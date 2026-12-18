open! Import

let max_jobs = 256

(* [select] can't wait on descriptors from [FD_SETSIZE] (1024 on Linux and
   macOS) on. *)
let fd_setsize = 1024

module Frame = struct
  type 'message t =
    | Message of 'message
    | Adopt of int
    | Release of int
  [@@deriving bin_io]
end

(* Each frame is sent as its length, in 8 bytes, then its bin_prot. *)
let header_length = 8

let with_header payload =
  let header = Bytes.create header_length in
  Stdlib.Bytes.set_int64_le header 0 (Int64.of_int (String.length payload));
  Bytes.to_string header ^ payload
;;

(* The bytes read from a pipe and not yet taken, from [start] to [stop]. *)
module Reader = struct
  type t =
    { mutable bytes : Bytes.t
    ; mutable start : int
    ; mutable stop : int
    }

  let create () = { bytes = Bytes.create 65536; start = 0; stop = 0 }

  (* Reads what is available, or [`Eof]. *)
  let read t fd =
    if t.stop = Bytes.length t.bytes
    then (
      let live = t.stop - t.start in
      let bytes =
        if 2 * live > Bytes.length t.bytes
        then Bytes.create (2 * Bytes.length t.bytes)
        else t.bytes
      in
      Bytes.blit ~src:t.bytes ~src_pos:t.start ~dst:bytes ~dst_pos:0 ~len:live;
      t.bytes <- bytes;
      t.start <- 0;
      t.stop <- live);
    match
      Core_unix.read
        ~restart:true
        fd
        ~buf:t.bytes
        ~pos:t.stop
        ~len:(Bytes.length t.bytes - t.stop)
    with
    | 0 -> `Eof
    | n ->
      t.stop <- t.stop + n;
      `Read
  ;;

  (* Gives [f] the payload of each complete frame, in order. *)
  let rec take t ~f =
    let available = t.stop - t.start in
    if available >= header_length
    then (
      let size =
        Stdlib.Bytes.get_int64_le t.bytes t.start |> Int64.to_int_exn
      in
      if available >= header_length + size
      then (
        let payload =
          Bytes.To_string.sub t.bytes ~pos:(t.start + header_length) ~len:size
        in
        t.start <- t.start + header_length + size;
        f payload;
        take t ~f))
  ;;
end

module Worker = struct
  type 'message t =
    { write : 'message Frame.t -> unit
    ; scratch_dir : string
    }

  let send t message = t.write (Message message)
  let scratch_dir t = t.scratch_dir
  let adopt_group t pid = t.write (Adopt (Pid.to_int pid))
  let release_group t pid = t.write (Release (Pid.to_int pid))
end

module Child = struct
  type 'task t =
    { task : 'task
    ; pid : Pid.t
    ; replies : Core_unix.File_descr.t
    ; reader : Reader.t
    ; scratch_dir : string
    ; groups : Pid.Hash_set.t (* Adopted and not released. *)
    }

  let output_path t = t.scratch_dir ^/ "output"

  let kill_groups t =
    List.iter
      (`Group t.pid
       :: List.map (Hash_set.to_list t.groups) ~f:(fun pid -> `Group pid))
      ~f:(fun target ->
        try Signal_unix.send_i Signal.kill target with
        | Core_unix.Unix_error _ -> ())
  ;;
end

let rec remove_tree path =
  match Core_unix.lstat path with
  | { st_kind = S_DIR; _ } ->
    Array.iter (Stdlib.Sys.readdir path) ~f:(fun name ->
      remove_tree (path ^/ name));
    Core_unix.rmdir path
  | _ -> Core_unix.unlink path
  | exception Core_unix.Unix_error (ENOENT, _, _) -> ()
;;

let interrupting = [ Signal.int; Signal.term; Signal.hup ]

exception Interrupted of Signal.t

(* Asynchronous exceptions, eg. [Stack_overflow], are caught too: else they
   would unwind to a handler in the code of the pool's process. *)
let in_child ~work task ~write_frame ~scratch_dir ~replies ~mask =
  let code =
    match
      Stdlib.Sys.with_async_exns (fun () ->
        let self = Core_unix.getpid () in
        Core_unix.setpgid ~of_:self ~to_:self;
        List.iter interrupting ~f:(fun signal ->
          Signal.Expert.set signal Default);
        ignore (Signal_unix.sigprocmask `Set mask : Signal.t list);
        let output =
          Core_unix.openfile
            (scratch_dir ^/ "output")
            ~mode:[ O_WRONLY; O_CREAT; O_TRUNC ]
            ~perm:0o600
        in
        Core_unix.dup2 ~src:output ~dst:Core_unix.stdout ();
        Core_unix.dup2 ~src:output ~dst:Core_unix.stderr ();
        Core_unix.close output;
        let channel = Core_unix.out_channel_of_descr replies in
        work
          task
          { Worker.write =
              (fun frame ->
                Out_channel.output_string channel (write_frame frame);
                Out_channel.flush channel)
          ; scratch_dir
          };
        0)
    with
    | code -> code
    | exception exn ->
      eprintf "%s\n" (Stdlib.Printexc.to_string exn);
      2
  in
  Out_channel.flush stdout;
  Out_channel.flush stderr;
  Core_unix.exit_immediately code
;;

let run
  (type message)
  ~jobs
  (module M : Binable.S with type t = message)
  tasks
  ~work
  ~on_message
  ~on_exit
  =
  if jobs < 1 || jobs > max_jobs
  then
    raise_s
      [%message
        "Worker_pool.run: jobs out of range" (jobs : int) (max_jobs : int)];
  let module F = struct
    type t = M.t Frame.t [@@deriving bin_io]
  end
  in
  let write_frame frame = with_header (Binable.to_string (module F) frame) in
  let pending = ref tasks in
  let running = ref [] in
  let mask = Signal_unix.sigprocmask `Block interrupting in
  (* The handlers only note the signal, and wake the [select] waiting on [wake]:
     raising from a handler would end the process. *)
  let interrupted = Atomic.make None in
  let wake, wake_w = Core_unix.pipe ~close_on_exec:true () in
  Core_unix.set_nonblock wake;
  Core_unix.set_nonblock wake_w;
  let handlers =
    List.map interrupting ~f:(fun signal ->
      ( signal
      , Signal.Expert.signal
          signal
          (Handle
             (fun signal ->
               Atomic.set interrupted (Some signal);
               try
                 ignore (Core_unix.single_write_substring wake_w ~buf:"!" : int)
               with
               | Core_unix.Unix_error _ -> ())) ))
  in
  let check_interrupted () =
    Option.iter (Atomic.get interrupted) ~f:(fun signal ->
      raise (Interrupted signal))
  in
  (* Signals are blocked but while waiting, so that they interrupt only that. *)
  let interruptible f =
    Exn.protect
      ~f:(fun () ->
        ignore (Signal_unix.sigprocmask `Unblock interrupting : Signal.t list);
        f ())
      ~finally:(fun () ->
        ignore (Signal_unix.sigprocmask `Block interrupting : Signal.t list))
  in
  let start task =
    Out_channel.flush stdout;
    Out_channel.flush stderr;
    let scratch_dir = Filename_unix.temp_dir "stag_worker" "" in
    let replies, replies_w = Core_unix.pipe ~close_on_exec:true () in
    if Core_unix.File_descr.to_int replies >= fd_setsize
    then (
      Core_unix.close replies;
      Core_unix.close replies_w;
      remove_tree scratch_dir;
      raise_s
        [%message
          "Worker_pool: too many open files to wait on another worker"
            ~fd:(Core_unix.File_descr.to_int replies : int)]);
    match Core_unix.fork () with
    | `In_the_child ->
      Core_unix.close replies;
      Core_unix.close wake;
      Core_unix.close wake_w;
      List.iter !running ~f:(fun (child : _ Child.t) ->
        Core_unix.close child.replies);
      never_returns
        (in_child ~work task ~write_frame ~scratch_dir ~replies:replies_w ~mask)
    | `In_the_parent pid ->
      Core_unix.close replies_w;
      (try Core_unix.setpgid ~of_:pid ~to_:pid with
       | Core_unix.Unix_error _ -> ());
      running
      := { Child.task
         ; pid
         ; replies
         ; reader = Reader.create ()
         ; scratch_dir
         ; groups = Pid.Hash_set.create ()
         }
         :: !running
  in
  let take (child : _ Child.t) ~on_message =
    Reader.take child.reader ~f:(fun payload ->
      match Binable.of_string (module F) payload with
      | Adopt pid -> Hash_set.add child.groups (Pid.of_int pid)
      | Release pid -> Hash_set.remove child.groups (Pid.of_int pid)
      | Message message -> on_message message)
  in
  let reap (child : _ Child.t) =
    running
    := List.filter !running ~f:(fun (other : _ Child.t) ->
         not (Pid.equal other.pid child.pid));
    Core_unix.close child.replies;
    let status = Core_unix.waitpid child.pid in
    (* Its processes left behind, eg. if it crashed. *)
    Child.kill_groups child;
    let output =
      try In_channel.read_all (Child.output_path child) with
      | Sys_error _ -> ""
    in
    remove_tree child.scratch_dir;
    status, output
  in
  let read (child : _ Child.t) =
    match Reader.read child.reader child.replies with
    | `Read -> take child ~on_message:(on_message child.task)
    | `Eof ->
      let status, output = reap child in
      pending := on_exit child.task ~status ~output @ !pending
  in
  let select fds ~timeout =
    (Core_unix.select ~restart:true ~read:fds ~write:[] ~except:[] ~timeout ())
      .read
  in
  let rec loop () =
    match !pending with
    | task :: rest when List.length !running < jobs ->
      pending := rest;
      start task;
      loop ()
    | _ when List.is_empty !running -> ()
    | _ ->
      let ready =
        interruptible (fun () ->
          select
            (wake
             :: List.map !running ~f:(fun (child : _ Child.t) -> child.replies)
            )
            ~timeout:`Never)
      in
      check_interrupted ();
      List.iter ready ~f:(fun fd ->
        match
          List.find !running ~f:(fun (child : _ Child.t) ->
            Core_unix.File_descr.equal child.replies fd)
        with
        | Some child -> read child
        | None -> ());
      loop ()
  in
  (* Kills the workers' groups, then reads what they sent before dying, to learn
     of every group they adopted, and kills those too. A process forked by a
     worker, which keeps its pipe open until it execs or exits, may delay the
     end of what it sent, so that is only waited for so long. *)
  let abort () =
    List.iter !running ~f:Child.kill_groups;
    let deadline = Time_ns.add (Time_ns.now ()) (Time_ns.Span.of_int_sec 5) in
    let rec drain (open_ : _ Child.t list) =
      let timeout = Time_ns.diff deadline (Time_ns.now ()) in
      if (not (List.is_empty open_)) && Time_ns.Span.is_positive timeout
      then (
        let ready =
          select
            (List.map open_ ~f:(fun (child : _ Child.t) -> child.replies))
            ~timeout:(`After timeout)
        in
        drain
          (List.filter open_ ~f:(fun (child : _ Child.t) ->
             (not
                (List.mem ready child.replies ~equal:Core_unix.File_descr.equal))
             ||
             match Reader.read child.reader child.replies with
             | `Read ->
               (try take child ~on_message:ignore with
                | _ -> ());
               true
             | `Eof -> false
             | exception Core_unix.Unix_error _ -> false)))
    in
    drain !running;
    List.iter !running ~f:(fun child -> ignore (reap child : _ * string))
  in
  let restore () =
    List.iter handlers ~f:(fun (signal, behavior) ->
      Signal.Expert.set signal behavior);
    Core_unix.close wake;
    Core_unix.close wake_w
  in
  match loop () with
  | () ->
    restore ();
    ignore (Signal_unix.sigprocmask `Set mask : Signal.t list)
  | exception exn ->
    let backtrace = Backtrace.Exn.most_recent () in
    abort ();
    restore ();
    (match exn with
     | Interrupted signal ->
       Signal_unix.send_i signal (`Pid (Core_unix.getpid ()))
     | _ -> ());
    (* Delivers the signal sent, if any, as this process would have without the
       pool. *)
    ignore (Signal_unix.sigprocmask `Set mask : Signal.t list);
    Exn.raise_with_original_backtrace exn backtrace
;;
