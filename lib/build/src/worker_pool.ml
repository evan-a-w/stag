open! Import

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

exception Interrupted of Signal.t [@@deriving sexp_of]

let rec remove_tree path =
  match Core_unix.lstat path with
  | { st_kind = S_DIR; _ } ->
    Array.iter (Stdlib.Sys.readdir path) ~f:(fun name ->
      remove_tree (path ^/ name));
    Core_unix.rmdir path
  | _ -> Core_unix.unlink path
  | exception Core_unix.Unix_error (ENOENT, _, _) -> ()
;;

(* In a worker, the groups it adopted and its scratch directory, for [abandon],
   which may run in a signal handler. *)
let adopted : int list Atomic.t = Atomic.make []
let own_scratch_dir : string option Atomic.t = Atomic.make None

let abandon () =
  List.iter (Atomic.get adopted) ~f:(fun pid ->
    try Signal_unix.send_i Signal.kill (`Group (Pid.of_int pid)) with
    | Core_unix.Unix_error _ -> ());
  Option.iter (Atomic.get own_scratch_dir) ~f:(fun dir ->
    try remove_tree dir with
    | Core_unix.Unix_error _ -> ());
  (* Its own group, with what it started in it, and it. *)
  Signal_unix.send_i Signal.kill `My_group;
  Core_unix.exit_immediately 2
;;

external term_with_parent : int -> int -> unit = "stag_build_term_with_parent"

module Worker = struct
  type 'message t =
    { write : 'message Frame.t -> unit
    ; scratch_dir : string
    ; lifeline : Core_unix.File_descr.t
    }

  let send t message = t.write (Message message)
  let scratch_dir t = t.scratch_dir
  let lifeline t = t.lifeline

  let adopt_group t pid =
    Atomic.set adopted (Pid.to_int pid :: Atomic.get adopted);
    t.write (Adopt (Pid.to_int pid))
  ;;

  let release_group t pid =
    t.write (Release (Pid.to_int pid));
    Atomic.set
      adopted
      (List.filter (Atomic.get adopted) ~f:(fun other ->
         other <> Pid.to_int pid))
  ;;

  let abandon _ = abandon ()
end

module Ending = struct
  type t =
    | Exited of Core_unix.Exit_or_signal.t
    | Timed_out
  [@@deriving sexp_of]
end

module Child = struct
  type 'task t =
    { task : 'task
    ; pid : Pid.t
    ; replies : Core_unix.File_descr.t
    ; lifeline : Core_unix.File_descr.t (* Its write end: ours alone. *)
    ; reader : Reader.t
    ; scratch_dir : string
    ; groups : Pid.Hash_set.t (* Adopted and not released. *)
    ; mutable timed_out : bool
    }

  let output_path t = t.scratch_dir ^/ "output"

  let groups t =
    `Group t.pid
    :: List.map (Hash_set.to_list t.groups) ~f:(fun pid -> `Group pid)
  ;;

  let signal_groups t signal =
    List.iter (groups t) ~f:(fun target ->
      try Signal_unix.send_i signal target with
      | Core_unix.Unix_error _ -> ())
  ;;

  let kill_groups t = signal_groups t Signal.kill
end

let interrupting = [ Signal.int; Signal.term; Signal.hup; Signal.quit ]

(* Asynchronous exceptions, eg. [Stack_overflow], are caught too: else they
   would unwind to a handler in the code of the pool's process. *)
let in_child
  ~work
  task
  ~write_frame
  ~scratch_dir
  ~replies
  ~lifeline
  ~parent
  ~previous
  ~mask
  =
  let code =
    match
      Stdlib.Sys.with_async_exns (fun () ->
        let self = Core_unix.getpid () in
        Core_unix.setpgid ~of_:self ~to_:self;
        Atomic.set own_scratch_dir (Some scratch_dir);
        List.iter previous ~f:(fun (signal, behavior) ->
          Signal.Expert.set signal behavior);
        let terminate signal =
          (* Only an orphan owns its scratch directory. A test can send SIGTERM
             itself, in which case the pool still needs the output. *)
          if Pid.equal self (Core_unix.getpid ())
             && not
                  (Option.equal Pid.equal (Core_unix.getppid ()) (Some parent))
          then never_returns (abandon ());
          Signal.Expert.set signal Default;
          Signal_unix.send_i signal (`Pid (Core_unix.getpid ()))
        in
        Signal.Expert.set Signal.term (Handle terminate);
        term_with_parent
          (Pid.to_int parent)
          (Core_unix.File_descr.to_int lifeline);
        ignore (Signal_unix.sigprocmask `Set mask : Signal.t list);
        let null = Core_unix.openfile "/dev/null" ~mode:[ O_RDONLY ] in
        Core_unix.dup2 ~src:null ~dst:Core_unix.stdin ();
        Core_unix.close null;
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
          ; lifeline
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
  ?(deadline = fun _ -> None)
  ~on_message
  ~on_exit
  ()
  =
  if jobs < 1 then raise_s [%message "Worker_pool.run: jobs < 1" (jobs : int)];
  let module F = struct
    type t = M.t Frame.t [@@deriving bin_io]
  end
  in
  let write_frame frame = with_header (Binable.to_string (module F) frame) in
  let pending = ref tasks in
  let running = ref [] in
  let self = Core_unix.getpid () in
  (* The handlers only note the signal, and wake the wait on [wake]: raising
     from a handler would end the process. *)
  let interrupted = Atomic.make None in
  let suspended = Atomic.make false in
  let wake, wake_w = Core_unix.pipe ~close_on_exec:true () in
  Core_unix.set_nonblock wake;
  Core_unix.set_nonblock wake_w;
  let wake_up () =
    try ignore (Core_unix.single_write_substring wake_w ~buf:"!" : int) with
    | Core_unix.Unix_error _ -> ()
  in
  (* Signals ignored, eg. by [nohup], stay ignored. *)
  let install signal handler =
    match Signal.Expert.signal signal (Handle handler) with
    | Ignore ->
      Signal.Expert.set signal Ignore;
      None
    | previous -> Some (signal, previous)
  in
  let previous =
    List.filter_map interrupting ~f:(fun signal ->
      install signal (fun signal ->
        Atomic.set interrupted (Some signal);
        wake_up ()))
  in
  let handle_tstp _ =
    Atomic.set suspended true;
    wake_up ()
  in
  let previous_tstp = install Signal.tstp handle_tstp in
  let blocked = List.map previous ~f:fst in
  let mask = Signal_unix.sigprocmask `Block blocked in
  (* Signals are blocked but while waiting, so that they interrupt only that. *)
  let interruptible f =
    Exn.protect
      ~f:(fun () ->
        ignore (Signal_unix.sigprocmask `Unblock blocked : Signal.t list);
        f ())
      ~finally:(fun () ->
        ignore (Signal_unix.sigprocmask `Block blocked : Signal.t list))
  in
  let suspend () =
    Atomic.set suspended false;
    List.iter !running ~f:(fun child -> Child.signal_groups child Signal.stop);
    Signal.Expert.set Signal.tstp Default;
    (* Stops this process, until it is continued. *)
    Signal_unix.send_i Signal.tstp (`Pid self);
    Signal.Expert.set Signal.tstp (Handle handle_tstp);
    List.iter !running ~f:(fun child -> Child.signal_groups child Signal.cont)
  in
  let check_signals () =
    Option.iter (Atomic.get interrupted) ~f:(fun signal ->
      raise (Interrupted signal));
    if Atomic.get suspended then suspend ()
  in
  let start task =
    Out_channel.flush stdout;
    Out_channel.flush stderr;
    let scratch_dir = Filename_unix.temp_dir "stag_worker" "" in
    let replies, replies_w = Core_unix.pipe ~close_on_exec:true () in
    let lifeline_r, lifeline_w = Core_unix.pipe ~close_on_exec:true () in
    match Core_unix.fork () with
    | `In_the_child ->
      List.iter
        ([ replies; lifeline_w; wake; wake_w ]
         @ List.concat_map !running ~f:(fun (child : _ Child.t) ->
           [ child.replies; child.lifeline ]))
        ~f:Core_unix.close;
      never_returns
        (in_child
           ~work
           task
           ~write_frame
           ~scratch_dir
           ~replies:replies_w
           ~lifeline:lifeline_r
           ~parent:self
           ~previous:
             (Option.to_list previous_tstp
              @ List.map previous ~f:(fun (signal, behavior) ->
                signal, behavior))
           ~mask)
    | `In_the_parent pid ->
      Core_unix.close replies_w;
      Core_unix.close lifeline_r;
      (try Core_unix.setpgid ~of_:pid ~to_:pid with
       | Core_unix.Unix_error _ -> ());
      running
      := { Child.task
         ; pid
         ; replies
         ; lifeline = lifeline_w
         ; reader = Reader.create ()
         ; scratch_dir
         ; groups = Pid.Hash_set.create ()
         ; timed_out = false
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
  (* Waits for it, once it closed its replies, killing what it left behind, eg.
     if it crashed, while its pid still names its group. *)
  let collect (child : _ Child.t) =
    running
    := List.filter !running ~f:(fun (other : _ Child.t) ->
         not (Pid.equal other.pid child.pid));
    Core_unix.close child.replies;
    Core_unix.close child.lifeline;
    Child.kill_groups child;
    let status = Core_unix.waitpid child.pid in
    let output =
      try In_channel.read_all (Child.output_path child) with
      | Sys_error _ -> ""
    in
    let ending : Ending.t =
      if child.timed_out then Timed_out else Exited status
    in
    ending, output
  in
  let read (child : _ Child.t) =
    match Reader.read child.reader child.replies with
    | `Read ->
      take child ~on_message:(fun message ->
        on_message child.task message ~scratch_dir:child.scratch_dir)
    | `Eof ->
      let ending, output = collect child in
      let next =
        Exn.protect
          ~f:(fun () ->
            on_exit child.task ending ~output ~scratch_dir:child.scratch_dir)
          ~finally:(fun () -> remove_tree child.scratch_dir)
      in
      pending := next @ !pending
  in
  let rec drain_wake () =
    match Core_unix.read wake ~buf:(Bytes.create 64) with
    | 0 -> ()
    | _ -> drain_wake ()
    | exception Core_unix.Unix_error ((EAGAIN | EWOULDBLOCK | EINTR), _, _) ->
      ()
  in
  let rec loop () =
    check_signals ();
    match !pending with
    | task :: rest when List.length !running < jobs ->
      pending := rest;
      start task;
      loop ()
    | _ when List.is_empty !running -> ()
    | _ ->
      let now = Time_ns.now () in
      let timeout =
        List.filter_map !running ~f:(fun (child : _ Child.t) ->
          if child.timed_out
          then None
          else (
            match deadline child.task with
            | Some deadline when Time_ns.( <= ) deadline now ->
              child.timed_out <- true;
              Child.kill_groups child;
              None
            | Some deadline -> Some (Time_ns.diff deadline now)
            | None -> None))
        |> List.min_elt ~compare:Time_ns.Span.compare
      in
      let ready =
        interruptible (fun () ->
          Poll.readable
            (wake
             :: List.map !running ~f:(fun (child : _ Child.t) -> child.replies)
            )
            ~timeout)
      in
      drain_wake ();
      check_signals ();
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
          Poll.readable
            (List.map open_ ~f:(fun (child : _ Child.t) -> child.replies))
            ~timeout:(Some timeout)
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
    List.iter !running ~f:(fun (child : _ Child.t) ->
      ignore (collect child : Ending.t * string);
      remove_tree child.scratch_dir)
  in
  let restore () =
    List.iter
      (Option.to_list previous_tstp @ previous)
      ~f:(fun (signal, behavior) -> Signal.Expert.set signal behavior);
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
     | Interrupted signal -> Signal_unix.send_i signal (`Pid self)
     | _ -> ());
    (* Delivers the signal sent, if any, as this process would have without the
       pool. *)
    ignore (Signal_unix.sigprocmask `Set mask : Signal.t list);
    Exn.raise_with_original_backtrace exn backtrace
;;
