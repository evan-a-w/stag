open! Import

(* Each message is sent as its length, in 8 bytes, then its bin_prot. *)
let header_length = 8

let frame (type message) (module M : Binable.S with type t = message) message =
  let payload = Binable.to_string (module M) message in
  let header = Bytes.create header_length in
  Stdlib.Bytes.set_int64_le header 0 (Int64.of_int (String.length payload));
  Bytes.to_string header ^ payload
;;

module Child = struct
  type 'task t =
    { task : 'task
    ; pid : Pid.t
    ; replies : Core_unix.File_descr.t
    ; output : string
    ; buffer : Buffer.t
    }

  (* Takes the messages complete in [buffer], in order. *)
  let rec take_messages t ~f =
    let length = Buffer.length t.buffer in
    if length >= header_length
    then (
      let size =
        Stdlib.String.get_int64_le
          (Buffer.To_string.sub t.buffer ~pos:0 ~len:header_length)
          0
        |> Int64.to_int_exn
      in
      if length >= header_length + size
      then (
        let payload =
          Buffer.To_string.sub t.buffer ~pos:header_length ~len:size
        in
        let rest =
          Buffer.To_string.sub
            t.buffer
            ~pos:(header_length + size)
            ~len:(length - header_length - size)
        in
        Buffer.clear t.buffer;
        Buffer.add_string t.buffer rest;
        f payload;
        take_messages t ~f))
  ;;

  let finish_killed t =
    (try Signal_unix.send_i Signal.kill (`Pid t.pid) with
     | Core_unix.Unix_error _ -> ());
    (try Core_unix.close t.replies with
     | Core_unix.Unix_error _ -> ());
    ignore (Core_unix.waitpid t.pid : Core_unix.Exit_or_signal.t);
    try Core_unix.unlink t.output with
    | Core_unix.Unix_error _ -> ()
  ;;
end

(* Asks [children] to stop, with [SIGTERM], kills those that haven't closed
   their end of the pipe within [grace], and waits for them all. *)
let stop_all children ~grace =
  List.iter children ~f:(fun (child : _ Child.t) ->
    try Signal_unix.send_i Signal.term (`Pid child.pid) with
    | Core_unix.Unix_error _ -> ());
  let deadline = Time_ns.add (Time_ns.now ()) grace in
  let chunk = Bytes.create 65536 in
  let rec drain (open_ : _ Child.t list) =
    let timeout = Time_ns.diff deadline (Time_ns.now ()) in
    if (not (List.is_empty open_)) && Time_ns.Span.is_positive timeout
    then (
      let ready =
        Core_unix.select
          ~restart:true
          ~read:(List.map open_ ~f:(fun child -> child.replies))
          ~write:[]
          ~except:[]
          ~timeout:(`After timeout)
          ()
      in
      drain
        (List.filter open_ ~f:(fun child ->
           (not
              (List.mem
                 ready.read
                 child.replies
                 ~equal:Core_unix.File_descr.equal))
           ||
           match Core_unix.read ~restart:true child.replies ~buf:chunk with
           | 0 -> false
           | _ -> true
           | exception Core_unix.Unix_error _ -> false)))
  in
  drain children;
  List.iter children ~f:Child.finish_killed
;;

let in_child messages ~work ~on_terminate task ~replies ~output =
  (* Not portable, but this process has one domain (see the interface). *)
  Signal.Expert.handle
    Signal.term
    (Basement.Stdlib_shim.Obj.magic_portable (fun (_ : Signal.t) ->
       on_terminate ();
       Core_unix.exit_immediately 3));
  let code =
    try
      let output = Core_unix.openfile output ~mode:[ O_WRONLY; O_TRUNC ] in
      Core_unix.dup2 ~src:output ~dst:Core_unix.stdout ();
      Core_unix.dup2 ~src:output ~dst:Core_unix.stderr ();
      Core_unix.close output;
      let channel = Core_unix.out_channel_of_descr replies in
      work task ~send:(fun message ->
        Out_channel.output_string channel (frame messages message);
        Out_channel.flush channel);
      0
    with
    | exn ->
      eprintf "%s\n" (Exn.to_string exn);
      2
  in
  Out_channel.flush stdout;
  Out_channel.flush stderr;
  Core_unix.exit_immediately code
;;

let run
  (type message)
  ?(on_terminate = ignore)
  ?(grace = Time_ns.Span.of_int_sec 2)
  ~jobs
  (module M : Binable.S with type t = message)
  tasks
  ~work
  ~on_message
  ~on_exit
  =
  let pending = ref tasks in
  let running = ref [] in
  let start task =
    Out_channel.flush stdout;
    Out_channel.flush stderr;
    let replies, replies_w = Core_unix.pipe ~close_on_exec:true () in
    let output = Filename_unix.temp_file "stag_worker" ".out" in
    match Core_unix.fork () with
    | `In_the_child ->
      Core_unix.close replies;
      List.iter !running ~f:(fun (child : _ Child.t) ->
        Core_unix.close child.replies);
      never_returns
        (in_child
           (module M)
           ~work
           ~on_terminate
           task
           ~replies:replies_w
           ~output)
    | `In_the_parent pid ->
      Core_unix.close replies_w;
      running
      := { Child.task; pid; replies; output; buffer = Buffer.create 4096 }
         :: !running
  in
  let finish (child : _ Child.t) =
    running
    := List.filter !running ~f:(fun (other : _ Child.t) ->
         not (Pid.equal other.pid child.pid));
    Core_unix.close child.replies;
    let status = Core_unix.waitpid child.pid in
    let output = In_channel.read_all child.output in
    Core_unix.unlink child.output;
    pending := on_exit child.task ~status ~output @ !pending
  in
  let chunk = Bytes.create 65536 in
  let read (child : _ Child.t) =
    match Core_unix.read ~restart:true child.replies ~buf:chunk with
    | 0 -> finish child
    | n ->
      Buffer.add_subbytes child.buffer chunk ~pos:0 ~len:n;
      Child.take_messages child ~f:(fun payload ->
        on_message child.task (Binable.of_string (module M) payload))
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
        Core_unix.select
          ~restart:true
          ~read:
            (List.map !running ~f:(fun (child : _ Child.t) -> child.replies))
          ~write:[]
          ~except:[]
          ~timeout:`Never
          ()
      in
      List.iter ready.read ~f:(fun fd ->
        match
          List.find !running ~f:(fun (child : _ Child.t) ->
            Core_unix.File_descr.equal child.replies fd)
        with
        | Some child -> read child
        | None -> ());
      loop ()
  in
  Exn.protect ~f:loop ~finally:(fun () ->
    stop_all !running ~grace;
    running := [])
;;
