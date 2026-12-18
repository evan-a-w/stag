open! Import

let host_fd = 3

type t =
  { pid : Pid.t
  ; replies : Core_unix.File_descr.t
  ; mutable stdin : Core_unix.File_descr.t option
  ; buffer : Buffer.t
  ; chunk : Bytes.t
  ; mutable eof : bool
  ; mutable status : Core_unix.Exit_or_signal.t option
  }

let open_out path =
  Core_unix.openfile
    path
    ~mode:[ O_WRONLY; O_CREAT; O_TRUNC; O_CLOEXEC ]
    ~perm:0o600
;;

(* In the child: moves each source onto its destination. Sources are first
   copied above [host_fd], since any of them may be a destination if the host
   started with some of 0 to 2 closed; the copies at or below it are
   overwritten. *)
let install_fds child_fds =
  let rec above_host_fd fd =
    let copy = Core_unix.dup ~close_on_exec:true fd in
    if Core_unix.File_descr.to_int copy > host_fd
    then copy
    else above_host_fd fd
  in
  List.map child_fds ~f:(fun (src, dst) -> above_host_fd src, dst)
  |> List.iter ~f:(fun (src, dst) -> Core_unix.dup2 ~src ~dst ())
;;

(* The runners spawned and not yet waited for, by pid, which is also their
   process group's. *)
let live = Pid.Hash_set.create ()

let kill_process_and_group pid =
  List.iter
    [ `Pid pid; `Group pid ]
    ~f:(fun target ->
      try Signal_unix.send_i Signal.kill target with
      | Core_unix.Unix_error _ -> ())
;;

let kill_all () = Hash_set.iter live ~f:kill_process_and_group

let spawn ~prog ~use_path ~args ~env ~stdin_pipe ~stdout ~stderr =
  let replies_r, replies_w = Core_unix.pipe ~close_on_exec:true () in
  let stdin_r, stdin_w =
    if stdin_pipe
    then (
      let r, w = Core_unix.pipe ~close_on_exec:true () in
      r, Some w)
    else Core_unix.openfile "/dev/null" ~mode:[ O_RDONLY; O_CLOEXEC ], None
  in
  let stdout_fd = open_out stdout in
  let stderr_fd = open_out stderr in
  let child_fds =
    [ stdin_r, Core_unix.stdin
    ; stdout_fd, Core_unix.stdout
    ; stderr_fd, Core_unix.stderr
    ; replies_w, Core_unix.File_descr.of_int host_fd
    ]
  in
  (* Blocked until the runner is in [live], so that [kill_all] from a signal
     handler can't miss it. *)
  let blocked = Signal_unix.sigprocmask `Block [ Signal.term ] in
  let pid =
    match Core_unix.fork () with
    | `In_the_child ->
      (try
         let self = Core_unix.getpid () in
         Core_unix.setpgid ~of_:self ~to_:self;
         ignore (Signal_unix.sigprocmask `Set blocked : Signal.t list);
         Signal.Expert.set Signal.pipe Default;
         install_fds child_fds;
         never_returns
           (Core_unix.exec
              ~prog
              ~argv:(prog :: args)
              ~use_path
              ~env:(`Extend (("STAG_HOST_FD", Int.to_string host_fd) :: env))
              ())
       with
       | exn ->
         eprintf "Failed to execute %s: %s\n%!" prog (Exn.to_string exn);
         Core_unix.exit_immediately 127)
    | `In_the_parent pid ->
      (* Also here, so that it is in its group before we may kill the group. *)
      (try Core_unix.setpgid ~of_:pid ~to_:pid with
       | Core_unix.Unix_error _ -> ());
      Hash_set.add live pid;
      ignore (Signal_unix.sigprocmask `Set blocked : Signal.t list);
      pid
  in
  List.iter child_fds ~f:(fun (fd, _) -> Core_unix.close fd);
  { pid
  ; replies = replies_r
  ; stdin = stdin_w
  ; buffer = Buffer.create 64
  ; chunk = Bytes.create 4096
  ; eof = false
  ; status = None
  }
;;

let take_line t =
  let contents = Buffer.contents t.buffer in
  let%map.Option i = String.index contents '\n' in
  Buffer.clear t.buffer;
  Buffer.add_substring
    t.buffer
    contents
    ~pos:(i + 1)
    ~len:(String.length contents - i - 1);
  String.prefix contents i
;;

let rec read_line t ~deadline =
  match take_line t with
  | Some line -> `Line line
  | None when t.eof -> `Eof
  | None ->
    let timeout =
      match deadline with
      | None -> `Never
      | Some deadline ->
        `After
          (Time_ns.Span.max
             Time_ns.Span.zero
             (Time_ns.diff deadline (Time_ns.now ())))
    in
    let ready =
      Core_unix.select
        ~restart:true
        ~read:[ t.replies ]
        ~write:[]
        ~except:[]
        ~timeout
        ()
    in
    if List.is_empty ready.read
    then `Timeout
    else (
      let n = Core_unix.read t.replies ~buf:t.chunk in
      if n = 0
      then t.eof <- true
      else Buffer.add_subbytes t.buffer t.chunk ~pos:0 ~len:n;
      read_line t ~deadline)
;;

(* A runner that exits between our writes would otherwise kill us with SIGPIPE,
   which is only ignored for the write so as not to change it for the rest of
   the host. *)
let write t string =
  match t.stdin with
  | None -> false
  | Some fd ->
    let previous = Signal.Expert.signal Signal.pipe Ignore in
    Exn.protect
      ~finally:(fun () -> Signal.Expert.set Signal.pipe previous)
      ~f:(fun () ->
        match
          Core_unix.write_substring fd ~buf:string |> (ignore : int -> unit)
        with
        | () -> true
        | exception Core_unix.Unix_error (EPIPE, _, _) -> false)
;;

let kill t =
  if Option.is_none t.status then Signal_unix.send_i Signal.kill (`Group t.pid)
;;

let close_stdin t =
  Option.iter t.stdin ~f:Core_unix.close;
  t.stdin <- None
;;

let wait t =
  match t.status with
  | Some status -> status
  | None ->
    close_stdin t;
    Core_unix.close t.replies;
    let status = Core_unix.waitpid t.pid in
    Hash_set.remove live t.pid;
    t.status <- Some status;
    status
;;

let stop t ~grace =
  close_stdin t;
  let deadline = Time_ns.add (Time_ns.now ()) grace in
  let rec drain () =
    match read_line t ~deadline:(Some deadline) with
    | `Line _ -> drain ()
    | `Eof -> ()
    | `Timeout -> kill t
  in
  if Option.is_none t.status then drain ();
  wait t
;;

let protect t ~f =
  Exn.protect ~f ~finally:(fun () ->
    kill t;
    ignore (wait t : Core_unix.Exit_or_signal.t))
;;

let stop_message ~(status : Core_unix.Exit_or_signal.t) ~stderr =
  match String.strip stderr, status with
  | "", Ok () -> "Exited with code 0"
  | "", Error (`Exit_non_zero code) -> sprintf "Exited with code %d" code
  | "", Error (`Signal signal) ->
    sprintf "Crashed: killed by %s" (Signal.to_string signal)
  | stderr, _ -> stderr
;;
