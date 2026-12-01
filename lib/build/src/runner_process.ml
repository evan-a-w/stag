open! Import

let host_fd = 3

type t =
  { pid : Pid.t
  ; replies : Core_unix.File_descr.t
  ; stdin : Core_unix.File_descr.t option
  ; buffer : Buffer.t
  ; chunk : Bytes.t
  ; mutable eof : bool
  ; mutable exited : bool
  }

let open_out path =
  Core_unix.openfile
    path
    ~mode:[ O_WRONLY; O_CREAT; O_TRUNC; O_CLOEXEC ]
    ~perm:0o600
;;

let spawn ~prog ~env ~stdin_pipe ~stdout ~stderr =
  (* A runner that exits between our writes would otherwise kill us. *)
  Signal.ignore Signal.pipe;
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
  let pid =
    match Core_unix.fork () with
    | `In_the_child ->
      (try
         (* The sources are above 2, so only the last, onto [host_fd], can
            overwrite one, which is copied by then. *)
         List.iter child_fds ~f:(fun (src, dst) ->
           if Core_unix.File_descr.equal src dst
           then Core_unix.clear_close_on_exec dst
           else Core_unix.dup2 ~src ~dst ());
         never_returns
           (Core_unix.exec
              ~prog
              ~argv:[ prog ]
              ~use_path:false
              ~env:(`Extend (("STAG_HOST_FD", Int.to_string host_fd) :: env))
              ())
       with
       | exn ->
         eprintf "Failed to execute %s: %s\n%!" prog (Exn.to_string exn);
         Core_unix.exit_immediately 127)
    | `In_the_parent pid -> pid
  in
  List.iter child_fds ~f:(fun (fd, _) -> Core_unix.close fd);
  { pid
  ; replies = replies_r
  ; stdin = stdin_w
  ; buffer = Buffer.create 64
  ; chunk = Bytes.create 4096
  ; eof = false
  ; exited = false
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

let write t string =
  match t.stdin with
  | None -> false
  | Some fd ->
    (match
       Core_unix.write_substring fd ~buf:string |> (ignore : int -> unit)
     with
     | () -> true
     | exception Core_unix.Unix_error (EPIPE, _, _) -> false)
;;

let kill t = if not t.exited then Signal_unix.send_i Signal.kill (`Pid t.pid)

let wait t =
  Option.iter t.stdin ~f:Core_unix.close;
  Core_unix.close t.replies;
  let status = Core_unix.waitpid t.pid in
  t.exited <- true;
  status
;;

let stop_message ~(status : Core_unix.Exit_or_signal.t) ~stderr =
  match String.strip stderr, status with
  | "", Ok () -> "Exited with code 0"
  | "", Error (`Exit_non_zero code) -> sprintf "Exited with code %d" code
  | "", Error (`Signal signal) ->
    sprintf "Crashed: killed by %s" (Signal.to_string signal)
  | stderr, _ -> stderr
;;
