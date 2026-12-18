open! Import

let host_fd = 3
let command_fd = 4

module Group_owner = struct
  type t =
    { adopt : Pid.t -> unit
    ; release : Pid.t -> unit
    ; lifeline : Core_unix.File_descr.t
    ; abandon : unit -> never_returns
    }
end

type t =
  { pid : Pid.t
  ; group_owner : Group_owner.t option
  ; replies : Core_unix.File_descr.t
  ; mutable commands : Core_unix.File_descr.t option
  ; buffer : Buffer.t
  ; chunk : Bytes.t
  ; mutable pos : int
  ; mutable stop : int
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

let spawn ?group_owner ~prog ~use_path ~args ~env ~stdout ~stderr () =
  let replies_r, replies_w = Core_unix.pipe ~close_on_exec:true () in
  let commands_r, commands_w = Core_unix.pipe ~close_on_exec:true () in
  let go_r, go_w = Core_unix.pipe ~close_on_exec:true () in
  let stdin_r = Core_unix.openfile "/dev/null" ~mode:[ O_RDONLY; O_CLOEXEC ] in
  let stdout_fd = open_out stdout in
  let stderr_fd = open_out stderr in
  let child_fds =
    [ stdin_r, Core_unix.stdin
    ; stdout_fd, Core_unix.stdout
    ; stderr_fd, Core_unix.stderr
    ; replies_w, Core_unix.File_descr.of_int host_fd
    ; commands_r, Core_unix.File_descr.of_int command_fd
    ]
  in
  let pid =
    match Core_unix.fork () with
    | `In_the_child ->
      (try
         let self = Core_unix.getpid () in
         Core_unix.setpgid ~of_:self ~to_:self;
         Core_unix.close go_w;
         (* Runs nothing before the group owner knows of its group: if we are
            gone before saying go, so is the program. *)
         if Core_unix.read go_r ~buf:(Bytes.create 1) <> 1
         then Core_unix.exit_immediately 127;
         Signal.Expert.set Signal.pipe Default;
         install_fds child_fds;
         never_returns
           (Core_unix.exec
              ~prog
              ~argv:(prog :: args)
              ~use_path
              ~env:
                (`Extend
                  (("STAG_HOST_FD", Int.to_string host_fd)
                   :: ("STAG_COMMAND_FD", Int.to_string command_fd)
                   :: env))
              ())
       with
       | exn ->
         eprintf "Failed to execute %s: %s\n%!" prog (Exn.to_string exn);
         Core_unix.exit_immediately 127)
    | `In_the_parent pid ->
      (* Also here, so that it is in its group before we may kill the group. *)
      (try Core_unix.setpgid ~of_:pid ~to_:pid with
       | Core_unix.Unix_error _ -> ());
      Option.iter group_owner ~f:(fun (owner : Group_owner.t) ->
        owner.adopt pid);
      ignore (Core_unix.write_substring go_w ~buf:"g" : int);
      pid
  in
  List.iter
    ([ go_r, (); go_w, () ] @ List.map child_fds ~f:(fun (fd, _) -> fd, ()))
    ~f:(fun (fd, ()) -> Core_unix.close fd);
  { pid
  ; group_owner
  ; replies = replies_r
  ; commands = Some commands_w
  ; buffer = Buffer.create 64
  ; chunk = Bytes.create 4096
  ; pos = 0
  ; stop = 0
  ; eof = false
  ; status = None
  }
;;

let take_line t =
  let start = t.pos in
  while t.pos < t.stop && not (Char.equal (Bytes.get t.chunk t.pos) '\n') do
    t.pos <- t.pos + 1
  done;
  Buffer.add_subbytes t.buffer t.chunk ~pos:start ~len:(t.pos - start);
  if t.pos = t.stop
  then None
  else (
    t.pos <- t.pos + 1;
    let line = Buffer.contents t.buffer in
    Buffer.clear t.buffer;
    Some line)
;;

(* Waits on its replies, and on the lifeline of its group's owner: once the
   owner's own supervisor is gone, so is it, and the runner with it. *)
let rec read_line t ~deadline =
  match take_line t with
  | Some line -> `Line line
  | None when t.eof -> `Eof
  | None ->
    let now = Time_ns.now () in
    if Option.exists deadline ~f:(fun deadline -> Time_ns.( >= ) now deadline)
    then `Timeout
    else (
      let lifeline =
        Option.map t.group_owner ~f:(fun (owner : Group_owner.t) ->
          owner.lifeline)
      in
      let ready =
        Poll.readable
          (t.replies :: Option.to_list lifeline)
          ~timeout:
            (Option.map deadline ~f:(fun deadline -> Time_ns.diff deadline now))
      in
      let is_ready fd = List.mem ready fd ~equal:Core_unix.File_descr.equal in
      Option.iter t.group_owner ~f:(fun owner ->
        if is_ready owner.lifeline then never_returns (owner.abandon ()));
      if is_ready t.replies
      then (
        t.pos <- 0;
        t.stop <- Core_unix.read t.replies ~buf:t.chunk;
        if t.stop = 0 then t.eof <- true);
      read_line t ~deadline)
;;

(* A runner that exits between our writes would otherwise kill us with SIGPIPE,
   which is only ignored for the write so as not to change it for the rest of
   the host. *)
let write t string =
  match t.commands with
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

let close_commands t =
  Option.iter t.commands ~f:Core_unix.close;
  t.commands <- None
;;

let wait t =
  match t.status with
  | Some status -> status
  | None ->
    close_commands t;
    Core_unix.close t.replies;
    let status = Core_unix.waitpid t.pid in
    (* Its group may outlive it, but can't be told from a new one with its pid
       once it is waited for. *)
    Option.iter t.group_owner ~f:(fun owner -> owner.release t.pid);
    t.status <- Some status;
    status
;;

let stop t ~grace =
  close_commands t;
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

let status_of : Core_unix.Exit_or_signal.t -> Runtime_error.Report.Status.t
  = function
  | Ok () -> Exit_code 0
  | Error (`Exit_non_zero code) -> Exit_code code
  | Error (`Signal signal) -> Signal signal
;;

let crashed ~status ~stderr : Runtime_error.Report.Kind.t =
  Crashed { status = status_of status; stderr }
;;

let stop_message ~status ~stderr =
  Runtime_error.Report.Kind.message (crashed ~status ~stderr)
;;
