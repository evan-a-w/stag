open! Import

(** A compiled test runner or bench server: a child process writing its replies,
    line by line, to the descriptor named by [STAG_HOST_FD] in its environment,
    see [c_runtime/stag_harness.c]. *)
type t

(** Runs [prog] (searched for in [PATH] if [use_path]) with [args], in a process
    group of its own, with [env] added to the environment, its stdout and stderr
    written to those files, and its stdin a pipe written by [write] if
    [stdin_pipe], else empty. *)
val spawn
  :  prog:string
  -> use_path:bool
  -> args:string list
  -> env:(string * string) list
  -> stdin_pipe:bool
  -> stdout:string
  -> stderr:string
  -> t

(** The next line of its replies, without its newline. [`Eof] once it closed
    them, eg. by exiting. [`Timeout] if none came by [deadline]. *)
val read_line
  :  t
  -> deadline:Time_ns.t option
  -> [ `Line of string | `Eof | `Timeout ]

(** Writes to its stdin. False if it closed it, eg. by exiting. *)
val write : t -> string -> bool

(** Kills its process group, unless it has been waited for. *)
val kill : t -> unit

(** Kills every runner spawned and not yet waited for, and their process groups.
    Safe to call from a signal handler: [spawn] blocks [SIGTERM] until the
    runner it starts is known here. *)
val kill_all : unit -> unit

(** Waits for it to exit, closing the pipes, unless it has been already. *)
val wait : t -> Core_unix.Exit_or_signal.t

(** Closes its stdin and waits for it to exit, killing it if it hasn't within
    [grace]. *)
val stop : t -> grace:Time_ns.Span.t -> Core_unix.Exit_or_signal.t

(** Runs [f], then kills it and waits for it, however [f] returns. *)
val protect : t -> f:(unit -> 'a) -> 'a

(** Why it stopped, from how it exited and what it wrote to stderr since, as the
    interpreter would say it. *)
val stop_message : status:Core_unix.Exit_or_signal.t -> stderr:string -> string
