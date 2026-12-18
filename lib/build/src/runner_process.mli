open! Import

(** A compiled test runner or bench server: a child process writing its replies,
    line by line, to the descriptor named by [STAG_HOST_FD] in its environment,
    see [c_runtime/stag_harness.c]. *)
type t

(** Who to tell of a runner's process group, eg. [Worker_pool.Worker]: told
    before the runner runs anything, and once it is waited for. *)
module Group_owner : sig
  type t =
    { adopt : Pid.t -> unit
    ; release : Pid.t -> unit
    }
end

(** Runs [prog] (searched for in [PATH] if [use_path]) with [args], in a process
    group of its own, with [env] added to the environment, its stdout and stderr
    written to those files, its stdin empty, and commands written by [write]
    readable from the descriptor named by [STAG_COMMAND_FD]. *)
val spawn
  :  ?group_owner:Group_owner.t
  -> prog:string
  -> use_path:bool
  -> args:string list
  -> env:(string * string) list
  -> stdout:string
  -> stderr:string
  -> unit
  -> t

(** The next line of its replies, without its newline. [`Eof] once it closed
    them, eg. by exiting. [`Timeout] if none came by [deadline]. *)
val read_line
  :  t
  -> deadline:Time_ns.t option
  -> [ `Line of string | `Eof | `Timeout ]

(** Writes a command. False if it closed them, eg. by exiting. *)
val write : t -> string -> bool

(** Kills its process group, unless it has been waited for. *)
val kill : t -> unit

(** Waits for it to exit, closing the pipes, unless it has been already. *)
val wait : t -> Core_unix.Exit_or_signal.t

(** Closes its commands and waits for it to exit, killing it if it hasn't within
    [grace]. *)
val stop : t -> grace:Time_ns.Span.t -> Core_unix.Exit_or_signal.t

(** Runs [f], then kills it and waits for it, however [f] returns. *)
val protect : t -> f:(unit -> 'a) -> 'a

(** Why it stopped, from how it exited and what it wrote to stderr since. *)
val stopped
  :  status:Core_unix.Exit_or_signal.t
  -> stderr:string
  -> Runtime_error.Report.Kind.t

(** [Runtime_error.Report.Kind.message (stopped ~status ~stderr)]. *)
val stop_message : status:Core_unix.Exit_or_signal.t -> stderr:string -> string
