open! Import

(** A compiled test runner or bench server: a child process writing its replies,
    line by line, to the descriptor named by [STAG_HOST_FD] in its environment,
    see [c_runtime/stag_harness.c]. *)
type t

(** Runs [prog] with [env] added to the environment, its stdout and stderr
    written to those files, and its stdin a pipe written by [write] if
    [stdin_pipe], else empty. *)
val spawn
  :  prog:string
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

(** Kills it, if it hasn't exited. *)
val kill : t -> unit

(** Waits for it to exit, closing the pipes. *)
val wait : t -> Core_unix.Exit_or_signal.t

(** Why it stopped, from how it exited and what it wrote to stderr since, as the
    interpreter would say it. *)
val stop_message : status:Core_unix.Exit_or_signal.t -> stderr:string -> string
