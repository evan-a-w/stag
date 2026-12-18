open! Import

(** Runs tasks in forked copies of this process, each sending messages back to
    it, so tasks run in parallel with the state this process had when they
    started. Only for single-domain processes without threads.

    Each worker runs in a process group of its own, its stdin empty. If the pool
    is aborted, by an exception from a callback, or by [SIGINT], [SIGTERM],
    [SIGHUP] or [SIGQUIT] to this process (unless ignored when [run] started),
    it kills each worker's group and the groups the worker adopted (eg. of
    [Runner_process]es), and waits for the workers, before raising the
    exception, or killing this process with the signal. If this process is
    killed outright, each worker gets [SIGTERM], on which it [Worker.abandon]s. [SIGTSTP] (Ctrl-Z) stops the workers and their groups
    with this process, and they continue with it. *)

(** Raised by [run] when a signal aborted it, if the signal didn't end this
    process. *)
exception Interrupted of Signal.t [@@deriving sexp_of]

(** What a worker can do: talk to the pool. *)
module Worker : sig
  type 'message t

  (** Sends a message, given to [on_message] in the pool, in the order sent. *)
  val send : 'message t -> 'message -> unit

  (** A directory of the worker's own, removed with everything in it once
      [on_exit] returns. *)
  val scratch_dir : _ t -> string

  (** Tells the pool to kill process group [pid] if it aborts, and has the
      worker kill it if the pool is gone. For the pool to be sure to know of the
      group, the group must not run anything before this returns. *)
  val adopt_group : _ t -> Pid.t -> unit

  (** Takes back [adopt_group], once the group is gone. *)
  val release_group : _ t -> Pid.t -> unit

  (** Readable, at its end, once the pool is gone: to wait on with other
      descriptors. *)
  val lifeline : _ t -> Core_unix.File_descr.t

  (** What the worker does once the pool is gone: kills the groups it adopted,
      removes its scratch directory, and kills its own group, and so itself. *)
  val abandon : _ t -> never_returns
end

(** How a worker ended. *)
module Ending : sig
  type t =
    | Exited of Core_unix.Exit_or_signal.t
    | Timed_out (** Killed, its [deadline] passed. *)
  [@@deriving sexp_of]
end

(** Runs [work] on each task, at most [jobs] at once, each in a worker forked
    for it, whose stdout and stderr are kept in a file. A worker still running
    at its task's [deadline] (none by default), asked for before each wait, is
    killed. Once a worker exits, [on_exit task ending ~output ~scratch_dir]
    (with what it wrote to stdout and stderr, and its [Worker.scratch_dir])
    gives the tasks to run next, eg. to resume after it crashed. A worker whose
    [work] raises, even asynchronously (eg. [Stack_overflow]), prints the
    exception, and exits with code 2. Tasks start in order, but [on_message]
    and [on_exit] of different tasks are called in no particular order. *)
val run
  :  jobs:int
  -> (module Binable.S with type t = 'message)
  -> 'task list
  -> work:('task -> 'message Worker.t -> unit)
  -> ?deadline:('task -> Time_ns.t option)
  -> on_message:('task -> 'message -> scratch_dir:string -> unit)
  -> on_exit:
       ('task -> Ending.t -> output:string -> scratch_dir:string -> 'task list)
  -> unit
  -> unit
