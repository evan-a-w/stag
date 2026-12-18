open! Import

(** Runs tasks in forked copies of this process, each sending messages back to
    it, so tasks run in parallel with the state this process had when they
    started. Only for single-domain processes without threads.

    Each worker runs in a process group of its own. If the pool is aborted, by
    an exception from [on_message] or [on_exit], or by [SIGINT], [SIGTERM] or
    [SIGHUP] to this process, it kills each worker's group and the groups the
    worker adopted (eg. of [Runner_process]es), and waits for the workers,
    before raising the exception, or killing this process with the signal. *)

(** What a worker can do: talk to the pool. *)
module Worker : sig
  type 'message t

  (** Sends a message, given to [on_message] in the pool, in the order sent. *)
  val send : 'message t -> 'message -> unit

  (** A directory of the worker's own, removed with everything in it once it
      exits, however it does. *)
  val scratch_dir : _ t -> string

  (** Tells the pool to kill process group [pid] if it aborts. For the pool to
      be sure to know of the group, the group must not run anything before this
      returns. *)
  val adopt_group : _ t -> Pid.t -> unit

  (** Takes back [adopt_group], once the group is gone. *)
  val release_group : _ t -> Pid.t -> unit
end

(** The most [jobs] [run] takes. *)
val max_jobs : int

(** Runs [work] on each task, at most [jobs] at once, each in a worker forked
    for it, whose stdout and stderr are kept in a file. Once a worker exits,
    [on_exit task ~status ~output] (what it wrote to stdout and stderr) gives
    the tasks to run next, eg. to resume after it crashed. A worker whose [work]
    raises prints the exception, and exits with code 2. Tasks start in order,
    but [on_message] and [on_exit] of different tasks are called in no
    particular order. *)
val run
  :  jobs:int
  -> (module Binable.S with type t = 'message)
  -> 'task list
  -> work:('task -> 'message Worker.t -> unit)
  -> on_message:('task -> 'message -> unit)
  -> on_exit:
       ('task
        -> status:Core_unix.Exit_or_signal.t
        -> output:string
        -> 'task list)
  -> unit
