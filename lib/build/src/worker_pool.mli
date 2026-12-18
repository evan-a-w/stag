open! Import

(** Runs tasks in forked copies of this process, each sending messages back to
    it, so tasks run in parallel with the state this process had when they
    started. Only for single-domain processes without threads. *)

(** Runs [work] on each task, at most [jobs] at once, each in a child forked for
    it, whose stdout and stderr are kept in a file. [work task ~send] sends
    messages, given to [on_message task] here, in the order sent. Once a child
    exits, [on_exit task ~status ~output] (what it wrote to stdout and stderr)
    gives the tasks to run next, eg. to resume after it crashed. A child whose
    [work] raises prints the exception, and exits with code 2. Tasks start in
    order, but [on_message] and [on_exit] of different tasks are called in no
    particular order. If one of them raises, the running children are sent
    [SIGTERM], on which they call [on_terminate] (eg. to kill processes of their
    own) and exit, and those still running after [grace] (2s by default) are
    killed. *)
val run
  :  ?on_terminate:(unit -> unit)
  -> ?grace:Time_ns.Span.t
  -> jobs:int
  -> (module Binable.S with type t = 'message)
  -> 'task list
  -> work:('task -> send:('message -> unit) -> unit)
  -> on_message:('task -> 'message -> unit)
  -> on_exit:
       ('task
        -> status:Core_unix.Exit_or_signal.t
        -> output:string
        -> 'task list)
  -> unit
