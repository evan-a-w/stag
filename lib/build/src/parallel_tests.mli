open! Import

(** Runs expect tests in parallel, in up to [jobs] processes at once (see
    [Worker_pool]), with the same results, in the same order, for every [jobs]:
    each file's tests run, in order, in a copy of the program of their own,
    after its toplevel, so tests can't see what the tests of other files did. *)

(** [Expect_test_runner.run ~limits] of [tests], which are those of [driver],
    evaluated. A test crashing its process (eg. by overflowing the stack) ends
    with an error saying so, after the output it printed until then, and a new
    process runs the tests after it. *)
val interpreted
  :  jobs:int
  -> limits:Limits.t
  -> Driver.t
  -> Typed.Expect_test.t list
  -> Expect_test_runner.Test_result.t list

(** As [Compiled_test_runner.run], each file's tests in runners of their own,
    its toplevel's output given to [toplevel_output] by the process running the
    first file's tests. *)
val compiled
  :  jobs:int
  -> Compiled_test_runner.Program.t
  -> time_limit:Time_ns.Span.t option
  -> toplevel_output:(string -> unit)
  -> Typed.Expect_test.t list
  -> Expect_test_runner.Test_result.t list Or_error.t

(** The default number of jobs: the number of cores. *)
val default_jobs : unit -> int

(** [-j N], [default_jobs ()] by default. *)
val jobs_param : int Command.Param.t
