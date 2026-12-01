open! Import

(** Runs expect tests compiled: a binary built with
    [Core_ir.Lower.Harness.Expect_tests tests] runs them, and its output is
    checked as [Expect_test_runner.run] checks the interpreter's. *)

(** The results of [tests], in order, run by [binary]. Its toplevel's output is
    given to [toplevel_output]. A test raising an exception ends with that
    error. A test crashing the runner, or taking longer than [time_limit], ends
    with an error saying so, and a new runner runs the tests after it. An error
    if the program's toplevel fails, with what it wrote to stderr. *)
val run
  :  Compiled_binary.t
  -> time_limit:Time_ns.Span.t option
  -> toplevel_output:(string -> unit)
  -> Typed.Expect_test.t list
  -> Expect_test_runner.Test_result.t list Or_error.t
