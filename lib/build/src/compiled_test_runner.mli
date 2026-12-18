open! Import

(** Runs expect tests compiled: a binary built with
    [Core_ir.Lower.Harness.Expect_tests tests], or a JavaScript program from
    [Stag_js.Compile.emit_test_runner], runs them, and its output is checked as
    [Expect_test_runner.run] checks the interpreter's. *)

(** A program running tests over the protocol of [c_runtime/stag_harness.c]. *)
module Program : sig
  type t =
    { prog : string
    ; use_path : bool (** [prog] is a command found in [PATH]. *)
    ; args : string list
    ; exceptions : Core_ir.Lower.Harness.Exceptions.t
    ; expect_points : string Located.t array
    (** Each [[%expect]], by the index its marker names. *)
    }

  val of_binary : Compiled_binary.t -> t
end

(** The results of the [tests] at [indices] (all by default), in that order, run
    by [program], which is told each test to run in turn on its command
    descriptor. Its toplevel's output is given to [toplevel_output]. A test
    raising an exception ends with that error. A test crashing the runner, or
    taking longer than [time_limit], ends with an error saying so, and a new
    runner runs the tests after it. An error if the program's toplevel fails,
    with what it wrote to stderr. Runners are in process groups told to
    [group_owner], and their scratch files are in a directory in [in_dir]. *)
val run
  :  ?group_owner:Runner_process.Group_owner.t
  -> ?in_dir:string
  -> Program.t
  -> time_limit:Time_ns.Span.t option
  -> toplevel_output:(string -> unit)
  -> ?indices:int list
  -> Typed.Expect_test.t list
  -> Expect_test_runner.Test_result.t list Or_error.t
