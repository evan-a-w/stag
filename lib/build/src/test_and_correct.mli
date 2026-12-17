open! Import

(** Running a checked program's expect tests and correcting its files, as
    [stag test] and [stag-build test] do. Stale inline expansions are errors,
    corrected like failing tests. *)

module Outcome : sig
  type t =
    { evaluated : bool (** The program evaluated, so its tests ran. *)
    ; tests : int
    ; failed : int
    ; errors : int
    (** Of [failed], those with a runtime error or different outputs at an
        [[%expect]], which correcting can't fix. *)
    ; differ : int
    (** Tests, and the toplevel's output, which differ compiled and interpreted,
        with [-differential]. *)
    ; stale : int (** Stale inline expansions. *)
    ; corrected : int (** Files with a correction. *)
    ; write_failed : bool
    }

  (** Prints, to stderr, how many tests failed and expansions are stale, if any,
      prefixed by [target], saying they are promoted if [promoted]. *)
  val print_summary : ?target:string -> ?promoted:bool -> t -> unit

  (** It evaluated, its errors and differences are none, its corrections were
      written and, if [mismatches_fail], it has no correction. *)
  val passed : mismatches_fail:bool -> t -> bool
end

(** How the tests run. *)
module Mode : sig
  type t =
    | Interpreted
    | Compiled of Compiled_binary.Options.t
    (** By a binary, see [Compiled_test_runner], and the program's toplevel by
        its [main], whose output is printed to stdout. *)
    | Differential of Compiled_binary.Options.t
    (** Both, correcting by the interpreter's results, and reporting where the
        compiled results, or the toplevel's output, differ. *)
    | Js
    (** By a JavaScript program (see [Stag_js.Compile.emit_test_runner]) run by
        [node], as [Compiled] runs them. *)

  (** [-compiled], [-differential] or [-js], with
      [Compiled_binary.Options.param]. *)
  val param : t Command.Param.t

  (** What the program must be checked with, see [run]. *)
  val interpreter : t -> (module Interpreter_intf.S)

  (** Says what the modes do, for [-help]. *)
  val readme : cache_dir:string -> string
end

(** Evaluates [driver], whose interpreter's output is as set, then runs the
    tests in [files], within [limits], as [mode] says (interpreted by default),
    in up to [jobs] processes at once (1 by default, see [Parallel_tests]).
    [driver] must be checked with [Mode.interpreter mode]. Compiled, binaries
    are cached in [cache_dir]. With [Js], the program imports [js_externals],
    each a specifier with the directory it is relative to, as
    [Program.js_externals] gives them. Its diagnostics (stale expansions, a
    runtime error, failed tests, differences) are given to [report], then each
    file's correction, or [None] if it has none, to [write], whose error is
    reported too. *)
val run
  :  ?mode:Mode.t
  -> ?jobs:int
  -> ?js_externals:(string * string) list
  -> cache_dir:string
  -> ?program_source:Stag_jit.Program_source.t Or_error.t
  -> limits:Limits.t
  -> report:(Diagnostic.t -> unit)
  -> write:
       (Source_file.t
        -> corrected:string option
        -> (unit, Diagnostic.t) Result.t)
  -> files:Source_file.t list
  -> Driver.t
  -> Outcome.t
