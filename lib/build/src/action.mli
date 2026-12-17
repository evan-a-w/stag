open! Import

(** The commands of [stag-build]. Each prints diagnostics to stderr, with paths
    relative to the project root, and returns whether it succeeded. *)

val corrections_dir : string

(** Each command checks a target at most once, and not if a library it depends
    on has errors, within [limits] in each phase, and sees the prelude of
    [Program.config]. Output at compile time is discarded. An expect test in an
    executable is warned about, as it is never run. *)

(** Checks every target, each against the interfaces of the libraries it depends
    on, and not again while they and its own sources are unchanged
    ([Check_cache]). With [explain], prints how each was checked. *)
val build : ?explain:bool -> limits:Limits.t -> Project.t -> bool

(** Checks and evaluates the executable [name]. *)
val exec : limits:Limits.t -> Project.t -> string -> bool

module Target : sig
  type t =
    | Native
    | Js
  [@@deriving sexp_of, equal, enumerate]

  val to_string : t -> string
  val of_string : string -> t Or_error.t
end

(** Checks and compiles the executable [name] to [output] for [target].
    [js_externs] are additional JS external module paths/specifiers (rejected
    for [Native]); for [Js], transitive [(js_externals ...)] from the
    executable's dependency closure are included before [js_externs]. *)
val compile
  :  target:Target.t
  -> output:string
  -> js_externs:string list
  -> limits:Limits.t
  -> Project.t
  -> string
  -> bool

(** Runs the expect tests in the files of each library and test named, or all of
    them. A file whose tests fail has its corrected version written to
    [corrections_dir], mirroring its path, with the digest of the version it
    corrects, and the diff printed. A file whose tests pass, or whose target
    doesn't check or evaluate, has its stale correction removed. Run as [mode]
    says, compiled binaries cached in [compiled_dir], in up to [jobs] processes
    at once (1 by default, see [Parallel_tests]). *)
val test
  :  ?mode:Test_and_correct.Mode.t
  -> ?jobs:int
  -> limits:Limits.t
  -> Project.t
  -> string list
  -> bool

(** Where compiled tests and benches are cached. *)
val compiled_dir : string

(** Where [-save-baseline] saves baselines. *)
val bench_dir : string

(** Measures the [let%bench]es of every target, each in its own program and
    named [TARGET/NAME], or with [phases] the interpreter's phases on the
    program of each target ([TARGET/parse], etc., see [Phase_bench]), those
    containing any of [filters] (all without). Output is discarded. With
    [compiled], benches are measured compiled, see [Compiled_bench]. *)
val bench
  :  ?compiled:Compiled_binary.Options.t
  -> limits:Limits.t
  -> Project.t
  -> Bench_command.Options.t
  -> filters:string list
  -> phases:bool
  -> bool

(** Moves the corrections in [corrections_dir] over their sources. Refuses,
    leaving it, a correction whose source is not one of the project's or has
    changed since it was made. *)
val promote : Project.t -> bool

(** Formats every source of the project, printing the diff of each file that is
    not formatted, and rewriting it in [Inplace] mode. Fails on a parse error,
    or in [Check] mode if a file is not formatted. *)
val fmt : Project.t -> mode:Format.Mode.t -> bool
