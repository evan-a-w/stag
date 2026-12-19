open! Import

(** Building a program into a native binary whose [main] is a harness (see
    [Core_ir.Lower.Harness]), for [stag test -compiled] and
    [stag bench -compiled]. Binaries are cached by the digest of their LLVM IR,
    options and toolchain. *)

module Runtime : sig
  type t =
    | C
    | Stag
  [@@deriving sexp_of, equal, enumerate]

  (** [c] or [stag]. *)
  val of_string : string -> t Or_error.t

  (** The archive to link, [None] for the default C runtime. *)
  val rt_archive : t -> string option
end

module Options : sig
  type t =
    { runtime : Runtime.t
    ; opt_level : Llvm.Opt_level.t
    }
  [@@deriving sexp_of]

  val default : t

  (** Default options for compiled tests ([-O 0], C runtime). *)
  val test_default : t

  (** Compiled benches' baselines record their options. *)
  val baseline_mode : t -> Measure.Baseline.Mode.t

  (** [-runtime c|stag] and [-O LEVEL], as [stag compile]'s, [None] if neither
      is given. *)
  val param : default:t -> t option Command.Param.t
end

(** What [build] built. *)
type t =
  { path : string
  ; exceptions : Core_ir.Lower.Harness.Exceptions.t
  ; expect_points : string Located.t array
  (** Each [[%expect]] lowered, by the index its marker names. *)
  }

(** Builds [driver]'s program, which [Stag_runtime_eval] checked and has not
    evaluated, with [harness] as its [main], into [cache_dir] unless it is there
    already. With [program_source], its [Stag.Code.run]s compile code at run
    time (see [Stag_jit.Program_source]). *)
val build
  :  Options.t
  -> cache_dir:string
  -> ?program_source:Stag_jit.Program_source.t Or_error.t
  -> Driver.t
  -> Stag_jit.Program_source.Harness.t
  -> t Or_error.t
