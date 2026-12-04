open! Import

(** The sources of a program compiled with run-time code generation, embedded in
    it so that the code it runs is compiled against the program checked again
    from them, deterministically, as it was when it was compiled. *)

module File : sig
  type t =
    { path : string
    ; contents : string
    }
  [@@deriving sexp]

  val of_source_file : Source_file.t -> t
end

module Prelude_sources : sig
  (** As [Prelude.Sources.t]. *)
  type t =
    { prelude : File.t
    ; core : File.t list
    ; interfaces : File.t list [@sexp.list]
    }
  [@@deriving sexp]
end

module Module : sig
  (** As [Driver.Module_group.t]. *)
  type t =
    | File of File.t
    | Group of string * t list
  [@@deriving sexp]
end

module C_calls_library : sig
  (** Root module [module_] is of [library], whose externals may be called at
      compile time if [allowed] (see [Compile_time_c_calls.of_libraries]). *)
  type t =
    { module_ : string
    ; library : string
    ; allowed : bool
    }
  [@@deriving sexp]
end

module Harness : sig
  (** Which [Core_ir.Lower.Harness.t] the program was lowered with. *)
  type t =
    | Expect_tests of string list
    (** [Expect_test_runner.tests] of these files. *)
    | Benches of string list option
    (** A session per bench (and argument) of these files, or all. *)
  [@@deriving sexp]

  val lower : t -> Driver.t -> Core_ir.Lower.Harness.t
end

type t =
  { prelude : Prelude_sources.t option (** [None]: the embedded prelude. *)
  ; modules : Module.t list (** In the order they were checked in. *)
  ; compile_time_c_calls : C_calls_library.t list option
  (** [None]: only the prelude's. *)
  ; expect_tests : bool
  (** Whether the program was lowered with [extra_exprs] its expect tests. *)
  ; harness : Harness.t option
  }
[@@deriving sexp]

val of_modules
  :  ?prelude:Prelude.Sources.t
  -> ?compile_time_c_calls:C_calls_library.t list
  -> ?expect_tests:bool
  -> Module.t list
  -> t

(** [of_modules] of a module per file. *)
val create
  :  ?prelude:Prelude.Sources.t
  -> ?expect_tests:bool
  -> Source_file.t list
  -> t

val with_harness : t -> Harness.t -> t
val to_string : t -> string
val of_string : string -> t

(** Checks the program as [stag compile] did, with no limits and no output. *)
val check : t -> Driver.t Or_error.t

(** The [extra_exprs] of [Core_ir.Lower.of_lower] the program was lowered with,
    of [check]'s result: each expect test as [expect_<i>] if [expect_tests]. *)
val extra_exprs : t -> Driver.t -> (string * Typed.Expr.t) list

(** [Harness.lower] of [harness], of [check]'s result. *)
val harness : t -> Driver.t -> Core_ir.Lower.Harness.t option
