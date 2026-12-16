open! Import

(** The type checker. Ids, which appear in sexps of types, depend only on what
    was done with the [t]. *)
type t

(** How a program's check checks the prelude. *)
module Prelude_checking : sig
  type t =
    | Units of Prelude_units.Settings.t (** In [Prelude_units]. *)
    | With_program
    (** For tests: as [check_prelude] does, with the program, to compare with
        [Units]. *)
  [@@deriving sexp_of]

  (** [Units] of [Prelude_units.Settings.default]. *)
  val default : t
end

(** Toplevel splices are run by [interpreter] while checking, which also gets
    every checked toplevel, to evaluate those used at compile time on demand,
    and the rest when it is [Interpreter.eval]ed. Idents are made by [stamps],
    which [interpreter] must have been created with, so are unique among those
    of every program it checks and those it mints. Its budget (see
    [Interpreter.set_limits]) is shared by every program checked with [t], but
    doesn't cover the prelude's compile-time code, which runs once per process
    within limits of its own, its output dropped (see [Prelude_units]); and
    toplevels it evaluates keep their values when [Interpreter.eval]ed. Programs
    see [prelude], by default [Prelude.toplevels]. With [const_toplevels]
    (default false, as for the interpreter), every toplevel must be [const].
    Externals may be called at compile time as [compile_time_c_calls] says, by
    default only the prelude's. With [record_references] (default false),
    [Checked.references] are recorded. Warnings are reported as [warnings] say
    ([Warning.Settings.default] by default), changed by [warning] attributes;
    the prelude's only by [check_prelude]. Programs' checks check the prelude as
    [prelude_checking] says, by default [Prelude_checking.default]. *)
val create
  :  stamps:Stamp_counter.t
  -> interpreter:Interpreter.t
  -> ?const_toplevels:bool
  -> ?compile_time_c_calls:Compile_time_c_calls.t
  -> ?record_references:bool
  -> ?warnings:Warning.Settings.t
  -> ?prelude:Syntax.Toplevel.t list
  -> ?prelude_checking:Prelude_checking.t
  -> unit
  -> t

module Checked : sig
  type sealed_implementations
  type implicit_env

  type t =
    { signature : Signature.t
    (** The signature of the program, mirroring it item by item, without its
        expect tests. *)
    ; sealed_implementations : sealed_implementations
    (** Unsealed implementation signatures of sealed modules at every nesting
        level. *)
    ; implicits : implicit_env
    (** Viewpoint- and seal-aware implicit environment for the checked program. *)
    ; program : Typed.Program.t
    ; expansions : Expansion.t list
    (** Of each [include%inline] and [module%inline], in source order. *)
    ; references : (Loc.t * Name_reference.t) list option
    (** The names of types, constructors and fields in the source, by location,
        and what they resolved to, if [create]d to record them. *)
    ; crosses_access : Type.ty -> bool
    (** Whether a type crosses the access axis, as checked: for
        [Signature.to_string_hum]. *)
    ; warnings : Typecheck_error.t list
    (** Each once, by location. Those [create]'s [warnings] make errors are
        among [Failed.errors] instead. *)
    ; crosses : Type.ty -> bool
    (** Whether values of a type of the program cross every mode axis (hold no
        pointers), for [Signature.interface_to_string_hum]. *)
    ; frame_ability : Type.ty -> Frame_ability.t
    (** What a coroutine frame of the program allows, for an interface inferred
        from it ([Frame_ability_check.ability]). *)
    ; interface_crossing :
        ?generated:(Canonical_name.t -> bool)
        -> path:string list
        -> unit
        -> (Type.ty -> bool) * (Type.ty -> bool)
    (** [(crosses, crosses_access)] as seen from the parent of [path] (outside
        [path]'s seal, inside enclosing seals), treating hidden types satisfied
        by [generated] as transparent. *)
    }

  (** The program's signature with the sealed modules along [path] replaced by
      their unsealed implementations, while preserving seals inside [path] and
      in sibling modules. *)
  val implementation : t -> path:string list -> Signature.t

  (** Lexical implicit modules visible from the module at [path] (innermost
      scope first), optionally filtered to those implementing [sig_name]. *)
  val lexical_implicits
    :  ?sig_name:Canonical_name.t
    -> path:string list
    -> t
    -> Implicit_entry.t list list

  (** Companion implicit modules visible in [type_module] from the viewpoint at
      [viewpoint], respecting module seals and triggering lazy prelude loading. *)
  val companion_implicits
    :  ?sig_name:Canonical_name.t
    -> viewpoint:string list
    -> t
    -> Module_path.t
    -> Implicit_entry.t list
end

(** What checked of a program with errors. *)
module Failed : sig
  type t =
    { errors : Typecheck_error.t list
    (** Not empty, each once, by location, then in the order found. *)
    ; partial : Checked.t
    (** What did not check is [Typed.Expr.Desc.Error] of its parts that did, and
        is left out of [signature]. *)
    }
end

(** Declarations, in any module, may refer to each other in any order. Names are
    first checked unique: members per module, parameters per type. Then
    declarations are checked in order, depth first, except those used before
    their turn, which are checked on demand: a type declaration once its
    constructors, fields or emptiness are used, a toplevel binding once used.
    Each strongly connected component of toplevel bindings is generalized once
    fully checked, if all its members are syntactic values and it is not
    recursive through a non-function, and persistent if all are syntactic
    functions.

    A toplevel splice is checked, run and replaced by the code it generates,
    inferred anew where it is spliced. Code run at compile time may use any
    toplevel whose component is checked. So a splice may run before later type
    declarations are checked.

    Checking goes on past errors: what did not check has type [Type.error], so
    that what uses it is not in error too, and splices whose code did not check
    are not run, generating nothing. *)
(** The modules of each of [units] are a library's units (see
    {!Module_scope.add}). *)
val typecheck
  :  ?units:Module_path.t list
  -> t
  -> program:Syntax.Program.t
  -> (Checked.t, Failed.t) Result.t

(** Checks the prelude itself, as [typecheck] does a program, all of its
    declarations, not only those a program uses: its [signature] is the
    prelude's. *)
val check_prelude : t -> (Checked.t, Failed.t) Result.t

(** The signature of the prelude ([Prelude]), which every program sees. *)
val prelude_signature : t -> Signature.t
