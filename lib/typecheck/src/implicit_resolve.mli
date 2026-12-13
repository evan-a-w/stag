open! Import

(** Deferred modular implicit resolution engine.

    Solves implicit module obligations [{M : S}] with strict 4-level precedence:
    1. Enclosing [{X : S}] parameters and [let implicit module] bindings
       (innermost scope first).
    2. Lexical [implicit module] declarations (current module, enclosing
       modules, prelude root — innermost first).
    3. Companion [implicit module]s on the nominal head type's defining module
       (respecting [.stagi] seals and lazy prelude imports).
    4. Structured fallback hook for Phase 4 compiler-synthesised [Free]/[Copy]
       instances ([Access]-crossing, structural tuples/records/variants, open
       rows). *)

val max_depth : int

module Local_implicit : sig
  type source =
    | Param of
        { name : string
        ; self : int
        ; lm : Local_module.t
        }
    | Local_struct of
        { name : string
        ; lm : Local_module.t
        }
    | Static_alias of
        { name : string
        ; path : Module_path.t
        ; scope : Module_scope.t
        }

  type t =
    { name : string
    ; source : source
    ; sig_ : Compiled_sig.t
    ; named_sigs : Canonical_name.Set.t
    ; type_params : (string * Type.arg) list
    ; implicit_params : Compiled_sig.Param.t list
    ; loc : Loc.t
    }
end

module Synthesized : sig
  (** Hook payload for Phase 4 compiler-synthesised [Free]/[Copy] instances. *)
  type t =
    { sig_name : Canonical_name.t
    ; target_ty : Type.ty
    ; description : string
    }
  [@@deriving sexp_of]
end

module Resolved : sig
  type t =
    | Static of Module_path.t
    | Apply_implicit of
        { functor_path : Module_path.t
        ; args : t list
        }
    | Local of
        { name : string
        ; lm : Local_module.t
        ; sig_ : Compiled_sig.t
        }
    | Synthesized of Synthesized.t

  module Key : sig
    type t [@@deriving compare, equal, hash, sexp_of]
  end

  val key : t -> Key.t
  val contains_local : t -> bool
  val to_string_hum : t -> string

  (** Converts to a [Program_env.Functor_body_implicit_val.resolved] when
      representable for functor-body coherence replay. *)
  val to_functor_body_val
    :  t
    -> Program_env.Functor_body_implicit_val.resolved option
end

module Obligation : sig
  type t =
    { param_name : string
    ; sig_name : Canonical_name.t option
    ; named_sigs : Canonical_name.Set.t
    ; targets : (string * Type.ty) list
    ; loc : Loc.t
    }
end

module Fallback : sig
  type t =
    Fresh.t
    -> Program_env.t
    -> viewpoint:Module_scope.t
    -> Obligation.t
    -> Synthesized.t option

  val none : t
end

module Context : sig
  type t =
    { fresh : Fresh.t
    ; program : Program_env.t
    ; viewpoint : Module_scope.t
    ; local_implicits : Local_implicit.t list list
    ; find_local_module_by_path : Module_path.t -> Local_module.t option
    ; rank : Type.Rank.t
    ; fallback : Fallback.t
    }
end

(** Resolves a single implicit obligation under [ctx], committing any output
    unifications of the unique winning candidate on [Ok]. *)
val resolve
  :  ?depth:int
  -> Context.t
  -> Obligation.t
  -> (Resolved.t, Typecheck_error.t) Result.t

(** Resolves an explicit parameterised [implicit module] argument (e.g.
    [copy {Ptr.Deep_copy} p]): matches [entry] against [obligation] and
    recursively solves [entry.implicit_params] under [ctx]. *)
val resolve_explicit_implicit_entry
  :  ?depth:int
  -> Context.t
  -> entry:Implicit_entry.t
  -> Obligation.t
  -> (Resolved.t, Typecheck_error.t) Result.t

(** Minimum rank of any free [Unbound] type/row/presence variable in [targets],
    used to decide whether a deferred obligation in a nested [let] must bubble
    to the enclosing scope before settling. *)
val min_unbound_rank : (string * Type.ty) list -> Type.Rank.t option

(** Extracts [(name, target_ty)] pairs for the 0-parameter type members of a
    [Compiled_sig.t] rooted at [mod_path]. *)
val sig_target_types
  :  mod_path:Module_path.t
  -> Compiled_sig.t
  -> (string * Type.ty) list
