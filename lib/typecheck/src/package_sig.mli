open! Import

(** Conversion and validation between [Compiled_sig.t] and [Type.package_sig]. *)

(** Validates and converts [compiled] into a first-class module package
    signature:
    - Rejects functor signatures ([Package_functor_sig]).
    - Rejects polymorphic values ([Package_polymorphic_value]).
    - Resolves mode-polymorphic values to their unique most-general monomorphic
      modes, or rejects them ([Package_mode_polymorphic_value]).
    - Checks the Milestone 1 sized-values rule for all value and exception types
      ([Package_unsized_value]). *)
val of_compiled_sig
  :  ?name:Canonical_name.t
  -> Fresh.t
  -> Type_env.t
  -> loc:Loc.t
  -> Compiled_sig.t
  -> (Type.package_sig, Typecheck_error.t) Result.t

(** Converts a [Type.package_sig] back to a [Compiled_sig.t] for signature
    matching and populating unpacked modules. *)
val to_compiled_sig : ?loc:Loc.t -> Type.package_sig -> Compiled_sig.t

(** Whether [ty] is sized in the current scope (contains no unsized abstract
    types from unpacked first-class modules outside [box]/[ptr]/etc.). *)
val is_sized_in_scope : Fresh.t -> Type_env.t -> Type.ty -> bool

(** Scopes the current typecheck context [(fresh, type_env)] used by sizedness
    watchers when a polymorphic type/row variable from another unit or earlier
    declaration is unified in the current unit. *)
val with_sized_ctx : Fresh.t -> Type_env.t -> f:(unit -> 'a) -> 'a

(** Requires [ty] to be sized in the current scope, immediately failing with
    [Unification_error.Unsized_type] if [ty] contains an unsized abstract type
    outside [box]/[ptr]/etc., and attaching undoable [Watcher.t]s to any
    unbound/generic type or row variables that must remain sized across
    unification and generalization/instantiation. *)
val require_sized_result
  :  Fresh.t
  -> Type_env.t
  -> Type.ty
  -> (unit, Unification_error.t) Result.t
