open! Import

(** Conversion and validation between [Compiled_sig.t] and [Type.package_sig]. *)

(** Validates and converts [compiled] into a first-class module package
    signature:
    - Rejects functor signatures ([Package_functor_sig]).
    - Rejects polymorphic values ([Package_polymorphic_value]).
    - Resolves mode-polymorphic values to their unique most-general monomorphic
      modes, or rejects them ([Package_mode_polymorphic_value]).
    - Checks the sizedness rules for package values and exceptions: top-level
      [PVal]s may have unsized types (recorded in [PVal.unsized]), while
      [PException] payloads and [TArrow] parameter/return types inside [PVal]
      must be sized ([Package_unsized_value]). *)
val of_compiled_sig
  :  ?name:Canonical_name.t
  -> Fresh.t
  -> Type_env.t
  -> loc:Loc.t
  -> Compiled_sig.t
  -> (Type.package_sig, Typecheck_error.t) Result.t

val evidence_key
  :  Fresh.t
  -> Type_env.t
  -> viewpoint:Module_scope.t
  -> loc:Loc.t
  -> self:Module_path.t
  -> Compiled_sig.Item.t list
  -> (Type_key.Moded.t * Type_key.Moded.t * Type_key.Moded.t) option

(** Converts a [Type.package_sig] back to a [Compiled_sig.t] for signature
    matching and populating unpacked modules. *)
val to_compiled_sig : ?loc:Loc.t -> Type.package_sig -> Compiled_sig.t

(** Whether [ty] is sized in the current scope (contains no unsized abstract
    types or unsized-polymorphic variables outside [box]/[ptr]/etc.). *)
val is_sized_in_scope : Fresh.t -> Type_env.t -> Type.ty -> bool

(** Whether a type declaration [decl] (optionally named [name]) defines a sized
    type (not [Abstract_unsized], not marked unsized abstract under [name] from
    the current viewpoint, and its body does not contain unsized abstract types,
    treating [decl.params] as sized parameters). *)
val is_type_decl_sized
  :  Fresh.t
  -> Type_env.t
  -> ?name:Canonical_name.t
  -> Signature.Type_decl.t
  -> bool

(** Attaches the sizedness watcher to a type or row variable if not already
    present. *)
val attach_sized_ty : (Type.ty, Nothing.t) Type.Var.t -> unit

val attach_sized_row : (Type.row, Type.bound) Type.Var.t -> unit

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
