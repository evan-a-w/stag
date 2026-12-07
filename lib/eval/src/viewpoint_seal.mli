open! Import

(** Querying module seals for [Stag.Code.erase], backed by the typechecker's
    [Module_scope] and [Type_env]. *)

type t =
  { enclosing_seals : Module_path.t -> Module_path.t list
  (** Sealed module paths enclosing [path] (including [path] itself), outermost
      first. Empty for an unsealed module. *)
  ; normalize_sealed_ty : caller_vp:Module_path.t option -> Type.ty -> Type.ty
  (** Expands transparent type aliases visible from [caller_vp] while leaving
      abstract, hidden, and sealed view types intact, so seal checks and
      [In_viewpoint.sealed_ty] see the underlying abstract types even through
      local transparent aliases. *)
  ; opens_type :
      code_vp:Module_path.t -> caller_vp:Module_path.t option -> Type.ty -> bool
  (** Whether [ty] contains an abstract or view type that opens at [code_vp]
      relative to [caller_vp] (or the root scope if [caller_vp] is [None]). *)
  ; type_has_sealed_view : caller_vp:Module_path.t option -> Type.ty -> bool
  (** Whether [ty] contains an abstract or view type opaque at [caller_vp] whose
      underlying target may open it (used by native [Code_erase]). *)
  }

(** Whether a quote or [In_viewpoint] boundary at [code_vp] with optional
    [sealed_ty] must stay wrapped in an opaque [In_viewpoint] when erased from
    [caller_vp]. *)
val should_seal
  :  t
  -> code_vp:Module_path.t
  -> caller_vp:Module_path.t option
  -> sealed_ty:Type.ty option
  -> bool
