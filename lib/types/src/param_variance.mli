open! Import

(** The variances of a type declaration's parameters ([params], as in
    [Signature.Type_decl.t]), from where they occur in its definition [kind]:
    fields and constructor arguments are covariant, as is a field's modality
    naming a mode parameter. [con] gives other types' parameters' variances. An
    abstract type's parameters are invariant. *)
val compute
  :  con:Variance.of_con
  -> params:Type.arg list
  -> Signature.Type_decl.Kind.t
  -> Variance.t list

(** The variance of each of [frames] in [ty], where a coroutine's frame counts
    at the variance of the coroutine itself rather than invariantly: whether
    [ty] gives out a coroutine with that frame (covariant), takes one in
    (contravariant), or both (invariant). *)
val of_frames
  :  con:Variance.of_con
  -> (Type.ty, Nothing.t) Type.Var.t list
  -> Type.ty
  -> Variance.t list
