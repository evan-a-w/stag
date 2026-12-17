open! Import

(** Whether the coroutine frame [frame] (a [Type.TFrame], whose [Generic]
    variables are instantiated first) has [Copy] or [Free] whenever what it is
    over does: its type variables are assumed to have the instance. *)
val holds
  :  Fresh.t
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> rank:Type.Rank.t
  -> loc:Loc.t
  -> Type.ty
  -> [ `Copy | `Free ]
  -> (unit, Typecheck_error.t) Result.t

(** The most [frame] allows, as [holds] decides: what an interface inferred from
    its implementation writes it as ([_ : Copy]). *)
val ability
  :  Fresh.t
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> Type.ty
  -> Frame_ability.t
