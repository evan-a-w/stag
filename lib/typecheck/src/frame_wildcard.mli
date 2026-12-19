open! Import

(** A coroutine frame written [_] (or [_ : Copy], [_ : Free]) or not at all in
    an annotation: the variable it elaborates to. *)
type t =
  { var : (Type.ty, Nothing.t) Type.Var.t
  ; ability : Frame_ability.t
  ; loc : Loc.t
  }
