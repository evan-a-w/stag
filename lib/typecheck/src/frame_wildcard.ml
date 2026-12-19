open! Import

type t =
  { var : (Type.ty, Nothing.t) Type.Var.t
  ; ability : Frame_ability.t
  ; loc : Loc.t
  }
