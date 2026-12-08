open! Import

(** Whether the type variables of [tys], a signature's, still allow any layout:
    [tys] are taken now, the result asked after unifying them. *)
val take : Type.ty list -> unit -> bool
