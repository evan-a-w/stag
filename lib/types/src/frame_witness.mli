open! Import

(** What a sealed frame ([Frame_id.Sealed]) stands for: [TFrame { id; args }]
    over [params] (distinct [Generic] variables, in the order of the frame's
    [args]) is [definition], which mentions no other variable. *)
type t =
  { params : (Type.ty, Nothing.t) Type.Var.t list
  ; definition : Type.ty
  }
[@@deriving sexp_of]

(** [definition] with [params] replaced by [args]. *)
val instantiate : t -> id:(unit -> Type.Id.t) -> Type.ty list -> Type.ty
