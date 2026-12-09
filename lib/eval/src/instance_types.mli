open! Import

(** How the instance of the code making a quote has the types of the quote's
    nodes: what code values record of them (see [docs/plans.md], "Code wire
    format"). *)
type t =
  { instantiate : Type.ty -> Type.ty (** A node's type, as the instance has it. *)
  ; fix : Mode.Var.t list -> Mode.Const.t Int.Map.t
  (** Of the mode variables of instantiated types, those the instance has at a
      point, at it, by id ([Mode_instance.points_of]). *)
  }
[@@deriving sexp_of]

(** Of code whose types are those of its one instance. *)
val as_they_are : t
