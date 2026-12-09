open! Import

(** How the instance of the code making a quote has the types of the quote's
    nodes: what code values record of them (see [docs/plans.md], "Code wire
    format"). Their mode variables stay variables, for the run check to solve as
    it checks the code, as the interpreters' run copies do: a point an instance
    reads an open variable at is no property of the code. *)
type t =
  { instantiate : Type.ty -> Type.ty
  (** A node's type, as the instance has it. *)
  }
[@@deriving sexp_of]

(** Of code whose types are those of its one instance. *)
val as_they_are : t
