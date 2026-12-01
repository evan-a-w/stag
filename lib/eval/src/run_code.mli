open! Import

(** Code [Stag.Code.run] checks anew: as the interpreters hold it, or as
    compiled code holds it, erased ([Stag.Code.erase]) and decoded. *)
type t =
  | Typed of Typed.Expr.t
  | Syntax of Syntax.Expr.t
