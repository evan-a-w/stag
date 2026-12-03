open! Import

(** Code [Stag.Code.run] checks anew (in both the interpreters and JIT), along
    with the capture-site types of the values it embeds. *)
type t =
  { expr : Typed.Expr.t
  ; embedded : (Typed.Ident.t * Type.ty) list
  }
