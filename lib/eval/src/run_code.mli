open! Import

(** Code [Stag.Code.run] checks anew: as the interpreters hold it, or as
    compiled code holds it, erased ([Stag.Code.erase]) and decoded, with the
    values it embeds bound to [embedded], each by its ident's name. *)
type t =
  | Typed of
      { expr : Typed.Expr.t
      ; embedded : (Typed.Ident.t * Type.ty) list
      }
  | Syntax of
      { expr : Syntax.Expr.t
      ; embedded : (Typed.Ident.t * Type.ty) list
      }
