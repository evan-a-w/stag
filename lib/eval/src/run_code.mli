open! Import

module Expr : sig
  type t =
    | Typed of Typed.Expr.t
    | Syntax of Syntax.Expr.t
end

(** Code [Stag.Code.run] checks anew: as the interpreters hold it, or as
    compiled code holds it, erased ([Stag.Code.erase]) and decoded. [embedded]
    binds the values it embeds, each by its ident (by its name in [Syntax]). *)
type t =
  { expr : Expr.t
  ; embedded : (Typed.Ident.t * Type.ty) list
  }
