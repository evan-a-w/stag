open! Import

type t =
  | Typed of Typed.Expr.t
  | Syntax of
      { expr : Syntax.Expr.t
      ; embedded : (Typed.Ident.t * Type.ty) list
      }
