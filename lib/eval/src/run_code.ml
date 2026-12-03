open! Import

type t =
  { expr : Typed.Expr.t
  ; embedded : (Typed.Ident.t * Type.ty) list
  }
