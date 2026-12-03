open! Import

type t =
  | Typed of
      { expr : Typed.Expr.t
      ; embedded : (Typed.Ident.t * Type.ty) list
      }
  | Syntax of
      { expr : Syntax.Expr.t
      ; embedded : (Typed.Ident.t * Type.ty) list
      }
