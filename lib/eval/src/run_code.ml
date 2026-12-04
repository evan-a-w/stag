open! Import

module Expr = struct
  type t =
    | Typed of Typed.Expr.t
    | Syntax of Syntax.Expr.t
end

type t =
  { expr : Expr.t
  ; embedded : (Typed.Ident.t * Type.ty) list
  }
