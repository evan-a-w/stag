open! Import

type t =
  | Typed of Typed.Expr.t
  | Syntax of Syntax.Expr.t
