open! Import

type t =
  { reaches : Typed.Ident.t list
  ; definition : Typed.Expr.t
  ; chosen : Chosen_modules.t
  }
