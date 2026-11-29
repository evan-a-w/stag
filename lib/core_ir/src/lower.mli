open! Import

val of_lower
  :  Eval_lower.t
  -> toplevels:Typed.Ident.t list
  -> ?extra_exprs:(string * Typed.Expr.t) list
  -> unit
  -> Program.t Or_error.t
