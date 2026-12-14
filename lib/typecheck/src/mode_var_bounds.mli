open! Import

(** Applies inline variable bounds ([Var_bound.t list]) directly onto [var]. *)
val apply
  :  Mode.Var.t
  -> Syntax.Mode_expr.Var_bound.t list
  -> resolve:
       (Syntax.Mode_expr.Var_name.t
        -> loc:Loc.t
        -> (Mode.Var.t, Typecheck_error.t) Result.t)
  -> reason:Mode.Reason.t
  -> loc:Loc.t
  -> (unit, Typecheck_error.t) Result.t

(** Whether any bound explicitly mentions locality or access. *)
val has_locality_or_access : Syntax.Mode_expr.Var_bound.t list -> bool
