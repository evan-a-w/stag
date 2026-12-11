open! Import

(** A mode written after [@] as [exclave(m)] or with bounds, [(m <= global)]: on
    each axis, a monotone function of at most one mode variable's point there,
    which is [m]'s ([exclave] releases its locality, [<=] meets and [>=] joins
    with the atoms on their axes). *)
type t

(** [default] gives the axes atoms written as [m] don't. *)
val of_syntax
  :  Syntax.Mode_expr.t
  -> default:Mode.Const.t
  -> (t, Typecheck_error.t) Result.t

(** The variable it is a function of, if any. *)
val base : t -> Syntax.Mode_expr.Var_name.t option

(** Whether it is its variable on every axis. *)
val is_identity : t -> bool

(** Constrains [var], a side of a type that [t] is written for, with [base] the
    variable of [base t]. The side's [variance] in the type it is of decides
    which way: where the side is [Covariant], so the type may be used at a
    greater mode there, [var] only needs to be at least [t]; where
    [Contravariant], at most; otherwise both. A bound this way that the solver
    can't hold of a variable (at most a join of [base] with a point) is an
    error. *)
val constrain
  :  t
  -> base:Mode.Var.t option
  -> Mode.Var.t
  -> variance:Variance.t
  -> (unit, Typecheck_error.t) Result.t

(** The variance of each arrow side's variable in a type, by [Mode.Var.id]: the
    join of its occurrences', [con] giving types' parameters'. Sides elsewhere
    (an entry's, a code type's) aren't given one. *)
val side_variances : con:Variance.of_con -> Type.ty -> Variance.t Int.Table.t
