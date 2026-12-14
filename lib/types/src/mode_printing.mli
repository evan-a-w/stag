open! Import

(** The mode variables of the arrows a [Type.Printer] renders, and the
    constraints to print after them, exact: they read back ([Type_env]) as
    implying just what the variables' constraints do, every axis's bounds and
    relations, through the functions of [Mode.Written_morphism]. Variables equal
    on every axis print as one, and a constraint the others imply as read back
    is left out, as is a result's [portable] lower bound, which every result
    reads back with. A variable in no relation and fixed on every axis prints as
    those points, as a constant (unwritten axes the default) reads back. *)

type t

(** With [name_all], a variable written once is named too, rather than [_].

    With [inline], a variable whose occurrences are all covariant or all
    contravariant, as [Type.side_variances] gives the sides read back, may be
    written inline when its constraints are only of its side: a covariant one
    only bounded from below, a contravariant one only from above, by points and
    by at most one other variable through one of [Mode_inline]'s functions on
    each axis. Read back, it is a fresh variable with just those constraints,
    so, when written once, the same scheme: [(<= global)], [exclave('m0)],
    [('m0 <= regional >= portable)].

    With [polar] too, it is written as general under submoding rather than as
    exactly the same: inline even if written more than once, without a mode when
    its only bound is from below by the default, as its other variable when it
    is bounded by it alone. *)
val create : ?name_all:bool -> ?inline:bool -> ?polar:bool -> unit -> t

(** Counts an occurrence, on an arrow's argument or result, or as a type's mode
    argument, which reads only its stage and provenance, while counting what a
    rendering names. [`Res_at] is a result's whose locality is fixed
    ([@ local 'm]), not reading its locality; an argument's is counted as
    [`Mode_arg]. An arrow side [reads_access] unless its type crosses access,
    when no use observes it; a mode argument never does. [polarity] is the
    occurrence's variance, as read back ([Invariant] where a variable can't be
    written inline: a mode argument's, an entry's, a constraint's). *)
val count
  :  t
  -> Mode.Var.t
  -> side:[ `Arg | `Res | `Res_at | `Mode_arg ]
  -> reads_access:bool
  -> polarity:Variance.t
  -> bindable:bool
  -> unit

(** Records an unprinted arrow [curry] that reads back as [regional] in a
    contravariant or invariant position, so variables constrained below it print
    their implied [regional] upper bound. *)
val bound_curry : t -> Mode.Var.t -> unit

(** Records a contravariant or invariant curried arrow's [(res, curry)] pair
    whose [curry] may be [local]. [settle] decides whether the arrow can print
    as [-> @(res)] (whose read-back sets [curry = join regional res], keeping
    local curried callbacks accepted) instead of bounding [curry <= regional]. *)
val callback_curry : t -> res:Mode.Var.t -> curry:Mode.Var.t -> unit

(** Whether [settle] decided to print this callback arrow as [-> @(res)]. *)
val is_curried_callback : t -> res:Mode.Var.t -> curry:Mode.Var.t -> bool

(** Records [var], counted as the result of a curried arrow, as the partial
    application holding [captured], the arguments before it on its arrow spine,
    with the arrow's [curry] if it reads back as what [Curried_capture.curry]
    gives ([None] if it reads back as any). [settle] leaves it out ([elided])
    if, written without a mode, it reads back as it is: no other occurrence, and
    in the closure of the constraints exactly [Curried_capture]'s. *)
val partial
  :  t
  -> Mode.Var.t
  -> captured:Arrow_modes.Side.t list
  -> curry:Arrow_modes.Side.t option
  -> unit

(** Whether [settle] left out the variable, to be written without a mode. *)
val elided : t -> Mode.Var.t -> bool

(** After counting a rendering: groups the variables counted so far. *)
val settle : t -> unit

(** Pure query: if the variable's class is printed as fixed atoms, returns them
    without assigning names or consuming inline bounds. *)
val atoms : t -> Mode.Var.t -> (Mode.Axis.Any.t * int) list option

(** Pure query: whether [side] would return [`Anonymous] for this variable,
    without assigning names or consuming inline bounds. *)
val is_anonymous : t -> Mode.Var.t -> bool

(** How to print the variable of an arrow side or mode argument: its name (with
    inline bounds on its first [bindable] site when [inline] is enabled), [_] if
    it is written once or [elided], or, if related to nothing and fixed on every
    axis it has, its points, which a written constant reads back as, or written
    inline ([create]). *)
val side
  :  t
  -> Mode.Var.t
  -> bindable:bool
  -> [ `Name of string
     | `Anonymous
     | `Atoms of (Mode.Axis.Any.t * int) list
     | `Inline of string Mode_inline.t
     ]

(** Whether two variables print as one. *)
val same_class : t -> Mode.Var.t -> Mode.Var.t -> bool

(** The constraints between the variables counted, as [["'m0 <= 'm1"]]. Those
    not added yet, as the layouts guarding them aren't known, print as
    ["'m0 <= 'm1 unless pointer_free('_a)"], [layout_name] naming the layouts:
    they are never generic, so this is never read back. *)
val constraints : t -> layout_name:(Mode.Layout.t -> string) -> string list

(** Whether a weak variable was named. *)
val weak : t -> bool
