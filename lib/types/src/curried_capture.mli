open! Import

(** The closure of a curried function's partial application holds the arguments
    given so far, and the function's own closure. What it holds is at most it:
    on stage and provenance plainly, on locality released (a [regional] argument
    is [local] once the region the partial application is made in has ended),
    and not on access, which a function crosses. It is also at least
    [portable gc], as it is allocated at run time.

    [Mode_rules] makes an implementation's partial applications hold what they
    do so. A curried arrow's result written without a mode is a partial
    application holding the arguments before it on the arrow spine: at least
    what it holds and [portable gc]. Where what each of them is is known on an
    axis, it is also at most what holding them and a function at the default
    mode is (as a declaration's, [Arrow_modes.default_const] joined with them),
    so a partial application of a function of [global] arguments is [global].
    [Type.Printer] leaves out the mode of a result that is exactly that. *)

(** [held <= m(partial)] on [axis]: the morphism [m] from the partial
    application's axis to the held value's, if they are related there. *)
val morphism : Mode.Axis.Any.t -> Mode.Morphism.t option

(** Constrains [partial] to hold a value of mode [held]. *)
val hold
  :  held:Mode.Var.t
  -> Mode.Var.t
  -> Mode.Reason.t
  -> (unit, Mode.Error.t) Result.t

(** The bounds, as points by index, on [axis] of a partial application holding
    values at [held] there: [None] for one not known, which leaves out the upper
    bound, and the lower one but for what it relates. *)
val bounds : Mode.Axis.Any.t -> held:int option list -> int * int

(** Constrains [partial], fresh, to be the partial application holding
    [captured]: related to each variable, and within [bounds] of what is known
    of them now (a variable fixed on the axis is known). *)
val constrain
  :  Mode.Var.t
  -> captured:Arrow_modes.Side.t list
  -> Mode.Reason.t
  -> (unit, Mode.Error.t) Result.t

(** What a partial application holding values at [held] on [axis] reads back as
    at most, if each of them is known there and the axis relates them: the point
    [Type.Printer] leaves out the mode of a result that is. *)
val known_upper : Mode.Axis.Any.t -> held:int option list -> int option

(** The [curry] a curried arrow's result written without a mode reads back with,
    holding values at [held] on locality ([None] for one not known, which makes
    it unbounded): as [curry_of] its upper bound. [Type_env], [Type.Printer] and
    [Mode_printing] all decide it by this. *)
val unwritten_curry : held:int option list -> Mode.Locality.t

(** [unwritten_curry] of the partial application holding [captured]: a point is
    known, a variable as [known] says. *)
val unwritten_curry_of
  :  Arrow_modes.Side.t list
  -> known:(Mode.Var.t -> Mode.Locality.t option)
  -> Mode.Locality.t

(** Whether [curry] reads back as [expected], an unwritten one's: a point equal
    to it, or a variable that may be it, which checking against the printing
    makes it. *)
val curry_reads_back : Arrow_modes.Side.t -> expected:Mode.Locality.t -> bool

(** A variable's locality, if fixed: what [constrain] knows of it. *)
val fixed_locality : Mode.Var.t -> Mode.Locality.t option

(** The [curry] of the arrow of a partial application at [partial], by its upper
    bound: unbounded if it may be [local], as of a curried function, else the
    default. *)
val curry_of : Arrow_modes.Side.t -> Mode.Locality.t
