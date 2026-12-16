open! Import

(** The modes of an arrow's argument and result. *)

module Side : sig
  type t =
    | Fixed of Mode.Const.t
    (** As in declarations and builtins, whose arrows are not polymorphic in
        their modes. *)
    | Var of Mode.Var.t
    | Var_at of
        { var : Mode.Var.t
        ; locality : Mode.Locality.t
        ; why : Mode.Reason.t
        }
    (** The variable's stage and provenance, and a fixed locality, for [why]: as
        written [@ local 'm], or a declaration's mode parameter, [@ 'p], whose
        locality is [global]. *)

  val var : t -> Mode.Var.t option

  (** [Fixed] at the point [fix] gives its variable, if any: of [Var_at], at its
      own locality. *)
  val fix : t -> fix:(Mode.Var.t -> Mode.Const.t option) -> t

  val to_var : Mode.Id_source.t -> rank:int -> t -> Mode.Var.t

  module On_axis : sig
    type 'a t =
      | Point of 'a * Mode.Reason.t option
      (** With why, if not only because the function type fixes it. *)
      | Var of Mode.Var.t
  end

  val on_axis : t -> 'a Mode.Axis.t -> 'a On_axis.t
end

type t =
  { arg : Side.t
  ; res : Side.t
  ; curry : Side.t
  (** On the locality axis only: how local the result may be where a tail call
      gives it further arguments. The closure of a partial application of a
      function of several parameters is never made then, so its arrows may leave
      it unbounded; any other function value returned must outlive the region
      the tail call ends, so is at most [regional]. *)
  }

(** The modes of an arrow written without them in a declaration. *)
val default_const : Mode.Const.t

(** The [curry] of an arrow written in a declaration: any function value may be
    held by what it types. *)
val default_curry : Side.t

val default_curry_const : Mode.Const.t
val default : t
val fresh : Mode.Id_source.t -> rank:int -> t

(** Unifies the modes of two arrows. *)
val equate : t -> t -> (unit, Mode.Error.t) Result.t

(** Unifies two sides' modes, for [reason]. *)
val equate_side
  :  Side.t
  -> Side.t
  -> reason:Mode.Reason.t
  -> (unit, Mode.Error.t) Result.t

(** Unifies the modes of two code types. *)
val equate_code : Side.t -> Side.t -> (unit, Mode.Error.t) Result.t

(** Whether two mode variables are the same variable. *)
val same_var : Mode.Var.t -> Mode.Var.t -> bool

(** As [iter_result], [exists], [map] and [same], of one side. *)

val iter_side
  :  Side.t
  -> f:(Mode.Var.t -> (unit, 'e) Result.t) @ local
  -> (unit, 'e) Result.t

val exists_side : Side.t -> f:(Mode.Var.t -> bool) @ local -> bool
val map_side : Side.t -> f:(Mode.Var.t -> Mode.Var.t) -> Side.t

val same_side
  :  ?same_var:(Mode.Var.t -> Mode.Var.t -> bool)
  -> Side.t
  -> Side.t
  -> bool

(** Applies [f] to each variable, stopping at the first error. *)
val iter_result
  :  t
  -> f:(Mode.Var.t -> (unit, 'e) Result.t) @ local
  -> (unit, 'e) Result.t

val exists : t -> f:(Mode.Var.t -> bool) @ local -> bool

(** Keeps [t] (physically) if [f] keeps each variable. *)
val map : t -> f:(Mode.Var.t -> Mode.Var.t) -> t

(** Whether the modes are the same: equal fixed modes, or the same variables, or
    ones [same_var] matches. *)
val same : ?same_var:(Mode.Var.t -> Mode.Var.t -> bool) -> t -> t -> bool

(** Constrains the arrow of modes [lower] to be usable as one of modes [upper]:
    its argument takes at least what [upper]'s does, its result is at most
    [upper]'s, and its [curry] is at least [upper]'s. *)
val sub : lower:t -> upper:t -> (unit, Mode.Error.t) Result.t

(** [lower <= upper], on every axis but those other than stage that values of
    [crossing] (by default none) always cross. On stage, crossing is to
    [portable]. [While_pointer_free] is taken as [Never]: a type not known yet
    may get pointers. *)
val sub_side
  :  ?crossing:Mode.Crossing.t
  -> Side.t
  -> Side.t
  -> (unit, Mode.Error.t) Result.t

(** [lower <= upper] of two [curry]s, on locality, the only axis a [curry] says
    anything on. *)
val sub_curry : Side.t -> Side.t -> (unit, Mode.Error.t) Result.t

(** [const] joined with what is known of [side] on each axis: its point, or its
    variable's, if [var]'s bounds of it are equal there. *)
val join_known
  :  Mode.Const.t
  -> Side.t
  -> var:(Mode.Var.t -> Mode.Const.t * Mode.Const.t)
  -> Mode.Const.t

(** [const] updated with what is known of [side] on each axis: its point, or its
    variable's, if [var]'s bounds of it are equal there. *)
val override_known
  :  Mode.Const.t
  -> Side.t
  -> var:(Mode.Var.t -> Mode.Const.t * Mode.Const.t)
  -> Mode.Const.t
