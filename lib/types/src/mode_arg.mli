open! Import

(** A type argument that is a mode: a type's mode parameter, as in
    [cell[string, external]], or what a [ptr]'s cell holds, as in
    [ptr[t @@ external]]. As part of the type, it is unified exactly: every
    alias of a value of the type agrees on it, whatever the aliases' own modes.
    It relates only stage and provenance, the axes a part or a cell reads: a
    variable's locality is left as it is. *)

module Const : sig
  type t =
    { stage : Mode.Stage.t
    ; provenance : Mode.Provenance.t
    }
  [@@deriving sexp_of, equal]

  (** The axes not written in a mode argument: [nonportable gc], as for a
      declared arrow. *)
  val default : t

  (** The greatest: meeting with it changes nothing, as a field without a
      modality. *)
  val top : t

  (** Its axes of a mode. *)
  val of_mode : Mode.Const.t -> t

  (** The point of an arrow side written with the mode parameter it is the
      argument of: its axes, [global] ([Arrow_modes.Side.fix] keeps the locality
      a side is written with) and [writable], as declared arrows. *)
  val to_mode : t -> Mode.Const.t
end

module On_axis : sig
  type 'e t =
    { f : 'a. 'a Mode.Axis.t -> get:(Const.t -> 'a) -> (unit, 'e) Result.t }
end

(** Applies [f] on stage then provenance, the axes a mode argument relates,
    stopping at the first error. *)
val on_axes : 'e On_axis.t -> (unit, 'e) Result.t

type t =
  | Fixed of Const.t
  | Var of Mode.Var.t

(** [ptr[t]]'s: [Const.default]. *)
val gc : t

(** Equates the two, on stage and provenance. *)
val equate : t -> t -> (unit, Mode.Error.t) Result.t

val iter_result
  :  t
  -> f:(Mode.Var.t -> (unit, 'e) Result.t) @ local
  -> (unit, 'e) Result.t

val exists : t -> f:(Mode.Var.t -> bool) @ local -> bool

(** Keeps [t] (physically) if [f] keeps the variable. *)
val map : t -> f:(Mode.Var.t -> Mode.Var.t) -> t

(** Equal constants, or the same variable, or ones [same_var] matches. *)
val same : ?same_var:(Mode.Var.t -> Mode.Var.t -> bool) -> t -> t -> bool

(** The constant it is fixed to: [Fixed], or a variable whose bounds meet on
    stage and provenance. *)
val known : t -> Const.t option

(** [Fixed] at the axes it relates of the point [fix] gives its variable, if
    any. *)
val fix : t -> fix:(Mode.Var.t -> Mode.Const.t option) -> t

val sexp_of_t : t -> Sexp.t

(** [lower <= upper], on stage and provenance: for a parameter that is
    covariant. *)
val sub : lower:t -> upper:t -> (unit, Mode.Error.t) Result.t
