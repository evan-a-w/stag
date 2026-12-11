open! Import

(** A mode written inline after [@], as [Type_env] ([Inline_mode]) reads it
    back: on each axis a function of at most one variable's point there,
    [base]'s, released if [exclave] (on locality), met with the point [at_most]
    gives the axis, then joined with [at_least]'s. Without [base], it is
    [at_least]'s points ([(>= gc)]) or [at_most]'s ([(<= global)]), never both. *)
type 'base t =
  { base : 'base option
  ; exclave : bool
  ; at_most : (Mode.Axis.Any.t * int) list
  ; at_least : (Mode.Axis.Any.t * int) list
  }
[@@deriving sexp_of]

module Direction : sig
  (** Which bounds a variable written inline gets, as [Inline_mode.constrain]
      gives them: a covariant side's only from below, a contravariant one's only
      from above. *)
  type t =
    | Lower
    | Upper
  [@@deriving sexp_of, equal]
end

(** How [function_], a table of the points of [axis] by those of a variable,
    reads back, as [Inline_mode.constrain] relates it: with [Lower], as
    [max c (left m x)] for [c] its least point, with [Upper] as
    [min c (right m x)] for [c] its greatest, by the first function [m] of
    [Mode.Written_morphism] from the axis to itself that is it, or [Some None]
    if it is the constant [c]. [None] if no function is. *)
val decompose
  :  direction:Direction.t
  -> Mode.Axis.Any.t
  -> int array
  -> Mode.Morphism.t option option

(** The simplest form whose function on each axis of [targets] is the table
    given (by the index of [base]'s point, or constant without [base]), [None]
    if there is none. With [Lower], every point is joined with [floor]'s (as a
    result's stage reads back at least [portable]), so a bound no greater is
    left out. Only a [Lower] form without [base] has [at_least], only an [Upper]
    one [at_most]. *)
val fit
  :  base:'base option
  -> direction:Direction.t
  -> floor:(Mode.Axis.Any.t -> int)
  -> (Mode.Axis.Any.t * int array) list
  -> 'base t option

(** Whether it is its base alone: written as its name. *)
val is_base : _ t -> bool

val map_base : 'a t -> f:('a -> 'b) -> 'b t

(** As written after [@]: [exclave('m0)], [('m0 <= regional >= portable)],
    [(<= global)]. If [bracketed] (default [false]), as written already inside
    brackets, as a curried arrow's [-> @(...)], so bounds aren't bracketed
    again: [-> @('m0 >= gc)]. *)
val to_string : ?bracketed:bool -> 'base t -> name:('base -> string) -> string
