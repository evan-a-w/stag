open! Import

(** The modes of a coroutine type [(a @ ma =[y @ my]=> r @ mr)['k]]: what each
    resume passes in ([arg], contravariant), what a yield hands out ([yield],
    covariant) and what the body returns at the end ([ret], covariant). *)
type t =
  { arg : Arrow_modes.Side.t
  ; yield : Arrow_modes.Side.t
  ; ret : Arrow_modes.Side.t
  }

(** Of a coroutine type written without modes. *)
val default : t

val fresh : Mode.Id_source.t -> rank:int -> t

(** Unifies the modes of two coroutine types. *)
val equate : t -> t -> (unit, Mode.Error.t) Result.t

(** Constrains a coroutine of modes [lower] to be usable as one of modes
    [upper]: it takes at least what [upper] does and gives at most what [upper]
    does. *)
val sub : lower:t -> upper:t -> (unit, Mode.Error.t) Result.t

val iter_result
  :  t
  -> f:(Mode.Var.t -> (unit, 'e) Result.t) @ local
  -> (unit, 'e) Result.t

val exists : t -> f:(Mode.Var.t -> bool) @ local -> bool

(** Keeps [t] (physically) if [f] keeps each variable. *)
val map : t -> f:(Mode.Var.t -> Mode.Var.t) -> t

val same : ?same_var:(Mode.Var.t -> Mode.Var.t -> bool) -> t -> t -> bool

(** As [Arrow_modes.Side.fix] of each side, keeping [t] if none changes. *)
val fix : t -> fix:(Mode.Var.t -> Mode.Const.t option) -> t

(** Of [a @ arg => b @ yield]: its [ret], of type [never], is at the least mode,
    so it is usable as any [(a =[b]=> never)['k]]. *)
val unboxed_closure : arg:Arrow_modes.Side.t -> yield:Arrow_modes.Side.t -> t

val unboxed_closure_ret : Arrow_modes.Side.t
