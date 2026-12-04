open! Import

(** The modes of a quote context entry: [read] for values read from the
    variable, [write] for values assigned to it. *)
type t =
  { read : Arrow_modes.Side.t
  ; write : Arrow_modes.Side.t
  }

val create : read:Arrow_modes.Side.t -> write:Arrow_modes.Side.t -> t
val same_mode : Arrow_modes.Side.t -> t
val fresh : Mode.Id_source.t -> rank:int -> t

(** Equates [read], and also [write] when [write] is true (default). *)
val equate : ?write:bool -> t -> t -> (unit, Mode.Error.t) Result.t

val iter_result
  :  t
  -> f:(Mode.Var.t -> (unit, 'e) Result.t) @ local
  -> (unit, 'e) Result.t

val exists : t -> f:(Mode.Var.t -> bool) @ local -> bool
val map : t -> f:(Mode.Var.t -> Mode.Var.t) -> t
val same : ?same_var:(Mode.Var.t -> Mode.Var.t -> bool) -> t -> t -> bool
