open! Import

(** What is left of [Limits.t] in a phase of evaluation: steps, call depth and
    time. *)
type t

(** The time limit counts from now. *)
val create : Limits.t -> t

(** Replaces the active limits and resets step/depth counters and deadline. *)
val set_limits : t -> Limits.t -> unit

(** Runs [f] as one step, one deeper than enclosing steps, returning a
    [Runtime_error] at [loc] if any limit is exceeded. *)
val step : t -> loc:Loc.t -> f:(unit -> 'a Or_error.t) @ local -> 'a Or_error.t

(** Starts a step without a closure: paired with [exit]. *)
val enter : t -> loc:Loc.t -> unit Or_error.t
[@@zero_alloc]

val exit : t -> unit [@@zero_alloc]

(** Runs [f], restoring depth to its value on entry even if [f] raises. *)
val protect_depth : t -> f:(unit -> 'a) @ local once -> 'a

(** A step in tail position: counted, without increasing depth. *)
val tail_step : t -> loc:Loc.t -> unit Or_error.t
[@@zero_alloc]

val depth : t -> int [@@zero_alloc]
