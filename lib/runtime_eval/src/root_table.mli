open! Import

(** C-backed extra root table ([holds_locals = false]) for exported rooted
    [Value.t]s. Deferred unregistrations can be enqueued safely from OCaml GC
    finalisers without touching [Stag_runtime.Rt].

    Assumes exclusive ownership of [Rt.t]'s extra root slots ([Rt.root_slot_*]):
    no other caller may push, pop, or mutate extra root slots on the same [Rt.t]
    while a [Root_table.t] is live. *)

module Id : sig
  type t [@@deriving equal, sexp_of]
end

type t

val create : Rt.t -> t

(** Pops all remaining root slots from [Rt.t]. Using [t] afterwards raises. *)
val destroy : t -> unit

val register : t -> Memory.Addr.t array -> Id.t

(** Idempotent: unregistering an already-unregistered id is a no-op. *)
val unregister : t -> Id.t -> unit

(** Safe to call from an OCaml [Gc.finalise] callback without touching
    [Stag_runtime.Rt]. Applied on the next [drain_deferred]. *)
val defer_unregister : t -> Id.t -> unit

val drain_deferred : t -> unit
val live_count : t -> int

(** Iterates over every currently rooted pointer word. *)
val iter : t -> f:(Memory.Addr.t -> unit) @ local -> unit
