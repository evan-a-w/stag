open! Import

(** Evaluation of fast-path [Compiled.Prim_op.t]s, general [Prim.t]s (from frame
    slots or curried snapshots), and GC-safe primitive exception construction. *)

(** Allocates the prelude exception for [exn] (GC-safe: roots string payload
    before allocating the exception block) and stores its address into the
    caller's rooted [dst]. *)
val store_prim_exn
  :  state:Runtime_state.t
  -> dst:Memory.Addr.t
  -> Prim.Exception.t
  -> unit

(** Evaluates a fast-path saturated [Compiled.Prim_op.t] directly on frame
    [arg_slots], writing the result into [dst] or calling [raise_prim_exn]. *)
val eval_prim_op
  :  Compiled.Prim_op.t
  -> frame:Memory.Addr.t
  -> arg_slots:Slot.t array
  -> dst:Memory.Addr.t
  -> raise_prim_exn:(Prim.Exception.t -> unit)
  -> unit

(** Evaluates a saturated [Prim.t] reading arguments from [arg_slots] and
    writing the result into [dst]. Returns a [Runtime_error] if
    [Prim.run_time_only prim && is_compile_time]. *)
val eval_prim_slots
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> io:Prim.Io.t
  -> is_compile_time:bool
  -> loc:Loc.t
  -> Prim.t
  -> frame:Memory.Addr.t
  -> arg_slots:Slot.t array
  -> dst:Memory.Addr.t
  -> raise_prim_exn:(Prim.Exception.t -> unit)
  -> unit Or_error.t

(** Evaluates a saturated curried [Prim.t]. [applied] holds the previously
    applied arguments in parameter order (oldest first); [last] holds the final
    argument. *)
val eval_prim_snapshots
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> io:Prim.Io.t
  -> is_compile_time:bool
  -> loc:Loc.t
  -> Prim.t
  -> applied:Runtime_objects.Value_snapshot.t list
  -> last:Memory.Addr.t
  -> dst:Memory.Addr.t
  -> raise_prim_exn:(Prim.Exception.t -> unit)
  -> unit Or_error.t
