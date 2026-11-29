open! Import
module Value = Value

(** Execution engine over [Compiled] IR and [Stag_runtime] memory, implementing
    [Interpreter_intf.S]. *)

include Interpreter_intf.S with module Value := Value

(** {2 Testing and inspection hooks} *)

val create_with_config
  :  ?heap_config:Heap.Config.t
  -> ?gc_config:Gc.Config.t
  -> stamps:Stamp_counter.t
  -> unit
  -> t

val runtime_state : t -> Runtime_state.t
val check_invariants : t -> unit Or_error.t
val collect : t -> Gc.Stats.t
val gc_collections : t -> int
val destroy : t -> unit
val shadow_stack_depth : t -> int
val live_root_count : t -> int
