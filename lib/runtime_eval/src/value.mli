open! Import

(** Rooted OCaml handle to a flat [Stag_runtime] value, implementing
    [Interpreter_intf.Value] with layout-guided formatting, syntax decoding, and
    polymorphic value re-encoding. *)

type t

include Interpreter_intf.Value with type t := t

(** Captures a value from [(src_s, src_p)] of concrete [ty] and [layout],
    rooting any live heap pointers in [Runtime_state.root_table] until the OCaml
    value is finalised or [release] is called.

    Only accepts heap or static values: raises if any live pointer points into
    [Runtime_state.data_stack] (region-allocated storage). *)
val of_memory
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> ty:Type.ty
  -> layout:Layout.t
  -> src_s:Memory.Addr.t
  -> src_p:Memory.Addr.t
  -> t

(** Wraps [snapshot] in a rooted handle. Only accepts heap or static values:
    raises if any live pointer points into [Runtime_state.data_stack]. *)
val of_snapshot
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> Runtime_objects.Value_snapshot.t
  -> t

(** Copies [t]'s raw representation into [(dst_s, dst_p)]. Requires the
    destination to have [t]'s exact [layout] and to be GC-rooted. *)
val write_to_memory : t -> dst_s:Memory.Addr.t -> dst_p:Memory.Addr.t -> unit

(** Immediately unregisters [t]'s [Root_table] entry, if any, and marks [t]
    released. Safe to call more than once. Calling formatting, decoding,
    writing, or [snapshot] after [release] raises [Invalid_argument]. *)
val release : t -> unit

val ty : t -> Type.ty
val layout : t -> Layout.t

(** Returns [t]'s underlying snapshot. The pointers in the returned snapshot are
    only GC-rooted while [t] remains alive (before [release] or finalisation). *)
val snapshot : t -> Runtime_objects.Value_snapshot.t

val to_string_for_message : t -> string

(** Formats a value directly from [(src_s, src_p)] (including region-allocated
    [Data_stack] values) for runtime error messages, capped at 1000 characters. *)
val to_string_for_message_mem
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> ty:Type.ty
  -> layout:Layout.t
  -> src_s:Memory.Addr.t
  -> src_p:Memory.Addr.t
  -> string
