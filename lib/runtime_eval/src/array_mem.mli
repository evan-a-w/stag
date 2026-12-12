open! Import

(** Flat unboxed mutable array layout over the Stag runtime.

    Header block: [Inline_bitmap (size_words = 3, bitmap = 0b100)]:
    - word 0: [length] ([int64])
    - word 1: [capacity] ([int64])
    - word 2: [data_ptr] ([NULL] when [capacity = 0] or element size is 0)

    Backing buffer block:
    - Pointer-free elements: [Bytes (length = capacity * stride)], elements at
      offset 0.
    - Pointer-only elements: [Ptr_only (size_words = capacity * (stride / 8))],
      elements at offset 0.
    - Mixed elements: [Desc_array] (word 0 = [capacity]), elements at offset 8.
    - Unused pointer slots in [[length .. capacity)] are always [NULL]. *)

val length : Memory.Addr.t -> int [@@zero_alloc]
val capacity : Memory.Addr.t -> int [@@zero_alloc]
val data_ptr : Memory.Addr.t -> Memory.Addr.t [@@zero_alloc]

(** Of [data_ptr] in the header block, in bytes. *)
val data_ptr_offset : int

(** Start of element 0 inside backing buffer [buf]: [buf] for [Bytes]/[Ptr_only]
    buffers, [buf + 8] for mixed [Desc_array] buffers. *)
val elem_base : elem_layout:Layout.t -> Memory.Addr.t -> Memory.Addr.t

(** Address of element [i] inside backing buffer [buf]. *)
val elem_addr
  :  elem_layout:Layout.t
  -> buf:Memory.Addr.t
  -> int
  -> Memory.Addr.t

val of_slots
  :  Runtime_state.t
  -> placement:Compiled.Placement.t
  -> elem_layout:Layout.t
  -> frame:Memory.Addr.t
  -> item_slots:Slot.t array
  -> dst:Memory.Addr.t
  -> (unit, [ `Overflow ]) Result.t

val make
  :  Runtime_state.t
  -> placement:Compiled.Placement.t
  -> elem_layout:Layout.t
  -> len:Int64_u.t
  -> value:Memory.Addr.t
  -> dst:Memory.Addr.t
  -> (unit, [ `Invalid_length ]) Result.t

val get
  :  elem_layout:Layout.t
  -> arr:Memory.Addr.t
  -> idx:Int64_u.t
  -> dst:Memory.Addr.t
  -> bool

(** The address of element [idx] (for any element layout), or null if out of
    bounds. A zero-size element has no storage: its address is the array's
    header. *)
val element_addr
  :  elem_layout:Layout.t
  -> arr:Memory.Addr.t
  -> idx:Int64_u.t
  -> Memory.Addr.t

val set
  :  elem_layout:Layout.t
  -> arr:Memory.Addr.t
  -> idx:Int64_u.t
  -> value:Memory.Addr.t
  -> bool

val push
  :  Runtime_state.t
  -> elem_layout:Layout.t
  -> arr:Memory.Addr.t
  -> value:Memory.Addr.t
  -> (unit, [ `Overflow ]) Result.t

val pop
  :  elem_layout:Layout.t
  -> pop_plan:Compiled.Array_pop_plan.t
  -> arr:Memory.Addr.t
  -> dst:Memory.Addr.t
  -> unit

val clear : elem_layout:Layout.t -> arr:Memory.Addr.t -> unit

val copy
  :  Runtime_state.t
  -> placement:Compiled.Placement.t
  -> elem_layout:Layout.t
  -> arr:Memory.Addr.t
  -> dst:Memory.Addr.t
  -> unit
