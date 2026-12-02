open! Import

(** Flat unboxed mutable array layout over the Stag runtime.

    Header block: [Scanned (size_words = 3, scalar_words = 2)]:
    - word 0: [length] ([int64])
    - word 1: [capacity] ([int64])
    - word 2: [data_ptr] ([NULL] when [capacity = 0] or element size is 0)

    Backing buffer block: [Scanned (size_words = buf_scalar_words + buf_ptr_words,
    scalar_words = buf_scalar_words)]:
    - element [i]'s scalars at byte offset [i * scalar_stride]
    - element [i]'s pointers at word offset [buf_scalar_words + i * ptr_stride]
    - unused pointer slots [[length * ptr_stride .. capacity * ptr_stride)] are
      always [NULL]. *)

val length : Memory.Addr.t -> int [@@zero_alloc]
val capacity : Memory.Addr.t -> int [@@zero_alloc]
val data_ptr : Memory.Addr.t -> Memory.Addr.t [@@zero_alloc]

(** Of [data_ptr] in the header block, in bytes. *)
val data_ptr_offset : int

val buf_scalar_words : elem_layout:Layout.t -> cap:int -> int

val elem_scalars
  :  elem_layout:Layout.t
  -> data_ptr:Memory.Addr.t
  -> int
  -> Memory.Addr.t

val elem_ptrs
  :  elem_layout:Layout.t
  -> cap:int
  -> data_ptr:Memory.Addr.t
  -> int
  -> Memory.Addr.t

val of_slots
  :  Runtime_state.t
  -> placement:Compiled.Placement.t
  -> elem_layout:Layout.t
  -> frame_s:Memory.Addr.t
  -> frame_p:Memory.Addr.t
  -> item_slots:Slot.t array
  -> dst_p:Memory.Addr.t
  -> (unit, [ `Overflow ]) Result.t

val make
  :  Runtime_state.t
  -> placement:Compiled.Placement.t
  -> elem_layout:Layout.t
  -> len:Int64_u.t
  -> val_s:Memory.Addr.t
  -> val_p:Memory.Addr.t
  -> dst_p:Memory.Addr.t
  -> (unit, [ `Invalid_length ]) Result.t

val get
  :  elem_layout:Layout.t
  -> arr_p:Memory.Addr.t
  -> idx:Int64_u.t
  -> dst_s:Memory.Addr.t
  -> dst_p:Memory.Addr.t
  -> bool

(** The address of a pointer-free element, null if out of bounds. A zero-size
    element has no storage: its address is the array's header. *)
val element_addr
  :  elem_layout:Layout.t
  -> arr_p:Memory.Addr.t
  -> idx:Int64_u.t
  -> Memory.Addr.t

val set
  :  elem_layout:Layout.t
  -> arr_p:Memory.Addr.t
  -> idx:Int64_u.t
  -> val_s:Memory.Addr.t
  -> val_p:Memory.Addr.t
  -> bool

val push
  :  Runtime_state.t
  -> elem_layout:Layout.t
  -> arr_p:Memory.Addr.t
  -> val_s:Memory.Addr.t
  -> val_p:Memory.Addr.t
  -> (unit, [ `Overflow ]) Result.t

val pop
  :  elem_layout:Layout.t
  -> pop_plan:Compiled.Array_pop_plan.t
  -> arr_p:Memory.Addr.t
  -> dst_s:Memory.Addr.t
  -> dst_p:Memory.Addr.t
  -> unit

val clear : elem_layout:Layout.t -> arr_p:Memory.Addr.t -> unit

val copy
  :  Runtime_state.t
  -> placement:Compiled.Placement.t
  -> elem_layout:Layout.t
  -> arr_p:Memory.Addr.t
  -> dst_p:Memory.Addr.t
  -> unit
