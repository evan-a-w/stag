open! Import

(** Low-level layout-guided reads, writes, copies, and discriminant operations
    over [Memory.Addr.t]. *)

val round_up_word : int -> int [@@zero_alloc]
val copy : Layout.t -> src:Memory.Addr.t -> dst:Memory.Addr.t -> unit
val zero_ptrs : Bitmap.t -> dst:Memory.Addr.t -> unit

(** Unsigned for [I8], [I16], [I32]; signed for [I64]; raw word for [Code].
    Raises on [F32]/[F64]. *)
val load_scalar_int : Shape.Scalar.t -> Memory.Addr.t -> int
[@@zero_alloc]

val store_scalar_int : Shape.Scalar.t -> Memory.Addr.t -> int -> unit
[@@zero_alloc]

val read_discriminant : Layout.Discriminant.t -> src:Memory.Addr.t -> int
[@@zero_alloc]

(** Nulls every 8-byte pointer word listed in [plan.ptr_offsets]. *)
val zero_plan_ptrs : Layout.Write_plan.t -> dst:Memory.Addr.t -> unit
[@@zero_alloc]

(** Writes only the discriminant leaf of [Write_plan.t], without zeroing pointer
    words. *)
val write_plan_tag : Layout.Write_plan.t -> dst:Memory.Addr.t -> unit
[@@zero_alloc]

(** Nulls [plan.ptr_offsets] first, then writes the discriminant leaf if any. *)
val write_discriminant : Layout.Write_plan.t -> dst:Memory.Addr.t -> unit
[@@zero_alloc]

val read_bytes : Memory.Addr.t -> len:int -> bytes
val write_bytes : bytes -> dst:Memory.Addr.t -> unit

(** Extracts every non-immediate pointer word ([>= Addr.non_pointer_bound]) from
    a serialized value [bytes] buffer using [Layout.ptr_bitmap layout]. *)
val extract_live_ptrs : Layout.t -> bytes -> Memory.Addr.t array

(** True iff any pointer word marked in [bitmap] at [addr] points into [rt]'s
    data stack. *)
val bitmap_has_data_stack : Rt.t -> Bitmap.t -> addr:Memory.Addr.t -> bool

(** True iff any pointer word of [layout] at [addr] points into [rt]'s data
    stack. *)
val layout_has_data_stack : Rt.t -> Layout.t -> addr:Memory.Addr.t -> bool
