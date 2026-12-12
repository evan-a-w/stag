open! Import

(** Mutable SSA CFG builder for a single [Func.t]. *)
type t

val create : id:Fn_id.t -> name:string -> ret:Ty.t option -> t
val set_export : t -> (string * C_signature.t) option -> unit
val add_param : t -> Ty.t -> Vreg.t
val alloc_scalar_slot : t -> bytes:int -> align:int -> Scalar_slot.t

(** Reserves [bytes] (rounded up to a multiple of 8, placed at an 8-byte aligned
    offset) in the function's unified shadow frame, unioning [ptr_bitmap]
    shifted by [offset / 8]. Returns the byte offset from [Frame_addr]. An
    out-of-bounds pointer or unrepresentable combined frame raises before
    modifying the builder; [Type_desc.catch] converts this to a diagnostic. *)
val alloc_frame_region : t -> bytes:int -> ptr_bitmap:Bitmap.t -> int

(** Reserves a single 8-byte GC pointer word in the function's unified shadow
    frame and returns its byte offset from [Frame_addr]. *)
val alloc_frame_ptr : t -> int

(** Reserves space for [layout] in the function's unified shadow frame and
    returns its byte offset from [Frame_addr]. *)
val alloc_frame_layout : t -> Layout.t -> int

val alloc_exn_slot : t -> Exn_slot.t
val frame_addr : t -> Vreg.t
val frame_slot_addr : t -> int -> Vreg.t
val load_frame_ptr : t -> int -> Vreg.t
val store_frame_ptr : t -> int -> Vreg.t -> unit
val new_block : t -> ?params:Ty.t list -> unit -> Block_id.t * Vreg.t list
val block_params : t -> Block_id.t -> (Vreg.t * Ty.t) list
val switch_to : t -> Block_id.t -> unit
val current_block : t -> Block_id.t
val is_terminated : t -> bool
val emit_val : t -> Ty.t -> Instr.Op.t -> Vreg.t
val emit_void : t -> Instr.Op.t -> unit
val terminate : t -> Terminator.t -> unit
val const_i64 : t -> int64 -> Vreg.t
val const_int : t -> int -> Vreg.t
val const_i32 : t -> int32 -> Vreg.t
val const_i16 : t -> int -> Vreg.t
val const_i8 : t -> int -> Vreg.t
val null_ptr : t -> Addr_space.t -> Vreg.t
val binop : t -> Ty.t -> Instr.Binop.t -> Vreg.t -> Vreg.t -> Vreg.t
val icmp : t -> Instr.Icmp.t -> Vreg.t -> Vreg.t -> Vreg.t
val ptr_add_const : t -> Addr_space.t -> Vreg.t -> int -> Vreg.t
val ptr_add : t -> Addr_space.t -> Vreg.t -> Vreg.t -> Vreg.t
val as_raw : t -> Vreg.t -> Vreg.t
val load : t -> ptr:Vreg.t -> offset:int -> Ty.t -> Vreg.t
val store : t -> ptr:Vreg.t -> offset:int -> value:Vreg.t -> Ty.t -> unit
val memcpy_const : t -> dst:Vreg.t -> src:Vreg.t -> bytes:int -> unit
val memzero_const : t -> dst:Vreg.t -> bytes:int -> unit
val zero_ptr_offsets : t -> dst:Vreg.t -> int list -> unit
val copy_layout : t -> Layout.t -> src:Vreg.t -> dst:Vreg.t -> unit
val finalize : t -> entry:Block_id.t -> Func.t
