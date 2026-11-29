open! Import

(** Mutable SSA CFG builder for a single [Func.t]. *)
type t

val create : id:Fn_id.t -> name:string -> ret:Ty.t option -> t
val set_export : t -> (string * C_signature.t) option -> unit
val add_param : t -> Ty.t -> Vreg.t
val alloc_scalar_slot : t -> bytes:int -> align:int -> Scalar_slot.t
val alloc_shadow_slots : t -> int -> Shadow_slot.t
val alloc_exn_slot : t -> Exn_slot.t
val shadow_slot_count : t -> int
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
val memzero_ptrs_const : t -> dst:Vreg.t -> count:int -> unit

val copy_layout
  :  t
  -> Layout.t
  -> src_s:Vreg.t
  -> src_p:Vreg.t
  -> dst_s:Vreg.t
  -> dst_p:Vreg.t
  -> unit

val finalize : t -> entry:Block_id.t -> Func.t
