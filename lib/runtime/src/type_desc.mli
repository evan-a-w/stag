open! Import

(** In-memory layouts of [stag_type_desc_t] and [stag_array_desc_t] from
    [c_runtime/stag_rt.h]:
    - [stag_type_desc_t]:
      [{ uint32_t size_words; uint32_t ptrdata_words; uint64_t bitmap[]; }]
    - [stag_array_desc_t]:
      [{ uint32_t elem_bytes; uint32_t elem_ptrdata_words; uint64_t elem_bitmap[]; }] *)

module Fixed : sig
  val size_words : Memory.Addr.t -> int [@@zero_alloc]
  val ptrdata_words : Memory.Addr.t -> int [@@zero_alloc]
  val bitmap_word : Memory.Addr.t -> int -> int64_u [@@zero_alloc]
  val byte_size : ptrdata_words:int -> int [@@zero_alloc]
end

module Array : sig
  val elem_bytes : Memory.Addr.t -> int [@@zero_alloc]
  val elem_ptrdata_words : Memory.Addr.t -> int [@@zero_alloc]
  val bitmap_word : Memory.Addr.t -> int -> int64_u [@@zero_alloc]
  val byte_size : elem_ptrdata_words:int -> int [@@zero_alloc]
end
