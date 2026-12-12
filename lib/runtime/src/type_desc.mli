open! Import

(** In-memory layouts of [stag_type_desc_t] and [stag_array_desc_t] from
    [c_runtime/stag_rt.h]:
    - [stag_type_desc_t]:
      [{ uint32_t size_words; uint32_t ptrdata_words; uint64_t bitmap[]; }]
    - [stag_array_desc_t]:
      [{ uint32_t elem_bytes; uint32_t elem_ptrdata_words; uint64_t elem_bitmap[]; }]

    The first field is a word count for fixed blocks and a byte stride for
    arrays. Both it and the bitmap's pointer-data extent fit in [uint32_t]. *)
type t = private
  { first_u32 : int
  ; bitmap : Bitmap.t
  }

(** Convert invalid descriptor and storage extent exceptions into compiler
    errors at the boundary of a lowering or emission pass. *)
val catch : (unit -> 'a Or_error.t) -> 'a Or_error.t

module Fixed : sig
  val create_exn : size_words:int -> ptr_bitmap:Bitmap.t -> t
  val size_words : Memory.Addr.t -> int [@@zero_alloc]
  val ptrdata_words : Memory.Addr.t -> int [@@zero_alloc]
  val bitmap_word : Memory.Addr.t -> int -> int64_u [@@zero_alloc]
  val byte_size : ptrdata_words:int -> int [@@zero_alloc]
end

module Array : sig
  val create_exn : elem_bytes:int -> elem_bitmap:Bitmap.t -> t

  (** Core IR arrays require a positive, word-aligned stride even when the
      bitmap is empty; the raw runtime ABI allows arbitrary byte strides then. *)
  val create_aligned_exn : elem_bytes:int -> elem_bitmap:Bitmap.t -> t

  val elem_bytes : Memory.Addr.t -> int [@@zero_alloc]
  val elem_ptrdata_words : Memory.Addr.t -> int [@@zero_alloc]
  val bitmap_word : Memory.Addr.t -> int -> int64_u [@@zero_alloc]
  val byte_size : elem_ptrdata_words:int -> int [@@zero_alloc]
end
