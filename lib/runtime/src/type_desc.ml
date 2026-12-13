open! Import

type t =
  { first_u32 : int
  ; bitmap : Bitmap.t
  }

exception Invalid of Sexp.t [@@deriving sexp]

let catch f =
  try f () with
  | Invalid sexp | Extent.Overflow sexp -> Or_error.error_s sexp
;;

let[@inline] [@zero_alloc] load_u32 addr =
  Int32_u.to_int (Memory.load_32 addr) land Extent.max_uint32
;;

let[@inline] [@zero_alloc] load_bitmap_word addr word_index =
  Memory.load_64
    (Memory.Addr.add addr (Abi.desc_bitmap_offset + (word_index * 8)))
;;

let[@inline] [@zero_alloc] desc_byte_size ~ptrdata_words =
  Abi.desc_bitmap_offset + ((ptrdata_words + 63) / 64 * 8)
;;

module Fixed = struct
  let create_exn ~size_words ~ptr_bitmap =
    let ptrdata_words = Bitmap.ptrdata_words ptr_bitmap in
    if size_words < 0
       || size_words > Extent.max_uint32
       || ptrdata_words > size_words
    then
      raise
        (Invalid
           [%message
             "Invalid fixed descriptor" (size_words : int) (ptrdata_words : int)]);
    { first_u32 = size_words; bitmap = ptr_bitmap }
  ;;

  let[@inline] [@zero_alloc] size_words addr = load_u32 addr

  let[@inline] [@zero_alloc] ptrdata_words addr =
    load_u32 (Memory.Addr.add addr Abi.desc_ptrdata_offset)
  ;;

  let[@inline] [@zero_alloc] bitmap_word addr i = load_bitmap_word addr i

  let[@inline] [@zero_alloc] byte_size ~ptrdata_words =
    desc_byte_size ~ptrdata_words
  ;;
end

module Array = struct
  let create ~require_aligned ~elem_bytes ~elem_bitmap =
    let elem_ptrdata_words = Bitmap.ptrdata_words elem_bitmap in
    if elem_bytes < 0
       || elem_bytes > Extent.max_uint32
       || ((require_aligned || elem_ptrdata_words > 0)
           && (elem_bytes = 0 || elem_bytes % 8 <> 0))
       || elem_ptrdata_words > elem_bytes / 8
    then
      raise
        (Invalid
           [%message
             "Invalid array descriptor"
               (elem_bytes : int)
               (elem_ptrdata_words : int)]);
    { first_u32 = elem_bytes; bitmap = elem_bitmap }
  ;;

  let create_exn = create ~require_aligned:false
  let create_aligned_exn = create ~require_aligned:true
  let[@inline] [@zero_alloc] elem_bytes addr = load_u32 addr

  let[@inline] [@zero_alloc] elem_ptrdata_words addr =
    load_u32 (Memory.Addr.add addr Abi.desc_ptrdata_offset)
  ;;

  let[@inline] [@zero_alloc] bitmap_word addr i = load_bitmap_word addr i

  let[@inline] [@zero_alloc] byte_size ~elem_ptrdata_words =
    desc_byte_size ~ptrdata_words:elem_ptrdata_words
  ;;
end
