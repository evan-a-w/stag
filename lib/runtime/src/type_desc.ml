open! Import

let[@inline] [@zero_alloc] load_u32 addr =
  Int32_u.to_int (Memory.load_32 addr) land 0xFFFF_FFFF
;;

let[@inline] [@zero_alloc] load_bitmap_word addr word_index =
  Memory.load_64 (Memory.Addr.add addr (8 + (word_index * 8)))
;;

let[@inline] [@zero_alloc] desc_byte_size ~ptrdata_words =
  8 + ((ptrdata_words + 63) / 64 * 8)
;;

module Fixed = struct
  let[@inline] [@zero_alloc] size_words addr = load_u32 addr

  let[@inline] [@zero_alloc] ptrdata_words addr =
    load_u32 (Memory.Addr.add addr 4)
  ;;

  let[@inline] [@zero_alloc] bitmap_word addr i = load_bitmap_word addr i

  let[@inline] [@zero_alloc] byte_size ~ptrdata_words =
    desc_byte_size ~ptrdata_words
  ;;
end

module Array = struct
  let[@inline] [@zero_alloc] elem_bytes addr = load_u32 addr

  let[@inline] [@zero_alloc] elem_ptrdata_words addr =
    load_u32 (Memory.Addr.add addr 4)
  ;;

  let[@inline] [@zero_alloc] bitmap_word addr i = load_bitmap_word addr i

  let[@inline] [@zero_alloc] byte_size ~elem_ptrdata_words =
    desc_byte_size ~ptrdata_words:elem_ptrdata_words
  ;;
end
