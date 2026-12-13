open! Import

module Kind = struct
  type t =
    | Ptr_only
    | Bytes
    | Free
    | Handle
    | Inline_bitmap
    | Desc_fixed
    | Desc_array
  [@@deriving sexp_of, equal, enumerate]

  let[@inline] [@zero_alloc] to_int = function
    | Ptr_only -> Abi.kind_ptr_only
    | Bytes -> Abi.kind_bytes
    | Free -> Abi.kind_free
    | Handle -> Abi.kind_handle
    | Inline_bitmap -> Abi.kind_inline_bitmap
    | Desc_fixed -> Abi.kind_desc_fixed
    | Desc_array -> Abi.kind_desc_array
  ;;
end

module Color = struct
  type t =
    | Unmarked
    | Marked
    | Immortal
  [@@deriving sexp_of, equal, enumerate]

  let[@inline] [@zero_alloc] to_int = function
    | Unmarked -> Abi.color_unmarked
    | Marked -> Abi.color_marked
    | Immortal -> Abi.color_immortal
  ;;
end

type t = int64_u

let max_size_words = Abi.header_max_size_words
let max_ptr_only_words = Abi.header_max_ptr_only_words
let max_length = Abi.header_max_length
let max_inline_words = Bitmap.max_inline_words

(* Not [raise_s], which the zero_alloc checker can't see raises. *)
let[@cold] fail sexp = raise (Error.to_exn (Error.create_s sexp))

let[@cold] fail_word sexp : Memory.Addr.t =
  match fail sexp with
  | (_ : Nothing.t) -> .
;;

let[@cold] fail_bits64 sexp : int64_u =
  match fail sexp with
  | (_ : Nothing.t) -> .
;;

let[@inline] [@zero_alloc] to_int64 t = t
let[@inline] [@zero_alloc] of_int64 t = t
let[@inline] [@zero_alloc] equal a b = Int64_u.equal a b

let[@inline] [@zero_alloc] low_byte ~kind color =
  (Kind.to_int kind lsl Abi.header_kind_shift) lor Color.to_int color
;;

let[@inline] [@zero_alloc] field t ~pos ~mask =
  Int64_u.to_int
    (Int64_u.logand (Int64_u.shift_right_logical t pos) (Int64_u.of_int mask))
;;

let[@inline] [@zero_alloc] make ~kind color ~upper =
  Int64_u.logor
    (Int64_u.shift_left (Int64_u.of_int upper) Abi.header_upper_shift)
    (Int64_u.of_int (low_byte ~kind color))
;;

let[@inline] [@zero_alloc] make_u64 ~kind color ~upper =
  Int64_u.logor
    (Int64_u.shift_left upper Abi.header_upper_shift)
    (Int64_u.of_int (low_byte ~kind color))
;;

let[@inline] [@zero_alloc] make_sized ~kind color ~size_words ~low =
  Int64_u.logor
    (Int64_u.shift_left (Int64_u.of_int size_words) Abi.header_size_shift)
    (Int64_u.logor
       (Int64_u.shift_left (Int64_u.of_int low) Abi.header_upper_shift)
       (Int64_u.of_int (low_byte ~kind color)))
;;

let[@inline] [@zero_alloc] ptr_only ~size_words color =
  if not Int.(0 <= size_words && size_words <= max_ptr_only_words)
  then fail [%message "Header.ptr_only" (size_words : int)];
  make ~kind:Ptr_only color ~upper:size_words
;;

let[@inline] [@zero_alloc] bytes ~length color =
  if not Int.(0 <= length && length <= max_length)
  then fail [%message "Header.bytes" (length : int)];
  make ~kind:Bytes color ~upper:length
;;

let[@inline] [@zero_alloc] free ~size_words =
  if not Int.(0 <= size_words && size_words <= max_size_words)
  then fail [%message "Header.free" (size_words : int)];
  make_sized ~kind:Free Unmarked ~size_words ~low:0
;;

let[@inline] [@zero_alloc] handle ~refs =
  if not Int.(0 <= refs && refs < max_size_words)
  then fail [%message "Header.handle" (refs : int)];
  make_sized ~kind:Handle Unmarked ~size_words:(refs + 1) ~low:1
;;

let[@inline] [@zero_alloc] inline_bitmap ~size_words ~bitmap color =
  if not Int.(0 <= size_words && size_words <= max_inline_words)
  then fail [%message "Header.inline_bitmap: size_words" (size_words : int)];
  let mask = Int64_u.sub (Int64_u.shift_left #1L size_words) #1L in
  if not (Int64_u.equal (Int64_u.logand bitmap (Int64_u.lognot mask)) #0L)
  then
    fail
      [%message
        "Header.inline_bitmap: bits beyond size_words"
          (size_words : int)
          ~bitmap:(Int64_u.to_int64 bitmap : int64)];
  Int64_u.logor
    (Int64_u.shift_left bitmap Abi.header_bitmap_shift)
    (Int64_u.logor
       (Int64_u.shift_left (Int64_u.of_int size_words) Abi.header_upper_shift)
       (Int64_u.of_int (low_byte ~kind:Inline_bitmap color)))
;;

let[@inline] [@zero_alloc] check_desc_addr ~name desc =
  if Memory.Addr.is_null desc || not (Memory.Addr.is_aligned desc 8)
  then fail [%message name "invalid descriptor address"];
  let w = Memory.Addr.to_word desc in
  if not
       (Nativeint_u.equal
          (Nativeint_u.shift_right_logical w Abi.header_upper_bits)
          #0n)
  then fail [%message name "descriptor address exceeds 56 bits"];
  Int64_u.of_int (Nativeint_u.to_int w)
;;

let[@inline] [@zero_alloc] desc_fixed ~desc color =
  let w = check_desc_addr ~name:"Header.desc_fixed" desc in
  make_u64 ~kind:Desc_fixed color ~upper:w
;;

let[@inline] [@zero_alloc] desc_array ~desc color =
  let w = check_desc_addr ~name:"Header.desc_array" desc in
  make_u64 ~kind:Desc_array color ~upper:w
;;

let[@inline] [@zero_alloc] kind t : Kind.t =
  match field t ~pos:Abi.header_kind_shift ~mask:Abi.header_kind_mask with
  | k when Int.equal k Abi.kind_ptr_only -> Ptr_only
  | k when Int.equal k Abi.kind_bytes -> Bytes
  | k when Int.equal k Abi.kind_free -> Free
  | k when Int.equal k Abi.kind_handle -> Handle
  | k when Int.equal k Abi.kind_inline_bitmap -> Inline_bitmap
  | k when Int.equal k Abi.kind_desc_fixed -> Desc_fixed
  | k when Int.equal k Abi.kind_desc_array -> Desc_array
  | kind -> fail [%message "Header: unknown kind" (kind : int)]
;;

let[@inline] [@zero_alloc] color t : Color.t =
  match field t ~pos:0 ~mask:Abi.header_color_mask with
  | c when Int.equal c Abi.color_unmarked -> Unmarked
  | c when Int.equal c Abi.color_marked -> Marked
  | c when Int.equal c Abi.color_immortal -> Immortal
  | color -> fail [%message "Header: unknown colour" (color : int)]
;;

let[@inline] [@zero_alloc] with_color t color =
  Int64_u.logor
    (Int64_u.logand t (Int64_u.lognot (Int64_u.of_int Abi.header_color_mask)))
    (Int64_u.of_int (Color.to_int color))
;;

let[@inline] [@zero_alloc] raw_upper56 t =
  field t ~pos:Abi.header_upper_shift ~mask:max_length
;;

let[@inline] [@zero_alloc] raw_size t =
  field t ~pos:Abi.header_size_shift ~mask:max_size_words
;;

let[@inline] [@zero_alloc] raw_inline_size t =
  field t ~pos:Abi.header_upper_shift ~mask:Abi.header_inline_size_mask
;;

let[@inline] [@zero_alloc] raw_bitmap t =
  Int64_u.shift_right_logical t Abi.header_bitmap_shift
;;

let[@inline] [@zero_alloc] raw_desc_addr t =
  Memory.Addr.of_word (Nativeint_u.of_int (raw_upper56 t))
;;

let[@inline] [@zero_alloc] desc_addr t =
  match kind t with
  | Desc_fixed | Desc_array -> raw_desc_addr t
  | (Ptr_only | Bytes | Free | Handle | Inline_bitmap) as kind ->
    fail_word
      [%message "Header.desc_addr: not a descriptor header" (kind : Kind.t)]
;;

let[@inline] [@zero_alloc] inline_bitmap_bits t =
  match kind t with
  | Inline_bitmap -> raw_bitmap t
  | (Ptr_only | Bytes | Free | Handle | Desc_fixed | Desc_array) as kind ->
    fail_bits64
      [%message "Header.inline_bitmap_bits: not Inline_bitmap" (kind : Kind.t)]
;;

let[@inline] [@zero_alloc] size_words t =
  match kind t with
  | Ptr_only -> raw_upper56 t
  | Bytes -> (raw_upper56 t + 7) / 8
  | Free | Handle -> raw_size t
  | Inline_bitmap -> raw_inline_size t
  | Desc_fixed -> Type_desc.Fixed.size_words (raw_desc_addr t)
  | Desc_array ->
    fail
      [%message
        "Header.size_words: Desc_array requires Header.block_size_words"]
;;

let[@inline] [@zero_alloc] block_size_words addr t =
  match kind t with
  | Desc_array ->
    let desc = raw_desc_addr t in
    let elem_bytes = Type_desc.Array.elem_bytes desc in
    let capacity = Int64_u.to_int (Memory.load_64 addr) in
    1 + (((capacity * elem_bytes) + 7) / 8)
  | Ptr_only | Bytes | Free | Handle | Inline_bitmap | Desc_fixed ->
    size_words t
;;

let[@inline] [@zero_alloc] has_ptrs t =
  match kind t with
  | Ptr_only -> Int.(raw_upper56 t > 0)
  | Bytes | Free -> false
  | Handle -> Int.(raw_size t > 1)
  | Inline_bitmap -> not (Int64_u.equal (raw_bitmap t) #0L)
  | Desc_fixed -> Int.(Type_desc.Fixed.ptrdata_words (raw_desc_addr t) > 0)
  | Desc_array -> Int.(Type_desc.Array.elem_ptrdata_words (raw_desc_addr t) > 0)
;;

let[@inline] [@zero_alloc] length t =
  match kind t with
  | Bytes -> raw_upper56 t
  | (Ptr_only | Free | Handle | Inline_bitmap | Desc_fixed | Desc_array) as kind
    -> fail [%message "Header.length: not Bytes" (kind : Kind.t)]
;;

let sexp_of_t t =
  let color = color t in
  match kind t with
  | Ptr_only ->
    [%message "Ptr_only" ~size_words:(raw_upper56 t : int) (color : Color.t)]
  | Bytes -> [%message "Bytes" ~length:(raw_upper56 t : int) (color : Color.t)]
  | Free -> [%message "Free" ~size_words:(raw_size t : int) (color : Color.t)]
  | Handle ->
    [%message "Handle" ~size_words:(raw_size t : int) (color : Color.t)]
  | Inline_bitmap ->
    let size_words = raw_inline_size t in
    let bitmap = Int64_u.to_int64 (raw_bitmap t) in
    let bitmap = Bitmap.of_words [| bitmap |] in
    [%message
      "Inline_bitmap" (size_words : int) (bitmap : Bitmap.t) (color : Color.t)]
  | Desc_fixed ->
    let desc = raw_desc_addr t in
    let size_words = Type_desc.Fixed.size_words desc in
    let ptrdata_words = Type_desc.Fixed.ptrdata_words desc in
    [%message
      "Desc_fixed" (size_words : int) (ptrdata_words : int) (color : Color.t)]
  | Desc_array ->
    let desc = raw_desc_addr t in
    let elem_bytes = Type_desc.Array.elem_bytes desc in
    let elem_ptrdata_words = Type_desc.Array.elem_ptrdata_words desc in
    [%message
      "Desc_array"
        (elem_bytes : int)
        (elem_ptrdata_words : int)
        (color : Color.t)]
;;

let[@inline] [@zero_alloc] load addr =
  Memory.load_64 (Memory.Addr.add addr (-8))
;;

let[@inline] [@zero_alloc] store addr t =
  Memory.store_64 (Memory.Addr.add addr (-8)) t
;;
