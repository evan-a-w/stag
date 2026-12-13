open! Import

module Array_header = struct
  let size_words = 3
  let length_offset = 0
  let capacity_offset = 8
  let data_offset = 16
  let bitmap = 0b100L

  let[@inline] [@zero_alloc] header color =
    Header.inline_bitmap ~size_words ~bitmap:#0b100L color
  ;;
end

module Repr = struct
  type t =
    | Bytes of { length : int }
    | Ptr_only of { size_words : int }
    | Inline_bitmap of
        { size_words : int
        ; bitmap : int64
        }
    | Desc_fixed of
        { size_words : int
        ; ptr_bitmap : Bitmap.t
        }
    | Desc_array of
        { elem_bytes : int
        ; elem_bitmap : Bitmap.t
        ; capacity : int
        }
  [@@deriving sexp_of, equal]

  let fixed ~bytes ~ptr_bitmap =
    if Bitmap.is_empty ptr_bitmap
    then (
      if bytes < 0 || bytes > Header.max_length
      then
        raise
          (Extent.Overflow [%message "invalid byte block length" (bytes : int)]);
      Bytes { length = bytes })
    else (
      if bytes < 0 || bytes % 8 <> 0
      then
        raise
          (Extent.Overflow [%message "invalid traced byte count" (bytes : int)]);
      let size_words = bytes / 8 in
      if Bitmap.is_all_ones ptr_bitmap ~size_words
      then (
        if size_words > Header.max_ptr_only_words
        then
          raise
            (Extent.Overflow
               [%message "invalid pointer count" (size_words : int)]);
        Ptr_only { size_words })
      else if Bitmap.fits_inline ptr_bitmap ~size_words
      then Inline_bitmap { size_words; bitmap = Bitmap.inline_bits ptr_bitmap }
      else (
        let (_ : Type_desc.t) =
          Type_desc.Fixed.create_exn ~size_words ~ptr_bitmap
        in
        Desc_fixed { size_words; ptr_bitmap }))
  ;;

  let fixed_words ~size_words ~ptr_bitmap =
    fixed ~bytes:(Extent.mul size_words 8) ~ptr_bitmap
  ;;

  let needs_desc = function
    | Desc_fixed _ | Desc_array _ -> true
    | Bytes _ | Ptr_only _ | Inline_bitmap _ -> false
  ;;

  let header_inline repr color =
    match repr with
    | Bytes { length } -> Header.bytes ~length color
    | Ptr_only { size_words } -> Header.ptr_only ~size_words color
    | Inline_bitmap { size_words; bitmap } ->
      Header.inline_bitmap ~size_words ~bitmap:(Int64_u.of_int64 bitmap) color
    | Desc_fixed _ | Desc_array _ ->
      (match
         raise_s
           [%message "Block.header_inline: requires descriptor" (repr : t)]
       with
       | (_ : Nothing.t) -> .)
  ;;
end

type t =
  | Fixed of Layout.t
  | Array of Layout.Element.t
[@@deriving sexp_of]

let fixed layout = Fixed layout
let array elt = Array { Layout.Element.stride = Layout.bytes elt; layout = elt }

let is_fixed = function
  | Fixed _ -> true
  | Array _ -> false
;;

let layout = function
  | Fixed l -> l
  | Array elt -> elt.layout
;;

let element = function
  | Fixed _ -> None
  | Array elt -> Some elt
;;

let[@inline] has_capacity_word_for_layout layout =
  let stride = Layout.bytes layout in
  if not (Layout.has_ptrs layout)
  then stride = 0
  else not (Layout.is_ptr_only layout)
;;

let has_capacity_word = function
  | Fixed _ -> false
  | Array { layout; _ } -> has_capacity_word_for_layout layout
;;

let[@inline] array_elements_offset layout =
  if has_capacity_word_for_layout layout then Abi.array_capacity_bytes else 0
;;

let elements_offset t =
  if has_capacity_word t then Abi.array_capacity_bytes else 0
;;

let max_array_capacity layout =
  let stride = Layout.bytes layout in
  if stride = 0
  then Stag_common.Array_capacity.max_length
  else if not (Layout.has_ptrs layout)
  then Header.max_length / stride
  else if Layout.is_ptr_only layout
  then Header.max_ptr_only_words / (stride / 8)
  else (
    let (_ : Type_desc.t) =
      Type_desc.Array.create_aligned_exn
        ~elem_bytes:stride
        ~elem_bitmap:(Layout.ptr_bitmap layout)
    in
    (Header.max_length - array_elements_offset layout) / stride)
;;

let array_capacity_fits layout ~length =
  let limit = max_array_capacity layout in
  length >= 0 && length <= limit
;;

let repr_fixed layout : Repr.t =
  Repr.fixed ~bytes:(Layout.bytes layout) ~ptr_bitmap:(Layout.ptr_bitmap layout)
;;

let repr t ~length : Repr.t =
  if length < 0 then raise_s [%message "Block.repr" (length : int)];
  match t with
  | Fixed layout ->
    if length <> 0 then raise_s [%message "Block.repr: fixed" (length : int)];
    repr_fixed layout
  | Array { stride; layout } ->
    let limit = max_array_capacity layout in
    if length > limit
    then
      raise
        (Extent.Overflow
           [%message "array capacity overflow" (length : int) (limit : int)]);
    if not (Layout.has_ptrs layout)
    then
      if stride = 0
      then Bytes { length = 8 }
      else Bytes { length = length * stride }
    else if Layout.is_ptr_only layout
    then Ptr_only { size_words = length * (stride / 8) }
    else
      Desc_array
        { elem_bytes = stride
        ; elem_bitmap = Layout.ptr_bitmap layout
        ; capacity = length
        }
;;

let needs_desc t = Repr.needs_desc (repr t ~length:0)
let header_inline t ~length color = Repr.header_inline (repr t ~length) color

let header t ~length ~alloc_type_desc ~alloc_array_desc color =
  match repr t ~length with
  | (Bytes _ | Ptr_only _ | Inline_bitmap _) as repr ->
    Repr.header_inline repr color
  | Desc_fixed { size_words; ptr_bitmap } ->
    let desc = alloc_type_desc ~size_words ~ptr_bitmap in
    Header.desc_fixed ~desc color
  | Desc_array { elem_bytes; elem_bitmap; capacity = _ } ->
    let desc = alloc_array_desc ~elem_bytes ~elem_bitmap in
    Header.desc_array ~desc color
;;

let expected_kind_for_fixed layout : Header.Kind.t =
  match repr_fixed layout with
  | Bytes _ -> Bytes
  | Ptr_only _ -> Ptr_only
  | Inline_bitmap _ -> Inline_bitmap
  | Desc_fixed _ -> Desc_fixed
  | Desc_array _ -> assert false
;;

let length t header =
  let kind = Header.kind header in
  match t with
  | Fixed layout ->
    let expected = expected_kind_for_fixed layout in
    if not (Header.Kind.equal kind expected)
    then
      raise_s
        [%message
          "Block.length: wrong kind"
            (kind : Header.Kind.t)
            (expected : Header.Kind.t)];
    0
  | Array { stride; layout } ->
    if not (Layout.has_ptrs layout)
    then (
      if not (Header.Kind.equal kind Bytes)
      then
        raise_s
          [%message
            "Block.length: wrong kind"
              (kind : Header.Kind.t)
              ~expected:(Header.Kind.Bytes : Header.Kind.t)];
      if stride = 0
      then raise_s [%message "Block.length: in the capacity word"]
      else Header.length header / stride)
    else if Layout.is_ptr_only layout
    then (
      if not (Header.Kind.equal kind Ptr_only)
      then
        raise_s
          [%message
            "Block.length: wrong kind"
              (kind : Header.Kind.t)
              ~expected:(Header.Kind.Ptr_only : Header.Kind.t)];
      Header.size_words header / (stride / 8))
    else (
      if not (Header.Kind.equal kind Desc_array)
      then
        raise_s
          [%message
            "Block.length: wrong kind"
              (kind : Header.Kind.t)
              ~expected:(Header.Kind.Desc_array : Header.Kind.t)];
      raise_s [%message "Block.length: in the capacity word"])
;;
