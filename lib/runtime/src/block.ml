open! Import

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

let has_capacity_word = function
  | Fixed _ -> false
  | Array { stride; layout } ->
    if not (Layout.has_ptrs layout)
    then stride = 0
    else not (Layout.is_ptr_only layout)
;;

let elements_offset t = if has_capacity_word t then 8 else 0

let repr_fixed layout : Repr.t =
  let bytes = Layout.bytes layout in
  if not (Layout.has_ptrs layout)
  then Bytes { length = bytes }
  else if Layout.is_ptr_only layout
  then Ptr_only { size_words = bytes / 8 }
  else (
    let size_words = (bytes + 7) / 8 in
    let ptr_bitmap = Layout.ptr_bitmap layout in
    if Bitmap.fits_inline ptr_bitmap ~size_words
    then Inline_bitmap { size_words; bitmap = Bitmap.inline_bits ptr_bitmap }
    else Desc_fixed { size_words; ptr_bitmap })
;;

let repr t ~length : Repr.t =
  if length < 0 then raise_s [%message "Block.repr" (length : int)];
  match t with
  | Fixed layout ->
    if length <> 0 then raise_s [%message "Block.repr: fixed" (length : int)];
    repr_fixed layout
  | Array { stride; layout } ->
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

let needs_desc = function
  | Fixed layout ->
    (match repr_fixed layout with
     | Desc_fixed _ -> true
     | Bytes _ | Ptr_only _ | Inline_bitmap _ | Desc_array _ -> false)
  | Array { layout; _ } ->
    Layout.has_ptrs layout && not (Layout.is_ptr_only layout)
;;

let header_inline t ~length color =
  match repr t ~length with
  | Bytes { length } -> Header.bytes ~length color
  | Ptr_only { size_words } -> Header.ptr_only ~size_words color
  | Inline_bitmap { size_words; bitmap } ->
    Header.inline_bitmap ~size_words ~bitmap:(Int64_u.of_int64 bitmap) color
  | (Desc_fixed _ | Desc_array _) as repr ->
    (match
       raise_s
         [%message "Block.header_inline: requires descriptor" (repr : Repr.t)]
     with
     | (_ : Nothing.t) -> .)
;;

let header t ~length ~alloc_type_desc ~alloc_array_desc color =
  match repr t ~length with
  | Bytes { length } -> Header.bytes ~length color
  | Ptr_only { size_words } -> Header.ptr_only ~size_words color
  | Inline_bitmap { size_words; bitmap } ->
    Header.inline_bitmap ~size_words ~bitmap:(Int64_u.of_int64 bitmap) color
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
