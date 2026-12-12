open! Import

module T = struct
  type t =
    { bytes : int
    ; ptr_bitmap : Bitmap.t
    }
  [@@deriving sexp_of, equal, compare, hash]
end

include T
include Hashable.Make_plain (T)

let empty = { bytes = 0; ptr_bitmap = Bitmap.empty }
let[@inline] [@zero_alloc] size_words t = t.bytes / 8

let round_up n ~align =
  if align <= 1
  then n
  else (
    let rem = n % align in
    if rem = 0 then n else n + (align - rem))
;;

module Builder = struct
  type frame_layout = t

  type t =
    { mutable bytes : int
    ; mutable ptr_bitmap : Bitmap.t
    }

  let create ~with_owner () =
    if with_owner
    then { bytes = 8; ptr_bitmap = Bitmap.single 0 }
    else { bytes = 0; ptr_bitmap = Bitmap.empty }
  ;;

  let word_count t = (t.bytes + 7) / 8
  let align_to_word t = t.bytes <- round_up t.bytes ~align:8

  let alloc t layout =
    let size = Layout.bytes layout in
    if size = 0
    then { Slot.offset = 0; layout }
    else (
      let align = Layout.align layout in
      let offset = round_up t.bytes ~align in
      t.bytes <- offset + size;
      if Layout.has_ptrs layout
      then (
        let shifted =
          Bitmap.shift (Layout.ptr_bitmap layout) ~words:(offset / 8)
        in
        t.ptr_bitmap <- Bitmap.union t.ptr_bitmap shifted);
      { Slot.offset; layout })
  ;;

  let finalize t : frame_layout =
    { bytes = round_up t.bytes ~align:8; ptr_bitmap = t.ptr_bitmap }
  ;;
end
