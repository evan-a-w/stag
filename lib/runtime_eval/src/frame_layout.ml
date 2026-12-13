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

  let padded_bytes t = Extent.round_up t.bytes ~align:8
  let word_count t = padded_bytes t / 8
  let align_to_word t = t.bytes <- padded_bytes t

  let reserve t ~bytes ~align ~word_padded ~ptr_bitmap =
    let ptrdata_words = Bitmap.ptrdata_words ptr_bitmap in
    if bytes < 0 || ptrdata_words > bytes / 8
    then
      raise
        (Extent.Overflow
           [%message "invalid frame region" (bytes : int) (ptrdata_words : int)]);
    if bytes = 0
    then 0
    else (
      let offset = Extent.round_up t.bytes ~align in
      if ptrdata_words > 0 && (align % 8 <> 0 || offset % 8 <> 0)
      then
        raise_s
          [%message
            "Frame_layout.Builder.reserve: unaligned pointer-bearing slot"
              (offset : int)
              (align : int)];
      (* Check the whole padded frame before shifting any bits. A traced frame
         needs a uint32 word extent, including trailing scalars. *)
      let limit =
        if Bitmap.is_empty t.ptr_bitmap && Bitmap.is_empty ptr_bitmap
        then Header.max_length / 8 * 8
        else Extent.max_uint32 * 8
      in
      let next = Extent.add ~limit offset bytes in
      let next = if word_padded then Extent.round_up next ~align:8 else next in
      let bitmap =
        Bitmap.union t.ptr_bitmap (Bitmap.shift ptr_bitmap ~words:(offset / 8))
      in
      t.bytes <- next;
      t.ptr_bitmap <- bitmap;
      offset)
  ;;

  let alloc_region t ~bytes ~ptr_bitmap =
    reserve t ~bytes ~align:8 ~word_padded:true ~ptr_bitmap
  ;;

  let alloc t layout =
    let offset =
      reserve
        t
        ~bytes:(Layout.bytes layout)
        ~align:(Layout.align layout)
        ~word_padded:false
        ~ptr_bitmap:(Layout.ptr_bitmap layout)
    in
    { Slot.offset; layout }
  ;;

  let finalize t : frame_layout =
    { bytes = padded_bytes t; ptr_bitmap = t.ptr_bitmap }
  ;;
end
