include Core
module Bitmap = Stag_runtime.Bitmap
module Memory = Stag_runtime.Memory
module Int8_u = Stdlib_stable.Int8_u
module Int16_u = Stdlib_stable.Int16_u
module Int32_u = Stdlib_upstream_compatible.Int32_u
module Int64_u = Stdlib_upstream_compatible.Int64_u
module Float_u = Stdlib_upstream_compatible.Float_u
module Float32_u = Stdlib_stable.Float32_u
module Type_desc = Stag_runtime.Type_desc
module Header = Stag_runtime.Header
module Shape = Stag_runtime.Shape
module Layout = Stag_runtime.Layout
module Block = Stag_runtime.Block
module Nativeint_u = Stdlib_upstream_compatible.Nativeint_u
module Handle_kind = Stag_runtime.Handle_kind
module Rt = Stag_runtime.Rt

(* Collections only when asked for: for tests of what a collection does at a
   given point, whatever the default (see [Rt.create]). *)
let manual = { Rt.Gc_config.space_overhead = 100; min_words = Int.max_value }

(* Test helper: builds a fixed header for [size_words] words where words
   [0 .. scalar_words - 1] are scalars and [scalar_words .. size_words - 1] are
   pointers, selecting [Bytes] / [Ptr_only] / [Inline_bitmap] / [Desc_fixed]. *)
let mixed_header ?rt ~size_words ~scalar_words color =
  if scalar_words = size_words
  then
    if size_words = 0
    then Header.ptr_only ~size_words:0 color
    else Header.bytes ~length:(size_words * 8) color
  else if scalar_words = 0
  then Header.ptr_only ~size_words color
  else if size_words <= Header.max_inline_words
  then (
    let ptrs = size_words - scalar_words in
    let mask = Int64.(shift_left (shift_left 1L ptrs - 1L) scalar_words) in
    Header.inline_bitmap ~size_words ~bitmap:(Int64_u.of_int64 mask) color)
  else (
    let rt =
      Option.value_exn
        rt
        ~message:"mixed_header: >50-word mixed header needs ~rt"
    in
    let ptr_bitmap =
      Bitmap.of_word_range
        ~first_word:scalar_words
        ~last_word:(size_words - 1)
        ~exclude:Bitmap.empty
    in
    let desc = Rt.alloc_type_desc rt ~size_words ~ptr_bitmap in
    Header.desc_fixed ~desc color)
;;
