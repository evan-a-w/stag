open! Import
open Layout_helpers

let show_block rt name block ~lengths =
  printf
    "%s: elements at %d%s%s\n"
    name
    (Block.elements_offset block)
    (if Block.has_capacity_word block then ", capacity word" else "")
    (if Block.needs_desc block then ", needs desc" else "");
  List.iter lengths ~f:(fun length ->
    let header =
      Block.header
        block
        ~length
        ~alloc_type_desc:(Rt.alloc_type_desc rt)
        ~alloc_array_desc:(Rt.alloc_array_desc rt)
        Unmarked
    in
    let recovered =
      match Block.length block header with
      | n -> Int.to_string n
      | exception _ -> "raises"
    in
    print_s
      [%message
        "" (length : int) ~_:(header : Header.t) ~length:(recovered : string)])
;;

let fixed shape = Block.fixed (layout shape)
let arr shape = Block.array (layout shape)

let%expect_test "literal and dynamic array limits agree without allocating a \
                 payload"
  =
  let elem = layout (array i8 ~length:(1 lsl 55)) in
  List.iter [ 0; 1; 2 ] ~f:(fun length ->
    let literal = Block.array_capacity_fits elem ~length in
    let dynamic = length <= Block.max_array_capacity elem in
    printf "%d: literal=%b dynamic=%b\n" length literal dynamic);
  [%expect
    {|
    0: literal=true dynamic=true
    1: literal=true dynamic=true
    2: literal=false dynamic=false
    |}]
;;

let%expect_test "dynamic array payload limits, including capacity words" =
  let check name shape max =
    let block = arr shape in
    let result length =
      match Block.repr block ~length with
      | _ -> "ok"
      | exception Stag_runtime.Import.Extent.Overflow _ -> "overflow"
    in
    printf
      "%s: %s, %s, %s\n"
      name
      (result max)
      (result (max + 1))
      (result (1 lsl 60))
  in
  check "bytes" i64 (Header.max_length / 8);
  check "pointers" (struct_ [ ptr; ptr ]) (Header.max_ptr_only_words / 2);
  check "mixed" (struct_ [ i64; ptr; i64 ]) ((Header.max_length - 8) / 24);
  (* 6361 divides 2^53 - 1, leaving only seven bytes for a capacity word after
     the final element if the whole header limit is used. *)
  check
    "mixed, capacity word costs one element"
    (c_struct [ ptr; array i64 ~length:6360 ])
    ((Header.max_length / (8 * 6361)) - 1);
  print_s [%sexp (Block.repr (arr unit) ~length:Int.max_value : Block.Repr.t)];
  [%expect
    {|
    bytes: ok, overflow, overflow
    pointers: ok, overflow, overflow
    mixed: ok, overflow, overflow
    mixed, capacity word costs one element: ok, overflow, overflow
    (Bytes (length 8))
    |}]
;;

let%expect_test "block representations cannot contain unencodable sizes" =
  let check name block =
    let result = Type_desc.catch (fun () -> Ok (Block.repr block ~length:0)) in
    printf "%s: %s\n" name (if Result.is_ok result then "ok" else "rejected")
  in
  let mixed words = c_struct [ ptr; array i64 ~length:(words - 1) ] in
  let limit = 1 lsl 32 in
  check "max bytes" (fixed (array i8 ~length:Header.max_length));
  check "oversize bytes" (fixed (array i8 ~length:(Header.max_length + 1)));
  check "max fixed words" (fixed (mixed (limit - 1)));
  check "oversize fixed words" (fixed (mixed limit));
  check "max aligned stride" (arr (mixed ((limit / 8) - 1)));
  check "oversize stride" (arr (mixed (limit / 8)));
  [%expect
    {|
    max bytes: ok
    oversize bytes: rejected
    max fixed words: ok
    oversize fixed words: rejected
    max aligned stride: ok
    oversize stride: rejected
    |}]
;;

let%expect_test "fixed blocks: Bytes, Ptr_only, Inline_bitmap, Desc_fixed" =
  let rt = Rt.create () in
  show_block rt "mixed small" (fixed (struct_ [ i64; ptr; i8 ])) ~lengths:[ 0 ];
  show_block rt "pointer-free" (fixed (struct_ [ i8; i8; i8 ])) ~lengths:[ 0 ];
  show_block rt "pointers only" (fixed (struct_ [ ptr; ptr ])) ~lengths:[ 0 ];
  show_block rt "empty" (fixed unit) ~lengths:[ 0 ];
  (* 51-word mixed struct: exceeds 50-word inline bitmap -> Desc_fixed! *)
  let big_mixed = struct_ (ptr :: List.init 50 ~f:(fun _ -> i64)) in
  show_block rt "mixed > 50 words" (fixed big_mixed) ~lengths:[ 0 ];
  (* Exactly 50-word mixed struct: fits in Inline_bitmap! *)
  let exact_50 = struct_ (List.init 49 ~f:(fun _ -> i64) @ [ ptr ]) in
  show_block rt "mixed == 50 words" (fixed exact_50) ~lengths:[ 0 ];
  Rt.destroy rt;
  [%expect
    {|
    mixed small: elements at 0
    ((length 0) (Inline_bitmap (size_words 3) (bitmap (1)) (color Unmarked))
     (length 0))
    pointer-free: elements at 0
    ((length 0) (Bytes (length 3) (color Unmarked)) (length 0))
    pointers only: elements at 0
    ((length 0) (Ptr_only (size_words 2) (color Unmarked)) (length 0))
    empty: elements at 0
    ((length 0) (Bytes (length 0) (color Unmarked)) (length 0))
    mixed > 50 words: elements at 0, needs desc
    ((length 0) (Desc_fixed (size_words 51) (ptrdata_words 1) (color Unmarked))
     (length 0))
    mixed == 50 words: elements at 0
    ((length 0) (Inline_bitmap (size_words 50) (bitmap (49)) (color Unmarked))
     (length 0))
    |}]
;;

let%expect_test "a fixed block has no elements" =
  let block = fixed (struct_ [ i64 ]) in
  print_s [%sexp (Block.element block : Layout.Element.t option)];
  Expect_test_helpers_core.require_does_raise (fun () ->
    ignore (Block.repr block ~length:1 : Block.Repr.t));
  [%expect {|
    ()
    ("Block.repr: fixed" (length 1))
    |}]
;;

let%expect_test "arrays: Bytes, Ptr_only, zero-size, and Desc_array" =
  let rt = Rt.create () in
  show_block rt "string" (arr i8) ~lengths:[ 0; 1; 7; 8; 13 ];
  show_block rt "i32 array" (arr i32) ~lengths:[ 0; 3 ];
  show_block rt "ptr array" (arr ptr) ~lengths:[ 0; 1; 5 ];
  show_block rt "ptr pair array" (arr (struct_ [ ptr; ptr ])) ~lengths:[ 0; 2 ];
  show_block rt "unit array" (arr unit) ~lengths:[ 0; 4 ];
  show_block
    rt
    "mixed array"
    (arr (struct_ [ i32; ptr; i8 ]))
    ~lengths:[ 0; 1; 3 ];
  Rt.destroy rt;
  [%expect
    {|
    string: elements at 0
    ((length 0) (Bytes (length 0) (color Unmarked)) (length 0))
    ((length 1) (Bytes (length 1) (color Unmarked)) (length 1))
    ((length 7) (Bytes (length 7) (color Unmarked)) (length 7))
    ((length 8) (Bytes (length 8) (color Unmarked)) (length 8))
    ((length 13) (Bytes (length 13) (color Unmarked)) (length 13))
    i32 array: elements at 0
    ((length 0) (Bytes (length 0) (color Unmarked)) (length 0))
    ((length 3) (Bytes (length 12) (color Unmarked)) (length 3))
    ptr array: elements at 0
    ((length 0) (Ptr_only (size_words 0) (color Unmarked)) (length 0))
    ((length 1) (Ptr_only (size_words 1) (color Unmarked)) (length 1))
    ((length 5) (Ptr_only (size_words 5) (color Unmarked)) (length 5))
    ptr pair array: elements at 0
    ((length 0) (Ptr_only (size_words 0) (color Unmarked)) (length 0))
    ((length 2) (Ptr_only (size_words 4) (color Unmarked)) (length 2))
    unit array: elements at 8, capacity word
    ((length 0) (Bytes (length 8) (color Unmarked)) (length raises))
    ((length 4) (Bytes (length 8) (color Unmarked)) (length raises))
    mixed array: elements at 8, capacity word, needs desc
    ((length 0)
     (Desc_array (elem_bytes 24) (elem_ptrdata_words 2) (color Unmarked))
     (length raises))
    ((length 1)
     (Desc_array (elem_bytes 24) (elem_ptrdata_words 2) (color Unmarked))
     (length raises))
    ((length 3)
     (Desc_array (elem_bytes 24) (elem_ptrdata_words 2) (color Unmarked))
     (length raises))
    |}]
;;

let%expect_test "length of a header of another kind" =
  let strings = arr i8 in
  let ptrs = arr ptr in
  Expect_test_helpers_core.require_does_raise (fun () ->
    Block.length strings (Block.header_inline ptrs ~length:1 Unmarked));
  Expect_test_helpers_core.require_does_raise (fun () ->
    Block.length ptrs (Header.free ~size_words:2));
  Expect_test_helpers_core.require_does_raise (fun () ->
    Block.length ptrs (Header.handle ~refs:1));
  Expect_test_helpers_core.require_does_raise (fun () ->
    Block.length (fixed (struct_ [ i64; ptr ])) (Header.handle ~refs:1));
  [%expect
    {|
    ("Block.length: wrong kind"
      (kind     Ptr_only)
      (expected Bytes))
    ("Block.length: wrong kind"
      (kind     Free)
      (expected Ptr_only))
    ("Block.length: wrong kind"
      (kind     Handle)
      (expected Ptr_only))
    ("Block.length: wrong kind"
      (kind     Handle)
      (expected Inline_bitmap))
    |}]
;;
