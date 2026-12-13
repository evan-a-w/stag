open! Import

let%expect_test "block ABI: all tags and descriptor boundaries" =
  List.iter Header.Kind.all ~f:(fun kind ->
    let tags = List.map Header.Color.all ~f:(Header.low_byte ~kind) in
    print_s [%sexp (kind : Header.Kind.t), (tags : int list)]);
  let module Abi = Stag_runtime.Abi in
  printf
    "shifts: %d %d %d %d; inline words: %d\n"
    Abi.header_kind_shift
    Abi.header_upper_shift
    Abi.header_bitmap_shift
    Abi.header_size_shift
    Header.max_inline_words;
  printf
    "descriptor: ptrdata @%d bitmap @%d; capacity: %d bytes\n"
    Abi.desc_ptrdata_offset
    Abi.desc_bitmap_offset
    Abi.array_capacity_bytes;
  [%expect
    {|
    (Ptr_only (0 1 2))
    (Bytes (4 5 6))
    (Free (8 9 10))
    (Handle (12 13 14))
    (Inline_bitmap (16 17 18))
    (Desc_fixed (20 21 22))
    (Desc_array (24 25 26))
    shifts: 2 8 14 32; inline words: 50
    descriptor: ptrdata @4 bitmap @8; capacity: 8 bytes
    |}]
;;

let%expect_test "descriptor uint32 bounds, without allocating the payload" =
  let rt = Rt.create () in
  let bitmap = Bitmap.single 0 in
  let fixed size_words =
    Type_desc.Fixed.size_words
      (Rt.alloc_type_desc rt ~size_words ~ptr_bitmap:bitmap)
  in
  let array elem_bytes =
    Type_desc.Array.elem_bytes
      (Rt.alloc_array_desc rt ~elem_bytes ~elem_bitmap:bitmap)
  in
  let show f n =
    match Type_desc.catch (fun () -> Ok (f n)) with
    | Ok stored -> printf "%d -> %d\n" n stored
    | Error _ -> printf "%d rejected\n" n
  in
  let limit = 1 lsl 32 in
  List.iter [ limit - 1; limit; limit + 64; 0 ] ~f:(show fixed);
  List.iter [ limit - 8; limit; limit + 16; 9 ] ~f:(show array);
  Rt.destroy rt;
  [%expect
    {|
    4294967295 -> 4294967295
    4294967296 rejected
    4294967360 rejected
    0 rejected
    4294967288 -> 4294967288
    4294967296 rejected
    4294967312 rejected
    9 rejected
    |}]
;;

let hex t = sprintf "0x%016Lx" (Int64_u.to_int64 (Header.to_int64 t))

let show t =
  print_s
    [%message
      (hex t)
        ~_:(t : Header.t)
        ~kind:(Header.kind t : Header.Kind.t)
        ~size_words:(Header.size_words t : int)
        ~has_ptrs:(Header.has_ptrs t : bool)]
;;

let%expect_test "every fixed kind and colour" =
  let rt = Rt.create () in
  let td =
    Rt.alloc_type_desc
      rt
      ~size_words:70
      ~ptr_bitmap:(Bitmap.union (Bitmap.single 1) (Bitmap.single 65))
  in
  List.iter Header.Color.all ~f:(fun color ->
    show (Header.ptr_only ~size_words:3 color);
    show (Header.bytes ~length:13 color);
    show (Header.inline_bitmap ~size_words:4 ~bitmap:#0b1010L color));
  show (Header.free ~size_words:5);
  show (Header.handle ~refs:2);
  let hd = Header.desc_fixed ~desc:td Unmarked in
  print_s
    [%message
      ""
        ~_:(hd : Header.t)
        ~kind:(Header.kind hd : Header.Kind.t)
        ~size_words:(Header.size_words hd : int)
        ~has_ptrs:(Header.has_ptrs hd : bool)
        ~desc_eq:(Memory.Addr.equal (Header.desc_addr hd) td : bool)];
  Rt.destroy rt;
  [%expect
    {|
    (0x0000000000000300 (Ptr_only (size_words 3) (color Unmarked))
     (kind Ptr_only) (size_words 3) (has_ptrs true))
    (0x0000000000000d04 (Bytes (length 13) (color Unmarked)) (kind Bytes)
     (size_words 2) (has_ptrs false))
    (0x0000000000028410
     (Inline_bitmap (size_words 4) (bitmap (1 3)) (color Unmarked))
     (kind Inline_bitmap) (size_words 4) (has_ptrs true))
    (0x0000000000000301 (Ptr_only (size_words 3) (color Marked)) (kind Ptr_only)
     (size_words 3) (has_ptrs true))
    (0x0000000000000d05 (Bytes (length 13) (color Marked)) (kind Bytes)
     (size_words 2) (has_ptrs false))
    (0x0000000000028411
     (Inline_bitmap (size_words 4) (bitmap (1 3)) (color Marked))
     (kind Inline_bitmap) (size_words 4) (has_ptrs true))
    (0x0000000000000302 (Ptr_only (size_words 3) (color Immortal))
     (kind Ptr_only) (size_words 3) (has_ptrs true))
    (0x0000000000000d06 (Bytes (length 13) (color Immortal)) (kind Bytes)
     (size_words 2) (has_ptrs false))
    (0x0000000000028412
     (Inline_bitmap (size_words 4) (bitmap (1 3)) (color Immortal))
     (kind Inline_bitmap) (size_words 4) (has_ptrs true))
    (0x0000000500000008 (Free (size_words 5) (color Unmarked)) (kind Free)
     (size_words 5) (has_ptrs false))
    (0x000000030000010c (Handle (size_words 3) (color Unmarked)) (kind Handle)
     (size_words 3) (has_ptrs true))
    ((Desc_fixed (size_words 70) (ptrdata_words 66) (color Unmarked))
     (kind Desc_fixed) (size_words 70) (has_ptrs true) (desc_eq true))
    |}]
;;

let round_trip t =
  let back = Header.of_int64 (Header.to_int64 t) in
  if not (Header.equal t back) then print_endline "round trip changed it";
  show back
;;

let%expect_test "extremes" =
  List.iter
    [ (fun () -> Header.ptr_only ~size_words:0 Unmarked)
    ; (fun () -> Header.ptr_only ~size_words:Header.max_ptr_only_words Immortal)
    ; (fun () -> Header.bytes ~length:0 Unmarked)
    ; (fun () -> Header.bytes ~length:1 Unmarked)
    ; (fun () -> Header.bytes ~length:8 Unmarked)
    ; (fun () -> Header.bytes ~length:9 Unmarked)
    ; (fun () -> Header.bytes ~length:Header.max_length Immortal)
    ; (fun () -> Header.free ~size_words:0)
    ; (fun () -> Header.free ~size_words:Header.max_size_words)
    ; (fun () -> Header.handle ~refs:0)
    ; (fun () -> Header.handle ~refs:1)
    ; (fun () -> Header.handle ~refs:(Header.max_size_words - 1))
    ; (fun () -> Header.inline_bitmap ~size_words:0 ~bitmap:#0L Unmarked)
    ; (fun () ->
        Header.inline_bitmap
          ~size_words:50
          ~bitmap:(Int64_u.logor (Int64_u.shift_left #1L 49) #1L)
          Immortal)
    ]
    ~f:(fun make -> round_trip (make ()));
  [%expect
    {|
    (0x0000000000000000 (Ptr_only (size_words 0) (color Unmarked))
     (kind Ptr_only) (size_words 0) (has_ptrs false))
    (0xffffffffffffff02
     (Ptr_only (size_words 72057594037927935) (color Immortal)) (kind Ptr_only)
     (size_words 72057594037927935) (has_ptrs true))
    (0x0000000000000004 (Bytes (length 0) (color Unmarked)) (kind Bytes)
     (size_words 0) (has_ptrs false))
    (0x0000000000000104 (Bytes (length 1) (color Unmarked)) (kind Bytes)
     (size_words 1) (has_ptrs false))
    (0x0000000000000804 (Bytes (length 8) (color Unmarked)) (kind Bytes)
     (size_words 1) (has_ptrs false))
    (0x0000000000000904 (Bytes (length 9) (color Unmarked)) (kind Bytes)
     (size_words 2) (has_ptrs false))
    (0xffffffffffffff06 (Bytes (length 72057594037927935) (color Immortal))
     (kind Bytes) (size_words 9007199254740992) (has_ptrs false))
    (0x0000000000000008 (Free (size_words 0) (color Unmarked)) (kind Free)
     (size_words 0) (has_ptrs false))
    (0xffffffff00000008 (Free (size_words 4294967295) (color Unmarked))
     (kind Free) (size_words 4294967295) (has_ptrs false))
    (0x000000010000010c (Handle (size_words 1) (color Unmarked)) (kind Handle)
     (size_words 1) (has_ptrs false))
    (0x000000020000010c (Handle (size_words 2) (color Unmarked)) (kind Handle)
     (size_words 2) (has_ptrs true))
    (0xffffffff0000010c (Handle (size_words 4294967295) (color Unmarked))
     (kind Handle) (size_words 4294967295) (has_ptrs true))
    (0x0000000000000010
     (Inline_bitmap (size_words 0) (bitmap ()) (color Unmarked))
     (kind Inline_bitmap) (size_words 0) (has_ptrs false))
    (0x8000000000007212
     (Inline_bitmap (size_words 50) (bitmap (0 49)) (color Immortal))
     (kind Inline_bitmap) (size_words 50) (has_ptrs true))
    |}]
;;

let%expect_test "out of range" =
  List.iter
    [ (fun () -> Header.ptr_only ~size_words:(-1) Unmarked)
    ; (fun () ->
        Header.ptr_only ~size_words:(Header.max_ptr_only_words + 1) Unmarked)
    ; (fun () -> Header.bytes ~length:(-1) Unmarked)
    ; (fun () -> Header.bytes ~length:(Header.max_length + 1) Unmarked)
    ; (fun () -> Header.free ~size_words:(-1))
    ; (fun () -> Header.free ~size_words:(Header.max_size_words + 1))
    ; (fun () -> Header.handle ~refs:(-1))
    ; (fun () -> Header.handle ~refs:Header.max_size_words)
    ; (fun () -> Header.inline_bitmap ~size_words:(-1) ~bitmap:#0L Unmarked)
    ; (fun () -> Header.inline_bitmap ~size_words:51 ~bitmap:#0L Unmarked)
    ; (fun () -> Header.inline_bitmap ~size_words:2 ~bitmap:#4L Unmarked)
    ; (fun () -> Header.desc_fixed ~desc:(Memory.Addr.null ()) Unmarked)
    ; (fun () -> Header.desc_array ~desc:(Memory.Addr.null ()) Unmarked)
    ]
    ~f:(fun make ->
      match make () with
      | t -> show t
      | exception exn -> print_s [%sexp (exn : exn)]);
  [%expect
    {|
    (Header.ptr_only (size_words -1))
    (Header.ptr_only (size_words 72057594037927936))
    (Header.bytes (length -1))
    (Header.bytes (length 72057594037927936))
    (Header.free (size_words -1))
    (Header.free (size_words 4294967296))
    (Header.handle (refs -1))
    (Header.handle (refs 4294967295))
    ("Header.inline_bitmap: size_words" (size_words -1))
    ("Header.inline_bitmap: size_words" (size_words 51))
    ("Header.inline_bitmap: bits beyond size_words" (size_words 2) (bitmap 4))
    (Header.desc_fixed "invalid descriptor address")
    (Header.desc_array "invalid descriptor address")
    |}]
;;

let%expect_test "length and desc_array block_size_words" =
  let rt = Rt.create () in
  let length t =
    print_s
      [%sexp (Or_error.try_with (fun () -> Header.length t) : int Or_error.t)]
  in
  length (Header.bytes ~length:13 Marked);
  length (Header.bytes ~length:0 Unmarked);
  length (Header.ptr_only ~size_words:2 Unmarked);
  length (Header.free ~size_words:2);
  let ad =
    Rt.alloc_array_desc
      rt
      ~elem_bytes:24
      ~elem_bitmap:(Bitmap.union (Bitmap.single 0) (Bitmap.single 2))
  in
  let arr = Rt.gc_alloc_array rt ~desc:ad ~capacity:4 in
  let ha = Header.load arr in
  print_s
    [%message
      ""
        ~header:(ha : Header.t)
        ~size_words_err:
          (Or_error.try_with (fun () -> Header.size_words ha) : int Or_error.t)
        ~block_size_words:(Header.block_size_words arr ha : int)];
  Rt.destroy rt;
  [%expect
    {|
    (Ok 13)
    (Ok 0)
    (Error ("Header.length: not Bytes" (kind Ptr_only)))
    (Error ("Header.length: not Bytes" (kind Free)))
    ((header
      (Desc_array (elem_bytes 24) (elem_ptrdata_words 3) (color Unmarked)))
     (size_words_err
      (Error "Header.size_words: Desc_array requires Header.block_size_words"))
     (block_size_words 13))
    |}]
;;

let%expect_test "unknown kind and colour" =
  let try_ name f =
    print_s [%message name ~_:(Or_error.try_with f : Sexp.t Or_error.t)]
  in
  (* Kind 7 (unknown). *)
  let t = Header.of_int64 #0x1cL in
  try_ "kind" (fun () -> [%sexp (Header.kind t : Header.Kind.t)]);
  try_ "color" (fun () -> [%sexp (Header.color t : Header.Color.t)]);
  (* Colour 3, of a [Ptr_only] header. *)
  let t = Header.of_int64 #0x0000000000000203L in
  try_ "kind" (fun () -> [%sexp (Header.kind t : Header.Kind.t)]);
  try_ "color" (fun () -> [%sexp (Header.color t : Header.Color.t)]);
  try_ "with_color" (fun () -> [%sexp (Header.with_color t Marked : Header.t)]);
  [%expect
    {|
    (kind (Error ("Header: unknown kind" (kind 7))))
    (color (Ok Unmarked))
    (kind (Ok Ptr_only))
    (color (Error ("Header: unknown colour" (color 3))))
    (with_color (Ok (Ptr_only (size_words 2) (color Marked))))
    |}]
;;

let%expect_test "with_color keeps the rest" =
  List.iter
    [ (fun () -> Header.ptr_only ~size_words:Header.max_ptr_only_words Unmarked)
    ; (fun () -> Header.bytes ~length:Header.max_length Unmarked)
    ; (fun () -> Header.free ~size_words:Header.max_size_words)
    ; (fun () ->
        Header.inline_bitmap
          ~size_words:50
          ~bitmap:#0x3_ffff_ffff_ffffL
          Unmarked)
    ]
    ~f:(fun make ->
      let t = make () in
      List.iter Header.Color.all ~f:(fun color ->
        let recolored = Header.with_color t color in
        print_s
          [%message
            (hex recolored)
              ~back:
                (Header.equal t (Header.with_color recolored Unmarked) : bool)]));
  [%expect
    {|
    (0xffffffffffffff00 (back true))
    (0xffffffffffffff01 (back true))
    (0xffffffffffffff02 (back true))
    (0xffffffffffffff04 (back true))
    (0xffffffffffffff05 (back true))
    (0xffffffffffffff06 (back true))
    (0xffffffff00000008 (back true))
    (0xffffffff00000009 (back true))
    (0xffffffff0000000a (back true))
    (0xfffffffffffff210 (back true))
    (0xfffffffffffff211 (back true))
    (0xfffffffffffff212 (back true))
    |}]
;;

let%expect_test "load and store at addr - 8" =
  let chunk = Memory.Chunk.create ~bytes:32 ~align:8 in
  let obj = Memory.Addr.add (Memory.Chunk.base chunk) 8 in
  Header.store obj (Header.inline_bitmap ~size_words:2 ~bitmap:#2L Unmarked);
  Memory.store_64 obj #42L;
  show (Header.load obj);
  print_s
    [%message
      ""
        ~word_0:
          (hex (Header.of_int64 (Memory.load_64 (Memory.Chunk.base chunk))))
        ~word_1:(Int64_u.to_int64 (Memory.load_64 obj) : int64)];
  Header.store obj (Header.with_color (Header.load obj) Marked);
  show (Header.load obj);
  Memory.Chunk.destroy chunk;
  [%expect
    {|
    (0x0000000000008210
     (Inline_bitmap (size_words 2) (bitmap (1)) (color Unmarked))
     (kind Inline_bitmap) (size_words 2) (has_ptrs true))
    ((word_0 0x0000000000008210) (word_1 42))
    (0x0000000000008211
     (Inline_bitmap (size_words 2) (bitmap (1)) (color Marked))
     (kind Inline_bitmap) (size_words 2) (has_ptrs true))
    |}]
;;
