open! Import
open Layout_helpers

let%expect_test "extent errors are reported before allocating bitmaps" =
  let check name shape =
    match Layout.of_shape shape with
    | Ok t -> printf "%s: %d bytes\n" name (Layout.bytes t)
    | Error _ -> printf "%s: rejected\n" name
  in
  let max = Int.max_value in
  let huge = array i8 ~length:max in
  check "largest byte array" huge;
  check "zero stride" (array unit ~length:max);
  check "last aligned" (array i64 ~length:(max / 8));
  check "first oversized" (array i64 ~length:((max / 8) + 1));
  check "wrap to zero" (array i64 ~length:(1 lsl 60));
  check "nested" (array (array i64 ~length:(1 lsl 30)) ~length:(1 lsl 30));
  check "struct sum" (struct_ [ huge; i8 ]);
  check "field alignment" (struct_ [ huge; i64 ]);
  check "final padding" (struct_ [ i64; array i8 ~length:(max - 8) ]);
  check "union tag" (union [ unit; huge ]);
  check "mixed" (array (struct_ [ ptr; i64 ]) ~length:(1 lsl 59));
  let words = Header.max_size_words in
  check "bitmap repeat" (array ptr ~length:(words + 1));
  check "bitmap shift" (struct_ [ array i64 ~length:words; ptr ]);
  check "last field" (struct_ [ array i64 ~length:(words - 1); ptr; ptr ]);
  check "outer repetition" (array (array ptr ~length:words) ~length:2);
  check "outer size" (array (array ptr ~length:words) ~length:max);
  check
    "last representable field"
    (struct_ [ array i64 ~length:(words - 1); ptr ]);
  check "union occupied words" (c_union [ unit; array i64 ~length:words ]);
  check "conflicting repr C union" (c_union [ array i64 ~length:words; ptr ]);
  check "niche scalar span" (union [ array i64 ~length:words; ptr ]);
  check "trailing scalar span" (union [ ptr; array i64 ~length:words ]);
  printf
    "all pointers: %b\n"
    (Layout.is_ptr_only (layout (array ptr ~length:words)));
  [%expect
    {|
    largest byte array: 4611686018427387903 bytes
    zero stride: 0 bytes
    last aligned: 4611686018427387896 bytes
    first oversized: rejected
    wrap to zero: rejected
    nested: rejected
    struct sum: rejected
    field alignment: rejected
    final padding: rejected
    union tag: rejected
    mixed: rejected
    bitmap repeat: rejected
    bitmap shift: rejected
    last field: rejected
    outer repetition: rejected
    outer size: rejected
    last representable field: 34359738360 bytes
    union occupied words: 34359738368 bytes
    conflicting repr C union: rejected
    niche scalar span: 34359738368 bytes
    trailing scalar span: 34359738368 bytes
    all pointers: true
    |}]
;;

let%expect_test "run-based union placement and bitmap materialisation" =
  let a = array (struct_ [ i64; ptr ]) ~length:33 in
  let b = array (struct_ [ ptr; i64 ]) ~length:33 in
  let t = layout (union [ a; b; array i8 ~length:9 ]) in
  List.iter [ 0; 1; 2 ] ~f:(fun i ->
    printf "case %d: %d\n" i (Layout.place t [ Case i ]).offset);
  let bits = Layout.ptr_bitmap t in
  printf "extent: %d\n" (Bitmap.ptrdata_words bits);
  print_endline
    (Sexp.to_string [%sexp (Bitmap.to_word_indices bits : int list)]);
  [%expect
    {|
    case 0: 8
    case 1: 16
    case 2: 1
    extent: 67
    (2 4 6 8 10 12 14 16 18 20 22 24 26 28 30 32 34 36 38 40 42 44 46 48 50 52 54 56 58 60 62 64 66)
    |}]
;;

let%expect_test "symbolic bitmap boundaries and candidate-local overflow" =
  let n = Header.max_size_words in
  let max_shape = array ptr ~length:n in
  let (niche, same, rejected, count), costs =
    Stag_runtime.Import.Work.Private.measure (fun () ->
      let option = layout (option max_shape) in
      let niche =
        match Layout.discriminant option with
        | Some (Niche _) -> Layout.bytes option
        | _ -> -1
      in
      let shape = struct_ [ array i64 ~length:(n - 1); ptr ] in
      let last = layout shape in
      let bits = Layout.ptr_bitmap last in
      let count = List.length (Bitmap.to_word_indices bits) in
      let same =
        Bitmap.equal bits (Bitmap.single (n - 1))
        && Bitmap.hash bits = Bitmap.hash (Bitmap.single (n - 1))
        && Layout.compare last (layout shape) = 0
        && Layout.hash last = Layout.hash (layout shape)
      in
      ignore (Layout.sexp_of_t option : Sexp.t);
      ignore (Layout.sexp_of_t last : Sexp.t);
      let rejected =
        Or_error.is_error
          (Or_error.try_with (fun () -> Block.max_array_capacity last))
      in
      niche, same, rejected, count)
  in
  printf
    "bytes=%d equal=%b invalid stride rejected=%b pointer count=%d bounded \
     allocation=%b\n"
    niche
    same
    rejected
    count
    (Map.find_exn costs "allocated_words" < 100_000);
  [%expect
    {| bytes=34359738360 equal=true invalid stride rejected=true pointer count=1 bounded allocation=true |}]
;;

let%expect_test "periodic search: a long match followed by a disagreement" =
  let test length =
    let prefix = array (struct_ [ ptr; i64 ]) ~length in
    let used = struct_ [ prefix; i64 ] in
    let candidate = struct_ [ prefix; ptr; ptr ] in
    let t, costs =
      Stag_runtime.Import.Work.Private.measure (fun () ->
        layout (union [ used; candidate ]))
    in
    let offset =
      Int.max
        (Layout.place t [ Case 0 ]).offset
        (Layout.place t [ Case 1 ]).offset
    in
    printf
      "length=%d correct offset=%b bounded comparisons=%b\n"
      length
      (offset = ((2 * length) + 1) * 8)
      (Map.find_exn costs "runtime.bitmap" < 100)
  in
  test 100;
  test 1_000_000;
  [%expect
    {|
    length=100 correct offset=true bounded comparisons=true
    length=1000000 correct offset=true bounded comparisons=true
    |}]
;;

let%expect_test "periodic placement of two-word and unaligned scalar cases" =
  let test length =
    let alternating = array (struct_ [ ptr; i64 ]) ~length in
    let check candidate =
      let t, costs =
        Stag_runtime.Import.Work.Private.measure (fun () ->
          layout (union [ alternating; candidate ]))
      in
      (Layout.place t [ Case 1 ]).offset = ((length * 2) - 1) * 8
      && Map.find_exn costs "runtime.bitmap" < 100
    in
    printf
      "length=%d two words=%b nine bytes=%b\n"
      length
      (check (array i64 ~length:2))
      (check (array i8 ~length:9))
  in
  test 100;
  test 1_000_000;
  [%expect
    {|
    length=100 two words=true nine bytes=true
    length=1000000 two words=true nine bytes=true
    |}]
;;

let%expect_test "comparison and hashing preserve nested periodic structure" =
  let test length =
    let inner = array (struct_ [ ptr; i64 ]) ~length in
    let shape = array (struct_ [ inner; i64 ]) ~length:2 in
    let build () = Layout.ptr_bitmap (layout shape) in
    let a = build ()
    and b = build () in
    let check a b =
      let same, costs =
        Stag_runtime.Import.Work.Private.measure (fun () ->
          Bitmap.equal a b && Bitmap.hash a = Bitmap.hash b)
      in
      same
      && Map.find_exn costs "runtime.bitmap" < 100
      && Map.find_exn costs "allocated_words" < 100_000
    in
    printf
      "length=%d nested=%b union=%b\n"
      length
      (check a b)
      (check (Bitmap.union a (Bitmap.single 0)) b)
  in
  test 100;
  test 1_000_000;
  [%expect
    {|
    length=100 nested=true union=true
    length=1000000 nested=true union=true
    |}]
;;

let%expect_test "a long opposing period still skips contiguous mismatches" =
  let test length =
    let used = array ptr ~length in
    let candidate = array (struct_ [ i64; ptr; array i64 ~length ]) ~length:2 in
    let t, costs =
      Stag_runtime.Import.Work.Private.measure (fun () ->
        layout (union [ used; candidate ]))
    in
    printf
      "length=%d correct offset=%b bounded work=%b\n"
      length
      ((Layout.place t [ Case 1 ]).offset = length * 8)
      (Map.find_exn costs "runtime.bitmap" < 100)
  in
  test 100;
  test 1_000_000;
  [%expect
    {|
    length=100 correct offset=true bounded work=true
    length=1000000 correct offset=true bounded work=true
    |}]
;;

let%expect_test "nested repetitions preserve inner conflict intervals" =
  let test length =
    let inner = array (struct_ [ ptr; i64 ]) ~length in
    let used = array (struct_ [ inner; i64 ]) ~length:2 in
    let t, costs =
      Stag_runtime.Import.Work.Private.measure (fun () ->
        layout (union [ used; array i64 ~length:2 ]))
    in
    printf
      "length=%d first word=%d bounded work=%b\n"
      length
      ((Layout.place t [ Case 1 ]).offset / 8)
      (Map.find_exn costs "runtime.bitmap" < 100)
  in
  test 100;
  test 1_000_000;
  [%expect
    {|
    length=100 first word=199 bounded work=true
    length=1000000 first word=1999999 bounded work=true
    |}]
;;

let%expect_test "composing inner conflict windows across enclosing cycles" =
  let test n m =
    let inner = array (struct_ [ ptr; i64 ]) ~length:n in
    let used = array (struct_ [ inner; ptr ]) ~length:m in
    let t, costs =
      Stag_runtime.Import.Work.Private.measure (fun () ->
        layout (union [ used; array i64 ~length:2 ]))
    in
    printf
      "n=%d m=%d relative first word=%d bounded work=%b bounded allocation=%b\n"
      n
      m
      ((Layout.place t [ Case 1 ]).offset / 8)
      (Map.find_exn costs "runtime.bitmap" < 200
       && Map.find_exn costs "runtime.bitmap.witness" < 200)
      (Map.find_exn costs "allocated_words" < 100_000)
  in
  test 4 100;
  test 4 1_000_000;
  test 1_000_000 100;
  [%expect
    {|
    n=4 m=100 relative first word=900 bounded work=true bounded allocation=true
    n=4 m=1000000 relative first word=9000000 bounded work=true bounded allocation=true
    n=1000000 m=100 relative first word=200000100 bounded work=true bounded allocation=true
    |}]
;;

let%expect_test "placement across adjacent stride-two and stride-four regions" =
  let fit n =
    let module O = Bitmap.Occupancy in
    let bitmap shape = Layout.ptr_bitmap (layout shape) in
    let used =
      bitmap
        (struct_
           [ array (struct_ [ ptr; i64 ]) ~length:(2 * n)
           ; array (struct_ [ i64; ptr; i64; ptr ]) ~length:n
           ])
    in
    let bits = bitmap (array (struct_ [ ptr; i64; ptr; i64 ]) ~length:n) in
    let occupied =
      match
        O.place
          O.empty
          ~first:0
          ~stop:(8 * n)
          ~bits:used
          ~aligned:true
          ~search:O.Search.empty
      with
      | Ok used -> used
      | Error _ -> assert false
    in
    let rec loop search first =
      match
        O.place
          occupied
          ~first
          ~stop:(first + (4 * n))
          ~bits
          ~aligned:true
          ~search
      with
      | Ok _ -> first
      | Error (next, search) -> loop search next
    in
    loop O.Search.empty 1
  in
  let dense n =
    let used =
      Array.init (8 * n) ~f:(fun i ->
        if i < 4 * n then i % 2 = 0 else i % 2 = 1)
    in
    let rec fits i j =
      i + j >= 8 * n
      || j >= 4 * n
      || (Bool.equal used.(i + j) (j % 2 = 0) && fits i (j + 1))
    in
    let rec loop i = if fits i 0 then i else loop (i + 1) in
    loop 1
  in
  printf
    "dense first fits agree=%b\n"
    (List.for_all (List.range 1 65) ~f:(fun n -> fit n = dense n));
  List.iter [ 100; 1_000_000 ] ~f:(fun n ->
    let first, costs =
      Stag_runtime.Import.Work.Private.measure (fun () -> fit n)
    in
    printf
      "n=%d first=%d bounded work=%b\n"
      n
      first
      (Map.find_exn costs "runtime.bitmap" < 500
       && Map.find_exn costs "runtime.bitmap.witness" < 500
       && Map.find_exn costs "allocated_words" < 100_000));
  [%expect
    {|
    dense first fits agree=true
    n=100 first=401 bounded work=true
    n=1000000 first=4000001 bounded work=true
    |}]
;;

let%expect_test "placement against overlapping repeat scales independently of \
                 count"
  =
  let module O = Bitmap.Occupancy in
  let pattern = Bitmap.of_words [| 0b1001L |] in
  let candidate =
    Layout.ptr_bitmap (layout (array (struct_ [ ptr; i64; i64 ]) ~length:100))
  in
  let cand_len = 300 in
  let fit n =
    let used = Bitmap.repeat pattern ~stride_words:2 ~count:n in
    let occupied =
      match
        O.place
          O.empty
          ~first:0
          ~stop:(Bitmap.ptrdata_words used)
          ~bits:used
          ~aligned:true
          ~search:O.Search.empty
      with
      | Ok used -> used
      | Error _ -> assert false
    in
    let rec loop search first =
      match
        O.place
          occupied
          ~first
          ~stop:(first + cand_len)
          ~bits:candidate
          ~aligned:true
          ~search
      with
      | Ok _ -> first
      | Error (next, search) -> loop search next
    in
    loop O.Search.empty 0
  in
  let dense n =
    let occ_len = (2 * n) + 2 in
    let used = Array.create ~len:occ_len false in
    for m = 0 to n - 1 do
      used.(2 * m) <- true;
      used.((2 * m) + 3) <- true
    done;
    let rec fits i j =
      i + j >= occ_len
      || j >= cand_len
      || (Bool.equal used.(i + j) (j % 3 = 0) && fits i (j + 1))
    in
    let rec loop i = if fits i 0 then i else loop (i + 1) in
    loop 0
  in
  printf
    "dense first fits agree=%b\n"
    (List.for_all (List.range 1 65) ~f:(fun n -> fit n = dense n));
  let cost costs key = Option.value (Map.find costs key) ~default:0 in
  List.iter [ 100; 1_000_000 ] ~f:(fun n ->
    let first, costs =
      Stag_runtime.Import.Work.Private.measure (fun () -> fit n)
    in
    printf
      "n=%d first=%d bounded work=%b\n"
      n
      first
      (cost costs "runtime.bitmap" < 500
       && cost costs "runtime.bitmap.witness" < 500
       && cost costs "allocated_words" < 100_000));
  [%expect
    {|
    dense first fits agree=true
    n=100 first=201 bounded work=true
    n=1000000 first=2000001 bounded work=true
    |}]
;;

let%expect_test "scalars and pointers" =
  List.iter [ i8; i16; i32; i64; f32; f64; code; ptr ] ~f:show;
  [%expect
    {|
    1 bytes (align 1), ptrdata 0, ptrs (), no niche
      .  I8 @0
    2 bytes (align 2), ptrdata 0, ptrs (), no niche
      .  I16 @0
    4 bytes (align 4), ptrdata 0, ptrs (), no niche
      .  I32 @0
    8 bytes (align 8), ptrdata 0, ptrs (), no niche
      .  I64 @0
    4 bytes (align 4), ptrdata 0, ptrs (), no niche
      .  F32 @0
    8 bytes (align 8), ptrdata 0, ptrs (), no niche
      .  F64 @0
    8 bytes (align 8), ptrdata 0, ptrs (), niche Code @0 from 0 (4096)
      .  Code @0
    8 bytes (align 8), ptrdata 8, ptrs (0), niche ptr @0 from 0 (4096)
      .  ptr @0
    |}]
;;

let%expect_test "point, meta, node: interleaved declaration order, everything \
                 addressable"
  =
  let point = struct_ [ i64; i64 ] in
  let meta = struct_ [ i64; ptr ] in
  let node = struct_ [ i64; point; meta; ptr ] in
  show node;
  List.iter
    [ [ Layout.Path.Step.Field 1 ]
    ; [ Field 2 ]
    ; [ Field 2; Field 0 ]
    ; [ Field 2; Field 1 ]
    ; [ Field 3 ]
    ; []
    ]
    ~f:(fun path ->
      printf
        "%s address offset: %d\n"
        (path_to_string path)
        (Layout.address_offset (layout node) path));
  [%expect
    {|
    48 bytes (align 8), ptrdata 48, ptrs (4 5), niche ptr @32 from 0 (4096)
      .0    I64 @0
      .1.0  I64 @8
      .1.1  I64 @16
      .2.0  I64 @24
      .2.1  ptr @32
      .3    ptr @40
    .1 address offset: 8
    .2 address offset: 24
    .2.0 address offset: 24
    .2.1 address offset: 32
    .3 address offset: 40
    . address offset: 0
    |}]
;;

let%expect_test "Default and repr C both keep declaration order" =
  let fields = [ i8; i64; i8; i16; i32; i8 ] in
  show (struct_ fields);
  show (c_struct fields);
  [%expect
    {|
    32 bytes (align 8), ptrdata 0, ptrs (), no niche
      .0  I8 @0
      .1  I64 @8
      .2  I8 @16
      .3  I16 @18
      .4  I32 @20
      .5  I8 @24
    32 bytes (align 8), ptrdata 0, ptrs (), no niche
      .0  I8 @0
      .1  I64 @8
      .2  I8 @16
      .3  I16 @18
      .4  I32 @20
      .5  I8 @24
    |}]
;;

let%expect_test "repr C uses a single payload base, including empty and short \
                 cases"
  =
  let mixed = c_struct [ i8; ptr ] in
  let short = c_struct [ i32 ] in
  let conflict = c_struct [ i64; i8 ] in
  let offsets cases =
    match Layout.of_shape (c_union cases) with
    | Error e -> print_s (Error.sexp_of_t e)
    | Ok t ->
      let offsets =
        List.mapi cases ~f:(fun i _ -> (Layout.place t [ Case i ]).offset)
      in
      let ptrs = Bitmap.to_word_indices (Layout.ptr_bitmap t) in
      print_s [%message (offsets : int list) (ptrs : int list)]
  in
  offsets [ i8; i32; unit ];
  offsets [ ptr; array ptr ~length:2; unit ];
  offsets [ mixed; short; unit; c_struct [ i64; ptr; i8 ] ];
  offsets [ short; mixed; conflict ];
  offsets [ conflict; short; mixed ];
  let t = layout (union [ mixed; conflict ]) in
  printf
    "default separates payloads: %b\n"
    ((Layout.place t [ Case 0 ]).offset <> (Layout.place t [ Case 1 ]).offset);
  [%expect
    {|
    ((offsets (4 4 4)) (ptrs ()))
    ((offsets (8 8 8)) (ptrs (1 2)))
    ((offsets (8 8 8 8)) (ptrs (2)))
    (Layout.of_shape "repr C union has conflicting pointer and scalar fields")
    (Layout.of_shape "repr C union has conflicting pointer and scalar fields")
    default separates payloads: true
    |}]
;;

let%expect_test "repr C with pointers is legal in structs and compatible unions"
  =
  show (c_struct [ i64; ptr ]);
  show (c_struct [ i8; ptr; i32; option ptr ]);
  show (c_union [ i64; ptr ]);
  show (c_union [ ptr; ptr ]);
  show (c_union [ struct_ [ ptr; i64 ]; struct_ [ ptr; i32 ] ]);
  show (c_union [ i8; i32 ]);
  show (c_union []);
  [%expect
    {|
    16 bytes (align 8), ptrdata 16, ptrs (1), niche ptr @8 from 0 (4096)
      .0  I64 @0
      .1  ptr @8
    32 bytes (align 8), ptrdata 32, ptrs (1 3), niche ptr @8 from 0 (4096)
      .0    I8 @0
      .1    ptr @8
      .2    I32 @16
      .3    niche ptr @24: |1 untagged, |0..|0 from 0
      .3|1  ptr @24
    (Layout.of_shape "repr C union has conflicting pointer and scalar fields")
    16 bytes (align 8), ptrdata 16, ptrs (1), niche I32 @0 from 2 (4294967294)
      .   tag I32 @0
      |0  ptr @8
      |1  ptr @8
    24 bytes (align 8), ptrdata 16, ptrs (1), niche I32 @0 from 2 (4294967294)
      .     tag I32 @0
      |0.0  ptr @8
      |0.1  I64 @16
      |1.0  ptr @8
      |1.1  I32 @16
    8 bytes (align 4), ptrdata 0, ptrs (), niche I32 @0 from 2 (4294967294)
      .   tag I32 @0
      |0  I8 @4
      |1  I32 @4
    (Layout.of_shape "repr C union with no cases")
    |}]
;;

let%expect_test "invalid shapes" =
  show (scalar I8 ~valid:(0, 256));
  show (scalar I8 ~valid:(5, 4));
  show (scalar I16 ~valid:(-1, 4));
  show (scalar Code ~valid:(4096, 5000));
  show (array i8 ~length:(-1));
  [%expect
    {|
    (Layout.of_shape ("invalid range" (scalar I8) (min 0) (max 256)))
    (Layout.of_shape ("invalid range" (scalar I8) (min 5) (max 4)))
    (Layout.of_shape ("invalid range" (scalar I16) (min -1) (max 4)))
    (Layout.of_shape "a valid range on Code")
    (Layout.of_shape ("negative array length" (length -1)))
    |}]
;;

let%expect_test "arrays of mixed elements" =
  let elt = struct_ [ i32; ptr; i8 ] in
  let shape = struct_ [ i8; array elt ~length:3; ptr ] in
  show shape;
  let layout = layout shape in
  print_s
    [%sexp
      (Layout.element (Layout.place layout [ Field 1 ]).layout
       |> Option.map ~f:(fun (e : Layout.Element.t) -> e.stride)
       : int option)];
  printf
    "element offset: %d, element's i32 offset: %d\n"
    (Layout.address_offset layout [ Field 1; Index 1 ])
    (Layout.address_offset layout [ Field 1; Index 1; Field 0 ]);
  show (array i64 ~length:0);
  show (array bool ~length:2);
  [%expect
    {|
    88 bytes (align 8), ptrdata 88, ptrs (2 5 8 10), niche ptr @16 from 0 (4096)
      .0       I8 @0
      .1[0].0  I32 @8
      .1[0].1  ptr @16
      .1[0].2  I8 @24
      .1[1].0  I32 @32
      .1[1].1  ptr @40
      .1[1].2  I8 @48
      .1[2].0  I32 @56
      .1[2].1  ptr @64
      .1[2].2  I8 @72
      .2       ptr @80
    (24)
    element offset: 32, element's i32 offset: 32
    0 bytes (align 8), ptrdata 0, ptrs (), no niche
    2 bytes (align 1), ptrdata 0, ptrs (), niche I8 @0 from 2 (254)
      [0]  tag I8 @0
      [1]  tag I8 @1
    |}]
;;

let%expect_test "option[ptr]: null is None; option[bool] nested" =
  show (option ptr);
  show (option code);
  show bool;
  show (option bool);
  show (option (option bool));
  [%expect
    {|
    8 bytes (align 8), ptrdata 8, ptrs (0), niche ptr @0 from 1 (4095)
      .   niche ptr @0: |1 untagged, |0..|0 from 0
      |1  ptr @0
    8 bytes (align 8), ptrdata 0, ptrs (), niche Code @0 from 1 (4095)
      .   niche Code @0: |1 untagged, |0..|0 from 0
      |1  Code @0
    1 bytes (align 1), ptrdata 0, ptrs (), niche I8 @0 from 2 (254)
      .  tag I8 @0
    1 bytes (align 1), ptrdata 0, ptrs (), niche I8 @0 from 3 (253)
      .   niche I8 @0: |1 untagged, |0..|0 from 2
      |1  tag I8 @0
    1 bytes (align 1), ptrdata 0, ptrs (), niche I8 @0 from 4 (252)
      .     niche I8 @0: |1 untagged, |0..|0 from 3
      |1    niche I8 @0: |1 untagged, |0..|0 from 2
      |1|1  tag I8 @0
    |}]
;;

let%expect_test "Option (a) fixed-bitmap unions: Either(int*string, \
                 string*int) and friends"
  =
  (* Either(int * ptr, ptr * int): niche in case 1's ptr @0, case 0 shares word
     1's i64! *)
  show (union [ struct_ [ i64; ptr ]; struct_ [ ptr; i64 ] ]);
  (* Nothing | Just of ptr * int *)
  show (union [ unit; struct_ [ ptr; i64 ] ]);
  (* Union with scalar and ptr cases *)
  show (union [ i64; ptr ]);
  (* Tagged beats niche-filling when niche forces larger size *)
  show (union [ struct_ [ i64; bool ]; struct_ [ i64; i64 ] ]);
  (* Untagged in middle of cases *)
  show (union [ unit; struct_ [ ptr; i32 ]; unit; unit ]);
  [%expect
    {|
    24 bytes (align 8), ptrdata 24, ptrs (0 2), niche ptr @0 from 1 (4095)
      .     niche ptr @0: |1 untagged, |0..|0 from 0
      |0.0  I64 @8
      |0.1  ptr @16
      |1.0  ptr @0
      |1.1  I64 @8
    16 bytes (align 8), ptrdata 8, ptrs (0), niche ptr @0 from 1 (4095)
      .     niche ptr @0: |1 untagged, |0..|0 from 0
      |1.0  ptr @0
      |1.1  I64 @8
    16 bytes (align 8), ptrdata 8, ptrs (0), niche ptr @0 from 1 (4095)
      .   niche ptr @0: |1 untagged, |0..|0 from 0
      |0  I64 @8
      |1  ptr @0
    24 bytes (align 8), ptrdata 0, ptrs (), niche I8 @0 from 2 (254)
      .     tag I8 @0
      |0.0  I64 @8
      |0.1  tag I8 @16
      |1.0  I64 @8
      |1.1  I64 @16
    16 bytes (align 8), ptrdata 8, ptrs (0), niche ptr @0 from 4 (4092)
      .     niche ptr @0: |1 untagged, |0..|3 from 0
      |1.0  ptr @0
      |1.1  I32 @8
    |}]
;;

let%expect_test "uninhabited and single case" =
  show (union []);
  show (option (union []));
  show (struct_ [ i64; union [] ]);
  show (union [ struct_ [ i64; ptr ] ]);
  show (option (union [ bool ]));
  [%expect
    {|
    0 bytes (align 1), ptrdata 0, ptrs (), no niche
      .  uninhabited
    0 bytes (align 1), ptrdata 0, ptrs (), no niche
      .   single |0
      |1  uninhabited
    8 bytes (align 8), ptrdata 0, ptrs (), no niche
      .0  I64 @0
      .1  uninhabited
    16 bytes (align 8), ptrdata 16, ptrs (1), niche ptr @8 from 0 (4096)
      .     single |0
      |0.0  I64 @0
      |0.1  ptr @8
    1 bytes (align 1), ptrdata 0, ptrs (), niche I8 @0 from 3 (253)
      .     niche I8 @0: |1 untagged, |0..|0 from 2
      |1    single |0
      |1|0  tag I8 @0
    |}]
;;

let%expect_test "write_plan" =
  let plans shape path =
    let t = layout shape in
    let count =
      match shape with
      | Shape.Union { cases; _ } -> List.length cases
      | _ -> assert false
    in
    for case = 0 to count - 1 do
      match Layout.write_plan t path ~case with
      | plan -> print_s [%message "" (case : int) (plan : Layout.Write_plan.t)]
      | exception exn -> print_s [%message "" (case : int) (exn : exn)]
    done
  in
  plans (option ptr) [];
  plans (union [ struct_ [ i64; ptr ]; struct_ [ ptr; i64 ] ]) [];
  plans (union [ i8; i64 ]) [];
  plans (union [ union []; i64 ]) [];
  (* At a path: shifted by the union's byte offset. *)
  let l = layout (struct_ [ ptr; i8; option ptr ]) in
  print_s
    [%sexp (Layout.write_plan l [ Field 2 ] ~case:0 : Layout.Write_plan.t)];
  [%expect
    {|
    ((case 0) (plan ((ptr_offsets (0)) (discriminant (((Ptr (offset 0)) 0))))))
    ((case 1) (plan ((ptr_offsets (0)) (discriminant ()))))
    ((case 0)
     (plan ((ptr_offsets (0 16)) (discriminant (((Ptr (offset 0)) 0))))))
    ((case 1) (plan ((ptr_offsets (0 16)) (discriminant ()))))
    ((case 0)
     (plan
      ((ptr_offsets ()) (discriminant (((Scalar (offset 0) (scalar I8)) 0))))))
    ((case 1)
     (plan
      ((ptr_offsets ()) (discriminant (((Scalar (offset 0) (scalar I8)) 1))))))
    ((case 0)
     (exn
      (Layout.write_plan "a case that is never stored" (path ()) (case 0)
       (t
        ((bytes 8) (align 8) (ptr_bitmap ()) (inhabited true)
         (desc
          (Union
           (cases
            (((offset 0)
              (layout
               ((bytes 0) (align 1) (ptr_bitmap ()) (inhabited false)
                (desc (Union (cases ()) (discriminant Uninhabited))))))
             ((offset 0)
              (layout
               ((bytes 8) (align 8) (ptr_bitmap ()) (inhabited true)
                (desc (Scalar I64)))))))
           (discriminant (Single (case 1))))))))))
    ((case 1) (plan ((ptr_offsets ()) (discriminant ()))))
    ((ptr_offsets (16)) (discriminant (((Ptr (offset 16)) 0))))
    |}]
;;

let%expect_test "transmutable compares bytes, align, ptrdata, and ptr_bitmap" =
  let cases =
    [ "option[ptr] vs ptr", option ptr, ptr
    ; "tagged union vs struct of its size", option i64, struct_ [ i64; i64 ]
    ; ( "i64 * ptr vs ptr * i64 (different bitmaps!)"
      , struct_ [ i64; ptr ]
      , struct_ [ ptr; i64 ] )
    ; ( "i8 * i64 vs i64 * i8 (same size/align, no ptrs)"
      , struct_ [ i8; i64 ]
      , struct_ [ i64; i8 ] )
    ; "inline array vs struct", array i32 ~length:2, struct_ [ i32; i32 ]
    ; "array of ptrs vs struct", array ptr ~length:2, struct_ [ ptr; ptr ]
    ; "same bytes, different alignment", array i8 ~length:8, i64
    ; "i64 vs ptr", i64, ptr
    ; "zero-sized", unit, struct_ [ unit; array i8 ~length:0 ]
    ; ( "zero-sized, different alignment"
      , unit
      , struct_ [ unit; array i64 ~length:0 ] )
    ; "unit vs uninhabited", unit, union []
    ; "i64 vs struct with uninhabited field", i64, struct_ [ i64; union [] ]
    ]
  in
  List.iter cases ~f:(fun (name, a, b) ->
    printf "%s: %b\n" name (Layout.transmutable (layout a) (layout b)));
  [%expect
    {|
    option[ptr] vs ptr: true
    tagged union vs struct of its size: true
    i64 * ptr vs ptr * i64 (different bitmaps!): false
    i8 * i64 vs i64 * i8 (same size/align, no ptrs): true
    inline array vs struct: true
    array of ptrs vs struct: true
    same bytes, different alignment: false
    i64 vs ptr: false
    zero-sized: true
    zero-sized, different alignment: false
    unit vs uninhabited: true
    i64 vs struct with uninhabited field: true
    |}]
;;

let%expect_test "a zero-size part's address is the value's, not its end" =
  let t = layout (struct_ [ i64; struct_ [] ]) in
  print_s
    [%sexp
      (Layout.place t [ Field 1 ] : Layout.Place.t)
      , (Layout.address_offset t [ Field 1 ] : int)];
  [%expect
    {|
    (((offset 8)
      (layout
       ((bytes 0) (align 1) (ptr_bitmap ()) (inhabited true)
        (desc (Struct (repr Default) (places ()))))))
     0)
    |}]
;;

let%expect_test "is_ptr_only and has_ptrs" =
  List.iter
    [ "unit", unit
    ; "i64", i64
    ; "ptr", ptr
    ; "ptr * ptr", struct_ [ ptr; ptr ]
    ; "option[ptr]", option ptr
    ; "i64 * ptr", struct_ [ i64; ptr ]
    ; "array ptr 3", array ptr ~length:3
    ; "array ptr 0", array ptr ~length:0
    ]
    ~f:(fun (name, shape) ->
      let l = layout shape in
      printf
        "%s: has_ptrs=%b is_ptr_only=%b ptrdata=%d\n"
        name
        (Layout.has_ptrs l)
        (Layout.is_ptr_only l)
        (Layout.ptrdata l));
  [%expect
    {|
    unit: has_ptrs=false is_ptr_only=false ptrdata=0
    i64: has_ptrs=false is_ptr_only=false ptrdata=0
    ptr: has_ptrs=true is_ptr_only=true ptrdata=8
    ptr * ptr: has_ptrs=true is_ptr_only=true ptrdata=16
    option[ptr]: has_ptrs=true is_ptr_only=true ptrdata=8
    i64 * ptr: has_ptrs=true is_ptr_only=false ptrdata=16
    array ptr 3: has_ptrs=true is_ptr_only=true ptrdata=24
    array ptr 0: has_ptrs=false is_ptr_only=false ptrdata=0
    |}]
;;

let%expect_test "Layout.equal, compare, and hash agree structurally" =
  let a1 = layout (struct_ [ i64; option ptr ]) in
  let a2 = layout (struct_ [ i64; option ptr ]) in
  let b = layout (struct_ [ i64; ptr ]) in
  let c = layout (union [ struct_ [ i64 ]; ptr ]) in
  let d = layout (array i64 ~length:2) in
  let e = layout (array i64 ~length:3) in
  let check label x y =
    let eq = Layout.equal x y in
    let cmp_zero = Int.equal (Layout.compare x y) 0 in
    let hash_ok = (not eq) || Int.equal (Layout.hash x) (Layout.hash y) in
    print_s [%message label (eq : bool) (cmp_zero : bool) (hash_ok : bool)]
  in
  check "same_struct" a1 a2;
  check "option_ptr_vs_ptr" a1 b;
  check "struct_vs_union" a1 c;
  check "different_array_len" d e;
  [%expect
    {|
    (same_struct (eq true) (cmp_zero true) (hash_ok true))
    (option_ptr_vs_ptr (eq false) (cmp_zero false) (hash_ok true))
    (struct_vs_union (eq false) (cmp_zero false) (hash_ok true))
    (different_array_len (eq false) (cmp_zero false) (hash_ok true))
    |}]
;;
