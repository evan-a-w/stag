open! Import

let%expect_test "reject unrepresentable bitmap extents before allocation" =
  let check name f =
    match f () with
    | bitmap -> printf "%s: %d words\n" name (Bitmap.ptrdata_words bitmap)
    | exception Stag_runtime.Import.Extent.Overflow _ ->
      printf "%s: overflow\n" name
  in
  let max = Header.max_size_words in
  let first = Bitmap.single 0 in
  check "single" (fun () -> Bitmap.single max);
  check "ones" (fun () -> Bitmap.all_ones (max + 1));
  check "shift" (fun () -> Bitmap.shift first ~words:Int.max_value);
  check "range" (fun () ->
    Bitmap.of_word_range ~first_word:max ~last_word:max ~exclude:Bitmap.empty);
  check "product" (fun () ->
    Bitmap.repeat first ~stride_words:(1 lsl 60) ~count:9);
  check "sum" (fun () -> Bitmap.repeat first ~stride_words:max ~count:2);
  check "zero stride" (fun () ->
    Bitmap.repeat first ~stride_words:0 ~count:Int.max_value);
  [%expect
    {|
    single: overflow
    ones: overflow
    shift: overflow
    range: overflow
    product: overflow
    sum: overflow
    zero stride: 1 words
    |}]
;;

let%expect_test "shift and repeat: carries, overlap, exact word boundaries" =
  let bits = Bitmap.union (Bitmap.single 63) (Bitmap.single 64) in
  let show t =
    let indices = Bitmap.to_word_indices t in
    let words = Array.length (Bitmap.to_words t) in
    print_s [%message "" (indices : int list) (words : int)]
  in
  show (Bitmap.shift bits ~words:1);
  show (Bitmap.shift bits ~words:63);
  show (Bitmap.shift bits ~words:64);
  show (Bitmap.repeat bits ~stride_words:1 ~count:3);
  show (Bitmap.repeat bits ~stride_words:63 ~count:2);
  show (Bitmap.repeat bits ~stride_words:64 ~count:2);
  show (Bitmap.repeat (Bitmap.single 1) ~stride_words:31 ~count:3);
  show
    (Bitmap.of_runs ~ptrdata_words:129 ~run:(function
      | 0 -> false, 63
      | 63 -> true, 65
      | 65 -> false, 127
      | _ -> true, 129));
  [%expect
    {|
    ((indices (64 65)) (words 2))
    ((indices (126 127)) (words 2))
    ((indices (127 128)) (words 3))
    ((indices (63 64 65 66)) (words 2))
    ((indices (63 64 126 127)) (words 2))
    ((indices (63 64 127 128)) (words 3))
    ((indices (1 32 63)) (words 1))
    ((indices (63 64 127 128)) (words 3))
    |}]
;;

let%expect_test "frame append, hash distribution, occupancy bounds" =
  let frame n =
    let (bits, encoded), costs =
      Stag_runtime.Import.Work.Private.measure (fun () ->
        let result = ref Bitmap.empty in
        for i = 0 to n - 1 do
          result := Bitmap.union !result (Bitmap.single (2 * i))
        done;
        !result, Bitmap.to_words !result)
    in
    let roundtrip = Bitmap.of_words encoded in
    printf
      "n=%d bounded allocation=%b equal=%b equal hashes=%b\n"
      n
      (Map.find_exn costs "allocated_words" < n * 1000)
      (Bitmap.equal bits roundtrip)
      (Bitmap.hash bits = Bitmap.hash roundtrip)
  in
  frame 100;
  frame 20_000;
  let common = Bitmap.union (Bitmap.all_ones 32) (Bitmap.single 4096) in
  let hashes =
    List.init 256 ~f:(fun i ->
      Bitmap.hash (Bitmap.union common (Bitmap.single (i + 32))))
  in
  let bad =
    Or_error.try_with (fun () ->
      Bitmap.Occupancy.place
        Bitmap.Occupancy.empty
        ~first:1
        ~stop:2
        ~bits:(Bitmap.all_ones 2)
        ~aligned:true
        ~search:Bitmap.Occupancy.Search.empty)
  in
  printf
    "distributed=%b invalid footprint rejected=%b\n"
    (Set.length (Int.Set.of_list hashes) > 250)
    (Or_error.is_error bad);
  [%expect
    {|
    n=100 bounded allocation=true equal=true equal hashes=true
    n=20000 bounded allocation=true equal=true equal hashes=true
    distributed=true invalid footprint rejected=true
    |}]
;;

let%expect_test "nested hash reuse and union of coprime periods" =
  let rec nest n =
    if n = 0
    then Bitmap.single 0
    else (
      let child = nest (n - 1) in
      Bitmap.repeat
        child
        ~stride_words:(Bitmap.ptrdata_words child + n)
        ~count:2)
  in
  let test n =
    let bits = nest n in
    let hash, costs =
      Stag_runtime.Import.Work.Private.measure (fun () -> Bitmap.hash bits)
    in
    printf
      "depth=%d consistent=%b bounded allocation=%b\n"
      n
      (hash = Bitmap.hash (nest n))
      (Map.find_exn costs "allocated_words" < n * n * 500)
  in
  test 4;
  test 22;
  let every n count = Bitmap.repeat (Bitmap.single 0) ~stride_words:n ~count in
  let compare count =
    let a = Bitmap.union (every 2 (3 * count)) (every 3 (2 * count)) in
    let b =
      Bitmap.repeat (Bitmap.of_words [| 0b011101L |]) ~stride_words:6 ~count
    in
    let same, costs =
      Stag_runtime.Import.Work.Private.measure (fun () ->
        Bitmap.equal a b && Bitmap.hash a = Bitmap.hash b)
    in
    printf
      "count=%d consistent=%b bounded work=%b\n"
      count
      same
      (Map.find_exn costs "runtime.bitmap" < 100
       && Map.find_exn costs "allocated_words" < 100_000)
  in
  compare 100;
  compare 1_000_000;
  let bits = ref Bitmap.empty in
  for _ = 1 to 20_000 do
    bits := Bitmap.union !bits (Bitmap.single 1)
  done;
  print_s (Bitmap.sexp_of_t !bits);
  [%expect
    {|
    depth=4 consistent=true bounded allocation=true
    depth=22 consistent=true bounded allocation=true
    count=100 consistent=true bounded work=true
    count=1000000 consistent=true bounded work=true
    (1)
    |}]
;;

let%expect_test "periodic conflicts reject entire intervals of phases" =
  let test n =
    let module O = Bitmap.Occupancy in
    let bits = Bitmap.repeat (Bitmap.all_ones 2) ~stride_words:4 ~count:n in
    let used =
      match
        O.place
          O.empty
          ~first:0
          ~stop:(4 * n)
          ~bits
          ~aligned:true
          ~search:O.Search.empty
      with
      | Ok t -> t
      | Error _ -> assert false
    in
    let rec loop search first =
      match
        O.place
          used
          ~first
          ~stop:(first + 3)
          ~bits:Bitmap.empty
          ~aligned:true
          ~search
      with
      | Ok _ -> first
      | Error (next, search) -> loop search next
    in
    let first, costs =
      Stag_runtime.Import.Work.Private.measure (fun () -> loop O.Search.empty 0)
    in
    printf
      "n=%d first=%d bounded comparisons=%b\n"
      n
      first
      (Map.find_exn costs "runtime.bitmap" < 100)
  in
  test 100;
  test 1_000_000;
  [%expect
    {|
    n=100 first=398 bounded comparisons=true
    n=1000000 first=3999998 bounded comparisons=true
    |}]
;;

let%expect_test "compressed hash agrees with independently generated dense bits"
  =
  let check name bits length mem =
    let words = Array.create ~len:((length + 63) / 64) 0L in
    for i = 0 to length - 1 do
      if mem i
      then (
        let wi = i / 64 in
        words.(wi) <- Int64.bit_or words.(wi) (Int64.shift_left 1L (i % 64)))
    done;
    let dense = Bitmap.of_words words in
    printf
      "%s bits=%b hash=%b\n"
      name
      ([%equal: int64 array] (Bitmap.to_words bits) (Bitmap.to_words dense))
      (Bitmap.hash bits = Bitmap.hash dense)
  in
  let inner = Bitmap.repeat (Bitmap.all_ones 2) ~stride_words:5 ~count:4 in
  let nested = Bitmap.repeat inner ~stride_words:23 ~count:6 in
  let mem i = i % 23 < 17 && i % 23 % 5 < 2 in
  check "nested" nested 138 mem;
  check "shifted" (Bitmap.shift nested ~words:63) 201 (fun i ->
    i >= 63 && mem (i - 63));
  let module O = Bitmap.Occupancy in
  let place used stop bits =
    match
      O.place used ~first:0 ~stop ~bits ~aligned:true ~search:O.Search.empty
    with
    | Ok used -> used
    | Error _ -> assert false
  in
  (* Clip the first copy through an interior run, preserving the phase of the
     rest of the padded pattern. *)
  let occupied = place O.empty 11 (Bitmap.of_words [| 0b10001100011L |]) in
  check "clipped" (O.bitmap (place occupied 138 nested)) 138 mem;
  let union length strides =
    List.fold strides ~init:Bitmap.empty ~f:(fun bits stride_words ->
      Bitmap.union
        bits
        (Bitmap.repeat
           (Bitmap.single 0)
           ~stride_words
           ~count:(1 + ((length - 1) / stride_words))))
  in
  let periods name n strides =
    check name (union n strides) n (fun i ->
      List.exists strides ~f:(fun stride -> i % stride = 0))
  in
  periods "three periods" 311 [ 2; 3; 5 ];
  periods "lcm exceeds span" 79 [ 11; 13; 17 ];
  [%expect
    {|
    nested bits=true hash=true
    shifted bits=true hash=true
    clipped bits=true hash=true
    three periods bits=true hash=true
    lcm exceeds span bits=true hash=true
    |}]
;;

let%expect_test "empty, single, all_ones, normalization" =
  let b0 = Bitmap.empty in
  let b_norm = Bitmap.of_words [| 0L; 0L; 0L |] in
  let b_s0 = Bitmap.single 0 in
  let b_s63 = Bitmap.single 63 in
  let b_s64 = Bitmap.single 64 in
  let b_s130 = Bitmap.single 130 in
  let b_all5 = Bitmap.all_ones 5 in
  let b_all64 = Bitmap.all_ones 64 in
  let b_all65 = Bitmap.all_ones 65 in
  print_s
    [%message
      ""
        ~empty_eq_norm:(Bitmap.equal b0 b_norm : bool)
        ~empty_is_empty:(Bitmap.is_empty b0 : bool)
        ~empty_ptrdata:(Bitmap.ptrdata_words b0 : int)
        ~s0:(b_s0 : Bitmap.t)
        ~s0_ptrdata:(Bitmap.ptrdata_words b_s0 : int)
        ~s63:(b_s63 : Bitmap.t)
        ~s63_ptrdata:(Bitmap.ptrdata_words b_s63 : int)
        ~s64:(b_s64 : Bitmap.t)
        ~s64_ptrdata:(Bitmap.ptrdata_words b_s64 : int)
        ~s130:(b_s130 : Bitmap.t)
        ~s130_ptrdata:(Bitmap.ptrdata_words b_s130 : int)
        ~all5:(b_all5 : Bitmap.t)
        ~is_all5:(Bitmap.is_all_ones b_all5 ~size_words:5 : bool)
        ~is_all5_wrong:(Bitmap.is_all_ones b_all5 ~size_words:6 : bool)
        ~is_all64:(Bitmap.is_all_ones b_all64 ~size_words:64 : bool)
        ~is_all65:(Bitmap.is_all_ones b_all65 ~size_words:65 : bool)
        ~is_all0:(Bitmap.is_all_ones Bitmap.empty ~size_words:0 : bool)];
  [%expect
    {|
    ((empty_eq_norm true) (empty_is_empty true) (empty_ptrdata 0) (s0 (0))
     (s0_ptrdata 1) (s63 (63)) (s63_ptrdata 64) (s64 (64)) (s64_ptrdata 65)
     (s130 (130)) (s130_ptrdata 131) (all5 (0 1 2 3 4)) (is_all5 true)
     (is_all5_wrong false) (is_all64 true) (is_all65 true) (is_all0 true))
    |}]
;;

let%expect_test "shift, union, intersects, repeat, of_word_range" =
  let a = Bitmap.union (Bitmap.single 0) (Bitmap.single 2) in
  let shifted_1 = Bitmap.shift a ~words:1 in
  let shifted_63 = Bitmap.shift a ~words:63 in
  let shifted_64 = Bitmap.shift a ~words:64 in
  let rep = Bitmap.repeat a ~stride_words:3 ~count:4 in
  let range = Bitmap.of_word_range ~first_word:0 ~last_word:11 ~exclude:rep in
  print_s
    [%message
      ""
        (a : Bitmap.t)
        (shifted_1 : Bitmap.t)
        (shifted_63 : Bitmap.t)
        (shifted_64 : Bitmap.t)
        (rep : Bitmap.t)
        (range : Bitmap.t)
        ~intersects_self:(Bitmap.intersects a a : bool)
        ~intersects_shifted:(Bitmap.intersects a shifted_1 : bool)
        ~intersects_rep_range:(Bitmap.intersects rep range : bool)
        ~mem_65:(Bitmap.mem shifted_63 65 : bool)
        ~mem_64:(Bitmap.mem shifted_63 64 : bool)];
  [%expect
    {|
    ((a (0 2)) (shifted_1 (1 3)) (shifted_63 (63 65)) (shifted_64 (64 66))
     (rep (0 2 3 5 6 8 9 11)) (range (1 4 7 10)) (intersects_self true)
     (intersects_shifted false) (intersects_rep_range false) (mem_65 true)
     (mem_64 false))
    |}]
;;

let%expect_test "fits_inline and inline_bits" =
  let b49 = Bitmap.union (Bitmap.single 0) (Bitmap.single 49) in
  let b50 = Bitmap.single 50 in
  print_s
    [%message
      ""
        ~fits_50:(Bitmap.fits_inline b49 ~size_words:50 : bool)
        ~fits_49:(Bitmap.fits_inline b49 ~size_words:49 : bool)
        ~fits_51:(Bitmap.fits_inline b49 ~size_words:51 : bool)
        ~b50_fits_50:(Bitmap.fits_inline b50 ~size_words:50 : bool)
        ~inline_bits:(sprintf "0x%Lx" (Bitmap.inline_bits b49) : string)
        ~empty_inline:
          (sprintf "0x%Lx" (Bitmap.inline_bits Bitmap.empty) : string)
        ~b50_inline_err:
          (Or_error.try_with (fun () -> Bitmap.inline_bits b50)
           : int64 Or_error.t)];
  [%expect
    {|
    ((fits_50 true) (fits_49 false) (fits_51 false) (b50_fits_50 false)
     (inline_bits 0x2000000000001) (empty_inline 0x0)
     (b50_inline_err
      (Error ("Bitmap.inline_bits: exceeds 50-bit inline limit" (pd 51)))))
    |}]
;;

let%expect_test "overlapping repeat agrees with dense oracle across strides, \
                 extents, and counts"
  =
  let dense_repeat pattern ~stride ~count =
    let p_extent = Bitmap.ptrdata_words pattern in
    if p_extent = 0 || count = 0
    then Bitmap.empty
    else (
      let p_indices = Bitmap.to_word_indices pattern in
      let total = ((count - 1) * stride) + p_extent in
      let words = Array.create ~len:((total + 63) / 64) 0L in
      for m = 0 to count - 1 do
        let base = m * stride in
        List.iter p_indices ~f:(fun b ->
          let i = base + b in
          let wi = i / 64 in
          words.(wi) <- Int64.bit_or words.(wi) (Int64.shift_left 1L (i % 64)))
      done;
      Bitmap.of_words words)
  in
  let manual_union_repeat pattern ~stride ~count =
    let acc = ref Bitmap.empty in
    for m = 0 to count - 1 do
      acc := Bitmap.union !acc (Bitmap.shift pattern ~words:(m * stride))
    done;
    !acc
  in
  let check_eq pattern ~stride ~count ~check_union =
    let rep = Bitmap.repeat pattern ~stride_words:stride ~count in
    let dense = dense_repeat pattern ~stride ~count in
    let base_ok =
      Bitmap.ptrdata_words rep = Bitmap.ptrdata_words dense
      && [%equal: int64 array] (Bitmap.to_words rep) (Bitmap.to_words dense)
      && Bitmap.equal rep dense
      && Bitmap.compare rep dense = 0
      && Bitmap.hash rep = Bitmap.hash dense
    in
    let union_ok =
      (not check_union)
      ||
      let manual = manual_union_repeat pattern ~stride ~count in
      Bitmap.equal rep manual && Bitmap.hash rep = Bitmap.hash manual
    in
    base_ok && union_ok
  in
  let fit_against ~occupied ~occ_len ~candidate ~cand_len =
    let module O = Bitmap.Occupancy in
    let used =
      match
        O.place
          O.empty
          ~first:0
          ~stop:occ_len
          ~bits:occupied
          ~aligned:true
          ~search:O.Search.empty
      with
      | Ok t -> t
      | Error _ -> assert false
    in
    let rec loop search first =
      match
        O.place
          used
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
  let dense_fit ~occupied ~occ_len ~candidate ~cand_len =
    let occ = Array.init occ_len ~f:(Bitmap.mem occupied) in
    let cand = Array.init cand_len ~f:(Bitmap.mem candidate) in
    let rec fits i j =
      j >= cand_len
      || i + j >= occ_len
      || (Bool.equal occ.(i + j) cand.(j) && fits i (j + 1))
    in
    let rec loop i = if fits i 0 then i else loop (i + 1) in
    loop 0
  in
  let p1001 = Bitmap.of_words [| 0b1001L |] in
  let cand_stride3 = Bitmap.repeat (Bitmap.single 0) ~stride_words:3 ~count:5 in
  let cand_ones3 = Bitmap.all_ones 3 in
  let sweep_1001 =
    List.for_all (List.range 1 65) ~f:(fun count ->
      let rep = Bitmap.repeat p1001 ~stride_words:2 ~count in
      let dense = dense_repeat p1001 ~stride:2 ~count in
      let occ_len = Bitmap.ptrdata_words dense in
      check_eq p1001 ~stride:2 ~count ~check_union:(count <= 16)
      && fit_against ~occupied:rep ~occ_len ~candidate:cand_stride3 ~cand_len:15
         = dense_fit
             ~occupied:dense
             ~occ_len
             ~candidate:cand_stride3
             ~cand_len:15
      && fit_against ~occupied:rep ~occ_len ~candidate:cand_ones3 ~cand_len:3
         = dense_fit ~occupied:dense ~occ_len ~candidate:cand_ones3 ~cand_len:3)
  in
  let matrix =
    let cases =
      [ p1001, [ 1; 2; 3 ], [ 1; 2; 3; 4; 5; 10; 64 ]
      ; Bitmap.of_words [| 0b10001L |], [ 1; 2; 3; 4 ], [ 1; 2; 3; 4; 5; 10 ]
      ; Bitmap.of_words [| 0b11011L |], [ 1; 2; 3; 4 ], [ 1; 2; 3; 5 ]
      ; Bitmap.of_words [| 0b1000011L |], [ 2; 3; 4; 5; 6 ], [ 1; 2; 3; 4; 7 ]
      ; ( Bitmap.of_words [| 0x8000_0000_0000_0001L; 0b1011L |]
        , [ 1; 2; 3; 63; 64; 65; 67 ]
        , [ 1; 2; 3; 5 ] )
      ; ( Bitmap.of_words [| 1L; 1L; 0b1000000L |]
        , [ 3; 63; 64; 65; 70; 130 ]
        , [ 1; 2; 3; 4 ] )
      ; ( Bitmap.union (Bitmap.single 100) (Bitmap.single 103)
        , [ 1; 2; 3; 50 ]
        , [ 1; 2; 5 ] )
      ]
    in
    List.for_all cases ~f:(fun (pattern, strides, counts) ->
      List.for_all strides ~f:(fun stride ->
        List.for_all counts ~f:(fun count ->
          check_eq pattern ~stride ~count ~check_union:(count <= 8))))
  in
  let compressed_repeat_and_slices =
    let rep3 = Bitmap.repeat (Bitmap.single 0) ~stride_words:3 ~count:1500 in
    let rep67 = Bitmap.repeat (Bitmap.single 0) ~stride_words:67 ~count:70 in
    let rep134 =
      Bitmap.repeat (Bitmap.of_words [| 0b101L |]) ~stride_words:134 ~count:70
    in
    let rep67_short =
      Bitmap.repeat (Bitmap.single 0) ~stride_words:67 ~count:65
    in
    let rep68_swap =
      Bitmap.repeat (Bitmap.single 0) ~stride_words:68 ~count:66
    in
    let sparse_slices = Bitmap.union (Bitmap.single 0) (Bitmap.single 5000) in
    check_eq rep3 ~stride:6 ~count:4 ~check_union:true
    && check_eq rep3 ~stride:2 ~count:5 ~check_union:true
    && check_eq rep3 ~stride:2 ~count:2 ~check_union:true
    && check_eq rep3 ~stride:4 ~count:4 ~check_union:true
    && check_eq rep67 ~stride:66 ~count:70 ~check_union:false
    && check_eq rep134 ~stride:132 ~count:70 ~check_union:false
    && check_eq rep67_short ~stride:66 ~count:68 ~check_union:false
    && check_eq rep68_swap ~stride:67 ~count:68 ~check_union:false
    && check_eq sparse_slices ~stride:3 ~count:5 ~check_union:true
    && check_eq sparse_slices ~stride:3 ~count:2000 ~check_union:false
  in
  printf
    "sweep_1001=%b matrix=%b compressed=%b\n"
    sweep_1001
    matrix
    compressed_repeat_and_slices;
  [%expect {| sweep_1001=true matrix=true compressed=true |}]
;;

let%expect_test "overlapping repeat and periodic union placement scale \
                 independently of count"
  =
  let module O = Bitmap.Occupancy in
  let candidate = Bitmap.repeat (Bitmap.single 0) ~stride_words:3 ~count:100 in
  let cand_len = 300 in
  let place_search occupied ~occ_len =
    let used =
      match
        O.place
          O.empty
          ~first:0
          ~stop:occ_len
          ~bits:occupied
          ~aligned:true
          ~search:O.Search.empty
      with
      | Ok t -> t
      | Error _ -> assert false
    in
    let rec loop search first =
      match
        O.place
          used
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
  let cost costs key = Option.value (Map.find costs key) ~default:0 in
  let bounded costs =
    cost costs "runtime.bitmap" < 500
    && cost costs "runtime.bitmap.witness" < 500
    && cost costs "allocated_words" < 100_000
  in
  let p1001 = Bitmap.of_words [| 0b1001L |] in
  let p10001 = Bitmap.of_words [| 0b10001L |] in
  let every stride count =
    Bitmap.repeat (Bitmap.single 0) ~stride_words:stride ~count
  in
  List.iter [ 100; 1_000_000 ] ~f:(fun n ->
    let first_1001, costs_1001 =
      Stag_runtime.Import.Work.Private.measure (fun () ->
        let occupied = Bitmap.repeat p1001 ~stride_words:2 ~count:n in
        place_search occupied ~occ_len:(Bitmap.ptrdata_words occupied))
    in
    let first_10001, costs_10001 =
      Stag_runtime.Import.Work.Private.measure (fun () ->
        let occupied = Bitmap.repeat p10001 ~stride_words:3 ~count:n in
        place_search occupied ~occ_len:(Bitmap.ptrdata_words occupied))
    in
    let first_union, costs_union =
      Stag_runtime.Import.Work.Private.measure (fun () ->
        let occupied = Bitmap.union (every 2 (3 * n)) (every 3 (2 * n)) in
        place_search occupied ~occ_len:(6 * n))
    in
    let equiv_ok, costs_equiv =
      Stag_runtime.Import.Work.Private.measure (fun () ->
        let a = Bitmap.repeat p1001 ~stride_words:2 ~count:n in
        let b =
          Bitmap.union
            (Bitmap.single 0)
            (Bitmap.union
               (Bitmap.shift (Bitmap.all_ones ((2 * n) - 2)) ~words:2)
               (Bitmap.single ((2 * n) + 1)))
        in
        Bitmap.equal a b && Bitmap.hash a = Bitmap.hash b)
    in
    printf
      "n=%d 1001=(%d,%b) 10001=(%d,%b) union=(%d,%b) equiv=(%b,%b)\n"
      n
      first_1001
      (bounded costs_1001)
      first_10001
      (bounded costs_10001)
      first_union
      (bounded costs_union)
      equiv_ok
      (cost costs_equiv "runtime.bitmap" < 100
       && cost costs_equiv "allocated_words" < 100_000));
  [%expect
    {|
    n=100 1001=(201,true) 10001=(298,true) union=(598,true) equiv=(true,true)
    n=1000000 1001=(2000001,true) 10001=(2999998,true) union=(5999998,true) equiv=(true,true)
    |}]
;;

let%expect_test "large-p overlapping repeat and Euclidean fold_mod stay \
                 bounded and match dense oracle"
  =
  let dense_repeat pattern ~stride ~count =
    let p_extent = Bitmap.ptrdata_words pattern in
    if p_extent = 0 || count = 0
    then Bitmap.empty
    else (
      let p_indices = Bitmap.to_word_indices pattern in
      let total = ((count - 1) * stride) + p_extent in
      let words = Array.create ~len:((total + 63) / 64) 0L in
      for m = 0 to count - 1 do
        let base = m * stride in
        List.iter p_indices ~f:(fun b ->
          let i = base + b in
          let wi = i / 64 in
          words.(wi) <- Int64.bit_or words.(wi) (Int64.shift_left 1L (i % 64)))
      done;
      Bitmap.of_words words)
  in
  let check_oracle pattern ~stride ~count =
    let rep = Bitmap.repeat pattern ~stride_words:stride ~count in
    let dense = dense_repeat pattern ~stride ~count in
    Bitmap.ptrdata_words rep = Bitmap.ptrdata_words dense
    && [%equal: int64 array] (Bitmap.to_words rep) (Bitmap.to_words dense)
    && Bitmap.equal rep dense
    && Bitmap.hash rep = Bitmap.hash dense
  in
  let cost costs key = Option.value (Map.find costs key) ~default:0 in
  let small_k_ok, small_k_costs =
    Stag_runtime.Import.Work.Private.measure (fun () ->
      let t =
        Bitmap.repeat (Bitmap.single 0) ~stride_words:10_000_000 ~count:3
      in
      let rep = Bitmap.repeat t ~stride_words:1 ~count:10_000_000 in
      let expected = Bitmap.all_ones 30_000_000 in
      Bitmap.equal rep expected && Bitmap.hash rep = Bitmap.hash expected)
  in
  let fold_mod_huge_ok, fold_mod_huge_costs =
    Stag_runtime.Import.Work.Private.measure (fun () ->
      let inner_rep =
        Bitmap.repeat (Bitmap.single 0) ~stride_words:100_001 ~count:65
      in
      let outer = Bitmap.repeat inner_rep ~stride_words:6_400_100 ~count:65 in
      let rep = Bitmap.repeat outer ~stride_words:100 ~count:64_001 in
      let mid = 6_400_000 in
      Bitmap.ptrdata_words rep = 422_406_465
      && Bitmap.mem rep mid
      && Bitmap.mem rep (mid + 64)
      && (not (Bitmap.mem rep (mid + 65)))
      && (not (Bitmap.mem rep (mid + 99)))
      && Bitmap.mem rep (mid + 100))
  in
  let large_p_k_count_ok =
    let rep_single =
      Bitmap.repeat (Bitmap.single 0) ~stride_words:100 ~count:100
    in
    let rep_pat =
      Bitmap.repeat (Bitmap.of_words [| 0b101L |]) ~stride_words:100 ~count:100
    in
    let rep_long =
      Bitmap.repeat (Bitmap.single 0) ~stride_words:100 ~count:200
    in
    check_oracle rep_single ~stride:1 ~count:200
    && check_oracle rep_pat ~stride:1 ~count:200
    && check_oracle rep_single ~stride:1 ~count:50
    && check_oracle rep_long ~stride:1 ~count:150
    && check_oracle rep_long ~stride:3 ~count:150
  in
  let fold_mod_oracle_ok =
    let case ~pattern ~inner ~k ~outer_inner ~outer_k ~stride ~count =
      let inner_rep = Bitmap.repeat pattern ~stride_words:inner ~count:k in
      let outer =
        Bitmap.repeat inner_rep ~stride_words:outer_inner ~count:outer_k
      in
      check_oracle outer ~stride ~count
    in
    case
      ~pattern:(Bitmap.single 0)
      ~inner:71
      ~k:65
      ~outer_inner:4600
      ~outer_k:65
      ~stride:100
      ~count:46
    && case
         ~pattern:(Bitmap.single 0)
         ~inner:131
         ~k:65
         ~outer_inner:8400
         ~outer_k:65
         ~stride:100
         ~count:84
    && case
         ~pattern:(Bitmap.of_words [| 0b10011L |])
         ~inner:101
         ~k:65
         ~outer_inner:6500
         ~outer_k:65
         ~stride:100
         ~count:65
    && case
         ~pattern:(Bitmap.of_words [| 0b1000001L |])
         ~inner:103
         ~k:70
         ~outer_inner:7200
         ~outer_k:65
         ~stride:100
         ~count:72
  in
  printf
    "small_k=(%b,%b) fold_mod_huge=(%b,%b) large_p_k_count=%b fold_mod_oracle=%b\n"
    small_k_ok
    (cost small_k_costs "runtime.bitmap" < 500
     && cost small_k_costs "allocated_words" < 500_000)
    fold_mod_huge_ok
    (cost fold_mod_huge_costs "runtime.bitmap" < 500
     && cost fold_mod_huge_costs "allocated_words" < 500_000)
    large_p_k_count_ok
    fold_mod_oracle_ok;
  [%expect
    {| small_k=(true,true) fold_mod_huge=(true,true) large_p_k_count=true fold_mod_oracle=true |}]
;;
