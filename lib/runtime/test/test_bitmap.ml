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
