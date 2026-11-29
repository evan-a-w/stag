open! Import
module Addr = Memory.Addr

let manual = { Rt.Gc_config.space_overhead = 100; min_words = Int.max_value }

let scanned ?(color = Header.Color.Unmarked) ?(scalar = 0) words =
  Header.scanned ~size_words:words ~scalar_words:scalar color
;;

(* [n] blocks, the [i]th of [header i]. *)
let alloc_n rt n ~header : Addr.t array =
  let blocks = Array.create ~len:n (Addr.null ()) in
  for i = 0 to n - 1 do
    blocks.(i) <- Rt.gc_alloc rt (header i)
  done;
  blocks
;;

let root_if rt (blocks : Addr.t array) ~f =
  let indices = List.filter (List.range 0 (Array.length blocks)) ~f in
  let n = List.length indices in
  let frame = Rt.shadow_push rt ~slots:n in
  List.iteri indices ~f:(fun slot_i block_i ->
    Memory.store_addr (Addr.add frame (slot_i * 8)) blocks.(block_i))
;;

let page_of addr =
  Int64.(
    shift_right_logical
      (of_nativeint (Nativeint_u.to_nativeint (Addr.to_word addr)))
      16)
;;

let%expect_test "allocating across small size classes" =
  let rt = Rt.create ~gc_config:manual () in
  let sizes = [| 1; 2; 3; 4; 8; 9; 16; 64; 512; 1024; 1 |] in
  let n = Array.length sizes in
  let blocks = alloc_n rt n ~header:(fun i -> scanned sizes.(i)) in
  let first_one = blocks.(0) in
  let second_one = blocks.(n - 1) in
  let indices = List.range 0 n in
  let all_owned =
    List.for_all indices ~f:(fun i -> Rt.heap_owns rt blocks.(i))
  in
  let all_live =
    List.for_all indices ~f:(fun i -> Rt.heap_is_live rt blocks.(i))
  in
  let all_starts =
    List.for_all indices ~f:(fun i ->
      Addr.equal (Rt.heap_block_start rt blocks.(i)) blocks.(i))
  in
  let header_sizes =
    List.map indices ~f:(fun i -> Header.size_words (Header.load blocks.(i)))
  in
  let live_blocks = Rt.heap_live_blocks rt in
  let live_words = Rt.heap_live_words rt in
  let inv = Rt.check_invariants rt in
  Rt.destroy rt;
  print_s
    [%message
      ""
        (all_owned : bool)
        (all_live : bool)
        (all_starts : bool)
        ~same_class_step:(Addr.diff second_one first_one : int)
        (header_sizes : int list)
        (live_blocks : int)
        (live_words : int)
        (inv : unit Or_error.t)];
  [%expect
    {|
    ((all_owned true) (all_live true) (all_starts true) (same_class_step 16)
     (header_sizes (1 2 3 4 8 9 16 64 512 1024 1)) (live_blocks 11)
     (live_words 1644) (inv (Ok ())))
    |}]
;;

let%expect_test "a page fills, then another is made" =
  let rt = Rt.create ~gc_config:manual () in
  (* Class 1024: slot is (1024 + 1) * 8 = 8200 bytes. (65536 - 24) / 8200 = 7
     slots per 64 KiB page. *)
  let blocks = alloc_n rt 9 ~header:(fun _ -> scanned 1024) in
  let first_page = page_of blocks.(0) in
  let second_page = page_of blocks.(7) in
  let first_seven_same_page =
    List.for_all (List.range 0 7) ~f:(fun i ->
      Int64.equal (page_of blocks.(i)) first_page)
  in
  let first_seven_steps =
    List.init 6 ~f:(fun i -> Addr.diff blocks.(i + 1) blocks.(i))
  in
  let second_page_distinct = not (Int64.equal first_page second_page) in
  let next_two_same_page = Int64.equal (page_of blocks.(8)) second_page in
  let second_page_step = Addr.diff blocks.(8) blocks.(7) in
  Rt.destroy rt;
  print_s
    [%message
      ""
        (first_seven_same_page : bool)
        (first_seven_steps : int list)
        (second_page_distinct : bool)
        (next_two_same_page : bool)
        (second_page_step : int)];
  [%expect
    {|
    ((first_seven_same_page true)
     (first_seven_steps (8200 8200 8200 8200 8200 8200))
     (second_page_distinct true) (next_two_same_page true)
     (second_page_step 8200))
    |}]
;;

let%expect_test "blocks are zeroed, their headers written" =
  let rt = Rt.create ~gc_config:manual () in
  let block = Rt.gc_alloc rt (scanned ~scalar:1 2) in
  Memory.store_64 block (Int64_u.of_int (-1));
  Memory.store_64 (Addr.add block 8) (Int64_u.of_int (-1));
  ignore (Rt.gc_collect rt : Rt.Gc_stats.t);
  let again = Rt.gc_alloc rt (Header.bytes ~length:13 Unmarked) in
  let same = Addr.equal block again in
  let header = Header.load again in
  let words =
    List.init 2 ~f:(fun i ->
      Int64_u.to_int64 (Memory.load_64 (Addr.add again (i * 8))))
  in
  Rt.destroy rt;
  print_s [%message "" (same : bool) (header : Header.t) (words : int64 list)];
  [%expect
    {| ((same true) (header (Bytes (length 13) (color Unmarked))) (words (0 0))) |}]
;;

let%expect_test "zero-size blocks are shared immortal atoms" =
  let rt = Rt.create ~gc_config:manual () in
  let a = Rt.gc_alloc rt (scanned 0) in
  let b = Rt.gc_alloc rt (scanned ~color:Immortal 0) in
  let s = Rt.gc_alloc rt (Header.bytes ~length:0 Unmarked) in
  let s' = Rt.gc_alloc rt (Header.bytes ~length:0 Unmarked) in
  let stats = Rt.gc_collect rt in
  print_s
    [%message
      ""
        ~same_scanned:(Addr.equal a b : bool)
        ~same_bytes:(Addr.equal s s' : bool)
        ~scanned_is_bytes:(Addr.equal a s : bool)
        ~scanned:(Header.load a : Header.t)
        ~bytes:(Header.load s : Header.t)
        ~owned:(Rt.heap_owns rt a : bool)
        ~block_start_null:(Addr.is_null (Rt.heap_block_start rt a) : bool)
        ~live_blocks:(Rt.heap_live_blocks rt : int)
        (stats : Rt.Gc_stats.t)
        ~after:(Header.load a : Header.t)];
  Rt.destroy rt;
  [%expect
    {|
    ((same_scanned true) (same_bytes true) (scanned_is_bytes false)
     (scanned (Scanned (size_words 0) (scalar_words 0) (color Immortal)))
     (bytes (Bytes (length 0) (color Immortal))) (owned false)
     (block_start_null true) (live_blocks 0)
     (stats
      ((collections 1) (marked_blocks 0) (marked_words 0) (freed_blocks 0)
       (freed_words 0) (live_words 0)))
     (after (Scanned (size_words 0) (scalar_words 0) (color Immortal))))
    |}]
;;

let%expect_test "allocating invalid headers raises" =
  let rt = Rt.create ~gc_config:manual () in
  let try_ h =
    print_s
      [%sexp
        (Or_error.try_with (fun () -> ignore (Rt.gc_alloc rt h : Addr.t))
         : unit Or_error.t)]
  in
  try_ (Header.free ~size_words:1);
  try_ (scanned ~color:Marked 1);
  try_ (Header.handle ~refs:0);
  Rt.destroy rt;
  [%expect
    {|
    (Error
     ("Rt.gc_alloc: a Free header"
      (header (Free (size_words 1) (color Unmarked)))))
    (Error
     ("Rt.gc_alloc: a Marked header"
      (header (Scanned (size_words 1) (scalar_words 0) (color Marked)))))
    (Error
     ("Rt.gc_alloc: use Rt.alloc_handle"
      (header (Handle (size_words 1) (color Unmarked)))))
    |}]
;;

(* For every byte from [from] for [bytes] bytes: classify [Rt.heap_block_start]
   by name as runs of equal results. *)
let print_block_starts rt ~label ~from ~bytes =
  let results =
    List.init bytes ~f:(fun i ->
      label (Rt.heap_block_start rt (Addr.add from i)))
  in
  let runs = List.group results ~break:String.( <> ) in
  let _, lines =
    List.fold runs ~init:(0, []) ~f:(fun (start, lines) run ->
      let stop = start + List.length run in
      stop, sprintf "[%d, %d): %s" start stop (List.hd_exn run) :: lines)
  in
  List.iter (List.rev lines) ~f:print_endline
;;

let%expect_test "interior pointers into small blocks" =
  let rt = Rt.create ~gc_config:manual () in
  (* Size class 12: slot is (12 + 1) * 8 = 104 bytes. [b] has 11 words (88
     bytes) inside a 12-word slot: its final 8-byte slack word must resolve to
     null, as must every header and free slot. *)
  let a = Rt.gc_alloc rt (scanned 12) in
  let b = Rt.gc_alloc rt (scanned 11) in
  let c = Rt.gc_alloc rt (Header.bytes ~length:89 Unmarked) in
  let label addr =
    if Addr.is_null addr
    then "null"
    else if Addr.equal addr a
    then "a"
    else if Addr.equal addr b
    then "b"
    else if Addr.equal addr c
    then "c"
    else "other"
  in
  (* Page base is [a - 32]: 24-byte descriptor + 8-byte header, then 3 slots of
     104 bytes plus a free slot. *)
  print_block_starts rt ~label ~from:(Addr.add a (-32)) ~bytes:(32 + (4 * 104));
  Rt.destroy rt;
  [%expect
    {|
    [0, 32): null
    [32, 128): a
    [128, 136): null
    [136, 224): b
    [224, 240): null
    [240, 336): c
    [336, 448): null
    |}]
;;

let%expect_test "free slots, descriptors and foreign addresses" =
  let rt = Rt.create ~gc_config:manual () in
  let a = Rt.gc_alloc rt (scanned 1) in
  let b = Rt.gc_alloc rt (scanned 1) in
  let root = Rt.shadow_push rt ~slots:1 in
  Memory.store_addr root a;
  ignore (Rt.gc_collect rt : Rt.Gc_stats.t);
  let other = Memory.Chunk.create ~bytes:256 ~align:256 in
  let show name addr =
    let found = Rt.heap_block_start rt addr in
    let label =
      if Addr.is_null found
      then "null"
      else if Addr.equal found a
      then "a"
      else "other"
    in
    print_s [%message name (label : string)]
  in
  show "a" a;
  show "b (freed)" b;
  show "descriptor" (Addr.add a (-32));
  show "a's header" (Addr.add a (-8));
  show "null" (Addr.null ());
  show "4095" (Addr.of_word #4095n);
  show "another chunk" (Memory.Chunk.base other);
  show "2^63" (Addr.of_word (Nativeint_u.shift_left #1n 63));
  show "past the last slot" (Addr.add a (-32 + 65535));
  show "the next page" (Addr.add a (-32 + 65536));
  Memory.Chunk.destroy other;
  Rt.destroy rt;
  [%expect
    {|
    (a (label a))
    ("b (freed)" (label null))
    (descriptor (label null))
    ("a's header" (label null))
    (null (label null))
    (4095 (label null))
    ("another chunk" (label null))
    (2^63 (label null))
    ("past the last slot" (label null))
    ("the next page" (label null))
    |}]
;;

let%expect_test "large blocks" =
  let rt = Rt.create ~gc_config:manual () in
  (* 1500 words (> 1024): 1 page (12032 bytes). Bytes length 200_000 (25000
     words): 4 pages (200032 bytes). *)
  let one = Rt.gc_alloc rt (scanned ~scalar:3 1500) in
  let four = Rt.gc_alloc rt (Header.bytes ~length:200_000 Unmarked) in
  let resolves blk offset =
    Addr.equal (Rt.heap_block_start rt (Addr.add blk offset)) blk
  in
  let is_null blk offset =
    Addr.is_null (Rt.heap_block_start rt (Addr.add blk offset))
  in
  print_s
    [%message
      ""
        ~one_header:(Header.load one : Header.t)
        ~four_header:(Header.load four : Header.t)
        ~one_bounds:
          (( is_null one (-32)
           , is_null one (-8)
           , resolves one 0
           , resolves one 6000
           , resolves one ((1500 * 8) - 1)
           , is_null one (1500 * 8) )
           : bool * bool * bool * bool * bool * bool)
        ~four_bounds:
          (( is_null four (-8)
           , resolves four 0
           , resolves four 65536
           , resolves four 131072
           , resolves four 199_999
           , is_null four 200_000 )
           : bool * bool * bool * bool * bool * bool)];
  Rt.destroy rt;
  [%expect
    {|
    ((one_header (Scanned (size_words 1500) (scalar_words 3) (color Unmarked)))
     (four_header (Bytes (length 200000) (color Unmarked)))
     (one_bounds (true true true true true true))
     (four_bounds (true true true true true true)))
    |}]
;;

let%expect_test "sweep" =
  let rt = Rt.create ~gc_config:manual () in
  let blocks = alloc_n rt 6 ~header:(fun i -> scanned ((i % 4) + 1)) in
  let large = Rt.gc_alloc rt (scanned 1500) in
  let large' = Rt.gc_alloc rt (scanned 2000) in
  let frame = Rt.shadow_push rt ~slots:4 in
  Memory.store_addr frame blocks.(0);
  Memory.store_addr (Addr.add frame 8) blocks.(2);
  Memory.store_addr (Addr.add frame 16) blocks.(4);
  Memory.store_addr (Addr.add frame 24) large;
  let stats1 = Rt.gc_collect rt in
  let inv1 = Rt.check_invariants rt in
  let large'_freed = Addr.is_null (Rt.heap_block_start rt large') in
  let kept_live =
    Rt.heap_is_live rt blocks.(0)
    && (not (Rt.heap_is_live rt blocks.(1)))
    && Rt.heap_is_live rt blocks.(2)
    && (not (Rt.heap_is_live rt blocks.(3)))
    && Rt.heap_is_live rt blocks.(4)
    && (not (Rt.heap_is_live rt blocks.(5)))
    && Rt.heap_is_live rt large
  in
  (* Unroot everything: all goes. *)
  Rt.shadow_pop_frame rt;
  let stats2 = Rt.gc_collect rt in
  let inv2 = Rt.check_invariants rt in
  let live_after = Rt.heap_live_blocks rt, Rt.heap_live_words rt in
  Rt.destroy rt;
  print_s
    [%message
      ""
        (stats1 : Rt.Gc_stats.t)
        (inv1 : unit Or_error.t)
        (large'_freed : bool)
        (kept_live : bool)
        (stats2 : Rt.Gc_stats.t)
        (inv2 : unit Or_error.t)
        (live_after : int * int)];
  [%expect
    {|
    ((stats1
      ((collections 1) (marked_blocks 4) (marked_words 1505) (freed_blocks 4)
       (freed_words 2008) (live_words 1505)))
     (inv1 (Ok ())) (large'_freed true) (kept_live true)
     (stats2
      ((collections 2) (marked_blocks 0) (marked_words 0) (freed_blocks 4)
       (freed_words 1505) (live_words 0)))
     (inv2 (Ok ())) (live_after (0 0)))
    |}]
;;

let%expect_test "freed slots are reused in address order" =
  let rt = Rt.create ~gc_config:manual () in
  let blocks = alloc_n rt 12 ~header:(fun _ -> scanned 2) in
  (* Keep every third: 0, 3, 6, 9. Freed: 1, 2, 4, 5, 7, 8, 10, 11. *)
  root_if rt blocks ~f:(fun i -> i % 3 = 0);
  ignore (Rt.gc_collect rt : Rt.Gc_stats.t);
  let freed_indices = List.filter (List.range 0 12) ~f:(fun i -> i % 3 <> 0) in
  let reused = alloc_n rt 8 ~header:(fun _ -> scanned 2) in
  let reused_in_order =
    List.for_alli freed_indices ~f:(fun j i -> Addr.equal reused.(j) blocks.(i))
  in
  let next_fresh = Rt.gc_alloc rt (scanned 2) in
  let next_after_last = Addr.diff next_fresh blocks.(11) in
  Rt.destroy rt;
  print_s [%message "" (reused_in_order : bool) (next_after_last : int)];
  [%expect {| ((reused_in_order true) (next_after_last 24)) |}]
;;

let%expect_test "immortal blocks are kept as they are" =
  let rt = Rt.create ~gc_config:manual () in
  let block = Rt.gc_alloc rt (scanned ~color:Immortal 1) in
  let large = Rt.gc_alloc rt (scanned ~color:Immortal 2000) in
  let stats = Rt.gc_collect rt in
  let inv = Rt.check_invariants rt in
  let headers =
    Header.sexp_of_t (Header.load block), Header.sexp_of_t (Header.load large)
  in
  let still_live = Rt.heap_is_live rt block && Rt.heap_is_live rt large in
  Rt.destroy rt;
  print_s
    [%message
      ""
        (stats : Rt.Gc_stats.t)
        (inv : unit Or_error.t)
        (headers : Sexp.t * Sexp.t)
        (still_live : bool)];
  [%expect
    {|
    ((stats
      ((collections 1) (marked_blocks 0) (marked_words 0) (freed_blocks 0)
       (freed_words 0) (live_words 2001)))
     (inv (Ok ()))
     (headers
      ((Scanned (size_words 1) (scalar_words 0) (color Immortal))
       (Scanned (size_words 2000) (scalar_words 0) (color Immortal))))
     (still_live true))
    |}]
;;

let%expect_test "iter" =
  let rt = Rt.create ~gc_config:manual () in
  let blocks = alloc_n rt 5 ~header:(fun i -> scanned ((i % 3) + 1)) in
  let _large = Rt.gc_alloc rt (scanned 1500) in
  root_if rt blocks ~f:(fun i -> i <> 1);
  ignore (Rt.gc_collect rt : Rt.Gc_stats.t);
  let seen = ref [] in
  Rt.For_testing.heap_iter rt ~f:(fun block ->
    seen := Nativeint_u.to_int (Addr.to_word block) :: !seen);
  let expected =
    [ 0; 2; 3; 4 ]
    |> List.map ~f:(fun i -> Nativeint_u.to_int (Addr.to_word blocks.(i)))
    |> Int.Set.of_list
  in
  let actual = Int.Set.of_list !seen in
  let exact_match = List.length !seen = 4 && Set.equal actual expected in
  Rt.destroy rt;
  print_s [%message "" (exact_match : bool)];
  [%expect {| (exact_match true) |}]
;;

let%expect_test "small vs large boundary (1024 vs 1025 words)" =
  let rt = Rt.create ~gc_config:manual () in
  let largest_small = Rt.gc_alloc rt (scanned 1024) in
  let smallest_large = Rt.gc_alloc rt (scanned 1025) in
  let odd = Rt.gc_alloc rt (scanned 9) in
  print_s
    [%message
      ""
        ~largest_small_end:
          (Addr.equal
             (Rt.heap_block_start rt (Addr.add largest_small ((1024 * 8) - 1)))
             largest_small
           : bool)
        ~largest_small_past:
          (Addr.is_null
             (Rt.heap_block_start rt (Addr.add largest_small (1024 * 8)))
           : bool)
        ~smallest_large_end:
          (Addr.equal
             (Rt.heap_block_start rt (Addr.add smallest_large (1024 * 8)))
             smallest_large
           : bool)
        ~smallest_large_past:
          (Addr.is_null
             (Rt.heap_block_start rt (Addr.add smallest_large (1025 * 8)))
           : bool)
        ~odd_slack_is_null:
          (Addr.is_null (Rt.heap_block_start rt (Addr.add odd (9 * 8))) : bool)
        ~invariants:(Rt.check_invariants rt : unit Or_error.t)];
  Rt.destroy rt;
  [%expect
    {|
    ((largest_small_end true) (largest_small_past true) (smallest_large_end true)
     (smallest_large_past true) (odd_slack_is_null true) (invariants (Ok ())))
    |}]
;;

let%expect_test "a large block spanning many pages (1 MiB) and arena-overflow \
                 (> 4 MiB)"
  =
  let rt = Rt.create ~gc_config:manual () in
  (* 1 MiB of fields: 17 pages with descriptor and header. *)
  let words = 1 lsl 17 in
  let block = Rt.gc_alloc rt (scanned words) in
  let resolves blk offset =
    Addr.equal (Rt.heap_block_start rt (Addr.add blk offset)) blk
  in
  let is_null blk offset =
    Addr.is_null (Rt.heap_block_start rt (Addr.add blk offset))
  in
  let mib_page_boundaries =
    List.for_all (List.range 1 17) ~f:(fun page ->
      resolves block ((page * 65536) - 32))
  in
  let mib_ok =
    resolves block 0
    && mib_page_boundaries
    && resolves block ((words * 8) - 1)
    && is_null block (words * 8)
  in
  (* > 4 MiB block (600_000 words = 4.8 MiB): gets its own dedicated chunk
     outside the 4 MiB arenas. *)
  let huge_words = 600_000 in
  let huge = Rt.gc_alloc rt (scanned ~scalar:huge_words huge_words) in
  Memory.store_64 (Addr.add huge ((huge_words - 1) * 8)) #987654321L;
  let root = Rt.shadow_push rt ~slots:1 in
  Memory.store_addr root (Addr.add huge (300_000 * 8));
  let huge_ok =
    resolves huge 0
    && resolves huge (300_000 * 8)
    && resolves huge ((huge_words * 8) - 1)
    && is_null huge (huge_words * 8)
  in
  (* Collect: 1 MiB block freed, 4.8 MiB block kept via interior pointer. *)
  let stats1 = Rt.gc_collect rt in
  let inv1 = Rt.check_invariants rt in
  let mib_freed = is_null block 0 in
  let huge_kept =
    Rt.heap_is_live rt huge
    && Int64_u.to_int (Memory.load_64 (Addr.add huge ((huge_words - 1) * 8)))
       = 987654321
  in
  Rt.shadow_pop_frame rt;
  let stats2 = Rt.gc_collect rt in
  let inv2 = Rt.check_invariants rt in
  let huge_freed = is_null huge 0 in
  Rt.destroy rt;
  print_s
    [%message
      ""
        (mib_ok : bool)
        (huge_ok : bool)
        (stats1 : Rt.Gc_stats.t)
        (inv1 : unit Or_error.t)
        (mib_freed : bool)
        (huge_kept : bool)
        (stats2 : Rt.Gc_stats.t)
        (inv2 : unit Or_error.t)
        (huge_freed : bool)];
  [%expect
    {|
    ((mib_ok true) (huge_ok true)
     (stats1
      ((collections 1) (marked_blocks 1) (marked_words 600000) (freed_blocks 1)
       (freed_words 131072) (live_words 600000)))
     (inv1 (Ok ())) (mib_freed true) (huge_kept true)
     (stats2
      ((collections 2) (marked_blocks 0) (marked_words 0) (freed_blocks 1)
       (freed_words 600000) (live_words 0)))
     (inv2 (Ok ())) (huge_freed true))
    |}]
;;

let%expect_test "large blocks freed and allocated again" =
  let rt = Rt.create ~gc_config:manual () in
  let rounds =
    List.init 4 ~f:(fun round ->
      let words = 1500 + (round * 2000) in
      let block = Rt.gc_alloc rt (scanned words) in
      let found = Addr.equal (Rt.heap_block_start rt block) block in
      let stats = Rt.gc_collect rt in
      let freed = Addr.is_null (Rt.heap_block_start rt block) in
      round, words, found, stats.freed_words, freed)
  in
  Rt.destroy rt;
  List.iter rounds ~f:(fun r ->
    print_s [%sexp (r : int * int * bool * int * bool)]);
  [%expect
    {|
    (0 1500 true 1500 true)
    (1 3500 true 3500 true)
    (2 5500 true 5500 true)
    (3 7500 true 7500 true)
    |}]
;;

let%expect_test "a rooted large block survives sweep" =
  let rt = Rt.create ~gc_config:manual () in
  let block = Rt.gc_alloc rt (scanned 2000) in
  let root = Rt.shadow_push rt ~slots:1 in
  Memory.store_addr root block;
  let stats1 = Rt.gc_collect rt in
  let header = Header.load block in
  let start_ok = Addr.equal (Rt.heap_block_start rt block) block in
  let interior_ok =
    Addr.equal (Rt.heap_block_start rt (Addr.add block 8000)) block
  in
  Rt.shadow_pop_frame rt;
  let stats2 = Rt.gc_collect rt in
  Rt.destroy rt;
  print_s
    [%message
      ""
        (stats1 : Rt.Gc_stats.t)
        (header : Header.t)
        (start_ok : bool)
        (interior_ok : bool)
        (stats2 : Rt.Gc_stats.t)];
  [%expect
    {|
    ((stats1
      ((collections 1) (marked_blocks 1) (marked_words 2000) (freed_blocks 0)
       (freed_words 0) (live_words 2000)))
     (header (Scanned (size_words 2000) (scalar_words 0) (color Unmarked)))
     (start_ok true) (interior_ok true)
     (stats2
      ((collections 2) (marked_blocks 0) (marked_words 0) (freed_blocks 1)
       (freed_words 2000) (live_words 0))))
    |}]
;;

let%expect_test "sweeping bytes blocks counts their words" =
  let rt = Rt.create ~gc_config:manual () in
  let kept = Rt.gc_alloc rt (Header.bytes ~length:9 Unmarked) in
  let _freed = Rt.gc_alloc rt (Header.bytes ~length:1 Unmarked) in
  let _freed_large = Rt.gc_alloc rt (Header.bytes ~length:10_000 Unmarked) in
  let root = Rt.shadow_push rt ~slots:1 in
  Memory.store_addr root kept;
  let stats = Rt.gc_collect rt in
  Rt.destroy rt;
  print_s [%sexp (stats : Rt.Gc_stats.t)];
  [%expect
    {|
    ((collections 1) (marked_blocks 1) (marked_words 2) (freed_blocks 2)
     (freed_words 1251) (live_words 2))
    |}]
;;

let%expect_test "destroy" =
  let rt = Rt.create ~gc_config:manual () in
  let block = Rt.gc_alloc rt (scanned 2) in
  let _large = Rt.gc_alloc rt (scanned 2000) in
  Rt.destroy rt;
  print_s
    [%message
      ""
        ~live_blocks:(Rt.heap_live_blocks rt : int)
        ~live_words:(Rt.heap_live_words rt : int)
        ~block_null:(Addr.is_null (Rt.heap_block_start rt block) : bool)
        ~again:(Or_error.try_with (fun () -> Rt.destroy rt) : unit Or_error.t)
        ~alloc:
          (Or_error.try_with (fun () ->
             ignore (Rt.gc_alloc rt (scanned 1) : Addr.t))
           : unit Or_error.t)];
  [%expect
    {|
    ((live_blocks 0) (live_words 0) (block_null true) (again (Ok ()))
     (alloc (Error ("Rt: destroyed" (name gc_alloc)))))
    |}]
;;
