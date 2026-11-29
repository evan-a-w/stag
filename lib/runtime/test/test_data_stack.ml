open! Import
module Addr = Memory.Addr

let scanned ~size ~scalars =
  Header.scanned ~size_words:size ~scalar_words:scalars Unmarked
;;

let word block i = Addr.add block (i * 8)
let manual = { Rt.Gc_config.space_overhead = 100; min_words = Int.max_value }

let normalize_addrs s =
  let len = String.length s in
  let buf = Buffer.create len in
  let is_hex c =
    Char.is_digit c
    || (Char.( >= ) c 'a' && Char.( <= ) c 'f')
    || (Char.( >= ) c 'A' && Char.( <= ) c 'F')
  in
  let rec loop i =
    if i >= len
    then ()
    else if i + 2 < len
            && Char.equal s.[i] '0'
            && Char.equal s.[i + 1] 'x'
            && is_hex s.[i + 2]
    then (
      Buffer.add_string buf "<addr>";
      let rec skip j =
        if j < len && is_hex s.[j] then skip (j + 1) else loop j
      in
      skip (i + 2))
    else (
      Buffer.add_char buf s.[i];
      loop (i + 1))
  in
  loop 0;
  Buffer.contents buf
;;

let check_invariants_sexp rt =
  match Rt.check_invariants rt with
  | Ok () -> [%sexp Ok ()]
  | Error err ->
    [%sexp Error (normalize_addrs (Error.to_string_hum err) : string)]
;;

let ds_headers rt =
  let acc = ref [] in
  Rt.For_testing.data_stack_iter rt ~f:(fun block ->
    acc := Header.sexp_of_t (Header.load block) :: !acc);
  List.rev !acc
;;

let%expect_test "regions nest" =
  let rt = Rt.create ~gc_config:manual () in
  let outer = Rt.region_enter rt in
  let a = Rt.region_alloc rt (scanned ~size:2 ~scalars:1) in
  let inner = Rt.region_enter rt in
  let _ = Rt.region_alloc rt (Header.bytes ~length:3 Marked) in
  let _ = Rt.region_alloc rt (scanned ~size:1 ~scalars:0) in
  print_s
    [%message
      ""
        (outer : Rt.Region_mark.t)
        (inner : Rt.Region_mark.t)
        ~depth:(Rt.data_stack_depth rt : int)];
  print_s [%sexp (ds_headers rt : Sexp.t list)];
  Rt.region_exit rt inner;
  print_s [%sexp (ds_headers rt : Sexp.t list)];
  (* Reused, and zeroed. *)
  Memory.store_64 (word a 1) #99L;
  Memory.store_64 (Addr.add a 24) #99L;
  let b = Rt.region_alloc rt (scanned ~size:2 ~scalars:0) in
  print_s
    [%message
      ""
        ~reused:(Addr.diff b a : int)
        ~zeroed:(Int64_u.to_int (Memory.load_64 b) : int)];
  Rt.region_exit rt outer;
  print_s
    [%message
      ""
        ~blocks:(ds_headers rt : Sexp.t list)
        ~depth:(Rt.data_stack_depth rt : int)];
  Rt.destroy rt;
  [%expect
    {|
    ((outer ((depth 1) (generation 1))) (inner ((depth 2) (generation 1)))
     (depth 2))
    ((Scanned (size_words 2) (scalar_words 1) (color Unmarked))
     (Bytes (length 3) (color Unmarked))
     (Scanned (size_words 1) (scalar_words 0) (color Unmarked)))
    ((Scanned (size_words 2) (scalar_words 1) (color Unmarked)))
    ((reused 24) (zeroed 0))
    ((blocks ()) (depth 0))
    |}]
;;

let%expect_test "zero-size blocks are the static ones" =
  let rt = Rt.create ~gc_config:manual () in
  print_s
    [%message
      ""
        ~same:
          ([ Addr.equal
               (Rt.region_alloc rt (scanned ~size:0 ~scalars:0))
               (Rt.empty_block ())
           ; Addr.equal
               (Rt.region_alloc rt (Header.bytes ~length:0 Unmarked))
               (Rt.empty_bytes ())
           ]
           : bool list)
        ~blocks:(ds_headers rt : Sexp.t list)];
  Rt.destroy rt;
  [%expect {| ((same (true true)) (blocks ())) |}]
;;

let%expect_test "segments: blocks never move, large ones get their own" =
  let rt = Rt.create ~gc_config:manual () in
  let mark = Rt.region_enter rt in
  (* 3000 words (~24 KiB) each: two fit in a 64 KiB segment, so 5 span 3
     segments. *)
  let blocks = Array.create ~len:5 (Addr.null ()) in
  for i = 0 to 4 do
    blocks.(i) <- Rt.region_alloc rt (scanned ~size:3000 ~scalars:3000);
    Memory.store_64 blocks.(i) (Int64_u.of_int i)
  done;
  (* 10,000 words (~80 KiB): larger than a 64 KiB segment, gets its own. *)
  let large = Rt.region_alloc rt (scanned ~size:10_000 ~scalars:10_000) in
  let after = Rt.region_alloc rt (scanned ~size:1 ~scalars:1) in
  print_s [%sexp (ds_headers rt : Sexp.t list)];
  print_s
    [%message
      ""
        ~still:
          (List.init 5 ~f:(fun i -> Int64_u.to_int (Memory.load_64 blocks.(i)))
           : int list)
        ~segments:(Rt.data_stack_segment_count rt : int)
        ~contains:
          ([ Rt.data_stack_contains rt large
           ; Rt.data_stack_contains rt after
           ; Rt.data_stack_contains rt (Addr.null ())
           ; Rt.data_stack_contains rt (Rt.empty_block ())
           ]
           : bool list)];
  (* Back to the start: segments are kept and reused; one too small for a large
     block is replaced. *)
  Rt.region_exit rt mark;
  let _ = Rt.region_alloc rt (scanned ~size:3000 ~scalars:3000) in
  let _ = Rt.region_alloc rt (scanned ~size:12_000 ~scalars:12_000) in
  print_s
    [%message
      ""
        ~blocks:(ds_headers rt : Sexp.t list)
        ~segments:(Rt.data_stack_segment_count rt : int)
        ~invariants:(check_invariants_sexp rt : Sexp.t)];
  Rt.destroy rt;
  [%expect
    {|
    ((Scanned (size_words 3000) (scalar_words 3000) (color Unmarked))
     (Scanned (size_words 3000) (scalar_words 3000) (color Unmarked))
     (Scanned (size_words 3000) (scalar_words 3000) (color Unmarked))
     (Scanned (size_words 3000) (scalar_words 3000) (color Unmarked))
     (Scanned (size_words 3000) (scalar_words 3000) (color Unmarked))
     (Scanned (size_words 10000) (scalar_words 10000) (color Unmarked))
     (Scanned (size_words 1) (scalar_words 1) (color Unmarked)))
    ((still (0 1 2 3 4)) (segments 5) (contains (true true false false)))
    ((blocks
      ((Scanned (size_words 3000) (scalar_words 3000) (color Unmarked))
       (Scanned (size_words 12000) (scalar_words 12000) (color Unmarked))))
     (segments 5) (invariants (Ok ())))
    |}]
;;

let%expect_test "marks in earlier segments and header/destroy errors" =
  let rt = Rt.create ~gc_config:manual () in
  let _ = Rt.region_alloc rt (scanned ~size:5000 ~scalars:5000) in
  let in_first = Rt.region_enter rt in
  let _ = Rt.region_alloc rt (scanned ~size:5000 ~scalars:5000) in
  let _ = Rt.region_alloc rt (scanned ~size:5000 ~scalars:5000) in
  let in_second = Rt.region_enter rt in
  let try_exit mark =
    print_s
      [%sexp
        (Or_error.try_with (fun () -> Rt.region_exit rt mark) : unit Or_error.t)]
  in
  try_exit in_first;
  print_s [%message "" ~blocks:(ds_headers rt : Sexp.t list)];
  (* Exited: a later mark is no longer live. *)
  try_exit in_second;
  print_s
    [%sexp
      (Or_error.try_with (fun () ->
         ignore (Rt.region_alloc rt (Header.free ~size_words:1) : Addr.t))
       : unit Or_error.t)];
  print_s
    [%sexp
      (Or_error.try_with (fun () ->
         ignore (Rt.region_alloc rt (Header.handle ~refs:0) : Addr.t))
       : unit Or_error.t)];
  Rt.destroy rt;
  print_s
    [%sexp
      (Or_error.try_with (fun () ->
         ignore (Rt.region_alloc rt (scanned ~size:1 ~scalars:1) : Addr.t))
       : unit Or_error.t)];
  print_s
    [%sexp
      (Or_error.try_with (fun () -> Rt.region_exit rt in_first)
       : unit Or_error.t)];
  [%expect
    {|
    (Ok ())
    (blocks ((Scanned (size_words 5000) (scalar_words 5000) (color Unmarked))))
    (Error ("Rt.region_exit: not a live mark" (mark ((depth 2) (generation 1)))))
    (Error
     ("Rt.region_alloc: a Free header"
      (header (Free (size_words 1) (color Unmarked)))))
    (Error
     ("Rt.region_alloc: a Handle header"
      (header (Handle (size_words 1) (color Unmarked)))))
    (Error ("Rt: destroyed" (name region_alloc)))
    (Error ("Rt: destroyed" (name region_exit)))
    |}]
;;

let%expect_test "the GC: data-stack blocks root heap blocks until their region \
                 exits"
  =
  let rt = Rt.create ~gc_config:manual () in
  let collect () =
    print_s [%sexp (Rt.gc_collect rt : Rt.Gc_stats.t)];
    print_s (check_invariants_sexp rt)
  in
  let mark = Rt.region_enter rt in
  (* [local] is [scalar; ptr; ptr]: its scalar looks like a pointer to [a], and
     is not followed. *)
  let local = Rt.region_alloc rt (scanned ~size:3 ~scalars:1) in
  let other_local = Rt.region_alloc rt (scanned ~size:1 ~scalars:0) in
  let a = Rt.gc_alloc rt (scanned ~size:1 ~scalars:1) in
  let b = Rt.gc_alloc rt (scanned ~size:1 ~scalars:0) in
  let c = Rt.gc_alloc rt (scanned ~size:1 ~scalars:1) in
  Memory.store_addr local a;
  Memory.store_addr (word local 1) b;
  Memory.store_addr (word local 2) other_local;
  Memory.store_addr other_local c;
  (* [b] points to [c] too. *)
  Memory.store_addr b c;
  (* Bytes are not scanned either. *)
  let bytes = Rt.region_alloc rt (Header.bytes ~length:8 Unmarked) in
  Memory.store_addr bytes a;
  collect ();
  Rt.region_exit rt mark;
  collect ();
  Rt.destroy rt;
  [%expect
    {|
    ((collections 1) (marked_blocks 2) (marked_words 2) (freed_blocks 1)
     (freed_words 1) (live_words 2))
    (Ok ())
    ((collections 2) (marked_blocks 0) (marked_words 0) (freed_blocks 2)
     (freed_words 2) (live_words 0))
    (Ok ())
    |}]
;;

let%expect_test "check_invariants: nothing but the data stack points into it" =
  let rt = Rt.create ~gc_config:manual () in
  let frame = Rt.shadow_push rt ~slots:1 in
  let local = Rt.region_alloc rt (scanned ~size:1 ~scalars:0) in
  let block = Rt.gc_alloc rt (scanned ~size:1 ~scalars:0) in
  let static_block = Rt.static_alloc rt (scanned ~size:1 ~scalars:0) in
  Memory.store_addr frame block;
  (* A shadow root may point into the data stack. *)
  let frame2 = Rt.shadow_push rt ~slots:1 in
  Memory.store_addr frame2 local;
  let check () = print_s (check_invariants_sexp rt) in
  check ();
  (* Heap block pointing into data stack. *)
  Memory.store_addr block local;
  check ();
  Memory.store_addr block (Addr.null ());
  (* Static block pointing into data stack. *)
  Memory.store_addr static_block local;
  check ();
  Memory.store_addr static_block (Addr.null ());
  (* A data-stack block pointing into the heap but to no live block. *)
  let local2 = Rt.region_alloc rt (scanned ~size:1 ~scalars:0) in
  Memory.store_addr local2 (Addr.add block 8);
  check ();
  Memory.store_addr local2 (Addr.null ());
  check ();
  Rt.destroy rt;
  [%expect
    {|
    (Ok ())
    (Error "heap block[0] word[0]: forbidden pointer into data stack (<addr>)")
    (Error "static block[0] word[0]: forbidden pointer into data stack (<addr>)")
    (Error
     "data_stack block[1] word[0]: pointer into heap (<addr>) does not point to an allocated block")
    (Ok ())
    |}]
;;

let%expect_test "stale and out-of-order marks raise" =
  let rt = Rt.create ~gc_config:manual () in
  let try_exit name mark =
    print_s
      [%message
        name
          ~_:
            (Or_error.try_with (fun () -> Rt.region_exit rt mark)
             : unit Or_error.t)]
  in
  (* [m1] is stale once [m0] exits, though a later block covers where it was. *)
  let m0 = Rt.region_enter rt in
  let _ = Rt.region_alloc rt (scanned ~size:2 ~scalars:2) in
  let m1 = Rt.region_enter rt in
  try_exit "m0" m0;
  let _ = Rt.region_alloc rt (scanned ~size:4 ~scalars:4) in
  try_exit "stale m1" m1;
  (* In an earlier segment: entered in segment 0, exited after growing. *)
  let a = Rt.region_enter rt in
  let _ = Rt.region_alloc rt (scanned ~size:5000 ~scalars:5000) in
  let b = Rt.region_enter rt in
  let _ = Rt.region_alloc rt (scanned ~size:5000 ~scalars:5000) in
  let _ = Rt.region_alloc rt (scanned ~size:5000 ~scalars:5000) in
  try_exit "a" a;
  let _ = Rt.region_enter rt in
  try_exit "stale b, at the same depth as a new region" b;
  (* Exiting an outer region exits those in it. *)
  let outer = Rt.region_enter rt in
  let inner = Rt.region_enter rt in
  try_exit "outer" outer;
  try_exit "inner, exited with it" inner;
  print_s [%message "" ~blocks:(ds_headers rt : Sexp.t list)];
  Rt.destroy rt;
  print_s
    [%sexp
      (Or_error.try_with (fun () ->
         ignore (Rt.region_enter rt : Rt.Region_mark.t))
       : unit Or_error.t)];
  [%expect
    {|
    (m0 (Ok ()))
    ("stale m1"
     (Error
      ("Rt.region_exit: not a live mark" (mark ((depth 2) (generation 1))))))
    (a (Ok ()))
    ("stale b, at the same depth as a new region"
     (Error
      ("Rt.region_exit: not a live mark" (mark ((depth 2) (generation 2))))))
    (outer (Ok ()))
    ("inner, exited with it"
     (Error
      ("Rt.region_exit: not a live mark" (mark ((depth 3) (generation 1))))))
    (blocks ((Scanned (size_words 4) (scalar_words 4) (color Unmarked))))
    (Error ("Rt: destroyed" (name region_enter)))
    |}]
;;

let%expect_test "live_contains" =
  let rt = Rt.create ~gc_config:manual () in
  let mark = Rt.region_enter rt in
  let a = Rt.region_alloc rt (scanned ~size:2 ~scalars:2) in
  let b = Rt.region_alloc rt (scanned ~size:5 ~scalars:5) in
  let show () =
    print_s
      [%message
        ""
          ~a:(Rt.data_stack_live_contains rt a : bool)
          ~a_header:(Rt.data_stack_live_contains rt (Addr.add a (-8)) : bool)
          ~b:(Rt.data_stack_live_contains rt b : bool)
          ~past_b:(Rt.data_stack_live_contains rt (word b 5) : bool)
          ~contains_b:(Rt.data_stack_contains rt b : bool)]
  in
  show ();
  Rt.region_exit rt mark;
  show ();
  Rt.destroy rt;
  [%expect
    {|
    ((a true) (a_header true) (b true) (past_b false) (contains_b true))
    ((a false) (a_header false) (b false) (past_b false) (contains_b true))
    |}]
;;

let%expect_test "check_invariants: dangling pointers into the data stack, and \
                 a broken walk"
  =
  let rt = Rt.create ~gc_config:manual () in
  let global = Rt.alloc_global rt (Layout.of_shape Ptr |> ok_exn) in
  let frame = Rt.shadow_push rt ~slots:1 in
  let check () = print_s (check_invariants_sexp rt) in
  let mark = Rt.region_enter rt in
  let old = Rt.region_alloc rt (scanned ~size:1 ~scalars:0) in
  let inner = Rt.region_enter rt in
  let young = Rt.region_alloc rt (scanned ~size:1 ~scalars:0) in
  Memory.store_addr frame young;
  Memory.store_addr old young;
  check ();
  (* After [young]'s region exits, frame and old both dangle. *)
  Rt.region_exit rt inner;
  check ();
  (* clear_dead_region_ptrs clears the dangling shadow slot. *)
  Rt.clear_dead_region_ptrs rt frame ~count:1;
  (* [old] still dangles to [young]. *)
  check ();
  Memory.store_addr old (Addr.null ());
  (* A global may never point into the data stack. *)
  Memory.store_addr (Rt.Global.ptrs global) old;
  check ();
  Memory.store_addr (Rt.Global.ptrs global) (Addr.null ());
  check ();
  (* A header the walk can't step over: overwritten by a program bug. *)
  Header.store old (Header.scanned ~size_words:100 ~scalar_words:100 Unmarked);
  check ();
  Header.store old (Header.free ~size_words:1);
  check ();
  Header.store old (Header.scanned ~size_words:1 ~scalar_words:0 Marked);
  check ();
  Header.store old (scanned ~size:1 ~scalars:0);
  Rt.region_exit rt mark;
  Rt.remove_global rt global;
  Rt.destroy rt;
  [%expect
    {|
    (Ok ())
    (Error
     "shadow_stack[0]: dangling pointer into data stack past live top (<addr>)")
    (Error
     "data_stack block[0] word[0]: dangling pointer into data stack past live top (<addr>)")
    (Error "global[0][0]: forbidden pointer into data stack (<addr>)")
    (Ok ())
    (Error "data_stack segment[0]: block[0] overruns segment end")
    (Error "data_stack block[0]: invalid kind 2")
    (Error "data_stack block[0]: expected Unmarked, got color 1")
    |}]
;;

let%expect_test "the GC ignores stale blocks in a reused segment" =
  let rt = Rt.create ~gc_config:manual () in
  let mark = Rt.region_enter rt in
  (* Fill multiple 64 KiB segments with blocks pointing to heap blocks. *)
  for _ = 1 to 6 do
    let local = Rt.region_alloc rt (scanned ~size:3000 ~scalars:2998) in
    Memory.store_addr
      (word local 2998)
      (Rt.gc_alloc rt (scanned ~size:1 ~scalars:1));
    Memory.store_addr
      (word local 2999)
      (Rt.gc_alloc rt (scanned ~size:1 ~scalars:1))
  done;
  let segments_before = Rt.data_stack_segment_count rt in
  Rt.region_exit rt mark;
  (* Regrow over the same segments with smaller blocks: the old ones' words are
     still there past each block and must not be read. *)
  let mark = Rt.region_enter rt in
  for _ = 1 to 5 do
    ignore (Rt.region_alloc rt (scanned ~size:1000 ~scalars:1000) : Addr.t)
  done;
  let stats = Rt.gc_collect rt in
  let inv = check_invariants_sexp rt in
  let segments_after = Rt.data_stack_segment_count rt in
  Rt.region_exit rt mark;
  Rt.destroy rt;
  print_s
    [%message
      ""
        (segments_before : int)
        (segments_after : int)
        (stats : Rt.Gc_stats.t)
        (inv : Sexp.t)];
  [%expect
    {|
    ((segments_before 3) (segments_after 3)
     (stats
      ((collections 1) (marked_blocks 0) (marked_words 0) (freed_blocks 12)
       (freed_words 12) (live_words 0)))
     (inv (Ok ())))
    |}]
;;
