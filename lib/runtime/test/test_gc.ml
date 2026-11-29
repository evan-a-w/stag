open! Import
module Addr = Memory.Addr

(* Collections only when asked for. *)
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

let check rt = Rt.check_invariants rt |> ok_exn

(* Collects, printing the stats, checking the invariants after. *)
let collect rt =
  let stats = Rt.gc_collect rt in
  print_s [%sexp (stats : Rt.Gc_stats.t)];
  check rt
;;

(* A block of [scalars] scalar words, then [ptrs] pointer words. *)
let alloc ?(scalars = 0) rt ~ptrs =
  Rt.gc_alloc
    rt
    (Header.scanned ~size_words:(scalars + ptrs) ~scalar_words:scalars Unmarked)
;;

let word block i = Addr.add block (i * 8)
let set block i value = Memory.store_addr (word block i) value
let set_int block i n = Memory.store_64 (word block i) (Int64_u.of_int n)
let get_int block i = Int64_u.to_int (Memory.load_64 (word block i))
let small n = Addr.of_word (Nativeint_u.of_int n)

let live_count rt =
  let n = ref 0 in
  Rt.For_testing.heap_iter rt ~f:(fun _ -> incr n);
  !n
;;

(* A list of [n] cells of [head; tail], [first] first, rooted nowhere. *)
let list rt ~n ~first =
  let roots = Rt.shadow_push rt ~slots:1 in
  for i = n - 1 downto 0 do
    let cell = alloc rt ~scalars:1 ~ptrs:1 in
    set_int cell 0 (first + i);
    set cell 1 (Memory.load_addr roots);
    Memory.store_addr roots cell
  done;
  let head = Memory.load_addr roots in
  Rt.shadow_pop_frame rt;
  head
;;

let rec list_values cell =
  if Addr.is_null cell
  then []
  else get_int cell 0 :: list_values (Memory.load_addr (word cell 1))
;;

let%expect_test "lists: the rooted one is kept" =
  let rt = Rt.create ~gc_config:manual () in
  let root = Rt.shadow_push rt ~slots:1 in
  Memory.store_addr root (list rt ~n:4 ~first:10);
  let (_ : Addr.t) = list rt ~n:3 ~first:100 in
  print_s [%message "" ~live_before:(live_count rt : int)];
  collect rt;
  print_s
    [%message
      ""
        ~live_after:(live_count rt : int)
        ~values:(list_values (Memory.load_addr root) : int list)];
  (* Dropping the root frees it all. *)
  Memory.store_addr root (Addr.null ());
  collect rt;
  print_s [%message "" ~live_final:(live_count rt : int)];
  Rt.destroy rt;
  [%expect
    {|
    (live_before 7)
    ((collections 1) (marked_blocks 4) (marked_words 8) (freed_blocks 3)
     (freed_words 6) (live_words 8))
    ((live_after 4) (values (10 11 12 13)))
    ((collections 2) (marked_blocks 0) (marked_words 0) (freed_blocks 4)
     (freed_words 8) (live_words 0))
    (live_final 0)
    |}]
;;

let%expect_test "trees and cycles" =
  let rt = Rt.create ~gc_config:manual () in
  let roots = Rt.shadow_push rt ~slots:2 in
  (* A tree of depth 3, each node [left; right]. *)
  let rec tree depth =
    if depth = 0
    then Addr.null ()
    else (
      let node = alloc rt ~ptrs:2 in
      (* [node] must be rooted across the allocations below. *)
      let frame = Rt.shadow_push rt ~slots:1 in
      Memory.store_addr frame node;
      set node 0 (tree (depth - 1));
      set node 1 (tree (depth - 1));
      Rt.shadow_pop_frame rt;
      node)
  in
  Memory.store_addr roots (tree 3);
  (* A cycle of three, rooted, and another not. *)
  let cycle () =
    let a = alloc rt ~ptrs:1 in
    let b = alloc rt ~ptrs:1 in
    let c = alloc rt ~ptrs:1 in
    set a 0 b;
    set b 0 c;
    set c 0 a;
    a
  in
  Memory.store_addr (word roots 1) (cycle ());
  let (_ : Addr.t) = cycle () in
  collect rt;
  (* Unrooting the tree's left half. *)
  set (Memory.load_addr roots) 0 (Addr.null ());
  collect rt;
  Memory.store_addr (word roots 1) (Addr.null ());
  collect rt;
  Rt.destroy rt;
  [%expect
    {|
    ((collections 1) (marked_blocks 10) (marked_words 17) (freed_blocks 3)
     (freed_words 3) (live_words 17))
    ((collections 2) (marked_blocks 7) (marked_words 11) (freed_blocks 3)
     (freed_words 6) (live_words 11))
    ((collections 3) (marked_blocks 4) (marked_words 8) (freed_blocks 3)
     (freed_words 3) (live_words 8))
    |}]
;;

let%expect_test "interior pointers keep their block" =
  let rt = Rt.create ~gc_config:manual () in
  let roots = Rt.shadow_push rt ~slots:3 in
  let small_block = alloc rt ~ptrs:4 in
  (* 1500 words > 1024: a genuine large block in C's 64 KiB-page heap. *)
  let large = alloc rt ~ptrs:1500 in
  let target = alloc rt ~ptrs:0 ~scalars:1 in
  (* Into its last word, and into a large block's middle, which points to
     [target]'s only word. *)
  Memory.store_addr roots (word small_block 3);
  Memory.store_addr (word roots 1) (word large 750);
  set large 1499 (word target 0);
  let dead = alloc rt ~ptrs:4 in
  collect rt;
  print_s
    [%message
      ""
        ~live:(live_count rt : int)
        ~kept:
          (( Rt.heap_is_live rt small_block
           , Rt.heap_is_live rt large
           , Rt.heap_is_live rt target
           , Rt.heap_is_live rt dead )
           : bool * bool * bool * bool)];
  Rt.destroy rt;
  [%expect
    {|
    ((collections 1) (marked_blocks 3) (marked_words 1505) (freed_blocks 1)
     (freed_words 4) (live_words 1505))
    ((live 3) (kept (true true true false)))
    |}]
;;

let%expect_test "words that aren't pointers to blocks are left alone" =
  let rt = Rt.create ~gc_config:manual () in
  let foreign = Memory.Chunk.create ~bytes:64 ~align:8 in
  let atom = alloc rt ~ptrs:0 in
  let block = alloc rt ~ptrs:5 in
  let roots = Rt.shadow_push rt ~slots:1 in
  Memory.store_addr roots block;
  (* A niche value, a foreign pointer, a zero-size atom, the largest small
     value. *)
  set block 0 (small 3);
  set block 1 (Memory.Chunk.base foreign);
  set block 2 atom;
  set block 3 (small 4095);
  collect rt;
  print_s [%message "" ~live:(live_count rt : int)];
  (* Pointers into the heap but to no block are skipped, but break the
     invariant. *)
  let freed = alloc rt ~ptrs:1 in
  set block 4 (Addr.add block (-8));
  print_s (check_invariants_sexp rt);
  set block 4 freed;
  print_s [%sexp (Rt.gc_collect rt : Rt.Gc_stats.t)];
  print_s (check_invariants_sexp rt);
  Rt.destroy rt;
  Memory.Chunk.destroy foreign;
  [%expect
    {|
    ((collections 1) (marked_blocks 1) (marked_words 5) (freed_blocks 0)
     (freed_words 0) (live_words 5))
    (live 1)
    (Error
     "heap block[1] word[4]: pointer into heap (<addr>) does not point to an allocated block")
    ((collections 2) (marked_blocks 2) (marked_words 6) (freed_blocks 0)
     (freed_words 0) (live_words 6))
    (Ok ())
    |}]
;;

let%expect_test "scalars are not traced" =
  let rt = Rt.create ~gc_config:manual () in
  let block = alloc rt ~scalars:2 ~ptrs:1 in
  let other = alloc rt ~ptrs:0 ~scalars:1 in
  let roots = Rt.shadow_push rt ~slots:1 in
  Memory.store_addr roots block;
  (* [other]'s address, but in a scalar word. *)
  set block 0 other;
  set block 1 (word other 0);
  collect rt;
  print_s
    [%message
      ""
        ~live:(live_count rt : int)
        ~block_live:(Rt.heap_is_live rt block : bool)
        ~other_live:(Rt.heap_is_live rt other : bool)];
  Rt.destroy rt;
  [%expect
    {|
    ((collections 1) (marked_blocks 1) (marked_words 3) (freed_blocks 1)
     (freed_words 1) (live_words 3))
    ((live 1) (block_live true) (other_live false))
    |}]
;;

let%expect_test "bytes blocks are marked, not scanned" =
  let rt = Rt.create ~gc_config:manual () in
  let string = Rt.gc_alloc rt (Header.bytes ~length:20 Unmarked) in
  let other = alloc rt ~ptrs:0 ~scalars:1 in
  (* Bytes that happen to be a pointer. *)
  set string 0 other;
  let roots = Rt.shadow_push rt ~slots:1 in
  Memory.store_addr roots string;
  collect rt;
  print_s
    [%message
      ""
        ~live:(live_count rt : int)
        ~string_live:(Rt.heap_is_live rt string : bool)
        ~other_live:(Rt.heap_is_live rt other : bool)];
  Rt.destroy rt;
  [%expect
    {|
    ((collections 1) (marked_blocks 1) (marked_words 3) (freed_blocks 1)
     (freed_words 1) (live_words 3))
    ((live 1) (string_live true) (other_live false))
    |}]
;;

let%expect_test "globals are roots" =
  let rt = Rt.create ~gc_config:manual () in
  let static = Memory.Chunk.create ~bytes:16 ~align:8 in
  let global = Memory.Chunk.base static in
  Rt.For_testing.register_global_roots rt global ~count:1;
  Memory.store_addr global (list rt ~n:2 ~first:1);
  let (_ : Addr.t) = alloc rt ~ptrs:1 in
  collect rt;
  print_s [%sexp (list_values (Memory.load_addr global) : int list)];
  Rt.For_testing.unregister_global_roots rt global;
  collect rt;
  Rt.destroy rt;
  Memory.Chunk.destroy static;
  [%expect
    {|
    ((collections 1) (marked_blocks 2) (marked_words 4) (freed_blocks 1)
     (freed_words 1) (live_words 4))
    (1 2)
    ((collections 2) (marked_blocks 0) (marked_words 0) (freed_blocks 2)
     (freed_words 4) (live_words 0))
    |}]
;;

let%expect_test "immortal blocks are not traced" =
  let rt = Rt.create ~gc_config:manual () in
  let immortal =
    Rt.gc_alloc rt (Header.scanned ~size_words:2 ~scalar_words:0 Immortal)
  in
  let immortal' =
    Rt.gc_alloc rt (Header.scanned ~size_words:1 ~scalar_words:0 Immortal)
  in
  set immortal 0 immortal';
  check rt;
  let mortal = alloc rt ~ptrs:0 ~scalars:1 in
  set immortal 1 mortal;
  print_s (check_invariants_sexp rt);
  (* Unrooted, so freed, even though [immortal] points to it. *)
  print_s [%sexp (Rt.gc_collect rt : Rt.Gc_stats.t)];
  set immortal 1 (Addr.null ());
  check rt;
  print_s
    [%message
      ""
        ~live:(live_count rt : int)
        ~kept:
          (Rt.heap_is_live rt immortal && Rt.heap_is_live rt immortal' : bool)];
  Rt.destroy rt;
  [%expect
    {|
    (Error
     "heap block[2] word[1]: immortal block points to mortal block (<addr>)")
    ((collections 1) (marked_blocks 0) (marked_words 0) (freed_blocks 1)
     (freed_words 1) (live_words 3))
    ((live 2) (kept true))
    |}]
;;

let%expect_test "a wide block grows the mark stack" =
  let rt = Rt.create ~gc_config:manual () in
  let roots = Rt.shadow_push rt ~slots:1 in
  let wide = alloc rt ~ptrs:3000 in
  Memory.store_addr roots wide;
  for i = 0 to 2999 do
    let leaf = alloc rt ~ptrs:1 in
    set wide i leaf
  done;
  let before = Rt.For_testing.mark_stack_capacity rt in
  collect rt;
  let after = Rt.For_testing.mark_stack_capacity rt in
  Rt.destroy rt;
  print_s [%message "" (before : int) (after : int)];
  [%expect
    {|
    ((collections 1) (marked_blocks 3001) (marked_words 6000) (freed_blocks 0)
     (freed_words 0) (live_words 6000))
    ((before 1024) (after 4096))
    |}]
;;

let%expect_test "a deep chain" =
  let rt = Rt.create ~gc_config:manual () in
  let head = list rt ~n:100_000 ~first:0 in
  let roots = Rt.shadow_push rt ~slots:1 in
  Memory.store_addr roots head;
  collect rt;
  let values = list_values (Memory.load_addr roots) in
  let cap = Rt.For_testing.mark_stack_capacity rt in
  Rt.destroy rt;
  print_s
    [%message
      ""
        ~length:(List.length values : int)
        ~in_order:(List.equal Int.equal values (List.range 0 100_000) : bool)
        ~mark_stack_capacity:(cap : int)];
  [%expect
    {|
    ((collections 1) (marked_blocks 100000) (marked_words 200000)
     (freed_blocks 0) (freed_words 0) (live_words 200000))
    ((length 100000) (in_order true) (mark_stack_capacity 1024))
    |}]
;;

let%expect_test "the policy" =
  let config = { Rt.Gc_config.space_overhead = 100; min_words = 100 } in
  let rt = Rt.create ~gc_config:config () in
  let roots = Rt.shadow_push rt ~slots:1 in
  let allocate_garbage n =
    for _ = 1 to n do
      ignore (alloc rt ~ptrs:1 : Addr.t)
    done
  in
  (* Nothing live: a collection every [min_words]. *)
  allocate_garbage 1000;
  print_s [%message "" ~collections:(Rt.gc_collections rt : int)];
  (* 1000 words live: every ~1500 footprint words. *)
  Memory.store_addr roots (list rt ~n:500 ~first:0);
  let collections = Rt.gc_collections rt in
  allocate_garbage 5000;
  print_s
    [%message
      ""
        ~collections:(Rt.gc_collections rt - collections : int)
        ~live:(List.length (list_values (Memory.load_addr roots)) : int)];
  check rt;
  Rt.destroy rt;
  [%expect {|
    (collections 19)
    ((collections 7) (live 500))
    |}]
;;

let%expect_test "collecting allocates the same however much is live" =
  let allocated_by_collect ~n =
    let rt = Rt.create ~gc_config:manual () in
    let roots = Rt.shadow_push rt ~slots:1 in
    Memory.store_addr roots (list rt ~n ~first:0);
    let (_ : Addr.t) = list rt ~n ~first:0 in
    (* Once to settle the free lists' pages. *)
    ignore (Rt.gc_collect rt : Rt.Gc_stats.t);
    let before = Gc.minor_words () in
    ignore (Rt.gc_collect rt : Rt.Gc_stats.t);
    let diff = Gc.minor_words () - before in
    Rt.destroy rt;
    diff
  in
  print_s
    [%message
      ""
        ~small:(allocated_by_collect ~n:10 : int)
        ~large:(allocated_by_collect ~n:100_000 : int)];
  [%expect {| ((small 7) (large 7)) |}]
;;

let%expect_test "destroy" =
  let rt = Rt.create () in
  Rt.destroy rt;
  let try_ f = print_s [%sexp (Or_error.try_with f : unit Or_error.t)] in
  try_ (fun () -> ignore (Rt.gc_collect rt : Rt.Gc_stats.t));
  try_ (fun () ->
    ignore
      (Rt.gc_alloc rt (Header.scanned ~size_words:1 ~scalar_words:0 Unmarked)
       : Memory.Addr.t));
  (* Destroy is idempotent on Rt. *)
  try_ (fun () -> Rt.destroy rt);
  [%expect
    {|
    (Error ("Rt: destroyed" (name gc_collect)))
    (Error ("Rt: destroyed" (name gc_alloc)))
    (Ok ())
    |}]
;;
