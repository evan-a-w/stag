open! Import
module Addr = Memory.Addr

let word n = Addr.of_word (Nativeint_u.of_int n)
let int_of addr = Nativeint_u.to_int (Addr.to_word addr)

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

let manual = { Rt.Gc_config.space_overhead = 100; min_words = Int.max_value }

let%expect_test "registered global roots keep heap blocks alive until \
                 unregistered"
  =
  let rt = Rt.create ~gc_config:manual () in
  let chunk = Memory.Chunk.create ~bytes:80 ~align:8 in
  let base = Memory.Chunk.base chunk in
  let slot i = Addr.add base (i * 8) in
  let blocks = Array.create ~len:5 (Addr.null ()) in
  for i = 0 to 4 do
    let b =
      Rt.gc_alloc rt (Header.scanned ~size_words:2 ~scalar_words:2 Unmarked)
    in
    Memory.store_64 b (Int64_u.of_int (1000 + i));
    Memory.store_addr (slot i) (if i = 2 then Addr.add b 8 else b);
    blocks.(i) <- b
  done;
  let unrooted =
    Rt.gc_alloc rt (Header.scanned ~size_words:1 ~scalar_words:1 Unmarked)
  in
  Rt.For_testing.register_global_roots rt base ~count:5;
  let stats1 = Rt.gc_collect rt in
  let inv1 = check_invariants_sexp rt in
  let live1 =
    List.init 5 ~f:(fun i -> Rt.heap_is_live rt blocks.(i))
    @ [ Rt.heap_is_live rt unrooted ]
  in
  (* Clear slot 3 and collect: only block 3 is freed. *)
  Memory.store_addr (slot 3) (Addr.null ());
  let stats2 = Rt.gc_collect rt in
  let inv2 = check_invariants_sexp rt in
  (* Unregister the global root range: remaining 4 blocks are freed. *)
  Rt.For_testing.unregister_global_roots rt base;
  let stats3 = Rt.gc_collect rt in
  let inv3 = check_invariants_sexp rt in
  (* Re-registering works, and negative count raises. *)
  let neg_err =
    Or_error.try_with (fun () ->
      Rt.For_testing.register_global_roots rt base ~count:(-1))
  in
  Rt.destroy rt;
  Memory.Chunk.destroy chunk;
  print_s
    [%message
      ""
        (stats1 : Rt.Gc_stats.t)
        (inv1 : Sexp.t)
        (live1 : bool list)
        (stats2 : Rt.Gc_stats.t)
        (inv2 : Sexp.t)
        (stats3 : Rt.Gc_stats.t)
        (inv3 : Sexp.t)
        (neg_err : unit Or_error.t)];
  [%expect
    {|
    ((stats1
      ((collections 1) (marked_blocks 5) (marked_words 10) (freed_blocks 1)
       (freed_words 1) (live_words 10)))
     (inv1 (Ok ())) (live1 (true true true true true false))
     (stats2
      ((collections 2) (marked_blocks 4) (marked_words 8) (freed_blocks 1)
       (freed_words 2) (live_words 8)))
     (inv2 (Ok ()))
     (stats3
      ((collections 3) (marked_blocks 0) (marked_words 0) (freed_blocks 4)
       (freed_words 8) (live_words 0)))
     (inv3 (Ok ()))
     (neg_err
      (Error ("Rt.For_testing.register_global_roots: negative count" (count -1)))))
    |}]
;;

let%expect_test "global roots reject data-stack pointers in check_invariants" =
  let rt = Rt.create ~gc_config:manual () in
  let chunk = Memory.Chunk.create ~bytes:16 ~align:8 in
  let base = Memory.Chunk.base chunk in
  Rt.For_testing.register_global_roots rt base ~count:1;
  let mark = Rt.region_enter rt in
  let local =
    Rt.region_alloc rt (Header.scanned ~size_words:1 ~scalar_words:1 Unmarked)
  in
  Memory.store_addr base local;
  let inv_bad = check_invariants_sexp rt in
  Memory.store_addr base (Addr.null ());
  let inv_ok = check_invariants_sexp rt in
  Rt.region_exit rt mark;
  Rt.For_testing.unregister_global_roots rt base;
  Rt.destroy rt;
  Memory.Chunk.destroy chunk;
  print_s [%message "" (inv_bad : Sexp.t) (inv_ok : Sexp.t)];
  [%expect
    {|
    ((inv_bad (Error "global[0][0]: forbidden pointer into data stack (<addr>)"))
     (inv_ok (Ok ())))
    |}]
;;

let%expect_test "C-backed extra root slots: push, pop, get, set, growth, and \
                 invariants"
  =
  let rt = Rt.create ~gc_config:manual () in
  let slot_values () =
    List.init (Rt.root_slot_count rt) ~f:(fun i ->
      int_of (Rt.root_slot_get rt i))
  in
  for i = 0 to 9 do
    let idx = Rt.root_slot_push rt (word (1000 + i)) in
    assert (idx = i)
  done;
  print_s
    [%message
      ""
        ~count:(Rt.root_slot_count rt : int)
        ~values:(slot_values () : int list)];
  Rt.root_slot_set rt 3 (word 2003);
  Rt.root_slot_pop rt;
  Rt.root_slot_pop rt;
  print_s
    [%message
      ""
        ~count:(Rt.root_slot_count rt : int)
        ~values:(slot_values () : int list)];
  let show f = print_s [%sexp (Or_error.try_with f : unit Or_error.t)] in
  show (fun () -> ignore (Rt.root_slot_get rt (-1) : Addr.t));
  show (fun () -> ignore (Rt.root_slot_get rt 8 : Addr.t));
  show (fun () -> Rt.root_slot_set rt 8 (Addr.null ()));
  while Rt.root_slot_count rt > 0 do
    Rt.root_slot_pop rt
  done;
  show (fun () -> Rt.root_slot_pop rt);
  (* Growing past initial capacity while rooting live heap blocks. *)
  let n = 500 in
  let blocks = Array.create ~len:n (Addr.null ()) in
  for i = 0 to n - 1 do
    let b =
      Rt.gc_alloc rt (Header.scanned ~size_words:1 ~scalar_words:1 Unmarked)
    in
    Memory.store_64 b (Int64_u.of_int i);
    let idx = Rt.root_slot_push rt b in
    assert (idx = i);
    blocks.(i) <- b
  done;
  let stats1 = Rt.gc_collect rt in
  let inv1 = check_invariants_sexp rt in
  let all_preserved =
    List.for_all (List.range 0 n) ~f:(fun i ->
      let b = blocks.(i) in
      Addr.equal (Rt.root_slot_get rt i) b
      && Int64_u.to_int (Memory.load_64 b) = i)
  in
  (* Extra root slots have holds_locals = false. *)
  let mark = Rt.region_enter rt in
  let local =
    Rt.region_alloc rt (Header.scanned ~size_words:1 ~scalar_words:1 Unmarked)
  in
  let local_idx = Rt.root_slot_push rt local in
  let inv_local = check_invariants_sexp rt in
  Rt.root_slot_set rt local_idx (Addr.null ());
  Rt.root_slot_pop rt;
  Rt.region_exit rt mark;
  for _ = 1 to n do
    Rt.root_slot_pop rt
  done;
  let stats2 = Rt.gc_collect rt in
  let inv2 = check_invariants_sexp rt in
  Rt.destroy rt;
  print_s
    [%message
      ""
        (stats1 : Rt.Gc_stats.t)
        (inv1 : Sexp.t)
        (all_preserved : bool)
        (inv_local : Sexp.t)
        (stats2 : Rt.Gc_stats.t)
        (inv2 : Sexp.t)];
  [%expect
    {|
    ((count 10) (values (1000 1001 1002 1003 1004 1005 1006 1007 1008 1009)))
    ((count 8) (values (1000 1001 1002 2003 1004 1005 1006 1007)))
    (Error ("Rt.root_slot_get: index out of range" (index -1) (count 8)))
    (Error ("Rt.root_slot_get: index out of range" (index 8) (count 8)))
    (Error ("Rt.root_slot_set: index out of range" (index 8) (count 8)))
    (Error "Rt.root_slot_pop: empty")
    ((stats1
      ((collections 1) (marked_blocks 500) (marked_words 500) (freed_blocks 0)
       (freed_words 0) (live_words 500)))
     (inv1 (Ok ())) (all_preserved true)
     (inv_local
      (Error "extra_root[500]: forbidden pointer into data stack (<addr>)"))
     (stats2
      ((collections 2) (marked_blocks 0) (marked_words 0) (freed_blocks 500)
       (freed_words 500) (live_words 0)))
     (inv2 (Ok ())))
    |}]
;;
