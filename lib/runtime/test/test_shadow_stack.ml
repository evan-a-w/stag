open! Import
module Addr = Memory.Addr

let word n = Addr.of_word (Nativeint_u.of_int n)
let int_of addr = Nativeint_u.to_int (Addr.to_word addr)

(* All shadow stack slot values bottom-up via [Rt.shadow_get]. *)
let slot_values rt =
  List.init (Rt.shadow_slot_count rt) ~f:(fun i -> int_of (Rt.shadow_get rt i))
;;

let print_roots rt =
  print_s
    [%message
      ""
        ~depth:(Rt.shadow_depth rt : int)
        ~slot_count:(Rt.shadow_slot_count rt : int)
        ~slots:(slot_values rt : int list)]
;;

(* Pushes a frame of [slots] holding [first], [first + 1], ... *)
let push rt ~slots ~first =
  let slot = Rt.shadow_push rt ~slots in
  for i = 0 to slots - 1 do
    Memory.store_addr (Addr.add slot (i * 8)) (word (first + i))
  done;
  slot
;;

let%expect_test "frames, indexed access, and error checks" =
  let rt = Rt.create () in
  print_roots rt;
  let first = Rt.shadow_push rt ~slots:2 in
  print_s
    [%message
      "a fresh frame's slots are null" ~slots:(slot_values rt : int list)];
  Memory.store_addr first (word 1);
  Rt.shadow_set rt 1 (word 2);
  let _ = push rt ~slots:0 ~first:0 in
  let _ = push rt ~slots:3 ~first:10 in
  print_roots rt;
  let try_ f = print_s [%sexp (Or_error.try_with f : unit Or_error.t)] in
  (* Wrong slot count for shadow_pop raises. *)
  try_ (fun () -> Rt.shadow_pop rt ~slots:2);
  (* Out-of-range get/set and negative push raise. *)
  try_ (fun () -> ignore (Rt.shadow_get rt (-1) : Addr.t));
  try_ (fun () -> ignore (Rt.shadow_get rt 5 : Addr.t));
  try_ (fun () -> Rt.shadow_set rt 5 (Addr.null ()));
  try_ (fun () -> ignore (Rt.shadow_push rt ~slots:(-1) : Addr.t));
  Rt.shadow_pop rt ~slots:3;
  print_roots rt;
  Rt.shadow_pop_frame rt;
  Rt.shadow_pop rt ~slots:2;
  print_roots rt;
  try_ (fun () -> Rt.shadow_pop_frame rt);
  try_ (fun () -> Rt.shadow_pop rt ~slots:0);
  Rt.destroy rt;
  [%expect
    {|
    ((depth 0) (slot_count 0) (slots ()))
    ("a fresh frame's slots are null" (slots (0 0)))
    ((depth 3) (slot_count 5) (slots (1 2 10 11 12)))
    (Error ("Rt.shadow_pop: slot count mismatch" (expected 3) (slots 2)))
    (Error ("Rt.shadow_get: index out of range" (index -1) (total 5)))
    (Error ("Rt.shadow_get: index out of range" (index 5) (total 5)))
    (Error ("Rt.shadow_set: index out of range" (index 5) (total 5)))
    (Error ("Rt.shadow_push: negative slots" (slots -1)))
    ((depth 2) (slot_count 2) (slots (1 2)))
    ((depth 0) (slot_count 0) (slots ()))
    (Error "Rt.shadow_pop_frame: empty shadow stack")
    (Error "Rt.shadow_pop: empty shadow stack")
    |}]
;;

let%expect_test "frames don't move as the stack grows across 64 KiB segments" =
  let rt = Rt.create () in
  (* 2000 slots = 16,016 bytes per frame -> 10 frames (~160 KiB) span 3+ 64 KiB
     segments. *)
  let frames = 10 in
  let slots_per_frame = 2000 in
  let slot_bases = Array.create ~len:frames (Addr.null ()) in
  for i = 0 to frames - 1 do
    slot_bases.(i) <- push rt ~slots:slots_per_frame ~first:(i * 10_000)
  done;
  (* Verify direct addresses never moved and match shadow_get. *)
  let still_there =
    List.for_all (List.range 0 frames) ~f:(fun i ->
      let base = slot_bases.(i) in
      let first_idx = i * slots_per_frame in
      let last_idx = first_idx + slots_per_frame - 1 in
      int_of (Memory.load_addr base) = i * 10_000
      && int_of (Memory.load_addr (Addr.add base ((slots_per_frame - 1) * 8)))
         = (i * 10_000) + slots_per_frame - 1
      && int_of (Rt.shadow_get rt first_idx) = i * 10_000
      && int_of (Rt.shadow_get rt last_idx) = (i * 10_000) + slots_per_frame - 1)
  in
  for _ = 1 to 6 do
    Rt.shadow_pop_frame rt
  done;
  let after_pop =
    ( Rt.shadow_depth rt
    , Rt.shadow_slot_count rt
    , int_of (Rt.shadow_get rt ((3 * slots_per_frame) + 42)) )
  in
  (* Pushing again reuses segments and keeps values coherent. *)
  for i = 4 to frames - 1 do
    slot_bases.(i) <- push rt ~slots:slots_per_frame ~first:(i * 100_000)
  done;
  let after_regrow =
    ( Rt.shadow_depth rt
    , Rt.shadow_slot_count rt
    , int_of (Rt.shadow_get rt (3 * slots_per_frame))
    , int_of (Rt.shadow_get rt (4 * slots_per_frame))
    , int_of (Rt.shadow_get rt ((9 * slots_per_frame) + slots_per_frame - 1)) )
  in
  Rt.destroy rt;
  print_s
    [%message
      ""
        (still_there : bool)
        (after_pop : int * int * int)
        (after_regrow : int * int * int * int * int)];
  [%expect
    {|
    ((still_there true) (after_pop (4 8000 30042))
     (after_regrow (10 20000 30000 400000 901999)))
    |}]
;;

let%expect_test "frames bigger than a 64 KiB segment" =
  let rt = Rt.create () in
  (* 10,000 slots = 80 KiB > 64 KiB segment; 20,000 slots = 160 KiB. *)
  let f1 = push rt ~slots:10_000 ~first:1_000 in
  let f2 = push rt ~slots:1 ~first:50_000 in
  let f3 = push rt ~slots:20_000 ~first:100_000 in
  let checks =
    ( Rt.shadow_depth rt
    , Rt.shadow_slot_count rt
    , int_of (Memory.load_addr f1)
    , int_of (Memory.load_addr (Addr.add f1 (9_999 * 8)))
    , int_of (Memory.load_addr f2)
    , int_of (Memory.load_addr f3)
    , int_of (Memory.load_addr (Addr.add f3 (19_999 * 8)))
    , int_of (Rt.shadow_get rt 10_000)
    , int_of (Rt.shadow_get rt 30_000) )
  in
  Rt.shadow_pop_frame rt;
  Rt.shadow_pop_frame rt;
  Rt.shadow_pop_frame rt;
  let empty_depth = Rt.shadow_depth rt, Rt.shadow_slot_count rt in
  let _ = push rt ~slots:1 ~first:7 in
  let reused = Rt.shadow_depth rt, slot_values rt in
  Rt.destroy rt;
  print_s
    [%message
      ""
        (checks : int * int * int * int * int * int * int * int * int)
        (empty_depth : int * int)
        (reused : int * int list)];
  [%expect
    {|
    ((checks (3 30001 1000 10999 50000 100000 119999 50000 119999))
     (empty_depth (0 0)) (reused (1 (7))))
    |}]
;;

let%expect_test "a deep stack" =
  let rt = Rt.create () in
  let depth = 10_000 in
  for i = 0 to depth - 1 do
    ignore (push rt ~slots:(i % 5) ~first:i : Addr.t)
  done;
  let count = Rt.shadow_slot_count rt in
  let full_depth = Rt.shadow_depth rt in
  (* Spot-check indexed access across the deep stack. *)
  let last_slot = int_of (Rt.shadow_get rt (count - 1)) in
  for _ = 1 to depth do
    Rt.shadow_pop_frame rt
  done;
  let end_depth = Rt.shadow_depth rt in
  let end_slots = Rt.shadow_slot_count rt in
  Rt.destroy rt;
  print_s
    [%message
      ""
        (full_depth : int)
        (count : int)
        (last_slot : int)
        (end_depth : int)
        (end_slots : int)];
  [%expect
    {|
    ((full_depth 10000) (count 20000) (last_slot 10002) (end_depth 0)
     (end_slots 0))
    |}]
;;

let%expect_test "a used segment too small for a frame is replaced" =
  let rt = Rt.create () in
  (* 4 frames of 2000 slots fill segment 0 (~64 KiB); 5th opens segment 1. *)
  for i = 0 to 3 do
    ignore (push rt ~slots:2000 ~first:(i * 10_000) : Addr.t)
  done;
  let _ = push rt ~slots:100 ~first:90_000 in
  Rt.shadow_pop_frame rt;
  (* Segment 1 (64 KiB) is now too small for a 12,000-slot (96 KiB) frame:
     replaced, while still rooting real heap blocks across GC. *)
  let big = Rt.shadow_push rt ~slots:12_000 in
  let blk =
    Rt.gc_alloc rt (Header.scanned ~size_words:2 ~scalar_words:2 Unmarked)
  in
  Memory.store_64 blk #4242L;
  Memory.store_addr (Addr.add big (11_999 * 8)) blk;
  let stats = Rt.gc_collect rt in
  let inv = Rt.check_invariants rt in
  let preserved =
    Rt.heap_is_live rt blk
    && Int64_u.to_int (Memory.load_64 blk) = 4242
    && Addr.equal (Rt.shadow_get rt (8_000 + 11_999)) blk
    && int_of (Rt.shadow_get rt 0) = 0
    && int_of (Rt.shadow_get rt 7_999) = 31_999
  in
  Rt.destroy rt;
  print_s
    [%message
      ""
        ~marked:(stats.marked_blocks : int)
        (inv : unit Or_error.t)
        (preserved : bool)];
  [%expect {| ((marked 1) (inv (Ok ())) (preserved true)) |}]
;;

let%expect_test "destroy" =
  let rt = Rt.create () in
  for i = 0 to 4 do
    ignore (push rt ~slots:2 ~first:(i * 10) : Addr.t)
  done;
  Rt.destroy rt;
  print_roots rt;
  let try_ f = print_s [%sexp (Or_error.try_with f : unit Or_error.t)] in
  try_ (fun () -> ignore (Rt.shadow_push rt ~slots:1 : Addr.t));
  try_ (fun () -> Rt.shadow_pop_frame rt);
  try_ (fun () -> ignore (Rt.shadow_get rt 0 : Addr.t));
  try_ (fun () -> Rt.shadow_set rt 0 (Addr.null ()));
  (* Destroy is idempotent on Rt. *)
  try_ (fun () -> Rt.destroy rt);
  [%expect
    {|
    ((depth 0) (slot_count 0) (slots ()))
    (Error ("Rt: destroyed" (name shadow_push)))
    (Error ("Rt: destroyed" (name shadow_pop_frame)))
    (Error ("Rt: destroyed" (name shadow_get)))
    (Error ("Rt: destroyed" (name shadow_set)))
    (Ok ())
    |}]
;;
