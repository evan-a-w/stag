open! Import
open Memory

(* Compiling these checks the [zero_alloc] claims of [Memory], [Header], and
   [Rt] across modules. *)

let[@zero_alloc] sum_words base ~words =
  let mutable acc = #0L in
  for i = 0 to words - 1 do
    acc <- Int64_u.add acc (load_64 (Addr.add base (i * 8)))
  done;
  acc
;;

let[@zero_alloc] round_trip chunk addr =
  if Chunk.contains chunk addr
  then (
    store_8 addr (load_8 addr);
    store_16 addr (load_16 addr);
    store_32 addr (load_32 addr);
    store_64 addr (load_64 addr);
    store_f32 addr (load_f32 addr);
    store_f64 addr (load_f64 addr);
    store_addr addr (load_addr addr);
    copy ~src:addr ~dst:addr ~bytes:8;
    fill_zero addr ~bytes:0)
;;

let[@zero_alloc] mark block =
  let header = Header.load block in
  Header.store block (Header.with_color header Marked);
  Header.size_words header - Header.scalar_words header
;;

let%expect_test "no allocation at run time" =
  let chunk = Chunk.create ~bytes:64 ~align:8 in
  let block = Addr.add (Chunk.base chunk) 8 in
  Header.store block (Header.scanned ~size_words:3 ~scalar_words:1 Unmarked);
  store_64 (Addr.add block 8) #5L;
  let before = Gc.minor_words () in
  let pointers = mark block in
  round_trip chunk block;
  let sum = sum_words block ~words:3 in
  let allocated = Gc.minor_words () - before in
  print_s
    [%message
      ""
        (pointers : int)
        ~sum:(Int64_u.to_int64 sum : int64)
        ~header:(Header.load block : Header.t)
        (allocated : int)];
  Chunk.destroy chunk;
  [%expect
    {|
    ((pointers 2) (sum 5)
     (header (Scanned (size_words 3) (scalar_words 1) (color Marked)))
     (allocated 0))
    |}]
;;

let[@zero_alloc] resolve_words rt block ~words =
  let mutable found = 0 in
  for i = 0 to words - 1 do
    let start = Rt.heap_block_start rt (Addr.add block (i * 8)) in
    if Addr.equal start block then found <- found + 1
  done;
  found
;;

let%expect_test "no allocation in Rt lookups" =
  let rt = Rt.create () in
  let block =
    Rt.gc_alloc rt (Header.scanned ~size_words:4 ~scalar_words:0 Unmarked)
  in
  let large =
    Rt.gc_alloc rt (Header.scanned ~size_words:2000 ~scalar_words:0 Unmarked)
  in
  let before = Gc.minor_words () in
  let small_found = resolve_words rt block ~words:4 in
  let large_found = resolve_words rt large ~words:2000 in
  let owned = Rt.heap_owns rt block in
  let not_owned = Rt.heap_owns rt (Addr.of_word #5000n) in
  let allocated = Gc.minor_words () - before in
  Rt.destroy rt;
  print_s
    [%message
      ""
        (small_found : int)
        (large_found : int)
        (owned : bool)
        (not_owned : bool)
        (allocated : int)];
  [%expect
    {|
    ((small_found 4) (large_found 2000) (owned true) (not_owned false)
     (allocated 0))
    |}]
;;

let[@zero_alloc] push_and_pop rt ~frames =
  let mutable count = 0 in
  for i = 1 to frames do
    let slots = i land 3 in
    let slot = Rt.shadow_push rt ~slots in
    if Int.(slots > 0)
    then (
      store_addr slot slot;
      count <- count + 1)
  done;
  for _ = 1 to frames do
    Rt.shadow_pop_frame rt
  done;
  count
;;

let%expect_test "no allocation in Rt shadow push and pop" =
  let rt = Rt.create () in
  let (_ : int) = push_and_pop rt ~frames:1_000 in
  let before = Gc.minor_words () in
  let count = push_and_pop rt ~frames:1_000 in
  let allocated = Gc.minor_words () - before in
  Rt.destroy rt;
  print_s [%message "" (count : int) (allocated : int)];
  [%expect {| ((count 750) (allocated 0)) |}]
;;

let[@zero_alloc] regions rt ~blocks =
  let outer = Rt.region_enter rt in
  let mutable live = 0 in
  for i = 1 to blocks do
    let inner = Rt.region_enter rt in
    let block =
      Rt.region_alloc
        rt
        (Header.scanned ~size_words:(1 + (i land 7)) ~scalar_words:1 Unmarked)
    in
    store_addr block block;
    if Rt.data_stack_live_contains rt block then live <- live + 1;
    if Int.(i land 1 = 0) then Rt.region_exit rt inner
  done;
  Rt.region_exit rt outer;
  live
;;

let%expect_test "no allocation in Rt data stack regions" =
  let rt = Rt.create () in
  let (_ : int) = regions rt ~blocks:1_000 in
  let before = Gc.minor_words () in
  let live = regions rt ~blocks:1_000 in
  let allocated = Gc.minor_words () - before in
  Rt.destroy rt;
  print_s [%message "" (live : int) (allocated : int)];
  [%expect {| ((live 1000) (allocated 0)) |}]
;;

let alloc_cells rt ~n =
  for _ = 1 to n do
    ignore
      (Rt.gc_alloc rt (Header.scanned ~size_words:2 ~scalar_words:1 Unmarked)
       : Addr.t)
  done
;;

let%expect_test "no OCaml allocation in Rt.gc_alloc fast path" =
  let rt =
    Rt.create
      ~gc_config:
        { Rt.Gc_config.space_overhead = 100; min_words = Int.max_value }
      ()
  in
  let root = Rt.shadow_push rt ~slots:1 in
  store_addr root (Addr.null ());
  for _ = 1 to 2_000 do
    let cell =
      Rt.gc_alloc rt (Header.scanned ~size_words:2 ~scalar_words:1 Unmarked)
    in
    store_addr (Addr.add cell 8) (load_addr root);
    store_addr root cell
  done;
  ignore (Rt.gc_collect rt : Rt.Gc_stats.t);
  let before = Gc.minor_words () in
  alloc_cells rt ~n:5_000;
  let allocated = Gc.minor_words () - before in
  let collections = Rt.gc_collections rt in
  let invariants = Rt.check_invariants rt in
  Rt.shadow_pop_frame rt;
  Rt.destroy rt;
  print_s
    [%message
      "" (allocated : int) (collections : int) (invariants : unit Or_error.t)];
  [%expect {| ((allocated 0) (collections 1) (invariants (Ok ()))) |}]
;;
