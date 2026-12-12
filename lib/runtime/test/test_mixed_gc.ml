open! Import
open Layout_helpers
module Addr = Memory.Addr

let manual = { Rt.Gc_config.space_overhead = 100; min_words = Int.max_value }

let%expect_test "mixed layout GC: Inline_bitmap, Desc_fixed (>50w), \
                 Desc_array, mixed shadow frames & globals"
  =
  let rt = Rt.create ~gc_config:manual () in
  (* 1. Descriptor interning deduplication. *)
  let big_bitmap =
    Bitmap.union
      (Bitmap.single 1)
      (Bitmap.union (Bitmap.single 63) (Bitmap.single 70))
  in
  let td1 = Rt.alloc_type_desc rt ~size_words:80 ~ptr_bitmap:big_bitmap in
  let td2 = Rt.alloc_type_desc rt ~size_words:80 ~ptr_bitmap:big_bitmap in
  let arr_bitmap = Bitmap.union (Bitmap.single 0) (Bitmap.single 2) in
  let ad1 = Rt.alloc_array_desc rt ~elem_bytes:24 ~elem_bitmap:arr_bitmap in
  let ad2 = Rt.alloc_array_desc rt ~elem_bytes:24 ~elem_bitmap:arr_bitmap in
  let descs_interned = Addr.equal td1 td2 && Addr.equal ad1 ad2 in
  (* 2. Mixed shadow frame (Inline_bitmap: 50 words, ptrs at 0 and 49). *)
  let bm50 = Int64_u.logor #1L (Int64_u.shift_left #1L 49) in
  let h50 = Header.inline_bitmap ~size_words:50 ~bitmap:bm50 Unmarked in
  let frame50 = Rt.shadow_push_frame rt ~desc:h50 in
  let leaf_a = Rt.gc_alloc rt (Header.bytes ~length:8 Unmarked) in
  let leaf_b = Rt.gc_alloc rt (Header.bytes ~length:8 Unmarked) in
  let unrooted = Rt.gc_alloc rt (Header.bytes ~length:8 Unmarked) in
  let blk50 = Rt.gc_alloc rt h50 in
  Memory.store_addr blk50 leaf_a;
  Memory.store_addr (Addr.add blk50 (49 * 8)) leaf_b;
  (* Scalar word 1 stores unrooted's bit pattern: GC must NOT trace it! *)
  Memory.store_addr (Addr.add blk50 8) unrooted;
  Memory.store_addr (Addr.add frame50 8) unrooted;
  (* Root blk50 via interior pointer at last word. *)
  Memory.store_addr frame50 (Addr.add blk50 (49 * 8));
  let stats1 = Rt.gc_collect rt in
  let inv1 = Rt.check_invariants rt in
  let live1 =
    ( Rt.heap_is_live rt blk50
    , Rt.heap_is_live rt leaf_a
    , Rt.heap_is_live rt leaf_b
    , Rt.heap_is_live rt unrooted )
  in
  (* 3. Desc_fixed (>50 words: 80 words, ptrs at 1, 63, 70) in heap & shadow
     frame. *)
  let h80 = Header.desc_fixed ~desc:td1 Unmarked in
  let frame80 = Rt.shadow_push_frame rt ~desc:h80 in
  let blk80 = Rt.gc_alloc rt h80 in
  let leaf_c = Rt.gc_alloc rt (Header.bytes ~length:8 Unmarked) in
  let leaf_d = Rt.gc_alloc rt (Header.bytes ~length:8 Unmarked) in
  Memory.store_addr (Addr.add blk80 (63 * 8)) leaf_c;
  Memory.store_addr (Addr.add blk80 (70 * 8)) leaf_d;
  Memory.store_addr (Addr.add frame80 (70 * 8)) (Addr.add blk80 (79 * 8));
  (* 4. Desc_array (capacity=3, elem_bytes=24, ptrs at word 0 & 2 of each
     element). *)
  let arr = Rt.gc_alloc_array rt ~desc:ad1 ~capacity:3 in
  let arr_leaves = Array.create ~len:6 (Addr.null ()) in
  for i = 0 to 5 do
    arr_leaves.(i) <- Rt.gc_alloc rt (Header.bytes ~length:8 Unmarked)
  done;
  for i = 0 to 2 do
    let elem = Addr.add arr (8 + (i * 24)) in
    Memory.store_addr elem arr_leaves.(i * 2);
    Memory.store_64 (Addr.add elem 8) (Int64_u.of_int (100 + i));
    Memory.store_addr (Addr.add elem 16) arr_leaves.((i * 2) + 1)
  done;
  Memory.store_addr (Addr.add frame80 (1 * 8)) arr;
  (* 5. Mixed data-stack block + Desc_array on data stack +
     clear_dead_region_ptrs_frame. *)
  let mark = Rt.region_enter rt in
  let ds_arr = Rt.region_alloc_array rt ~desc:ad1 ~capacity:2 in
  let leaf_ds = Rt.gc_alloc rt (Header.bytes ~length:8 Unmarked) in
  Memory.store_addr (Addr.add ds_arr 8) leaf_ds;
  let stats2 = Rt.gc_collect rt in
  let inv2 = Rt.check_invariants rt in
  let all_arr_live =
    Rt.heap_is_live rt arr
    && Rt.heap_is_live rt blk80
    && Rt.heap_is_live rt leaf_c
    && Rt.heap_is_live rt leaf_d
    && Rt.heap_is_live rt leaf_ds
    && List.for_all (List.range 0 6) ~f:(fun i ->
      Rt.heap_is_live rt arr_leaves.(i))
  in
  (* Dead region ptr in pointer slot vs scalar slot of mixed frame50. *)
  Memory.store_addr (Addr.add frame50 (49 * 8)) ds_arr;
  Memory.store_addr (Addr.add frame50 16) ds_arr;
  Rt.region_exit rt mark;
  let inv_dangling = Result.is_error (Rt.check_invariants rt) in
  Rt.clear_dead_region_ptrs_frame rt ~frame:frame50 ~desc:h50;
  let cleared_ptr_kept_scalar =
    Addr.is_null (Memory.load_addr (Addr.add frame50 (49 * 8)))
    && Addr.equal (Memory.load_addr (Addr.add frame50 16)) ds_arr
  in
  let inv3 = Rt.check_invariants rt in
  (* 6. Mixed global (> 50 words, uses Desc_fixed under the hood!). *)
  let big_global_layout =
    layout (struct_ ((i64 :: ptr :: List.init 55 ~f:(fun _ -> i64)) @ [ ptr ]))
  in
  let big_global = Rt.alloc_global rt big_global_layout in
  let g_leaf = Rt.gc_alloc rt (Header.bytes ~length:8 Unmarked) in
  Memory.store_addr (Addr.add (Rt.Global.addr big_global) (57 * 8)) g_leaf;
  Rt.shadow_pop_frame rt;
  Rt.shadow_pop_frame rt;
  let stats3 = Rt.gc_collect rt in
  let inv4 = Rt.check_invariants rt in
  let only_global_leaf_live =
    Rt.heap_is_live rt g_leaf && Rt.heap_live_blocks rt = 1
  in
  Rt.remove_global rt big_global;
  let stats4 = Rt.gc_collect rt in
  let inv5 = Rt.check_invariants rt in
  Rt.destroy rt;
  print_s
    [%message
      ""
        (descs_interned : bool)
        (stats1 : Rt.Gc_stats.t)
        (inv1 : unit Or_error.t)
        (live1 : bool * bool * bool * bool)
        (stats2 : Rt.Gc_stats.t)
        (inv2 : unit Or_error.t)
        (all_arr_live : bool)
        (inv_dangling : bool)
        (cleared_ptr_kept_scalar : bool)
        (inv3 : unit Or_error.t)
        (stats3 : Rt.Gc_stats.t)
        (inv4 : unit Or_error.t)
        (only_global_leaf_live : bool)
        (stats4 : Rt.Gc_stats.t)
        (inv5 : unit Or_error.t)];
  [%expect
    {|
    ((descs_interned true)
     (stats1
      ((collections 1) (marked_blocks 3) (marked_words 52) (freed_blocks 1)
       (freed_words 1) (live_words 52)))
     (inv1 (Ok ())) (live1 (true true true false))
     (stats2
      ((collections 2) (marked_blocks 14) (marked_words 151) (freed_blocks 0)
       (freed_words 0) (live_words 151)))
     (inv2 (Ok ())) (all_arr_live true) (inv_dangling true)
     (cleared_ptr_kept_scalar true) (inv3 (Ok ()))
     (stats3
      ((collections 3) (marked_blocks 1) (marked_words 1) (freed_blocks 14)
       (freed_words 151) (live_words 1)))
     (inv4 (Ok ())) (only_global_leaf_live true)
     (stats4
      ((collections 4) (marked_blocks 0) (marked_words 0) (freed_blocks 1)
       (freed_words 1) (live_words 0)))
     (inv5 (Ok ())))
    |}]
;;
