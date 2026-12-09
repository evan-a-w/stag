open! Import
module Addr = Memory.Addr

let capture_exn f =
  match f () with
  | () -> Sexp.Atom "no-exn"
  | exception exn -> Exn.sexp_of_t exn
;;

let%expect_test "lifecycle, empty atoms, and use-after-destroy" =
  let rt = Rt.create () in
  let e_blk = Rt.empty_block () in
  let e_bytes = Rt.empty_bytes () in
  let g_empty =
    Rt.gc_alloc rt (Header.scanned ~size_words:0 ~scalar_words:0 Unmarked)
  in
  let g_empty_b = Rt.gc_alloc rt (Header.bytes ~length:0 Unmarked) in
  let r_empty =
    Rt.region_alloc rt (Header.scanned ~size_words:0 ~scalar_words:0 Unmarked)
  in
  let s_empty = Rt.static_alloc rt (Header.bytes ~length:0 Immortal) in
  let atoms_match =
    Addr.equal e_blk g_empty
    && Addr.equal e_blk r_empty
    && Addr.equal e_bytes g_empty_b
    && Addr.equal e_bytes s_empty
    && not (Addr.equal e_blk e_bytes)
  in
  let empty_headers =
    Header.sexp_of_t (Header.load e_blk), Header.sexp_of_t (Header.load e_bytes)
  in
  Rt.destroy rt;
  (* Idempotent destroy *)
  Rt.destroy rt;
  let after_destroy =
    [ capture_exn (fun () ->
        ignore
          (Rt.gc_alloc
             rt
             (Header.scanned ~size_words:1 ~scalar_words:1 Unmarked)
           : Addr.t))
    ; capture_exn (fun () -> ignore (Rt.gc_collect rt : Rt.Gc_stats.t))
    ; capture_exn (fun () -> ignore (Rt.region_enter rt : Rt.Region_mark.t))
    ; capture_exn (fun () -> ignore (Rt.shadow_push rt ~slots:1 : Addr.t))
    ; capture_exn (fun () -> ignore (Rt.root_slot_push rt (Addr.null ()) : int))
    ]
  in
  let inv_destroyed = Rt.check_invariants rt in
  print_s
    [%message
      ""
        (atoms_match : bool)
        (empty_headers : Sexp.t * Sexp.t)
        ~is_destroyed:(Rt.is_destroyed rt : bool)
        ~all_raised:
          (List.for_all after_destroy ~f:(fun s ->
             not (Sexp.equal s (Atom "no-exn")))
           : bool)
        ~inv_error:(Result.is_error inv_destroyed : bool)];
  [%expect
    {|
    ((atoms_match true)
     (empty_headers
      ((Scanned (size_words 0) (scalar_words 0) (color Immortal))
       (Bytes (length 0) (color Immortal))))
     (is_destroyed true) (all_raised true) (inv_error true))
    |}]
;;

let%expect_test "heap, interior pointers, large blocks, and GC" =
  let rt = Rt.create () in
  let slot = Rt.shadow_push rt ~slots:2 in
  let small =
    Rt.gc_alloc rt (Header.scanned ~size_words:4 ~scalar_words:2 Unmarked)
  in
  let large =
    Rt.gc_alloc rt (Header.scanned ~size_words:1500 ~scalar_words:1500 Unmarked)
  in
  let dead =
    Rt.gc_alloc rt (Header.scanned ~size_words:3 ~scalar_words:3 Unmarked)
  in
  Memory.store_64 small #42L;
  Memory.store_64 (Addr.add large (1499 * 8)) #99L;
  Memory.store_addr slot small;
  Memory.store_addr (Addr.add slot 8) large;
  let interior_ok =
    Addr.equal (Rt.heap_block_start rt (Addr.add small 16)) small
    && Addr.equal (Rt.heap_block_start rt (Addr.add large 8000)) large
    && Addr.is_null (Rt.heap_block_start rt (Addr.add small (-8)))
  in
  let stats1 = Rt.gc_collect rt in
  let inv1 = Rt.check_invariants rt in
  let live_after_1 =
    ( Rt.heap_is_live rt small
    , Rt.heap_is_live rt large
    , Rt.heap_is_live rt dead
    , Rt.heap_live_blocks rt
    , Rt.heap_live_words rt )
  in
  let values_ok =
    Int64_u.to_int (Memory.load_64 small) = 42
    && Int64_u.to_int (Memory.load_64 (Addr.add large (1499 * 8))) = 99
  in
  Rt.shadow_pop_frame rt;
  let stats2 = Rt.gc_collect rt in
  let inv2 = Rt.check_invariants rt in
  Rt.destroy rt;
  print_s
    [%message
      ""
        (interior_ok : bool)
        (stats1 : Rt.Gc_stats.t)
        (inv1 : unit Or_error.t)
        (live_after_1 : bool * bool * bool * int * int)
        (values_ok : bool)
        (stats2 : Rt.Gc_stats.t)
        (inv2 : unit Or_error.t)];
  [%expect
    {|
    ((interior_ok true)
     (stats1
      ((collections 1) (marked_blocks 2) (marked_words 1504) (freed_blocks 1)
       (freed_words 3) (live_words 1504)))
     (inv1 (Ok ())) (live_after_1 (true true false 2 1504)) (values_ok true)
     (stats2
      ((collections 2) (marked_blocks 0) (marked_words 0) (freed_blocks 2)
       (freed_words 1504) (live_words 0)))
     (inv2 (Ok ())))
    |}]
;;

let%expect_test "data stack regions, GC rooting, and stale mark errors" =
  let rt = Rt.create () in
  let m1 = Rt.region_enter rt in
  let reg_blk =
    Rt.region_alloc rt (Header.scanned ~size_words:2 ~scalar_words:1 Unmarked)
  in
  let heap_blk =
    Rt.gc_alloc rt (Header.scanned ~size_words:2 ~scalar_words:2 Unmarked)
  in
  Memory.store_64 heap_blk #777L;
  Memory.store_addr (Addr.add reg_blk 8) heap_blk;
  let m2 = Rt.region_enter rt in
  let inner_blk = Rt.region_alloc rt (Header.bytes ~length:16 Unmarked) in
  let depth_2 = Rt.data_stack_depth rt in
  let live_both =
    Rt.data_stack_live_contains rt reg_blk
    && Rt.data_stack_live_contains rt inner_blk
  in
  let stats_kept = Rt.gc_collect rt in
  let inv_kept = Rt.check_invariants rt in
  Rt.region_exit rt m1;
  let stale_exit = capture_exn (fun () -> Rt.region_exit rt m2) in
  let after_exit =
    ( Rt.data_stack_depth rt
    , Rt.data_stack_contains rt reg_blk
    , Rt.data_stack_live_contains rt reg_blk )
  in
  let stats_freed = Rt.gc_collect rt in
  let inv_freed = Rt.check_invariants rt in
  Rt.destroy rt;
  print_s
    [%message
      ""
        (depth_2 : int)
        (live_both : bool)
        (stats_kept : Rt.Gc_stats.t)
        (inv_kept : unit Or_error.t)
        ~stale_raised:(not (Sexp.equal stale_exit (Atom "no-exn")) : bool)
        (after_exit : int * bool * bool)
        (stats_freed : Rt.Gc_stats.t)
        (inv_freed : unit Or_error.t)];
  [%expect
    {|
    ((depth_2 2) (live_both true)
     (stats_kept
      ((collections 1) (marked_blocks 1) (marked_words 2) (freed_blocks 0)
       (freed_words 0) (live_words 2)))
     (inv_kept (Ok ())) (stale_raised true) (after_exit (0 true false))
     (stats_freed
      ((collections 2) (marked_blocks 0) (marked_words 0) (freed_blocks 1)
       (freed_words 2) (live_words 0)))
     (inv_freed (Ok ())))
    |}]
;;

let%expect_test "shadow stack, static globals, and extra root slots" =
  let rt = Rt.create () in
  let layout =
    Layout.of_shape
      (Shape.Struct
         { repr = Default
         ; fields = [ Scalar { scalar = I64; valid = None }; Ptr ]
         })
    |> Or_error.ok_exn
  in
  let g = Rt.alloc_global rt layout in
  let b_shadow = Rt.gc_alloc rt (Header.bytes ~length:8 Unmarked) in
  let b_global = Rt.gc_alloc rt (Header.bytes ~length:8 Unmarked) in
  let b_extra = Rt.gc_alloc rt (Header.bytes ~length:8 Unmarked) in
  let b_dead = Rt.gc_alloc rt (Header.bytes ~length:8 Unmarked) in
  let _ = Rt.shadow_push rt ~slots:1 in
  Rt.shadow_set rt 0 b_shadow;
  let shadow_roundtrip = Addr.equal (Rt.shadow_get rt 0) b_shadow in
  Memory.store_addr (Rt.Global.ptrs g) b_global;
  let ridx = Rt.root_slot_push rt b_extra in
  let extra_roundtrip = Addr.equal (Rt.root_slot_get rt ridx) b_extra in
  let stats1 = Rt.gc_collect rt in
  let inv1 = Rt.check_invariants rt in
  let liveness1 =
    ( Rt.heap_is_live rt b_shadow
    , Rt.heap_is_live rt b_global
    , Rt.heap_is_live rt b_extra
    , Rt.heap_is_live rt b_dead )
  in
  Rt.shadow_pop rt ~slots:1;
  Rt.remove_global rt g;
  Rt.root_slot_pop rt;
  let stats2 = Rt.gc_collect rt in
  let inv2 = Rt.check_invariants rt in
  Rt.destroy rt;
  print_s
    [%message
      ""
        (shadow_roundtrip : bool)
        (extra_roundtrip : bool)
        (stats1 : Rt.Gc_stats.t)
        (inv1 : unit Or_error.t)
        (liveness1 : bool * bool * bool * bool)
        (stats2 : Rt.Gc_stats.t)
        (inv2 : unit Or_error.t)];
  [%expect
    {|
    ((shadow_roundtrip true) (extra_roundtrip true)
     (stats1
      ((collections 1) (marked_blocks 3) (marked_words 3) (freed_blocks 1)
       (freed_words 1) (live_words 3)))
     (inv1 (Ok ())) (liveness1 (true true true false))
     (stats2
      ((collections 2) (marked_blocks 0) (marked_words 0) (freed_blocks 3)
       (freed_words 3) (live_words 0)))
     (inv2 (Ok ())))
    |}]
;;

let%expect_test "handles: tracing, deferred sweep cleanup, Handle_ref, and \
                 auto-GC"
  =
  let rt =
    Rt.create ~gc_config:{ Rt.Gc_config.space_overhead = 1; min_words = 16 } ()
  in
  let kind_a =
    Handle_kind.create
      ~name:"pair"
      (fun (label, _) -> Sexp.Atom label)
      ~refs:(fun (_, ptr) -> [| Addr.of_word (Nativeint_u.of_nativeint ptr) |])
  in
  let kind_b =
    Handle_kind.create ~name:"other" Int.sexp_of_t ~refs:(fun _ -> [||])
  in
  let root = Rt.shadow_push rt ~slots:1 in
  let target = Rt.gc_alloc rt (Header.bytes ~length:16 Unmarked) in
  Memory.store_64 target #12345L;
  (* [target] is NOT rooted in shadow stack; [alloc_handle] roots its refs
     across any GC triggered during handle allocation. *)
  let h_live =
    Rt.alloc_handle
      rt
      kind_a
      ("kept", Nativeint_u.to_nativeint (Addr.to_word target))
  in
  Memory.store_addr root h_live;
  let href_live = Rt.handle_ref rt h_live in
  let h_dead = Rt.alloc_handle rt kind_b 99 in
  let href_dead = Rt.handle_ref rt h_dead in
  (* Allocate many unrooted handles to trigger auto-GC and deferred handle
     finalization without OCaml reentrancy. *)
  for i = 0 to 200 do
    ignore (Rt.alloc_handle rt kind_b i : Addr.t)
  done;
  let auto_gcs = Rt.gc_collections rt > 0 in
  ignore (Rt.gc_collect rt : Rt.Gc_stats.t);
  let inv = Rt.check_invariants rt in
  let count_after = Rt.handle_count rt in
  let live_label = Rt.get_handle rt kind_a h_live |> Option.map ~f:fst in
  let wrong_kind = Rt.get_handle rt kind_b h_live in
  let checked_live =
    Rt.get_handle_checked rt kind_a href_live |> Option.map ~f:fst
  in
  let checked_dead = Rt.get_handle_checked rt kind_b href_dead in
  let target_preserved =
    Rt.heap_is_live rt target && Int64_u.to_int (Memory.load_64 target) = 12345
  in
  (* Rejecting data-stack ref in handle *)
  let m = Rt.region_enter rt in
  let local_blk = Rt.region_alloc rt (Header.bytes ~length:8 Unmarked) in
  let reject_local =
    capture_exn (fun () ->
      ignore
        (Rt.alloc_handle
           rt
           kind_a
           ("bad", Nativeint_u.to_nativeint (Addr.to_word local_blk))
         : Addr.t))
  in
  Rt.region_exit rt m;
  Rt.shadow_pop_frame rt;
  ignore (Rt.gc_collect rt : Rt.Gc_stats.t);
  let count_zero = Rt.handle_count rt in
  Rt.destroy rt;
  print_s
    [%message
      ""
        (auto_gcs : bool)
        (inv : unit Or_error.t)
        (count_after : int)
        (live_label : string option)
        (wrong_kind : int option)
        (checked_live : string option)
        (checked_dead : int option)
        (target_preserved : bool)
        ~rejected_local:(not (Sexp.equal reject_local (Atom "no-exn")) : bool)
        (count_zero : int)];
  [%expect
    {|
    ((auto_gcs true) (inv (Ok ())) (count_after 1) (live_label (kept))
     (wrong_kind ()) (checked_live (kept)) (checked_dead ())
     (target_preserved true) (rejected_local true) (count_zero 0))
    |}]
;;

let%expect_test "check_invariants detects violations" =
  let rt = Rt.create () in
  let m = Rt.region_enter rt in
  let local_blk = Rt.region_alloc rt (Header.bytes ~length:8 Unmarked) in
  let slot = Rt.shadow_push rt ~slots:1 in
  Memory.store_addr slot local_blk;
  let ok_while_live = Result.is_ok (Rt.check_invariants rt) in
  Rt.region_exit rt m;
  let err_dangling = Result.is_error (Rt.check_invariants rt) in
  Rt.clear_dead_region_ptrs rt slot ~count:1;
  let ok_after_clear = Result.is_ok (Rt.check_invariants rt) in
  Rt.shadow_pop_frame rt;
  Rt.destroy rt;
  print_s
    [%message
      "" (ok_while_live : bool) (err_dangling : bool) (ok_after_clear : bool)];
  [%expect
    {| ((ok_while_live true) (err_dangling true) (ok_after_clear true)) |}]
;;

let%expect_test "multi-instance isolation" =
  let rt1 = Rt.create () in
  let rt2 = Rt.create () in
  let b1 = Rt.gc_alloc rt1 (Header.bytes ~length:16 Unmarked) in
  let b2 = Rt.gc_alloc rt2 (Header.bytes ~length:16 Unmarked) in
  let s1 = Rt.shadow_push rt1 ~slots:1 in
  let s2 = Rt.shadow_push rt2 ~slots:1 in
  Memory.store_addr s1 b1;
  Memory.store_addr s2 b2;
  let owns_isolated =
    Rt.heap_owns rt1 b1
    && (not (Rt.heap_owns rt1 b2))
    && Rt.heap_owns rt2 b2
    && not (Rt.heap_owns rt2 b1)
  in
  Rt.destroy rt1;
  let rt2_still_ok =
    Rt.heap_is_live rt2 b2 && Result.is_ok (Rt.check_invariants rt2)
  in
  Rt.destroy rt2;
  print_s [%message "" (owns_isolated : bool) (rt2_still_ok : bool)];
  [%expect {| ((owns_isolated true) (rt2_still_ok true)) |}]
;;

let%expect_test "the runtime's binders are numbered from 2^40, above templates'"
  =
  print_s
    [%message
      ""
        ~initial_quote_stamp:(Rt.initial_quote_stamp : int)
        ~is_2_40:(Rt.initial_quote_stamp = 1 lsl 40 : bool)];
  [%expect {| ((initial_quote_stamp 1099511627776) (is_2_40 true)) |}]
;;
