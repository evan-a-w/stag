open! Import
open Layout_helpers
module Addr = Memory.Addr

let manual = { Rt.Gc_config.space_overhead = 100; min_words = Int.max_value }
let word block i = Addr.add block (i * 8)
let small n = Addr.of_word (Nativeint_u.of_int n)

let scanned ~size ~scalars =
  Header.scanned ~size_words:size ~scalar_words:scalars
;;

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

let static_headers rt =
  let acc = ref [] in
  Rt.For_testing.static_iter rt ~f:(fun block ->
    acc := Header.sexp_of_t (Header.load block) :: !acc);
  List.rev !acc
;;

let%expect_test "immortal blocks, bump allocated" =
  let rt = Rt.create ~gc_config:manual () in
  let a = Rt.static_alloc rt (scanned ~size:2 ~scalars:1 Unmarked) in
  let b = Rt.static_alloc rt (Header.bytes ~length:5 Marked) in
  let c = Rt.static_alloc rt (scanned ~size:1 ~scalars:0 Immortal) in
  Memory.store_64 a #7L;
  Memory.store_addr (word a 1) c;
  print_s [%sexp (static_headers rt : Sexp.t list)];
  print_s
    [%message
      ""
        ~a_to_c:(Addr.equal (Memory.load_addr (word a 1)) c : bool)
        ~a_scalar:(Int64_u.to_int (Memory.load_64 a) : int)
        ~bump_offsets:((Addr.diff b a, Addr.diff c b) : int * int)
        ~contains:
          ([ Rt.static_owns rt a
           ; Rt.static_owns rt (Addr.add a (-8))
           ; Rt.static_owns rt (word c 1)
           ; Rt.static_owns rt b
           ; Rt.static_owns rt (Addr.null ())
           ]
           : bool list)
        ~invariants:(check_invariants_sexp rt : Sexp.t)];
  let count = ref 0 in
  Rt.For_testing.static_iter rt ~f:(fun _ -> incr count);
  print_s [%message "" ~blocks:(!count : int)];
  Rt.destroy rt;
  [%expect
    {|
    ((Scanned (size_words 2) (scalar_words 1) (color Immortal))
     (Bytes (length 5) (color Immortal))
     (Scanned (size_words 1) (scalar_words 0) (color Immortal)))
    ((a_to_c true) (a_scalar 7) (bump_offsets (24 16))
     (contains (true true false true false)) (invariants (Ok ())))
    (blocks 3)
    |}]
;;

let%expect_test "blocks larger than a segment get one of their own" =
  let rt = Rt.create ~gc_config:manual () in
  let a = Rt.static_alloc rt (scanned ~size:1 ~scalars:1 Unmarked) in
  let big = Rt.static_alloc rt (Header.bytes ~length:100_000 Unmarked) in
  let c = Rt.static_alloc rt (scanned ~size:1 ~scalars:1 Unmarked) in
  Memory.store_64 (Addr.add big 99_992) #123456L;
  print_s [%sexp (static_headers rt : Sexp.t list)];
  print_s
    [%message
      ""
        ~a_and_c_adjacent:(Addr.diff c a = 16 : bool)
        ~owns_big_end:(Rt.static_owns rt (Addr.add big 99_999) : bool)
        ~big_tail:(Int64_u.to_int (Memory.load_64 (Addr.add big 99_992)) : int)
        ~invariants:(check_invariants_sexp rt : Sexp.t)];
  Rt.destroy rt;
  [%expect
    {|
    ((Scanned (size_words 1) (scalar_words 1) (color Immortal))
     (Scanned (size_words 1) (scalar_words 1) (color Immortal))
     (Bytes (length 100000) (color Immortal)))
    ((a_and_c_adjacent true) (owns_big_end true) (big_tail 123456)
     (invariants (Ok ())))
    |}]
;;

let%expect_test "zero-size blocks are shared, by heaps too" =
  let rt = Rt.create ~gc_config:manual () in
  let scanned_empty =
    Rt.static_alloc rt (scanned ~size:0 ~scalars:0 Unmarked)
  in
  let bytes_empty = Rt.static_alloc rt (Header.bytes ~length:0 Unmarked) in
  print_s
    [%message
      ""
        ~same:
          ([ Addr.equal scanned_empty (Rt.empty_block ())
           ; Addr.equal bytes_empty (Rt.empty_bytes ())
           ; Addr.equal
               (Rt.gc_alloc rt (scanned ~size:0 ~scalars:0 Unmarked))
               (Rt.empty_block ())
           ; Addr.equal
               (Rt.gc_alloc rt (Header.bytes ~length:0 Unmarked))
               (Rt.empty_bytes ())
           ]
           : bool list)
        ~scanned_header:(Header.load (Rt.empty_block ()) : Header.t)
        ~bytes_header:(Header.load (Rt.empty_bytes ()) : Header.t)
        ~in_static:(Rt.static_owns rt (Rt.empty_block ()) : bool)
        ~block_start:
          (Addr.is_null (Rt.heap_block_start rt (Rt.empty_block ())) : bool)];
  Rt.destroy rt;
  [%expect
    {|
    ((same (true true true true))
     (scanned_header (Scanned (size_words 0) (scalar_words 0) (color Immortal)))
     (bytes_header (Bytes (length 0) (color Immortal))) (in_static false)
     (block_start true))
    |}]
;;

let%expect_test "errors" =
  let rt = Rt.create ~gc_config:manual () in
  let try_ f = print_s [%sexp (Or_error.try_with f : unit Or_error.t)] in
  try_ (fun () ->
    ignore (Rt.static_alloc rt (Header.free ~size_words:1) : Addr.t));
  try_ (fun () -> ignore (Rt.static_alloc rt (Header.handle ~refs:0) : Addr.t));
  Rt.destroy rt;
  try_ (fun () ->
    ignore (Rt.static_alloc rt (scanned ~size:1 ~scalars:1 Unmarked) : Addr.t));
  (* Destroy is idempotent on Rt. *)
  try_ (fun () -> Rt.destroy rt);
  [%expect
    {|
    (Error
     ("Rt.static_alloc: a Free header"
      (header (Free (size_words 1) (color Unmarked)))))
    (Error
     ("Rt.static_alloc: a Handle header"
      (header (Handle (size_words 1) (color Unmarked)))))
    (Error ("Rt: destroyed" (name static_alloc)))
    (Ok ())
    |}]
;;

let%expect_test "globals: scalars, then pointer slots that are roots" =
  let rt = Rt.create ~gc_config:manual () in
  (* An i8, an i64 and two pointers: 16 bytes of scalars, then two slots. *)
  let global =
    Rt.alloc_global rt (layout (struct_ [ scalar I8; ptr; scalar I64; ptr ]))
  in
  let nothing = Rt.alloc_global rt (layout (struct_ [])) in
  let only_scalars = Rt.alloc_global rt (layout (scalar I32)) in
  let a = Rt.gc_alloc rt (scanned ~size:1 ~scalars:1 Unmarked) in
  let b = Rt.gc_alloc rt (scanned ~size:1 ~scalars:1 Unmarked) in
  Memory.store_addr (Rt.Global.ptrs global) a;
  Memory.store_addr (Addr.add (Rt.Global.ptrs global) 8) b;
  let stats_rooted = Rt.gc_collect rt in
  print_s
    [%message
      ""
        ~ptrs_from_scalars:
          (Addr.diff (Rt.Global.ptrs global) (Rt.Global.scalars global) : int)
        ~header:(Header.load (Rt.Global.block global) : Header.t)
        ~empty_global_is_empty_bytes:
          (Addr.equal (Rt.Global.block nothing) (Rt.empty_bytes ()) : bool)
        ~only_scalars_header:
          (Header.load (Rt.Global.block only_scalars) : Header.t)
        ~marked_while_rooted:(stats_rooted.marked_blocks : int)];
  Rt.remove_global rt global;
  let stats_removed = Rt.gc_collect rt in
  print_s
    [%message "removed" ~freed_after_remove:(stats_removed.freed_blocks : int)];
  print_s
    [%sexp
      (Or_error.try_with (fun () -> Rt.remove_global rt global)
       : unit Or_error.t)];
  Rt.remove_global rt nothing;
  Rt.remove_global rt only_scalars;
  Rt.destroy rt;
  [%expect
    {|
    ((ptrs_from_scalars 16) (header (Bytes (length 32) (color Immortal)))
     (empty_global_is_empty_bytes true)
     (only_scalars_header (Bytes (length 8) (color Immortal)))
     (marked_while_rooted 2))
    (removed (freed_after_remove 2))
    (Error "Rt.remove_global: already removed")
    |}]
;;

let%expect_test "a global keeps what its slots point to alive, until removed" =
  let rt = Rt.create ~gc_config:manual () in
  let global = Rt.alloc_global rt (layout (struct_ [ ptr; scalar I64 ])) in
  let cell = Rt.gc_alloc rt (scanned ~size:2 ~scalars:1 Unmarked) in
  let other = Rt.gc_alloc rt (scanned ~size:1 ~scalars:1 Unmarked) in
  Memory.store_addr (word cell 1) other;
  Memory.store_addr (Rt.Global.ptrs global) cell;
  Memory.store_64 (Rt.Global.scalars global) #42L;
  let collect () =
    let stats = Rt.gc_collect rt in
    print_s [%sexp (stats : Rt.Gc_stats.t)];
    Rt.check_invariants rt |> ok_exn
  in
  collect ();
  print_s
    [%message
      ""
        ~scalar:
          (Int64_u.to_int (Memory.load_64 (Rt.Global.scalars global)) : int)];
  Rt.remove_global rt global;
  collect ();
  Rt.destroy rt;
  [%expect
    {|
    ((collections 1) (marked_blocks 2) (marked_words 3) (freed_blocks 0)
     (freed_words 0) (live_words 3))
    (scalar 42)
    ((collections 2) (marked_blocks 0) (marked_words 0) (freed_blocks 2)
     (freed_words 3) (live_words 0))
    |}]
;;

let%expect_test "check_invariants: static data must not point into the heap" =
  let rt = Rt.create ~gc_config:manual () in
  let frame = Rt.shadow_push rt ~slots:1 in
  let cell = Rt.gc_alloc rt (scanned ~size:1 ~scalars:1 Unmarked) in
  Memory.store_addr frame cell;
  let a = Rt.static_alloc rt (scanned ~size:3 ~scalars:0 Unmarked) in
  let b = Rt.static_alloc rt (scanned ~size:1 ~scalars:0 Unmarked) in
  (* Static data, a niche value, empty atom: fine. *)
  Memory.store_addr a b;
  Memory.store_addr (word a 1) (small 3);
  Memory.store_addr (word a 2) (Rt.empty_block ());
  (* Even a heap address stored in a [Bytes] static block is not a pointer. *)
  let bytes = Rt.static_alloc rt (Header.bytes ~length:8 Unmarked) in
  Memory.store_addr bytes cell;
  print_s (check_invariants_sexp rt);
  Memory.store_addr (word a 1) cell;
  print_s (check_invariants_sexp rt);
  Rt.shadow_pop_frame rt;
  Rt.destroy rt;
  [%expect
    {|
    (Ok ())
    (Error "static block[0] word[1]: static data points into the heap (<addr>)")
    |}]
;;
