open! Import
module Addr = Memory.Addr

module Test_interpreter = struct
  module Value = Treewalk.Value

  type t =
    { inner : Treewalk.t
    ; lower : Lower.t
    }

  let type_id : t Type_equal.Id.t =
    Type_equal.Id.create ~name:"Test_values.Test_interpreter" sexp_of_opaque
  ;;

  let create ~stamps () =
    { inner = Treewalk.create ~stamps (); lower = Lower.create () }
  ;;

  let set_output t output = Treewalk.set_output t.inner output
  let set_argv t argv = Treewalk.set_argv t.inner argv
  let with_output t output ~f = Treewalk.with_output t.inner output ~f
  let set_limits t limits = Treewalk.set_limits t.inner limits
  let set_check_code t = Treewalk.set_check_code t.inner

  let add_ident_info t ~ident ~info =
    Lower.add_ident_info t.lower ~ident ~info;
    Treewalk.add_ident_info t.inner ~ident ~info
  ;;

  let add_type_decl t ~name ~decl =
    Lower.add_type_decl t.lower ~name ~decl;
    Treewalk.add_type_decl t.inner ~name ~decl
  ;;

  let add_scc t scc ~allocations =
    Lower.add_scc t.lower scc ~allocations;
    Treewalk.add_scc t.inner scc ~allocations
  ;;

  let splice t ~code ~level ~entry ~reflect =
    Treewalk.splice t.inner ~code ~level ~entry ~reflect
  ;;

  let run t expr ~level ~reflect = Treewalk.run t.inner expr ~level ~reflect
  let global_info t ~ident = Treewalk.global_info t.inner ~ident

  let run_expect_test t test ~on_expect =
    Treewalk.run_expect_test t.inner test ~on_expect
  ;;

  let eval_expr ?bindings t expr = Treewalk.eval_expr ?bindings t.inner expr
  let eval_toplevel t ~ident = Treewalk.eval_toplevel t.inner ~ident
  let find t ~ident = Treewalk.find t.inner ~ident
end

let test_interpreter = (module Test_interpreter : Interpreter_intf.S)

let prelude_refs =
  {|
let _prelude_refs
  (_ : list[int])
  (_ : option[int])
  (_ : Stag.Type_expr.t)
  (_ : Stag.Type_decl.Kind.t)
  (_ : Stag.Pattern.t)
  (_ : Stag.Expr.t)
  (_ : Stag.Toplevel.t)
  (_ : Stag.Type_ref.Path.t)
  (_ : Stag.Type.Decl.t)
  = ()
|}
;;

let check_program source =
  let program =
    match Parser.program ~file:"test.stag" (prelude_refs ^ "\n" ^ source) with
    | Ok p -> p
    | Error error -> raise_s [%message "Parse failed" (error : Parser.Error.t)]
  in
  let driver =
    match Driver.check ~interpreter:test_interpreter program with
    | Ok d -> d
    | Error failed ->
      raise_s
        [%message "Typecheck failed" (failed.errors : Typecheck_error.t list)]
  in
  let state =
    Interpreter.state (Driver.interpreter driver) Test_interpreter.type_id
    |> Option.value_exn
  in
  let checked = Driver.checked driver in
  let find_top name =
    List.find_map_exn checked.program.sccs ~f:(fun scc ->
      List.find_map scc.members ~f:(fun top ->
        Option.some_if (String.equal top.ident.name name) top.ident))
  in
  let eval_top name =
    let ident = find_top name in
    Treewalk.eval_toplevel state.inner ~ident |> Or_error.ok_exn;
    Treewalk.find state.inner ~ident |> Or_error.ok_exn
  in
  let top_ty name =
    let ident = find_top name in
    let info = Treewalk.global_info state.inner ~ident |> Option.value_exn in
    info.ty
  in
  Lower.runtime_types state.lower, eval_top, top_ty, checked
;;

let prelude_runtime_types =
  lazy
    (let rt, _, _, _ = check_program "" in
     rt)
;;

let layout_exn rt ty =
  match Runtime_types.layout rt ty with
  | Ok l -> l
  | Error e ->
    raise_s
      [%message
        "Runtime_types.layout failed"
          ~ty:(Type.to_string_hum ty : string)
          (e : Runtime_types.Error.t)]
;;

let shape_layout_exn shape = Layout.of_shape shape |> Or_error.ok_exn
let prelude_con name args = Type.TCon (Prelude_path.canonical name, args)
let option_ty a = prelude_con "option" [ Type.ATy a ]
let list_ty a = prelude_con "list" [ Type.ATy a ]
let ptr_ty a = Type.TCon (Runtime_types.ptr_name, [ Type.ATy a ])
let box_ty a = Type.TCon (Type.box_name, [ Type.ATy a ])

let poly_row entries =
  List.fold_right entries ~init:Type.REmpty ~f:(fun (label, ty) rest ->
    Type.RExtend (label, Type.Present, Type.Absent, ty, rest))
;;

let poly_record_ty id entries = Type.TRecord { id; row = poly_row entries }
let poly_variant_ty id entries = Type.TVariant { id; row = poly_row entries }

let capture_exn f =
  match f () with
  | _ -> Sexp.Atom "DID_NOT_RAISE"
  | exception exn -> Exn.sexp_of_t exn
;;

let with_state ?gc_config f =
  let live_before = Memory.Chunk.For_testing.live () in
  let state = Runtime_state.create ?gc_config () in
  let result =
    Exn.protect
      ~f:(fun () -> f state)
      ~finally:(fun () -> Runtime_state.destroy state)
  in
  let leaked_chunks = Memory.Chunk.For_testing.live () - live_before in
  if leaked_chunks <> 0
  then raise_s [%message "Chunk leak detected" (leaked_chunks : int)];
  result
;;

let make_value state rt ty ~init =
  let layout = layout_exn rt ty in
  Runtime_state.with_temp_value state layout ~f:(fun ~scalars ~ptrs ->
    init ~layout ~dst_s:scalars ~dst_p:ptrs;
    Value.of_memory
      ~state
      ~runtime_types:rt
      ~ty
      ~layout
      ~src_s:scalars
      ~src_p:ptrs)
;;

let write_int dst_s n = Memory.store_64 dst_s (Int64_u.of_int n)

let write_bool dst_s b =
  Memory.store_8 dst_s (Int8_u.of_int (if b then 1 else 0))
;;

let write_char dst_s c = Memory.store_8 dst_s (Int8_u.of_int (Char.to_int c))

let write_str state dst_p s =
  Memory.store_addr dst_p (Runtime_state.alloc_string state s)
;;

let write_case layout ~case ~dst_s ~dst_p ~fields =
  let plan = Layout.write_plan layout [] ~case in
  Layout_mem.zero_plan_ptrs plan ~dst_p;
  List.iteri fields ~f:(fun j f ->
    let place = Layout.place layout [ Case case; Field j ] in
    f
      ~layout:place.layout
      ~dst_s:(Addr.add dst_s place.scalar_offset)
      ~dst_p:(Addr.add dst_p (place.ptr_index * 8)));
  Layout_mem.write_plan_tag plan ~dst_s ~dst_p
;;

let write_struct layout ~dst_s ~dst_p ~fields =
  Layout_mem.zero_ptrs dst_p ~count:(Layout.ptr_words layout);
  List.iteri fields ~f:(fun i f ->
    let place = Layout.place layout [ Field i ] in
    f
      ~layout:place.layout
      ~dst_s:(Addr.add dst_s place.scalar_offset)
      ~dst_p:(Addr.add dst_p (place.ptr_index * 8)))
;;

let write_box state elem_layout ~dst_p ~init =
  let block = Runtime_state.alloc_heap_block state elem_layout in
  Memory.store_addr dst_p block;
  init
    ~layout:elem_layout
    ~dst_s:block
    ~dst_p:(Layout_mem.block_ptrs elem_layout block)
;;

let rec write_list state rt elem_ty elem_writer elems ~layout ~dst_s ~dst_p =
  match elems with
  | [] -> write_case layout ~case:0 ~dst_s ~dst_p ~fields:[]
  | x :: xs ->
    let pair_ty = Type.TTuple [ elem_ty; list_ty elem_ty ] in
    let pair_layout = layout_exn rt pair_ty in
    write_case
      layout
      ~case:1
      ~dst_s
      ~dst_p
      ~fields:
        [ (fun ~layout:_ ~dst_s:_ ~dst_p ->
            write_box
              state
              pair_layout
              ~dst_p
              ~init:(fun ~layout ~dst_s ~dst_p ->
                write_struct
                  layout
                  ~dst_s
                  ~dst_p
                  ~fields:
                    [ elem_writer x
                    ; write_list state rt elem_ty elem_writer xs
                    ]))
        ]
;;

let%expect_test "Scalar_stack: alignment, zeroing, 0-byte alloc, mark reuse" =
  let live_before = Memory.Chunk.For_testing.live () in
  let stack = Scalar_stack.create () in
  let m0 = Scalar_stack.enter stack in
  let a0 = Scalar_stack.alloc stack 0 in
  let sizes = [| 1; 3; 7; 8; 9; 15; 16 |] in
  let addrs = Array.create ~len:(Array.length sizes) (Addr.null ()) in
  for i = 0 to Array.length sizes - 1 do
    addrs.(i) <- Scalar_stack.alloc stack sizes.(i)
  done;
  let aligned =
    List.init (Array.length addrs) ~f:(fun i -> Addr.is_aligned addrs.(i) 8)
    |> List.for_all ~f:Fn.id
  in
  let diffs =
    List.init
      (Array.length addrs - 1)
      ~f:(fun i -> Addr.diff addrs.(i + 1) addrs.(i))
  in
  let first = addrs.(0) in
  let initially_zero = Int64_u.to_int (Memory.load_64 first) = 0 in
  Memory.store_64 first (Int64_u.of_int 0x1234_5678_9abc);
  let after_write = Int64_u.to_int (Memory.load_64 first) in
  Scalar_stack.exit stack m0;
  let m1 = Scalar_stack.enter stack in
  let reused = Scalar_stack.alloc stack 8 in
  let same_addr = Addr.equal first reused in
  let zeroed_on_reuse = Int64_u.to_int (Memory.load_64 reused) = 0 in
  Scalar_stack.exit stack m1;
  let neg_exn =
    capture_exn (fun () -> ignore (Scalar_stack.alloc stack (-1) : Addr.t))
  in
  let bad_seg_exn =
    capture_exn (fun () ->
      ignore (Scalar_stack.create ~segment_bytes:4 () : Scalar_stack.t))
  in
  Scalar_stack.destroy stack;
  let after_destroy =
    [ capture_exn (fun () ->
        ignore (Scalar_stack.enter stack : Scalar_stack.Mark.t))
    ; capture_exn (fun () -> ignore (Scalar_stack.alloc stack 8 : Addr.t))
    ; capture_exn (fun () -> Scalar_stack.exit stack m1)
    ; capture_exn (fun () -> Scalar_stack.destroy stack)
    ]
  in
  let leaked = Memory.Chunk.For_testing.live () - live_before in
  print_s
    [%message
      ""
        (Addr.is_null a0 : bool)
        (aligned : bool)
        (diffs : int list)
        (initially_zero : bool)
        (after_write : int)
        (same_addr : bool)
        (zeroed_on_reuse : bool)
        (neg_exn : Sexp.t)
        (bad_seg_exn : Sexp.t)
        (after_destroy : Sexp.t list)
        (leaked : int)];
  [%expect
    {|
    (("Addr.is_null a0" true) (aligned true) (diffs (8 8 8 8 16 16))
     (initially_zero true) (after_write 20015998343868) (same_addr true)
     (zeroed_on_reuse true) (neg_exn (Scalar_stack.alloc (bytes -1)))
     (bad_seg_exn (Scalar_stack.create (segment_bytes 4)))
     (after_destroy
      ("Scalar_stack.enter: destroyed" "Scalar_stack.alloc: destroyed"
       ("Scalar_stack.exit: not a live mark" (mark ((depth 1) (generation 2))))
       "Scalar_stack.destroy: destroyed"))
     (leaked 0))
    |}]
;;

let%expect_test "Scalar_stack: multi-segment (>64 KiB), oversized frames, deep \
                 marks"
  =
  let live_before = Memory.Chunk.For_testing.live () in
  let stack = Scalar_stack.create () in
  let m = Scalar_stack.enter stack in
  let blocks = Array.create ~len:20 (Addr.null ()) in
  for i = 0 to 19 do
    let a = Scalar_stack.alloc stack 4096 in
    Memory.store_64 a (Int64_u.of_int ((i * 100) + 7));
    Memory.store_64 (Addr.add a 4088) (Int64_u.of_int ((i * 100) + 99));
    blocks.(i) <- a
  done;
  let all_preserved =
    List.init 20 ~f:(fun i ->
      let a = blocks.(i) in
      Int64_u.to_int (Memory.load_64 a) = (i * 100) + 7
      && Int64_u.to_int (Memory.load_64 (Addr.add a 4088)) = (i * 100) + 99)
    |> List.for_all ~f:Fn.id
  in
  let chunks_for_80k = Memory.Chunk.For_testing.live () - live_before in
  Scalar_stack.exit stack m;
  Scalar_stack.destroy stack;
  let s2 = Scalar_stack.create ~segment_bytes:64 () in
  let m_outer = Scalar_stack.enter s2 in
  let seg_addrs = Array.create ~len:6 (Addr.null ()) in
  for i = 0 to 5 do
    let a = Scalar_stack.alloc s2 64 in
    Memory.store_64 a (Int64_u.of_int (i + 1));
    seg_addrs.(i) <- a
  done;
  let six_segs_ok =
    List.init 6 ~f:(fun i ->
      Int64_u.to_int (Memory.load_64 seg_addrs.(i)) = i + 1)
    |> List.for_all ~f:Fn.id
  in
  Scalar_stack.exit s2 m_outer;
  let m_ov = Scalar_stack.enter s2 in
  let _fill0 = Scalar_stack.alloc s2 64 in
  let ov256 = Scalar_stack.alloc s2 256 in
  Memory.store_64 (Addr.add ov256 248) (Int64_u.of_int 42);
  Scalar_stack.exit s2 m_ov;
  let m_reuse = Scalar_stack.enter s2 in
  let _fill0' = Scalar_stack.alloc s2 64 in
  let ov128 = Scalar_stack.alloc s2 128 in
  let reused_oversized = Addr.equal ov256 ov128 in
  let ov128_zeroed = Int64_u.to_int (Memory.load_64 ov128) = 0 in
  Scalar_stack.exit s2 m_reuse;
  let m_grow = Scalar_stack.enter s2 in
  let _fill0'' = Scalar_stack.alloc s2 64 in
  let ov512 = Scalar_stack.alloc s2 512 in
  Memory.store_64 (Addr.add ov512 504) (Int64_u.of_int 777);
  let ov512_ok = Int64_u.to_int (Memory.load_64 (Addr.add ov512 504)) = 777 in
  Scalar_stack.exit s2 m_grow;
  let marks = Array.init 24 ~f:(fun _ -> Scalar_stack.enter s2) in
  let mid_mark = marks.(10) in
  let leaf_mark = marks.(23) in
  Scalar_stack.exit s2 mid_mark;
  let stale_leaf_exn = capture_exn (fun () -> Scalar_stack.exit s2 leaf_mark) in
  let double_mid_exn = capture_exn (fun () -> Scalar_stack.exit s2 mid_mark) in
  let fresh_at_10 = Scalar_stack.enter s2 in
  let stale_gen_exn = capture_exn (fun () -> Scalar_stack.exit s2 mid_mark) in
  let marks_distinct = not (Scalar_stack.Mark.equal mid_mark fresh_at_10) in
  Scalar_stack.exit s2 marks.(0);
  Scalar_stack.destroy s2;
  let leaked = Memory.Chunk.For_testing.live () - live_before in
  print_s
    [%message
      ""
        (all_preserved : bool)
        (chunks_for_80k : int)
        (six_segs_ok : bool)
        (reused_oversized : bool)
        (ov128_zeroed : bool)
        (ov512_ok : bool)
        (stale_leaf_exn : Sexp.t)
        (double_mid_exn : Sexp.t)
        (stale_gen_exn : Sexp.t)
        (marks_distinct : bool)
        (leaked : int)];
  [%expect
    {|
    ((all_preserved true) (chunks_for_80k 2) (six_segs_ok true)
     (reused_oversized true) (ov128_zeroed true) (ov512_ok true)
     (stale_leaf_exn
      ("Scalar_stack.exit: not a live mark" (mark ((depth 24) (generation 1)))))
     (double_mid_exn
      ("Scalar_stack.exit: not a live mark" (mark ((depth 11) (generation 1)))))
     (stale_gen_exn
      ("Scalar_stack.exit: not a live mark" (mark ((depth 11) (generation 1)))))
     (marks_distinct true) (leaked 0))
    |}]
;;

let root_table_words rt =
  let words = ref [] in
  Root_table.iter rt ~f:(fun addr ->
    let w = Nativeint_u.to_int (Addr.to_word addr) in
    words := w :: !words);
  List.sort !words ~compare:Int.compare
;;

let%expect_test "Root_table: register, O(1) swap-remove, defer/drain, growth" =
  let live_before = Memory.Chunk.For_testing.live () in
  let c_rt = Rt.create () in
  let rt = Root_table.create c_rt in
  let mk n = Addr.of_word (Nativeint_u.of_int n) in
  let id_empty = Root_table.register rt [||] in
  let id_a = Root_table.register rt [| mk 10; mk 11 |] in
  let id_b = Root_table.register rt [| mk 20 |] in
  let id_c = Root_table.register rt [| mk 30; mk 31; mk 32 |] in
  let id_d = Root_table.register rt [| mk 40 |] in
  let initial_count = Root_table.live_count rt in
  let initial_words = root_table_words rt in
  Root_table.unregister rt id_a;
  let after_first = Root_table.live_count rt, root_table_words rt in
  Root_table.unregister rt id_c;
  let after_middle = Root_table.live_count rt, root_table_words rt in
  Root_table.unregister rt id_d;
  let after_last = Root_table.live_count rt, root_table_words rt in
  Root_table.unregister rt id_c;
  Root_table.unregister rt id_empty;
  Root_table.unregister rt id_b;
  let after_all = Root_table.live_count rt, root_table_words rt in
  (* Trigger moved_id = id during multi-slot swap-remove: x=[100] (slot 0),
     y=[101] (slot 1), m=[200; 201] (slots 2, 3). Unregister y -> moves (m,1) to
     slot 1 so m.indices = [|2; 1|]. Register z=[102] (slot 3), unregister x ->
     moves z to slot 0. Slots are now [z; (m,1); (m,0)]. Unregistering m moves
     (m,0) into (m,1)'s slot! *)
  let x = Root_table.register rt [| mk 100 |] in
  let y = Root_table.register rt [| mk 101 |] in
  let m = Root_table.register rt [| mk 200; mk 201 |] in
  Root_table.unregister rt y;
  let z = Root_table.register rt [| mk 102 |] in
  Root_table.unregister rt x;
  Root_table.unregister rt m;
  let after_self_swap = Root_table.live_count rt, root_table_words rt in
  Root_table.unregister rt z;
  let ids =
    List.init 80 ~f:(fun i -> Root_table.register rt [| mk (1000 + i) |])
  in
  let count_at_80 = Root_table.live_count rt in
  let len_words_80 = List.length (root_table_words rt) in
  List.iteri ids ~f:(fun i id ->
    if i % 2 = 0 then Root_table.defer_unregister rt id);
  let before_drain = Root_table.live_count rt in
  Root_table.drain_deferred rt;
  let after_drain = Root_table.live_count rt in
  let remaining_even_check =
    List.for_all (root_table_words rt) ~f:(fun w -> (w - 1000) % 2 = 1)
  in
  Root_table.destroy rt;
  let post_destroy_register_exn =
    capture_exn (fun () ->
      ignore (Root_table.register rt [| mk 1 |] : Root_table.Id.t))
  in
  Root_table.unregister rt (List.hd_exn ids);
  Root_table.defer_unregister rt (List.hd_exn ids);
  Root_table.drain_deferred rt;
  Rt.destroy c_rt;
  let leaked = Memory.Chunk.For_testing.live () - live_before in
  print_s
    [%message
      ""
        (initial_count : int)
        (initial_words : int list)
        (after_first : int * int list)
        (after_middle : int * int list)
        (after_last : int * int list)
        (after_all : int * int list)
        (after_self_swap : int * int list)
        (count_at_80 : int)
        (len_words_80 : int)
        (before_drain : int)
        (after_drain : int)
        (remaining_even_check : bool)
        (post_destroy_register_exn : Sexp.t)
        (leaked : int)];
  [%expect
    {|
    ((initial_count 5) (initial_words (10 11 20 30 31 32 40))
     (after_first (4 (20 30 31 32 40))) (after_middle (3 (20 40)))
     (after_last (2 (20))) (after_all (0 ())) (after_self_swap (1 (102)))
     (count_at_80 80) (len_words_80 80) (before_drain 80) (after_drain 40)
     (remaining_even_check true)
     (post_destroy_register_exn "Root_table: destroyed") (leaked 0))
    |}]
;;

let%expect_test "Root_table: GC integration with Rt.gc_collect and \
                 Rt.check_invariants"
  =
  let live_before = Memory.Chunk.For_testing.live () in
  let c_rt = Rt.create () in
  let rt = Root_table.create c_rt in
  let hdr = Header.scanned ~size_words:2 ~scalar_words:2 Unmarked in
  let b1 = Rt.gc_alloc c_rt hdr in
  let b2 = Rt.gc_alloc c_rt hdr in
  let b3 = Rt.gc_alloc c_rt hdr in
  Memory.store_64 b1 (Int64_u.of_int 111);
  Memory.store_64 b2 (Int64_u.of_int 222);
  let r1 = Root_table.register rt [| b1; b2 |] in
  ignore (b3 : Addr.t);
  let stats1 = Rt.gc_collect c_rt in
  let inv1 = Rt.check_invariants c_rt in
  let values_preserved =
    Int64_u.to_int (Memory.load_64 b1), Int64_u.to_int (Memory.load_64 b2)
  in
  Root_table.defer_unregister rt r1;
  Root_table.drain_deferred rt;
  let stats2 = Rt.gc_collect c_rt in
  let inv2 = Rt.check_invariants c_rt in
  Root_table.destroy rt;
  Rt.destroy c_rt;
  let leaked = Memory.Chunk.For_testing.live () - live_before in
  print_s
    [%message
      ""
        (stats1 : Rt.Gc_stats.t)
        (inv1 : unit Or_error.t)
        (values_preserved : int * int)
        (stats2 : Rt.Gc_stats.t)
        (inv2 : unit Or_error.t)
        (leaked : int)];
  [%expect
    {|
    ((stats1
      ((collections 1) (marked_blocks 2) (marked_words 4) (freed_blocks 1)
       (freed_words 2) (live_words 4)))
     (inv1 (Ok ())) (values_preserved (111 222))
     (stats2
      ((collections 2) (marked_blocks 0) (marked_words 0) (freed_blocks 2)
       (freed_words 4) (live_words 0)))
     (inv2 (Ok ())) (leaked 0))
    |}]
;;

let%expect_test "Layout_mem: scalar load/store unsigned masking and float \
                 errors"
  =
  let chunk = Memory.Chunk.create ~bytes:64 ~align:8 in
  let base = Memory.Chunk.base chunk in
  let roundtrip scalar vals =
    List.map vals ~f:(fun v ->
      Layout_mem.store_scalar_int scalar base v;
      Layout_mem.load_scalar_int scalar base)
  in
  let i8 = roundtrip I8 [ 0; 127; 128; 255; -1 ] in
  let i16 = roundtrip I16 [ 0; 32767; 32768; 65535; -1 ] in
  let i32 = roundtrip I32 [ 0; 0x7fff_ffff; 0x8000_0000; 0xffff_ffff; -1 ] in
  let i64 =
    roundtrip I64 [ 0; -1; 42; -999_999; Int.max_value; Int.min_value ]
  in
  let code = roundtrip Code [ 0x1000; 0x1234_5678 ] in
  let float_errors =
    [ capture_exn (fun () -> ignore (Layout_mem.load_scalar_int F32 base : int))
    ; capture_exn (fun () -> ignore (Layout_mem.load_scalar_int F64 base : int))
    ; capture_exn (fun () -> Layout_mem.store_scalar_int F32 base 0)
    ; capture_exn (fun () -> Layout_mem.store_scalar_int F64 base 0)
    ]
  in
  Memory.Chunk.destroy chunk;
  print_s
    [%message
      ""
        (i8 : int list)
        (i16 : int list)
        (i32 : int list)
        (i64 : int list)
        (code : int list)
        (float_errors : Sexp.t list)];
  [%expect
    {|
    ((i8 (0 127 128 255 255)) (i16 (0 32767 32768 65535 65535))
     (i32 (0 2147483647 2147483648 4294967295 4294967295))
     (i64 (0 -1 42 -999999 4611686018427387903 -4611686018427387904))
     (code (4096 305419896))
     (float_errors
      (("Layout_mem.load_scalar_int: float scalar" (scalar F32))
       ("Layout_mem.load_scalar_int: float scalar" (scalar F64))
       ("Layout_mem.store_scalar_int: float scalar" (scalar F32))
       ("Layout_mem.store_scalar_int: float scalar" (scalar F64)))))
    |}]
;;

let%expect_test "Layout_mem: discriminants (Single, Tag, wrapped Niche scalar \
                 & ptr, Uninhabited)"
  =
  let chunk = Memory.Chunk.create ~bytes:256 ~align:8 in
  let base_s = Memory.Chunk.base chunk in
  let base_p = Addr.add base_s 128 in
  let unit_s = Shape.Struct { repr = Default; fields = [] } in
  let uninhabited_s = Shape.Union { repr = Default; cases = [] } in
  let test_disc label layout cases ~prepare_case =
    let disc = Layout.discriminant layout |> Option.value_exn in
    let results =
      List.map cases ~f:(fun c ->
        Memory.fill_zero base_s ~bytes:128;
        Memory.fill_zero base_p ~bytes:128;
        let plan = Layout.write_plan layout [] ~case:c in
        Layout_mem.write_discriminant plan ~dst_s:base_s ~dst_p:base_p;
        prepare_case c layout base_s base_p;
        c, Layout_mem.read_discriminant disc ~src_s:base_s ~src_p:base_p)
    in
    label, disc, results
  in
  let single_layout =
    shape_layout_exn
      (Union { repr = Default; cases = [ uninhabited_s; unit_s ] })
  in
  let r_single =
    test_disc "single" single_layout [ 1 ] ~prepare_case:(fun _ _ _ _ -> ())
  in
  let tag_i8 =
    shape_layout_exn
      (Union
         { repr = Default
         ; cases =
             [ Scalar { scalar = I64; valid = None }
             ; Scalar { scalar = I64; valid = None }
             ; unit_s
             ]
         })
  in
  let r_tag_i8 =
    test_disc "tag_i8" tag_i8 [ 0; 1; 2 ] ~prepare_case:(fun _ _ _ _ -> ())
  in
  let tag_c =
    shape_layout_exn
      (Union
         { repr = C; cases = [ Scalar { scalar = I8; valid = None }; unit_s ] })
  in
  let r_tag_c =
    test_disc "tag_c" tag_c [ 0; 1 ] ~prepare_case:(fun _ _ _ _ -> ())
  in
  (* 3. Wrapped scalar Niche (I8): valid=(5,254) -> niche start=255, available=6
     values: 255, 0, 1, 2, 3, 4. Put untagged at case 1 so case 0 gets 255, case
     2 gets 1, case 3 gets 2! *)
  let wrapped_i8 =
    shape_layout_exn
      (Union
         { repr = Default
         ; cases =
             [ unit_s
             ; Scalar { scalar = I8; valid = Some (5, 254) }
             ; unit_s
             ; unit_s
             ]
         })
  in
  let r_wrapped_i8 =
    test_disc
      "wrapped_i8_niche"
      wrapped_i8
      [ 0; 1; 2; 3 ]
      ~prepare_case:(fun c _ s _ ->
        if c = 1 then Memory.store_8 s (Int8_u.of_int 5))
  in
  let wrapped_i8_upper_ok =
    let disc = Layout.discriminant wrapped_i8 |> Option.value_exn in
    Memory.store_8 base_s (Int8_u.of_int 254);
    Layout_mem.read_discriminant disc ~src_s:base_s ~src_p:base_p = 1
  in
  (* 4. Wrapped scalar Niche (I16): valid=(5, 65534) -> start=65535, wraps to
     0, 1. *)
  let wrapped_i16 =
    shape_layout_exn
      (Union
         { repr = Default
         ; cases =
             [ unit_s
             ; Scalar { scalar = I16; valid = Some (5, 65534) }
             ; unit_s
             ]
         })
  in
  let r_wrapped_i16 =
    test_disc
      "wrapped_i16_niche"
      wrapped_i16
      [ 0; 1; 2 ]
      ~prepare_case:(fun c _ s _ ->
        if c = 1 then Memory.store_16 s (Int16_u.of_int 65534))
  in
  let ptr_niche =
    shape_layout_exn (Union { repr = Default; cases = [ unit_s; Ptr; unit_s ] })
  in
  let r_ptr_niche =
    test_disc "ptr_niche" ptr_niche [ 0; 1; 2 ] ~prepare_case:(fun c _ _ p ->
      if c = 1
      then Memory.store_addr p (Addr.of_word (Nativeint_u.of_int 0x10000)))
  in
  let inner_opt_ptr = Shape.Union { repr = Default; cases = [ unit_s; Ptr ] } in
  let nested_ptr_niche =
    shape_layout_exn
      (Union { repr = Default; cases = [ unit_s; inner_opt_ptr ] })
  in
  let nested_disc = Layout.discriminant nested_ptr_niche |> Option.value_exn in
  let inner_disc =
    Layout.discriminant (Layout.place nested_ptr_niche [ Case 1 ]).layout
    |> Option.value_exn
  in
  let nested_results =
    let p0 = Layout.write_plan nested_ptr_niche [] ~case:0 in
    Layout_mem.write_discriminant p0 ~dst_s:base_s ~dst_p:base_p;
    let a =
      Layout_mem.read_discriminant nested_disc ~src_s:base_s ~src_p:base_p
    in
    let p1 = Layout.write_plan nested_ptr_niche [] ~case:1 in
    Layout_mem.zero_plan_ptrs p1 ~dst_p:base_p;
    let pi0 = Layout.write_plan nested_ptr_niche [ Case 1 ] ~case:0 in
    Layout_mem.write_discriminant pi0 ~dst_s:base_s ~dst_p:base_p;
    Layout_mem.write_plan_tag p1 ~dst_s:base_s ~dst_p:base_p;
    let b_outer =
      Layout_mem.read_discriminant nested_disc ~src_s:base_s ~src_p:base_p
    in
    let b_inner =
      Layout_mem.read_discriminant inner_disc ~src_s:base_s ~src_p:base_p
    in
    Layout_mem.zero_plan_ptrs p1 ~dst_p:base_p;
    Memory.store_addr base_p (Addr.of_word (Nativeint_u.of_int 0x20000));
    Layout_mem.write_plan_tag p1 ~dst_s:base_s ~dst_p:base_p;
    let c_outer =
      Layout_mem.read_discriminant nested_disc ~src_s:base_s ~src_p:base_p
    in
    let c_inner =
      Layout_mem.read_discriminant inner_disc ~src_s:base_s ~src_p:base_p
    in
    a, (b_outer, b_inner), (c_outer, c_inner)
  in
  let union_with_ptrs =
    shape_layout_exn
      (Union
         { repr = Default
         ; cases = [ unit_s; Struct { repr = Default; fields = [ Ptr; Ptr ] } ]
         })
  in
  Memory.store_addr base_p (Addr.of_word (Nativeint_u.of_int 0xdead0));
  Memory.store_addr
    (Addr.add base_p 8)
    (Addr.of_word (Nativeint_u.of_int 0xdead8));
  let plan_unit = Layout.write_plan union_with_ptrs [] ~case:0 in
  Layout_mem.write_discriminant plan_unit ~dst_s:base_s ~dst_p:base_p;
  let stale_ptrs_zeroed =
    Addr.is_non_pointer (Memory.load_addr base_p)
    && Addr.is_null (Memory.load_addr (Addr.add base_p 8))
  in
  let uninh_layout = shape_layout_exn uninhabited_s in
  let uninh_disc = Layout.discriminant uninh_layout |> Option.value_exn in
  let uninh_exn =
    capture_exn (fun () ->
      ignore
        (Layout_mem.read_discriminant uninh_disc ~src_s:base_s ~src_p:base_p
         : int))
  in
  let ptr_niche_real_heap =
    with_state (fun state ->
      let real_ptr = Runtime_state.alloc_string state "real-heap-ptr" in
      let disc = Layout.discriminant ptr_niche |> Option.value_exn in
      Memory.store_addr base_p real_ptr;
      let with_heap_ptr =
        Layout_mem.read_discriminant disc ~src_s:base_s ~src_p:base_p
      in
      Memory.store_addr base_p (Addr.of_word (Nativeint_u.of_int 50));
      let with_out_of_range_non_ptr =
        Layout_mem.read_discriminant disc ~src_s:base_s ~src_p:base_p
      in
      with_heap_ptr, with_out_of_range_non_ptr)
  in
  let ptr_tag_disc = Layout.Discriminant.Tag (Ptr { ptr_index = 0 }) in
  let ptr_tag_results =
    List.map [ 0; 1; 2 ] ~f:(fun c ->
      let plan : Layout.Write_plan.t =
        { ptr_index = 0
        ; ptr_words = 1
        ; discriminant = Some (Ptr { ptr_index = 0 }, c)
        }
      in
      Layout_mem.write_discriminant plan ~dst_s:base_s ~dst_p:base_p;
      c, Layout_mem.read_discriminant ptr_tag_disc ~src_s:base_s ~src_p:base_p)
  in
  Memory.Chunk.destroy chunk;
  print_s
    [%message
      ""
        (r_single : string * Layout.Discriminant.t * (int * int) list)
        (r_tag_i8 : string * Layout.Discriminant.t * (int * int) list)
        (r_tag_c : string * Layout.Discriminant.t * (int * int) list)
        (r_wrapped_i8 : string * Layout.Discriminant.t * (int * int) list)
        (wrapped_i8_upper_ok : bool)
        (r_wrapped_i16 : string * Layout.Discriminant.t * (int * int) list)
        (r_ptr_niche : string * Layout.Discriminant.t * (int * int) list)
        (ptr_niche_real_heap : int * int)
        (ptr_tag_results : (int * int) list)
        (nested_results : int * (int * int) * (int * int))
        (stale_ptrs_zeroed : bool)
        (uninh_exn : Sexp.t)];
  [%expect
    {|
    ((r_single (single (Single (case 1)) ((1 1))))
     (r_tag_i8
      (tag_i8 (Tag (Scalar (scalar_offset 0) (scalar I8))) ((0 0) (1 1) (2 2))))
     (r_tag_c
      (tag_c (Tag (Scalar (scalar_offset 0) (scalar I32))) ((0 0) (1 1))))
     (r_wrapped_i8
      (wrapped_i8_niche
       (Niche (leaf (Scalar (scalar_offset 0) (scalar I8))) (untagged 1)
        (first 0) (last 3) (start 255))
       ((0 0) (1 1) (2 2) (3 3))))
     (wrapped_i8_upper_ok true)
     (r_wrapped_i16
      (wrapped_i16_niche
       (Niche (leaf (Scalar (scalar_offset 0) (scalar I16))) (untagged 1)
        (first 0) (last 2) (start 65535))
       ((0 0) (1 1) (2 2))))
     (r_ptr_niche
      (ptr_niche
       (Niche (leaf (Ptr (ptr_index 0))) (untagged 1) (first 0) (last 2)
        (start 0))
       ((0 0) (1 1) (2 2))))
     (ptr_niche_real_heap (1 1)) (ptr_tag_results ((0 0) (1 1) (2 2)))
     (nested_results (0 (1 0) (1 1))) (stale_ptrs_zeroed true)
     (uninh_exn "Layout_mem.read_discriminant: uninhabited"))
    |}]
;;

let%expect_test "Layout_mem: copy, copy_to_block, copy_from_block, zero_ptrs, \
                 bytes/ptrs"
  =
  let layout =
    shape_layout_exn
      (Struct
         { repr = Default
         ; fields =
             [ Scalar { scalar = I64; valid = None }
             ; Scalar { scalar = I8; valid = None }
             ; Ptr
             ; Ptr
             ]
         })
  in
  let chunk = Memory.Chunk.create ~bytes:256 ~align:8 in
  let src_s = Memory.Chunk.base chunk in
  let src_p = Addr.add src_s 32 in
  let blk = Addr.add src_s 64 in
  let dst_s = Addr.add src_s 128 in
  let dst_p = Addr.add src_s 160 in
  let p_i64 = Layout.place layout [ Field 0 ] in
  let p_i8 = Layout.place layout [ Field 1 ] in
  let p_ptr0 = Layout.place layout [ Field 2 ] in
  let p_ptr1 = Layout.place layout [ Field 3 ] in
  Memory.store_64 (Addr.add src_s p_i64.scalar_offset) (Int64_u.of_int 987654);
  Memory.store_8 (Addr.add src_s p_i8.scalar_offset) (Int8_u.of_int 0xab);
  let w0 = Addr.of_word (Nativeint_u.of_int 0x10000) in
  let w1 = Addr.of_word (Nativeint_u.of_int 0x20000) in
  Memory.store_addr (Addr.add src_p (p_ptr0.ptr_index * 8)) w0;
  Memory.store_addr (Addr.add src_p (p_ptr1.ptr_index * 8)) w1;
  Layout_mem.copy_to_block layout ~src_s ~src_p ~dst:blk;
  Layout_mem.copy_from_block layout ~src:blk ~dst_s ~dst_p;
  let dst2_s = Addr.add src_s 192 in
  let dst2_p = Addr.add src_s 224 in
  Layout_mem.copy layout ~src_s:dst_s ~src_p:dst_p ~dst_s:dst2_s ~dst_p:dst2_p;
  let empty_layout =
    shape_layout_exn (Struct { repr = Default; fields = [] })
  in
  Layout_mem.copy
    empty_layout
    ~src_s:(Addr.null ())
    ~src_p:(Addr.null ())
    ~dst_s:(Addr.null ())
    ~dst_p:(Addr.null ());
  let block_ptr_offset = Addr.diff (Layout_mem.block_ptrs layout blk) blk in
  let copied_i64 =
    Int64_u.to_int (Memory.load_64 (Addr.add dst2_s p_i64.scalar_offset))
  in
  let copied_i8 =
    Layout_mem.load_scalar_int I8 (Addr.add dst2_s p_i8.scalar_offset)
  in
  let copied_ptrs = Layout_mem.read_ptrs dst2_p ~count:2 in
  let ptrs_match =
    Addr.equal copied_ptrs.(0) w0 && Addr.equal copied_ptrs.(1) w1
  in
  Layout_mem.zero_ptrs dst_p ~count:2;
  let zeroed_ptrs =
    let after = Layout_mem.read_ptrs dst_p ~count:2 in
    Addr.is_null after.(0) && Addr.is_null after.(1)
  in
  let bytes_roundtrip =
    List.map
      [ ""; "abc"; "12345678"; "hello, world!"; "0123456789abcdefABCDEFGH" ]
      ~f:(fun s ->
        let buf = Bytes.of_string s in
        Layout_mem.write_bytes buf ~dst:dst_s;
        let out = Layout_mem.read_bytes dst_s ~len:(String.length s) in
        String.equal s (Bytes.to_string out))
  in
  Memory.Chunk.destroy chunk;
  print_s
    [%message
      ""
        (Layout.scalar_bytes layout : int)
        (block_ptr_offset : int)
        (copied_i64 : int)
        (copied_i8 : int)
        (ptrs_match : bool)
        (zeroed_ptrs : bool)
        (bytes_roundtrip : bool list)];
  [%expect
    {|
    (("Layout.scalar_bytes layout" 16) (block_ptr_offset 16) (copied_i64 987654)
     (copied_i8 171) (ptrs_match true) (zeroed_ptrs true)
     (bytes_roundtrip (true true true true true)))
    |}]
;;

let%expect_test "Runtime_objects & Runtime_state: closures, partials, exns, \
                 strings, handles, temp/snapshot"
  =
  let rt = force prelude_runtime_types in
  with_state (fun state ->
    let int_layout = layout_exn rt Type.int in
    let str_layout = layout_exn rt Type.string in
    let env_layout = layout_exn rt (Type.TTuple [ Type.int; Type.string ]) in
    let fn0 = Compiled.Fn_id.of_int 0 in
    let fn1 = Compiled.Fn_id.of_int 1 in
    let dmark = Rt.region_enter (Runtime_state.rt state) in
    let c_heap =
      Runtime_state.alloc_closure_block
        state
        ~placement:Heap
        ~fn_id:fn0
        ~env_layout
    in
    let c_region =
      Runtime_state.alloc_closure_block
        state
        ~placement:Region
        ~fn_id:fn1
        ~env_layout
    in
    let c_caller =
      Runtime_state.alloc_closure_block
        state
        ~placement:Caller_region
        ~fn_id:fn0
        ~env_layout
    in
    let placement_in_data_stack =
      [ Rt.data_stack_live_contains (Runtime_state.rt state) c_heap
      ; Rt.data_stack_live_contains (Runtime_state.rt state) c_region
      ; Rt.data_stack_live_contains (Runtime_state.rt state) c_caller
      ]
    in
    let b_heap = Runtime_state.alloc_block state ~placement:Heap int_layout in
    let b_region =
      Runtime_state.alloc_block state ~placement:Region int_layout
    in
    let b_caller =
      Runtime_state.alloc_block state ~placement:Caller_region int_layout
    in
    let b_region_direct = Runtime_state.alloc_region_block state int_layout in
    let alloc_block_in_data_stack =
      [ Rt.data_stack_live_contains (Runtime_state.rt state) b_heap
      ; Rt.data_stack_live_contains (Runtime_state.rt state) b_region
      ; Rt.data_stack_live_contains (Runtime_state.rt state) b_caller
      ; Rt.data_stack_live_contains (Runtime_state.rt state) b_region_direct
      ]
    in
    let closure_tags =
      Runtime_objects.closure_tag c_heap, Runtime_objects.closure_tag c_region
    in
    let pt = Runtime_state.partial_table state in
    let p0 =
      Runtime_objects.Partial_table.intern
        pt
        ~fn_id:fn0
        ~applied_count:1
        ~env_layout
        ~arg_layouts:[| int_layout |]
    in
    let p0_dup =
      Runtime_objects.Partial_table.intern
        pt
        ~fn_id:fn0
        ~applied_count:1
        ~env_layout
        ~arg_layouts:[| int_layout |]
    in
    let partial_conflict_env_exn =
      capture_exn (fun () ->
        ignore
          (Runtime_objects.Partial_table.intern
             pt
             ~fn_id:fn0
             ~applied_count:1
             ~env_layout:int_layout
             ~arg_layouts:[| int_layout |]
           : Runtime_objects.Partial_desc.t))
    in
    let partial_conflict_args_exn =
      capture_exn (fun () ->
        ignore
          (Runtime_objects.Partial_table.intern
             pt
             ~fn_id:fn0
             ~applied_count:1
             ~env_layout
             ~arg_layouts:[| str_layout |]
           : Runtime_objects.Partial_desc.t))
    in
    let p1 =
      Runtime_objects.Partial_table.intern
        pt
        ~fn_id:fn0
        ~applied_count:2
        ~env_layout
        ~arg_layouts:[| int_layout; str_layout |]
    in
    let p_block =
      Runtime_state.alloc_partial_block state ~placement:Region p1
    in
    let p_s = Runtime_objects.Partial_desc.payload_scalars p_block in
    let p_p = Runtime_objects.Partial_desc.payload_ptrs p1 p_block in
    Memory.store_64
      (Addr.add p_s p1.arg_slots.(0).scalar_offset)
      (Int64_u.of_int 55);
    let s_arg = Runtime_state.alloc_string state "partial-arg" in
    Memory.store_addr (Addr.add p_p (p1.arg_slots.(1).ptr_index * 8)) s_arg;
    let partial_readback =
      let found_p1 = Runtime_objects.Partial_table.find pt p1.id in
      ( Runtime_objects.closure_tag p_block
      , found_p1.applied_count
      , Int64_u.to_int
          (Memory.load_64 (Addr.add p_s p1.arg_slots.(0).scalar_offset))
      , Runtime_state.read_string
          (Memory.load_addr (Addr.add p_p (p1.arg_slots.(1).ptr_index * 8))) )
    in
    Rt.region_exit (Runtime_state.rt state) dmark;
    let et = Runtime_state.exn_table state in
    let e0 =
      Runtime_objects.Exn_table.intern
        et
        ~name:"Failure"
        ~arg_tys:[| Type.string |]
        ~payload_layout:str_layout
    in
    let e0_dup =
      Runtime_objects.Exn_table.intern
        et
        ~name:"Failure"
        ~arg_tys:[| Type.string |]
        ~payload_layout:str_layout
    in
    let e1 =
      Runtime_objects.Exn_table.intern
        et
        ~name:"Failure"
        ~arg_tys:[| Type.int |]
        ~payload_layout:int_layout
    in
    let exn_blk =
      Runtime_state.alloc_exn_block
        state
        ~exn_id:e0.id
        ~payload_layout:str_layout
    in
    let exn_root = Runtime_state.register_root state [| exn_blk |] in
    let exn_str = Runtime_state.alloc_string state "boom" in
    Memory.store_addr
      (Runtime_objects.exn_payload_ptrs str_layout exn_blk)
      exn_str;
    let exn_readback =
      let found_e0 = Runtime_objects.Exn_table.find et e0.id in
      ( Runtime_objects.exn_id exn_blk
      , found_e0.name
      , Runtime_state.read_string
          (Memory.load_addr
             (Runtime_objects.exn_payload_ptrs str_layout exn_blk))
      , Option.is_some (Runtime_objects.Exn_table.find_opt et e0.id)
      , Option.is_some (Runtime_objects.Exn_table.find_opt et 999) )
    in
    Runtime_state.unregister_root state exn_root;
    let st_empty = Runtime_state.alloc_static_string state "" in
    let dy_empty = Runtime_state.alloc_string state "" in
    let st1 = Runtime_state.alloc_static_string state "interned" in
    let st2 = Runtime_state.alloc_static_string state "interned" in
    let st3 = Runtime_state.alloc_static_string state "other" in
    let strings_ok =
      ( Addr.equal st_empty (Rt.empty_bytes ())
      , Addr.equal dy_empty (Rt.empty_bytes ())
      , Addr.equal st1 st2
      , not (Addr.equal st1 st3)
      , Runtime_state.read_string st1 )
    in
    let h_type =
      Runtime_state.alloc_handle
        state
        Runtime_objects.Type_val.handle_kind
        (Parser.type_expr ~file:"t" "int -> string"
         |> Result.ok
         |> Option.value_exn)
    in
    let h_ref =
      Runtime_state.alloc_handle
        state
        Runtime_objects.Decl_ref_val.handle_kind
        { Decl_ref.kind = Type; name = Syntax.Decl_name.canonical "M.t" }
    in
    let h_intr =
      Runtime_state.alloc_handle
        state
        Runtime_objects.Callable.handle_kind
        (Intrinsic { intrinsic = Intrinsic.Box_make; intrinsic_info = None })
    in
    let handles_ok =
      ( Option.is_some
          (Runtime_state.get_handle
             state
             Runtime_objects.Type_val.handle_kind
             h_type)
      , Option.is_none
          (Runtime_state.get_handle
             state
             Runtime_objects.Decl_ref_val.handle_kind
             h_type)
      , Runtime_state.get_handle
          state
          Runtime_objects.Decl_ref_val.handle_kind
          h_ref
      , Runtime_state.get_handle
          state
          Runtime_objects.Callable.handle_kind
          h_intr )
    in
    let shadow_depth_before = Rt.shadow_depth (Runtime_state.rt state) in
    let ss = Runtime_state.scalar_stack state in
    let probe_mark_before = Scalar_stack.enter ss in
    let probe_addr_before = Scalar_stack.alloc ss 8 in
    Scalar_stack.exit ss probe_mark_before;
    let temp_exn =
      capture_exn (fun () ->
        Runtime_state.with_temp_value
          state
          env_layout
          ~f:(fun ~scalars:_ ~ptrs:_ -> failwith "abort"))
    in
    let shadow_depth_after = Rt.shadow_depth (Runtime_state.rt state) in
    let probe_mark_after = Scalar_stack.enter ss in
    let probe_addr_after = Scalar_stack.alloc ss 8 in
    Scalar_stack.exit ss probe_mark_after;
    let temp_unwound_ok =
      shadow_depth_before = shadow_depth_after
      && Addr.equal probe_addr_before probe_addr_after
    in
    let opt_str_layout = layout_exn rt (option_ty Type.string) in
    let none_snap =
      Runtime_state.with_temp_value
        state
        opt_str_layout
        ~f:(fun ~scalars ~ptrs ->
          write_case
            opt_str_layout
            ~case:0
            ~dst_s:scalars
            ~dst_p:ptrs
            ~fields:[];
          Runtime_objects.Value_snapshot.of_memory
            ~ty:(option_ty Type.string)
            ~layout:opt_str_layout
            ~src_s:scalars
            ~src_p:ptrs)
    in
    let h_prim_niche =
      Runtime_state.alloc_handle
        state
        Runtime_objects.Callable.handle_kind
        (Prim
           { prim =
               Prim.find (Syntax.Path.of_list_exn [ "String"; "concat" ])
               |> Option.value_exn
           ; applied = [ none_snap ]
           })
    in
    let dummy_expr : Typed.Expr.t =
      { desc = Lit (Int 0)
      ; ty = Type.int
      ; loc = Loc.none
      ; made = Typed.Expr.Made.none
      ; views = []
      }
    in
    let h_code_niche =
      Runtime_state.alloc_handle
        state
        Runtime_objects.Code.handle_kind
        { expr = dummy_expr
        ; persistent =
            Typed.Ident.Map.singleton
              { Typed.Ident.name = "none_opt"; stamp = 1 }
              (Runtime_objects.Persistent_entry.Value none_snap)
        ; level = 1
        }
    in
    let niche_root =
      Runtime_state.register_root state [| h_prim_niche; h_code_niche |]
    in
    ignore (Runtime_state.collect state : Rt.Gc_stats.t);
    let inv_after_niche_gc = Runtime_state.check_invariants state in
    Runtime_state.unregister_root state niche_root;
    let inv = Runtime_state.check_invariants state in
    print_s
      [%message
        ""
          (placement_in_data_stack : bool list)
          (alloc_block_in_data_stack : bool list)
          (closure_tags : int * int)
          ~partial_dedup:(p0.id = p0_dup.id && p0.id <> p1.id : bool)
          (partial_conflict_env_exn : Sexp.t)
          (partial_conflict_args_exn : Sexp.t)
          ~partial_tags:
            (( Runtime_objects.Partial_desc.tag_word p0
             , Runtime_objects.Partial_desc.tag_word p1 )
             : int * int)
          (partial_readback : int * int * int * string)
          ~exn_dedup:(e0.id = e0_dup.id && e0.id <> e1.id : bool)
          (exn_readback : int * string * string * bool * bool)
          (strings_ok : bool * bool * bool * bool * string)
          (handles_ok
           : bool
             * bool
             * Runtime_objects.Decl_ref_val.t option
             * Runtime_objects.Callable.t option)
          (temp_exn : Sexp.t)
          (shadow_depth_before : int)
          (shadow_depth_after : int)
          (probe_mark_before : Scalar_stack.Mark.t)
          (probe_mark_after : Scalar_stack.Mark.t)
          (temp_unwound_ok : bool)
          (inv_after_niche_gc : unit Or_error.t)
          (inv : unit Or_error.t)]);
  [%expect
    {|
    ((placement_in_data_stack (false true true))
     (alloc_block_in_data_stack (false true true true)) (closure_tags (0 1))
     (partial_dedup true)
     (partial_conflict_env_exn
      ("Partial_table.intern: conflicting layouts for existing descriptor"
       (fn_id 0) (applied_count 1)
       (existing_env
        ((scalar_bytes 8) (scalar_align 8) (ptr_words 1) (inhabited true)
         (niche ((leaf (Ptr (ptr_index 0))) (start 0) (available 4096)))
         (desc
          (Struct (repr Default)
           (places
            (((scalar_offset 0) (ptr_index 0)
              (layout
               ((scalar_bytes 8) (scalar_align 8) (ptr_words 0) (inhabited true)
                (desc (Scalar I64)))))
             ((scalar_offset 8) (ptr_index 0)
              (layout
               ((scalar_bytes 0) (scalar_align 1) (ptr_words 1) (inhabited true)
                (niche ((leaf (Ptr (ptr_index 0))) (start 0) (available 4096)))
                (desc Ptr))))))
           (reserved 0)))))
       (new_env
        ((scalar_bytes 8) (scalar_align 8) (ptr_words 0) (inhabited true)
         (desc (Scalar I64))))
       (existing_args
        (((scalar_bytes 8) (scalar_align 8) (ptr_words 0) (inhabited true)
          (desc (Scalar I64)))))
       (new_args
        (((scalar_bytes 8) (scalar_align 8) (ptr_words 0) (inhabited true)
          (desc (Scalar I64)))))))
     (partial_conflict_args_exn
      ("Partial_table.intern: conflicting layouts for existing descriptor"
       (fn_id 0) (applied_count 1)
       (existing_env
        ((scalar_bytes 8) (scalar_align 8) (ptr_words 1) (inhabited true)
         (niche ((leaf (Ptr (ptr_index 0))) (start 0) (available 4096)))
         (desc
          (Struct (repr Default)
           (places
            (((scalar_offset 0) (ptr_index 0)
              (layout
               ((scalar_bytes 8) (scalar_align 8) (ptr_words 0) (inhabited true)
                (desc (Scalar I64)))))
             ((scalar_offset 8) (ptr_index 0)
              (layout
               ((scalar_bytes 0) (scalar_align 1) (ptr_words 1) (inhabited true)
                (niche ((leaf (Ptr (ptr_index 0))) (start 0) (available 4096)))
                (desc Ptr))))))
           (reserved 0)))))
       (new_env
        ((scalar_bytes 8) (scalar_align 8) (ptr_words 1) (inhabited true)
         (niche ((leaf (Ptr (ptr_index 0))) (start 0) (available 4096)))
         (desc
          (Struct (repr Default)
           (places
            (((scalar_offset 0) (ptr_index 0)
              (layout
               ((scalar_bytes 8) (scalar_align 8) (ptr_words 0) (inhabited true)
                (desc (Scalar I64)))))
             ((scalar_offset 8) (ptr_index 0)
              (layout
               ((scalar_bytes 0) (scalar_align 1) (ptr_words 1) (inhabited true)
                (niche ((leaf (Ptr (ptr_index 0))) (start 0) (available 4096)))
                (desc Ptr))))))
           (reserved 0)))))
       (existing_args
        (((scalar_bytes 8) (scalar_align 8) (ptr_words 0) (inhabited true)
          (desc (Scalar I64)))))
       (new_args
        (((scalar_bytes 0) (scalar_align 1) (ptr_words 1) (inhabited true)
          (niche ((leaf (Ptr (ptr_index 0))) (start 0) (available 4096)))
          (desc Ptr))))))
     (partial_tags (-1 -2)) (partial_readback (-2 2 55 partial-arg))
     (exn_dedup true) (exn_readback (0 Failure boom true false))
     (strings_ok (true true true true interned))
     (handles_ok
      (true true ((type M.t))
       ((Intrinsic (intrinsic Box_make) (intrinsic_info ())))))
     (temp_exn (Failure abort)) (shadow_depth_before 0) (shadow_depth_after 0)
     (probe_mark_before ((depth 1) (generation 1)))
     (probe_mark_after ((depth 1) (generation 3))) (temp_unwound_ok true)
     (inv_after_niche_gc (Ok ())) (inv (Ok ())))
    |}]
;;

let%expect_test "Runtime_objects & Runtime_state: GC stress with handles, \
                 closures, globals, and reclamation"
  =
  let rt = force prelude_runtime_types in
  let gc_config : Rt.Gc_config.t = { space_overhead = 25; min_words = 32 } in
  with_state ~gc_config (fun state ->
    let str_layout = layout_exn rt Type.string in
    let dummy_expr : Typed.Expr.t =
      { desc = Lit Unit
      ; ty = Type.unit
      ; loc = Loc.none
      ; made = Typed.Expr.Made.none
      ; views = []
      }
    in
    let mk_str_snap s =
      Runtime_state.with_temp_value state str_layout ~f:(fun ~scalars ~ptrs ->
        Memory.store_addr ptrs (Runtime_state.alloc_string state s);
        Runtime_objects.Value_snapshot.of_memory
          ~ty:Type.string
          ~layout:str_layout
          ~src_s:scalars
          ~src_p:ptrs)
    in
    (* Build a Code handle referencing strings directly and via nested
       Poly_fn/Poly_value *)
    let id1 : Typed.Ident.t = { name = "x"; stamp = 1 } in
    let id2 : Typed.Ident.t = { name = "f"; stamp = 2 } in
    let id3 : Typed.Ident.t = { name = "v"; stamp = 3 } in
    let id_cap : Typed.Ident.t = { name = "cap"; stamp = 4 } in
    let s1 = mk_str_snap "direct-persistent" in
    let s2 = mk_str_snap "poly-fn-capture" in
    let s3 = mk_str_snap "poly-val-capture" in
    let s_prim = mk_str_snap "prim-applied-arg" in
    let s_ext = mk_str_snap "ext-applied-arg" in
    (* Keep the snapshot pointers rooted across handle allocation! *)
    let snap_root =
      Runtime_state.register_root
        state
        [| s1.ptrs.(0)
         ; s2.ptrs.(0)
         ; s3.ptrs.(0)
         ; s_prim.ptrs.(0)
         ; s_ext.ptrs.(0)
        |]
    in
    let persistent =
      Typed.Ident.Map.of_alist_exn
        [ id1, Runtime_objects.Persistent_entry.Value s1
        ; ( id2
          , Poly_fn
              { ident = id2
              ; params = []
              ; body = dummy_expr
              ; partials = []
              ; made = None
              ; scheme = Type.unit
              ; captures = [ id_cap, Value s2 ]
              ; parent_subst = Mono_type.Subst.empty
              ; level = 0
              } )
        ; ( id3
          , Poly_value
              { body = dummy_expr
              ; scheme = Type.unit
              ; captures = [ id_cap, Value s3 ]
              ; parent_subst = Mono_type.Subst.empty
              ; level = 0
              } )
        ]
    in
    let h_code =
      Runtime_state.alloc_handle
        state
        Runtime_objects.Code.handle_kind
        { expr = dummy_expr; persistent; level = 1 }
    in
    let h_prim =
      Runtime_state.alloc_handle
        state
        Runtime_objects.Callable.handle_kind
        (Prim
           { prim =
               Prim.find (Syntax.Path.of_list_exn [ "String"; "concat" ])
               |> Option.value_exn
           ; applied = [ s_prim ]
           })
    in
    let h_ext =
      Runtime_state.alloc_handle
        state
        Runtime_objects.Callable.handle_kind
        (External
           { symbol = "c_fn"
           ; signature = { args = [ String; Int ]; result = Int }
           ; at_compile_time = Allowed
           ; applied = [ s_ext ]
           })
    in
    (* Also root a global pointing to a heap string. *)
    let g = Runtime_state.alloc_global state str_layout in
    let g_str = Runtime_state.alloc_string state "global-string" in
    Memory.store_addr (Rt.Global.ptrs g) g_str;
    (* Root only the handles, release snap_root so handles are the SOLE roots
       for s1..s_ext! *)
    let handle_root =
      Runtime_state.register_root state [| h_code; h_prim; h_ext |]
    in
    Runtime_state.unregister_root state snap_root;
    (* Allocate lots of garbage to trigger multiple automatic GC collections. *)
    for i = 0 to 199 do
      ignore
        (Runtime_state.alloc_string state (sprintf "garbage-%04d-payload" i)
         : Addr.t)
    done;
    let collections_during_stress =
      Rt.gc_collections (Runtime_state.rt state)
    in
    let inv_during = Runtime_state.check_invariants state in
    let read_snap (snap : Runtime_objects.Value_snapshot.t) =
      Runtime_state.read_string snap.ptrs.(0)
    in
    let code_payload =
      Runtime_state.get_handle state Runtime_objects.Code.handle_kind h_code
      |> Option.value_exn
    in
    let survived_strings =
      let get_val k =
        match Map.find_exn code_payload.persistent k with
        | Value s -> read_snap s
        | Poly_fn { captures = [ (_, Value s) ]; _ }
        | Poly_value { captures = [ (_, Value s) ]; _ } -> read_snap s
        | _ -> assert false
      in
      let prim_s =
        match
          Runtime_state.get_handle
            state
            Runtime_objects.Callable.handle_kind
            h_prim
          |> Option.value_exn
        with
        | Prim { applied = [ s ]; _ } -> read_snap s
        | _ -> assert false
      in
      let ext_s =
        match
          Runtime_state.get_handle
            state
            Runtime_objects.Callable.handle_kind
            h_ext
          |> Option.value_exn
        with
        | External { applied = [ s ]; _ } -> read_snap s
        | _ -> assert false
      in
      [ get_val id1
      ; get_val id2
      ; get_val id3
      ; prim_s
      ; ext_s
      ; Runtime_state.read_string (Memory.load_addr (Rt.Global.ptrs g))
      ]
    in
    (* Release handle_root and global, collect, and verify handles + strings are
       reclaimed. *)
    Runtime_state.unregister_root state handle_root;
    Memory.store_addr (Rt.Global.ptrs g) (Addr.null ());
    let stats_after_release = Runtime_state.collect state in
    let inv_after = Runtime_state.check_invariants state in
    print_s
      [%message
        ""
          ~triggered_gc:(collections_during_stress > 0 : bool)
          (inv_during : unit Or_error.t)
          (survived_strings : string list)
          ~all_reclaimed:(stats_after_release.marked_blocks = 0 : bool)
          ~freed_positive:(stats_after_release.freed_blocks >= 9 : bool)
          (inv_after : unit Or_error.t)]);
  [%expect
    {|
    ((triggered_gc true) (inv_during (Ok ()))
     (survived_strings
      (direct-persistent poly-fn-capture poly-val-capture prim-applied-arg
       ext-applied-arg global-string))
     (all_reclaimed true) (freed_positive true) (inv_after (Ok ())))
    |}]
;;

let[@inline never] alloc_transient_string_value state rt s =
  let v =
    make_value state rt Type.string ~init:(fun ~layout:_ ~dst_s:_ ~dst_p ->
      write_str state dst_p s)
  in
  let count_while_live =
    Root_table.live_count (Runtime_state.root_table state)
  in
  let text = Value.to_string_hum v in
  count_while_live, text
;;

let%expect_test "Value: of_memory, of_snapshot, write_to_memory, release, and \
                 finaliser-triggered unregistration"
  =
  let rt = force prelude_runtime_types in
  with_state (fun state ->
    let pair_ty = Type.TTuple [ Type.int; Type.string ] in
    let v1 =
      make_value state rt pair_ty ~init:(fun ~layout ~dst_s ~dst_p ->
        write_struct
          layout
          ~dst_s
          ~dst_p
          ~fields:
            [ (fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s 77)
            ; (fun ~layout:_ ~dst_s:_ ~dst_p -> write_str state dst_p "rooted")
            ])
    in
    let live_after_create =
      Root_table.live_count (Runtime_state.root_table state)
    in
    let v2 = Value.of_snapshot ~state ~runtime_types:rt (Value.snapshot v1) in
    let live_after_clone =
      Root_table.live_count (Runtime_state.root_table state)
    in
    let pair_layout = Value.layout v1 in
    let roundtrip_hum =
      Runtime_state.with_temp_value state pair_layout ~f:(fun ~scalars ~ptrs ->
        Value.write_to_memory v1 ~dst_s:scalars ~dst_p:ptrs;
        let v3 =
          Value.of_memory
            ~state
            ~runtime_types:rt
            ~ty:pair_ty
            ~layout:pair_layout
            ~src_s:scalars
            ~src_p:ptrs
        in
        let s = Value.to_string_hum v3 in
        Value.release v3;
        s)
    in
    Value.release v1;
    Value.release v1;
    Value.release v2;
    let live_after_release =
      Root_table.live_count (Runtime_state.root_table state)
    in
    let count_while_live, transient_text =
      alloc_transient_string_value state rt "ephemeral-value"
    in
    Stdlib.Gc.full_major ();
    Stdlib.Gc.full_major ();
    let stats = Runtime_state.collect state in
    let live_after_finalise =
      Root_table.live_count (Runtime_state.root_table state)
    in
    let inv = Runtime_state.check_invariants state in
    print_s
      [%message
        ""
          (live_after_create : int)
          (live_after_clone : int)
          (roundtrip_hum : string)
          (live_after_release : int)
          (count_while_live : int)
          (transient_text : string)
          (live_after_finalise : int)
          ~ephemeral_reclaimed:
            (stats.marked_blocks = 0 && stats.freed_blocks > 0 : bool)
          (inv : unit Or_error.t)]);
  [%expect
    {|
    ((live_after_create 1) (live_after_clone 2)
     (roundtrip_hum "(77, \"rooted\")") (live_after_release 0)
     (count_while_live 1) (transient_text "\"ephemeral-value\"")
     (live_after_finalise 0) (ephemeral_reclaimed true) (inv (Ok ())))
    |}]
;;

let%expect_test "Value: use-after-release, Data_stack capture rejection, and \
                 to_string_for_message"
  =
  let rt = force prelude_runtime_types in
  with_state (fun state ->
    let str_layout = layout_exn rt Type.string in
    let int_layout = layout_exn rt Type.int in
    let v_str =
      make_value state rt Type.string ~init:(fun ~layout:_ ~dst_s:_ ~dst_p ->
        write_str state dst_p "hello")
    in
    let v_long =
      make_value state rt Type.string ~init:(fun ~layout:_ ~dst_s:_ ~dst_p ->
        write_str state dst_p (String.make 1200 'a'))
    in
    let short_msg = Value.to_string_for_message v_str in
    let long_msg = Value.to_string_for_message v_long in
    let long_msg_len = String.length long_msg in
    let long_msg_suffix = String.suffix long_msg 6 in
    Value.release v_long;
    Value.release v_str;
    let use_after_release_str =
      Runtime_state.with_temp_value state str_layout ~f:(fun ~scalars ~ptrs ->
        [ ( "to_string_hum"
          , capture_exn (fun () -> ignore (Value.to_string_hum v_str : string))
          )
        ; ( "to_string_for_message"
          , capture_exn (fun () ->
              ignore (Value.to_string_for_message v_str : string)) )
        ; ( "sexp_of_t"
          , capture_exn (fun () -> ignore (Value.sexp_of_t v_str : Sexp.t)) )
        ; ( "to_syntax"
          , capture_exn (fun () ->
              ignore
                (Value.to_syntax Expr v_str ~loc:Loc.none
                 : Syntax.Expr.t Or_error.t)) )
        ; ( "write_to_memory"
          , capture_exn (fun () ->
              Value.write_to_memory v_str ~dst_s:scalars ~dst_p:ptrs) )
        ; ( "write_as"
          , capture_exn (fun () ->
              ignore
                (Value.write_as
                   v_str
                   ~dst_ty:Type.string
                   ~dst_layout:str_layout
                   ~dst_s:scalars
                   ~dst_p:ptrs
                 : unit Or_error.t)) )
        ; ( "snapshot"
          , capture_exn (fun () ->
              ignore (Value.snapshot v_str : Runtime_objects.Value_snapshot.t))
          )
        ])
    in
    let v_int =
      make_value state rt Type.int ~init:(fun ~layout:_ ~dst_s ~dst_p:_ ->
        write_int dst_s 5)
    in
    Value.release v_int;
    let use_after_release_scalar =
      capture_exn (fun () -> ignore (Value.to_string_hum v_int : string))
    in
    let dmark = Rt.region_enter (Runtime_state.rt state) in
    let reg_blk = Runtime_state.alloc_region_block state int_layout in
    Memory.store_64 reg_blk (Int64_u.of_int 123);
    let ptr_int_ty = ptr_ty Type.int in
    let ptr_int_layout = layout_exn rt ptr_int_ty in
    let roots_before = Root_table.live_count (Runtime_state.root_table state) in
    let of_memory_region_exn =
      Runtime_state.with_temp_value
        state
        ptr_int_layout
        ~f:(fun ~scalars ~ptrs ->
          Memory.store_addr ptrs reg_blk;
          capture_exn (fun () ->
            ignore
              (Value.of_memory
                 ~state
                 ~runtime_types:rt
                 ~ty:ptr_int_ty
                 ~layout:ptr_int_layout
                 ~src_s:scalars
                 ~src_p:ptrs
               : Value.t)))
    in
    let of_snapshot_region_exn =
      let snap : Runtime_objects.Value_snapshot.t =
        { ty = ptr_int_ty
        ; layout = ptr_int_layout
        ; scalars = Bytes.create 0
        ; ptrs = [| reg_blk |]
        }
      in
      capture_exn (fun () ->
        ignore (Value.of_snapshot ~state ~runtime_types:rt snap : Value.t))
    in
    let roots_after = Root_table.live_count (Runtime_state.root_table state) in
    Rt.region_exit (Runtime_state.rt state) dmark;
    let inv = Runtime_state.check_invariants state in
    print_s
      [%message
        ""
          (short_msg : string)
          (long_msg_len : int)
          (long_msg_suffix : string)
          (use_after_release_str : (string * Sexp.t) list)
          (use_after_release_scalar : Sexp.t)
          (of_memory_region_exn : Sexp.t)
          (of_snapshot_region_exn : Sexp.t)
          ~no_root_leak:(roots_before = roots_after : bool)
          (inv : unit Or_error.t)]);
  [%expect
    {|
    ((short_msg "\"hello\"") (long_msg_len 1003) (long_msg_suffix aaa...)
     (use_after_release_str
      ((to_string_hum
        (Invalid_argument "Value: cannot use value after Value.release"))
       (to_string_for_message
        (Invalid_argument "Value: cannot use value after Value.release"))
       (sexp_of_t
        (Invalid_argument "Value: cannot use value after Value.release"))
       (to_syntax
        (Invalid_argument "Value: cannot use value after Value.release"))
       (write_to_memory
        (Invalid_argument "Value: cannot use value after Value.release"))
       (write_as
        (Invalid_argument "Value: cannot use value after Value.release"))
       (snapshot
        (Invalid_argument "Value: cannot use value after Value.release"))))
     (use_after_release_scalar
      (Invalid_argument "Value: cannot use value after Value.release"))
     (of_memory_region_exn
      "Value: cannot capture pointer into Data_stack (region-allocated value)")
     (of_snapshot_region_exn
      "Value: cannot capture pointer into Data_stack (region-allocated value)")
     (no_root_leak true) (inv (Ok ())))
    |}]
;;

let%expect_test "Value: sexp_of_t and to_string_hum parity with Treewalk" =
  let source =
    {|
module M = struct
  type point = { x : int; y : string }
  type shape =
    | Empty
    | Single of int
    | Pair of int * string
    | Tuple_arg of (int * int)
    | With_rec of point
  type outer =
    | Nested of shape
end

type tree['a] =
  | Leaf
  | Node of box[(tree['a] * 'a * tree['a])]

exception E0
exception E1 of int
exception E2 of int * string

let v_int_pos = 42
let v_int_neg = Int.sub 0 17
let v_bool_t = true
let v_bool_f = false
let v_char_a = 'a'
let v_char_nl = '\n'
let v_unit = ()
let v_str_empty = ""
let v_str = "hello\n\"world\""
let v_tuple = (1, (Int.sub 0 5, "ok"))
let v_rec = { M.x = 10; y = "ten" }
let v_poly_rec = { `b = "two"; `a = 1 }
let v_var_empty = M.Empty
let v_var_single_pos = M.Single 7
let v_var_single_neg = M.Single (Int.sub 0 7)
let v_var_pair = M.Pair (3, "three")
let v_var_tuple_arg = M.Tuple_arg (1, 2)
let v_var_nested_unit = M.Nested M.Empty
let v_var_nested_arg = M.Nested (M.Single 9)
let v_var_with_rec = M.With_rec { M.x = 1; y = "one" }
let v_opt_bool_none : option[bool] = None
let v_opt_bool_some : option[bool] = Some true
let v_opt_str_none : option[string] = None
let v_opt_str_some : option[string] = Some "hi"
let v_opt_opt_none : option[option[string]] = None
let v_opt_opt_some_none : option[option[string]] = Some None
let v_opt_opt_some_some : option[option[string]] = Some (Some "deep")
let v_list_nil : list[int] = Nil
let v_list_cons : list[int] = Cons (Box.make (1, Cons (Box.make (2, Nil))))
let v_tree : tree[int] =
  Node (Box.make (Leaf, 10, Node (Box.make (Leaf, 20, Leaf))))
let v_pvar_unit : [ `A | `B of int ] = `A
let v_pvar_pos : [ `A | `B of int ] = `B 5
let v_pvar_neg : [ `A | `B of int ] = `B (Int.sub 0 5)
let v_pvar_nested : [ `Out of [ `In of int | `U ] ] = `Out (`In 3)
let v_pvar_nested_u : [ `Out of [ `In of int | `U ] ] = `Out `U
let v_box = Box.make 42
let v_box_neg = Box.make (Int.sub 0 3)
let v_box_box = Box.make (Box.make 1)
let v_ptr = Ptr.make "cell"
let v_fun (x : int) = x
|}
  in
  let rt, eval_top, top_ty, _ = check_program source in
  with_state (fun state ->
    let check name rv =
      let tv = eval_top name in
      let rs = Value.sexp_of_t rv in
      let ts = Treewalk.Value.sexp_of_t tv in
      let rh = Value.to_string_hum rv in
      let th = Treewalk.Value.to_string_hum tv in
      if (not (Sexp.equal rs ts)) || not (String.equal rh th)
      then
        raise_s
          [%message
            "Parity mismatch"
              (name : string)
              ~runtime_sexp:(rs : Sexp.t)
              ~treewalk_sexp:(ts : Sexp.t)
              ~runtime_hum:(rh : string)
              ~treewalk_hum:(th : string)];
      Value.release rv;
      name, rs, rh
    in
    let mk name init = make_value state rt (top_ty name) ~init in
    let point_ty = top_ty "v_rec" in
    let shape_ty = top_ty "v_var_empty" in
    let write_point x y ~layout ~dst_s ~dst_p =
      write_struct
        layout
        ~dst_s
        ~dst_p
        ~fields:
          [ (fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s x)
          ; (fun ~layout:_ ~dst_s:_ ~dst_p -> write_str state dst_p y)
          ]
    in
    let rec write_tree t ~layout ~dst_s ~dst_p =
      match t with
      | `Leaf -> write_case layout ~case:0 ~dst_s ~dst_p ~fields:[]
      | `Node (l, v, r) ->
        let tree_ty = top_ty "v_tree" in
        let tup_ty = Type.TTuple [ tree_ty; Type.int; tree_ty ] in
        let tup_layout = layout_exn rt tup_ty in
        write_case
          layout
          ~case:1
          ~dst_s
          ~dst_p
          ~fields:
            [ (fun ~layout:_ ~dst_s:_ ~dst_p ->
                write_box
                  state
                  tup_layout
                  ~dst_p
                  ~init:(fun ~layout ~dst_s ~dst_p ->
                    write_struct
                      layout
                      ~dst_s
                      ~dst_p
                      ~fields:
                        [ write_tree l
                        ; (fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s v)
                        ; write_tree r
                        ]))
            ]
    in
    let results =
      [ check
          "v_int_pos"
          (mk "v_int_pos" (fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s 42))
      ; check
          "v_int_neg"
          (mk "v_int_neg" (fun ~layout:_ ~dst_s ~dst_p:_ ->
             write_int dst_s (-17)))
      ; check
          "v_bool_t"
          (mk "v_bool_t" (fun ~layout:_ ~dst_s ~dst_p:_ ->
             write_bool dst_s true))
      ; check
          "v_bool_f"
          (mk "v_bool_f" (fun ~layout:_ ~dst_s ~dst_p:_ ->
             write_bool dst_s false))
      ; check
          "v_char_a"
          (mk "v_char_a" (fun ~layout:_ ~dst_s ~dst_p:_ -> write_char dst_s 'a'))
      ; check
          "v_char_nl"
          (mk "v_char_nl" (fun ~layout:_ ~dst_s ~dst_p:_ ->
             write_char dst_s '\n'))
      ; check "v_unit" (mk "v_unit" (fun ~layout:_ ~dst_s:_ ~dst_p:_ -> ()))
      ; check
          "v_str_empty"
          (mk "v_str_empty" (fun ~layout:_ ~dst_s:_ ~dst_p ->
             write_str state dst_p ""))
      ; check
          "v_str"
          (mk "v_str" (fun ~layout:_ ~dst_s:_ ~dst_p ->
             write_str state dst_p "hello\n\"world\""))
      ; check
          "v_tuple"
          (mk "v_tuple" (fun ~layout ~dst_s ~dst_p ->
             write_struct
               layout
               ~dst_s
               ~dst_p
               ~fields:
                 [ (fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s 1)
                 ; (fun ~layout ~dst_s ~dst_p ->
                     write_struct
                       layout
                       ~dst_s
                       ~dst_p
                       ~fields:
                         [ (fun ~layout:_ ~dst_s ~dst_p:_ ->
                             write_int dst_s (-5))
                         ; (fun ~layout:_ ~dst_s:_ ~dst_p ->
                             write_str state dst_p "ok")
                         ])
                 ]))
      ; check "v_rec" (mk "v_rec" (write_point 10 "ten"))
      ; check
          "v_poly_rec"
          (mk "v_poly_rec" (fun ~layout ~dst_s ~dst_p ->
             (* Sorted labels: a (int), b (string) *)
             write_struct
               layout
               ~dst_s
               ~dst_p
               ~fields:
                 [ (fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s 1)
                 ; (fun ~layout:_ ~dst_s:_ ~dst_p ->
                     write_str state dst_p "two")
                 ]))
      ; check
          "v_var_empty"
          (mk "v_var_empty" (fun ~layout ~dst_s ~dst_p ->
             write_case layout ~case:0 ~dst_s ~dst_p ~fields:[]))
      ; check
          "v_var_single_pos"
          (mk "v_var_single_pos" (fun ~layout ~dst_s ~dst_p ->
             write_case
               layout
               ~case:1
               ~dst_s
               ~dst_p
               ~fields:[ (fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s 7) ]))
      ; check
          "v_var_single_neg"
          (mk "v_var_single_neg" (fun ~layout ~dst_s ~dst_p ->
             write_case
               layout
               ~case:1
               ~dst_s
               ~dst_p
               ~fields:
                 [ (fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s (-7)) ]))
      ; check
          "v_var_pair"
          (mk "v_var_pair" (fun ~layout ~dst_s ~dst_p ->
             write_case
               layout
               ~case:2
               ~dst_s
               ~dst_p
               ~fields:
                 [ (fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s 3)
                 ; (fun ~layout:_ ~dst_s:_ ~dst_p ->
                     write_str state dst_p "three")
                 ]))
      ; check
          "v_var_tuple_arg"
          (mk "v_var_tuple_arg" (fun ~layout ~dst_s ~dst_p ->
             write_case
               layout
               ~case:3
               ~dst_s
               ~dst_p
               ~fields:
                 [ (fun ~layout ~dst_s ~dst_p ->
                     write_struct
                       layout
                       ~dst_s
                       ~dst_p
                       ~fields:
                         [ (fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s 1)
                         ; (fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s 2)
                         ])
                 ]))
      ; check
          "v_var_nested_unit"
          (mk "v_var_nested_unit" (fun ~layout ~dst_s ~dst_p ->
             ignore (shape_ty : Type.ty);
             write_case
               layout
               ~case:0
               ~dst_s
               ~dst_p
               ~fields:
                 [ (fun ~layout ~dst_s ~dst_p ->
                     write_case layout ~case:0 ~dst_s ~dst_p ~fields:[])
                 ]))
      ; check
          "v_var_nested_arg"
          (mk "v_var_nested_arg" (fun ~layout ~dst_s ~dst_p ->
             write_case
               layout
               ~case:0
               ~dst_s
               ~dst_p
               ~fields:
                 [ (fun ~layout ~dst_s ~dst_p ->
                     write_case
                       layout
                       ~case:1
                       ~dst_s
                       ~dst_p
                       ~fields:
                         [ (fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s 9)
                         ])
                 ]))
      ; check
          "v_var_with_rec"
          (mk "v_var_with_rec" (fun ~layout ~dst_s ~dst_p ->
             ignore (point_ty : Type.ty);
             write_case
               layout
               ~case:4
               ~dst_s
               ~dst_p
               ~fields:[ write_point 1 "one" ]))
      ; check
          "v_opt_bool_none"
          (mk "v_opt_bool_none" (fun ~layout ~dst_s ~dst_p ->
             write_case layout ~case:0 ~dst_s ~dst_p ~fields:[]))
      ; check
          "v_opt_bool_some"
          (mk "v_opt_bool_some" (fun ~layout ~dst_s ~dst_p ->
             write_case
               layout
               ~case:1
               ~dst_s
               ~dst_p
               ~fields:
                 [ (fun ~layout:_ ~dst_s ~dst_p:_ -> write_bool dst_s true) ]))
      ; check
          "v_opt_str_none"
          (mk "v_opt_str_none" (fun ~layout ~dst_s ~dst_p ->
             write_case layout ~case:0 ~dst_s ~dst_p ~fields:[]))
      ; check
          "v_opt_str_some"
          (mk "v_opt_str_some" (fun ~layout ~dst_s ~dst_p ->
             write_case
               layout
               ~case:1
               ~dst_s
               ~dst_p
               ~fields:
                 [ (fun ~layout:_ ~dst_s:_ ~dst_p -> write_str state dst_p "hi")
                 ]))
      ; check
          "v_opt_opt_none"
          (mk "v_opt_opt_none" (fun ~layout ~dst_s ~dst_p ->
             write_case layout ~case:0 ~dst_s ~dst_p ~fields:[]))
      ; check
          "v_opt_opt_some_none"
          (mk "v_opt_opt_some_none" (fun ~layout ~dst_s ~dst_p ->
             write_case
               layout
               ~case:1
               ~dst_s
               ~dst_p
               ~fields:
                 [ (fun ~layout ~dst_s ~dst_p ->
                     write_case layout ~case:0 ~dst_s ~dst_p ~fields:[])
                 ]))
      ; check
          "v_opt_opt_some_some"
          (mk "v_opt_opt_some_some" (fun ~layout ~dst_s ~dst_p ->
             write_case
               layout
               ~case:1
               ~dst_s
               ~dst_p
               ~fields:
                 [ (fun ~layout ~dst_s ~dst_p ->
                     write_case
                       layout
                       ~case:1
                       ~dst_s
                       ~dst_p
                       ~fields:
                         [ (fun ~layout:_ ~dst_s:_ ~dst_p ->
                             write_str state dst_p "deep")
                         ])
                 ]))
      ; check
          "v_list_nil"
          (mk
             "v_list_nil"
             (write_list
                state
                rt
                Type.int
                (fun n ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s n)
                []))
      ; check
          "v_list_cons"
          (mk
             "v_list_cons"
             (write_list
                state
                rt
                Type.int
                (fun n ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s n)
                [ 1; 2 ]))
      ; check
          "v_tree"
          (mk
             "v_tree"
             (write_tree (`Node (`Leaf, 10, `Node (`Leaf, 20, `Leaf)))))
      ; check
          "v_pvar_unit"
          (mk "v_pvar_unit" (fun ~layout ~dst_s ~dst_p ->
             write_case
               layout
               ~case:0
               ~dst_s
               ~dst_p
               ~fields:[ (fun ~layout:_ ~dst_s:_ ~dst_p:_ -> ()) ]))
      ; check
          "v_pvar_pos"
          (mk "v_pvar_pos" (fun ~layout ~dst_s ~dst_p ->
             write_case
               layout
               ~case:1
               ~dst_s
               ~dst_p
               ~fields:[ (fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s 5) ]))
      ; check
          "v_pvar_neg"
          (mk "v_pvar_neg" (fun ~layout ~dst_s ~dst_p ->
             write_case
               layout
               ~case:1
               ~dst_s
               ~dst_p
               ~fields:
                 [ (fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s (-5)) ]))
      ; check
          "v_pvar_nested"
          (mk "v_pvar_nested" (fun ~layout ~dst_s ~dst_p ->
             write_case
               layout
               ~case:0
               ~dst_s
               ~dst_p
               ~fields:
                 [ (fun ~layout ~dst_s ~dst_p ->
                     (* Sorted labels: In (0), U (1) *)
                     write_case
                       layout
                       ~case:0
                       ~dst_s
                       ~dst_p
                       ~fields:
                         [ (fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s 3)
                         ])
                 ]))
      ; check
          "v_pvar_nested_u"
          (mk "v_pvar_nested_u" (fun ~layout ~dst_s ~dst_p ->
             write_case
               layout
               ~case:0
               ~dst_s
               ~dst_p
               ~fields:
                 [ (fun ~layout ~dst_s ~dst_p ->
                     write_case
                       layout
                       ~case:1
                       ~dst_s
                       ~dst_p
                       ~fields:[ (fun ~layout:_ ~dst_s:_ ~dst_p:_ -> ()) ])
                 ]))
      ; check
          "v_box"
          (mk "v_box" (fun ~layout:_ ~dst_s:_ ~dst_p ->
             write_box
               state
               (layout_exn rt Type.int)
               ~dst_p
               ~init:(fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s 42)))
      ; check
          "v_box_neg"
          (mk "v_box_neg" (fun ~layout:_ ~dst_s:_ ~dst_p ->
             write_box
               state
               (layout_exn rt Type.int)
               ~dst_p
               ~init:(fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s (-3))))
      ; check
          "v_box_box"
          (mk "v_box_box" (fun ~layout:_ ~dst_s:_ ~dst_p ->
             write_box
               state
               (layout_exn rt (box_ty Type.int))
               ~dst_p
               ~init:(fun ~layout:_ ~dst_s:_ ~dst_p ->
                 write_box
                   state
                   (layout_exn rt Type.int)
                   ~dst_p
                   ~init:(fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s 1))))
      ; check
          "v_ptr"
          (mk "v_ptr" (fun ~layout:_ ~dst_s:_ ~dst_p ->
             write_box
               state
               (layout_exn rt Type.string)
               ~dst_p
               ~init:(fun ~layout:_ ~dst_s:_ ~dst_p ->
                 write_str state dst_p "cell")))
      ; check
          "v_fun"
          (mk "v_fun" (fun ~layout:_ ~dst_s:_ ~dst_p ->
             let blk =
               Runtime_state.alloc_closure_block
                 state
                 ~placement:Heap
                 ~fn_id:(Compiled.Fn_id.of_int 0)
                 ~env_layout:(layout_exn rt Type.unit)
             in
             Memory.store_addr dst_p blk))
      ]
    in
    List.iter results ~f:(fun (name, sexp, hum) ->
      printf "%s:\n  sexp: %s\n  hum:  %s\n" name (Sexp.to_string sexp) hum));
  [%expect
    {|
    v_int_pos:
      sexp: 42
      hum:  42
    v_int_neg:
      sexp: -17
      hum:  -17
    v_bool_t:
      sexp: true
      hum:  true
    v_bool_f:
      sexp: false
      hum:  false
    v_char_a:
      sexp: (Char a)
      hum:  'a'
    v_char_nl:
      sexp: (Char"\n")
      hum:  '\n'
    v_unit:
      sexp: "()"
      hum:  ()
    v_str_empty:
      sexp: (String"")
      hum:  ""
    v_str:
      sexp: (String"hello\n\"world\"")
      hum:  "hello\n\"world\""
    v_tuple:
      sexp: (Tuple 1(Tuple -5(String ok)))
      hum:  (1, (-5, "ok"))
    v_rec:
      sexp: (M.point(x 10)(y(String ten)))
      hum:  {M.x = 10; y = "ten"}
    v_poly_rec:
      sexp: ((a 1)(b(String two)))
      hum:  {`a = 1; `b = "two"}
    v_var_empty:
      sexp: (M.Empty)
      hum:  M.Empty
    v_var_single_pos:
      sexp: (M.Single 7)
      hum:  M.Single 7
    v_var_single_neg:
      sexp: (M.Single -7)
      hum:  M.Single (-7)
    v_var_pair:
      sexp: (M.Pair 3(String three))
      hum:  M.Pair (3, "three")
    v_var_tuple_arg:
      sexp: (M.Tuple_arg(Tuple 1 2))
      hum:  M.Tuple_arg ((1, 2))
    v_var_nested_unit:
      sexp: (M.Nested(M.Empty))
      hum:  M.Nested M.Empty
    v_var_nested_arg:
      sexp: (M.Nested(M.Single 9))
      hum:  M.Nested (M.Single 9)
    v_var_with_rec:
      sexp: (M.With_rec(M.point(x 1)(y(String one))))
      hum:  M.With_rec {M.x = 1; y = "one"}
    v_opt_bool_none:
      sexp: (None)
      hum:  None
    v_opt_bool_some:
      sexp: (Some true)
      hum:  Some true
    v_opt_str_none:
      sexp: (None)
      hum:  None
    v_opt_str_some:
      sexp: (Some(String hi))
      hum:  Some "hi"
    v_opt_opt_none:
      sexp: (None)
      hum:  None
    v_opt_opt_some_none:
      sexp: (Some(None))
      hum:  Some None
    v_opt_opt_some_some:
      sexp: (Some(Some(String deep)))
      hum:  Some (Some "deep")
    v_list_nil:
      sexp: (Nil)
      hum:  Nil
    v_list_cons:
      sexp: (Cons 1(Cons 2(Nil)))
      hum:  Cons (Box.make (1, Cons (Box.make (2, Nil))))
    v_tree:
      sexp: (Node(Box(Tuple(Leaf)10(Node(Box(Tuple(Leaf)20(Leaf)))))))
      hum:  Node (Box.make (Leaf, 10, Node (Box.make (Leaf, 20, Leaf))))
    v_pvar_unit:
      sexp: `A
      hum:  `A
    v_pvar_pos:
      sexp: (`B 5)
      hum:  `B 5
    v_pvar_neg:
      sexp: (`B -5)
      hum:  `B (-5)
    v_pvar_nested:
      sexp: (`Out(`In 3))
      hum:  `Out (`In 3)
    v_pvar_nested_u:
      sexp: (`Out `U)
      hum:  `Out `U
    v_box:
      sexp: (Box 42)
      hum:  Box.make 42
    v_box_neg:
      sexp: (Box -3)
      hum:  Box.make (-3)
    v_box_box:
      sexp: (Box(Box 1))
      hum:  Box.make (Box.make 1)
    v_ptr:
      sexp: (Ptr(String cell))
      hum:  Ptr.make "cell"
    v_fun:
      sexp: <fun>
      hum:  <fun>
    |}]
;;

let%expect_test "Value: cyclic ptr, exn, code, type, refs, and max_length \
                 truncation"
  =
  let source = {|
type node = { tag : int; next : option[ptr[node]] }
|} in
  let rt, _, _, _ = check_program source in
  with_state (fun state ->
    let node_ty = Type.TCon ("node", []) in
    let node_layout = layout_exn rt node_ty in
    let opt_ptr_node_ty = option_ty (ptr_ty node_ty) in
    let p_node = ptr_ty node_ty in
    let cyclic_v =
      make_value state rt p_node ~init:(fun ~layout:_ ~dst_s:_ ~dst_p ->
        let blk = Runtime_state.alloc_heap_block state node_layout in
        Memory.store_addr dst_p blk;
        let b_s = blk in
        let b_p = Layout_mem.block_ptrs node_layout blk in
        write_struct
          node_layout
          ~dst_s:b_s
          ~dst_p:b_p
          ~fields:
            [ (fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s 1)
            ; (fun ~layout ~dst_s ~dst_p ->
                ignore (opt_ptr_node_ty : Type.ty);
                write_case
                  layout
                  ~case:1
                  ~dst_s
                  ~dst_p
                  ~fields:
                    [ (fun ~layout:_ ~dst_s:_ ~dst_p ->
                        Memory.store_addr dst_p blk)
                    ])
            ])
    in
    let cyclic_sexp = Value.sexp_of_t cyclic_v in
    let cyclic_hum = Value.to_string_hum cyclic_v in
    let cyclic_trunc = Value.to_string_hum ~max_length:18 cyclic_v in
    Value.release cyclic_v;
    (* 2. Exceptions: 0-arg, 1-arg (negative int), 2-arg (int * string), and
       nested in Some. Note: [Lower] always lays out exception payloads as
       [Shape.Struct] of their arg shapes. *)
    let exn_payload_layout arg_tys =
      let fields =
        List.map arg_tys ~f:(fun ty ->
          Runtime_types.shape rt ty |> Result.ok |> Option.value_exn)
      in
      shape_layout_exn (Struct { repr = Default; fields })
    in
    let et = Runtime_state.exn_table state in
    let e0_layout = exn_payload_layout [] in
    let e0 =
      Runtime_objects.Exn_table.intern
        et
        ~name:"E0"
        ~arg_tys:[||]
        ~payload_layout:e0_layout
    in
    let e1_layout = exn_payload_layout [ Type.int ] in
    let e1 =
      Runtime_objects.Exn_table.intern
        et
        ~name:"E1"
        ~arg_tys:[| Type.int |]
        ~payload_layout:e1_layout
    in
    let e2_layout = exn_payload_layout [ Type.int; Type.string ] in
    let e2 =
      Runtime_objects.Exn_table.intern
        et
        ~name:"E2"
        ~arg_tys:[| Type.int; Type.string |]
        ~payload_layout:e2_layout
    in
    let exn_ty = Type.TCon ("exn", []) in
    let mk_exn_val desc fill =
      make_value state rt exn_ty ~init:(fun ~layout:_ ~dst_s:_ ~dst_p ->
        let blk =
          Runtime_state.alloc_exn_block
            state
            ~exn_id:desc.Runtime_objects.Exn_desc.id
            ~payload_layout:desc.payload_layout
        in
        Memory.store_addr dst_p blk;
        fill
          ~dst_s:(Runtime_objects.exn_payload_scalars blk)
          ~dst_p:(Runtime_objects.exn_payload_ptrs desc.payload_layout blk))
    in
    let v_e0 = mk_exn_val e0 (fun ~dst_s:_ ~dst_p:_ -> ()) in
    let v_e1 =
      mk_exn_val e1 (fun ~dst_s ~dst_p ->
        write_struct
          e1_layout
          ~dst_s
          ~dst_p
          ~fields:[ (fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s (-9)) ])
    in
    let v_e2 =
      mk_exn_val e2 (fun ~dst_s ~dst_p ->
        write_struct
          e2_layout
          ~dst_s
          ~dst_p
          ~fields:
            [ (fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s 5)
            ; (fun ~layout:_ ~dst_s:_ ~dst_p -> write_str state dst_p "err")
            ])
    in
    let v_opt_e2 =
      make_value state rt (option_ty exn_ty) ~init:(fun ~layout ~dst_s ~dst_p ->
        write_case
          layout
          ~case:1
          ~dst_s
          ~dst_p
          ~fields:
            [ (fun ~layout:_ ~dst_s:_ ~dst_p ->
                Value.write_to_memory v_e2 ~dst_s ~dst_p)
            ])
    in
    let exns =
      List.map [ v_e0; v_e1; v_e2; v_opt_e2 ] ~f:(fun v ->
        let out = Value.sexp_of_t v, Value.to_string_hum v in
        Value.release v;
        out)
    in
    let code_ty = Type.TCode { inner = Type.int; context = Type.REmpty } in
    let dummy_expr : Typed.Expr.t =
      { desc = Lit (Int 123)
      ; ty = Type.int
      ; loc = Loc.none
      ; made = Typed.Expr.Made.none
      ; views = []
      }
    in
    let v_code_empty =
      make_value state rt code_ty ~init:(fun ~layout:_ ~dst_s:_ ~dst_p ->
        let h =
          Runtime_state.alloc_handle
            state
            Runtime_objects.Code.handle_kind
            { expr = dummy_expr; persistent = Typed.Ident.Map.empty; level = 1 }
        in
        Memory.store_addr dst_p h)
    in
    let int_snap =
      Runtime_state.with_temp_value
        state
        (layout_exn rt Type.int)
        ~f:(fun ~scalars ~ptrs ->
          write_int scalars 99;
          Runtime_objects.Value_snapshot.of_memory
            ~ty:Type.int
            ~layout:(layout_exn rt Type.int)
            ~src_s:scalars
            ~src_p:ptrs)
    in
    let str_snap =
      Runtime_state.with_temp_value
        state
        (layout_exn rt Type.string)
        ~f:(fun ~scalars ~ptrs ->
          write_str state ptrs "persisted-str";
          Runtime_objects.Value_snapshot.of_memory
            ~ty:Type.string
            ~layout:(layout_exn rt Type.string)
            ~src_s:scalars
            ~src_p:ptrs)
    in
    let v_code_pers =
      let tmp_root = Runtime_state.register_root state str_snap.ptrs in
      let v =
        make_value state rt code_ty ~init:(fun ~layout:_ ~dst_s:_ ~dst_p ->
          let persistent =
            Typed.Ident.Map.of_alist_exn
              [ ( { Typed.Ident.name = "n"; stamp = 1 }
                , Runtime_objects.Persistent_entry.Value int_snap )
              ; ( { Typed.Ident.name = "s"; stamp = 4 }
                , Runtime_objects.Persistent_entry.Value str_snap )
              ; ( { name = "f"; stamp = 2 }
                , Poly_fn
                    { ident = { name = "f"; stamp = 2 }
                    ; params = []
                    ; body = dummy_expr
                    ; partials = []
                    ; made = None
                    ; scheme = Type.int
                    ; captures = []
                    ; parent_subst = Mono_type.Subst.empty
                    ; level = 0
                    } )
              ; ( { name = "p"; stamp = 3 }
                , Poly_value
                    { body = dummy_expr
                    ; scheme = Type.int
                    ; captures = []
                    ; parent_subst = Mono_type.Subst.empty
                    ; level = 0
                    } )
              ]
          in
          let h =
            Runtime_state.alloc_handle
              state
              Runtime_objects.Code.handle_kind
              { expr = dummy_expr; persistent; level = 1 }
          in
          Memory.store_addr dst_p h)
      in
      Runtime_state.unregister_root state tmp_root;
      ignore (Runtime_state.collect state : Rt.Gc_stats.t);
      v
    in
    let type_expr =
      Parser.type_expr ~file:"t" "int" |> Result.ok |> Option.value_exn
    in
    let type_expr = Located.create ~loc:Loc.none type_expr.txt in
    let stag_type_ty = prelude_con "Stag.Type.t" [ Type.ATy Type.int ] in
    let v_type =
      make_value state rt stag_type_ty ~init:(fun ~layout:_ ~dst_s:_ ~dst_p ->
        let h =
          Runtime_state.alloc_handle
            state
            Runtime_objects.Type_val.handle_kind
            type_expr
        in
        Memory.store_addr dst_p h)
    in
    let tv_type = Treewalk.Value.Type type_expr in
    let type_parity =
      Sexp.equal (Value.sexp_of_t v_type) (Treewalk.Value.sexp_of_t tv_type)
      && String.equal
           (Value.to_string_hum v_type)
           (Treewalk.Value.to_string_hum tv_type)
    in
    let v_ref =
      make_value
        state
        rt
        (prelude_con "Stag.Type_ref.t" [])
        ~init:(fun ~layout:_ ~dst_s:_ ~dst_p ->
          let h =
            Runtime_state.alloc_handle
              state
              Runtime_objects.Decl_ref_val.handle_kind
              { Decl_ref.kind = Type
              ; name = Syntax.Decl_name.canonical "Foo.bar"
              }
          in
          Memory.store_addr dst_p h)
    in
    let tv_ref =
      Treewalk.Value.Ref
        { kind = Type; name = Syntax.Decl_name.canonical "Foo.bar" }
    in
    let ref_parity =
      Sexp.equal (Value.sexp_of_t v_ref) (Treewalk.Value.sexp_of_t tv_ref)
      && String.equal
           (Value.to_string_hum v_ref)
           (Treewalk.Value.to_string_hum tv_ref)
    in
    let meta_out =
      List.map [ v_code_empty; v_code_pers; v_type; v_ref ] ~f:(fun v ->
        let out = Value.sexp_of_t v, Value.to_string_hum v in
        Value.release v;
        out)
    in
    let inv = Runtime_state.check_invariants state in
    print_s
      [%message
        ""
          (cyclic_sexp : Sexp.t)
          (cyclic_hum : string)
          (cyclic_trunc : string)
          (exns : (Sexp.t * string) list)
          (type_parity : bool)
          (ref_parity : bool)
          (meta_out : (Sexp.t * string) list)
          (inv : unit Or_error.t)]);
  [%expect
    {|
    ((cyclic_sexp (Ptr (node (tag 1) (next (Some <cycle>)))))
     (cyclic_hum "Ptr.make {tag = 1; next = Some <cycle>}")
     (cyclic_trunc "Ptr.make {tag = 1;...")
     (exns
      (((E0) E0) ((E1 -9) "E1 (-9)") ((E2 5 (String err)) "E2 (5, \"err\")")
       ((Some (E2 5 (String err))) "Some (E2 (5, \"err\"))")))
     (type_parity true) (ref_parity true)
     (meta_out
      (((Code (Lit (Int 123) : int)) <code>)
       ((Code (Lit (Int 123) : int)
         ((f/2 <fun>) (n/1 99) (p/3 <poly_value>) (s/4 (String persisted-str))))
        <code>)
       ((Type (Con (int @ t:1:0-3) ())) <type>)
       ((Ref (type Foo.bar)) "<type Foo.bar>")))
     (inv (Ok ())))
    |}]
;;

let%expect_test "Value: reencode and write_as (fast path, polymorphic layouts, \
                 cycles, and errors)"
  =
  let source =
    {|
type alias_int = int
type wrapper['a] = { tag : int; payload : option['a] }
type cyc['a] = { item : option['a]; next : option[ptr[cyc['a]]] }
|}
  in
  let rt, _, _, _ = check_program source in
  with_state (fun state ->
    let reencode_val v dst_ty =
      let dst_layout = layout_exn rt dst_ty in
      Runtime_state.with_temp_value state dst_layout ~f:(fun ~scalars ~ptrs ->
        match
          Value.write_as v ~dst_ty ~dst_layout ~dst_s:scalars ~dst_p:ptrs
        with
        | Error err -> Error err
        | Ok () ->
          let v' =
            Value.of_memory
              ~state
              ~runtime_types:rt
              ~ty:dst_ty
              ~layout:dst_layout
              ~src_s:scalars
              ~src_p:ptrs
          in
          Ok v')
    in
    let show_reencode label v dst_ty =
      match reencode_val v dst_ty with
      | Ok v' ->
        let out = Value.sexp_of_t v', Value.to_string_hum v' in
        Value.release v';
        label, Ok out
      | Error err -> label, Error err
    in
    let v_int =
      make_value state rt Type.int ~init:(fun ~layout:_ ~dst_s ~dst_p:_ ->
        write_int dst_s 42)
    in
    let r_same = show_reencode "int->int" v_int Type.int in
    let r_alias =
      show_reencode "int->alias_int" v_int (Type.TCon ("alias_int", []))
    in
    Value.release v_int;
    let opt_u_none =
      make_value
        state
        rt
        (option_ty Type.unit)
        ~init:(fun ~layout ~dst_s ~dst_p ->
          write_case layout ~case:0 ~dst_s ~dst_p ~fields:[])
    in
    let opt_i_none =
      reencode_val opt_u_none (option_ty Type.int) |> Or_error.ok_exn
    in
    let opt_s_none =
      reencode_val opt_i_none (option_ty Type.string) |> Or_error.ok_exn
    in
    let opt_b_none =
      reencode_val opt_s_none (option_ty Type.bool) |> Or_error.ok_exn
    in
    let opt_chain =
      [ Value.to_string_hum opt_i_none
      ; Value.to_string_hum opt_s_none
      ; Value.to_string_hum opt_b_none
      ]
    in
    List.iter
      [ opt_u_none; opt_i_none; opt_s_none; opt_b_none ]
      ~f:Value.release;
    let opt2_none =
      make_value
        state
        rt
        (option_ty (option_ty Type.unit))
        ~init:(fun ~layout ~dst_s ~dst_p ->
          write_case layout ~case:0 ~dst_s ~dst_p ~fields:[])
    in
    let opt2_some_none =
      make_value
        state
        rt
        (option_ty (option_ty Type.unit))
        ~init:(fun ~layout ~dst_s ~dst_p ->
          write_case
            layout
            ~case:1
            ~dst_s
            ~dst_p
            ~fields:
              [ (fun ~layout ~dst_s ~dst_p ->
                  write_case layout ~case:0 ~dst_s ~dst_p ~fields:[])
              ])
    in
    let r_opt2_none =
      show_reencode
        "opt2_none->str"
        opt2_none
        (option_ty (option_ty Type.string))
    in
    let r_opt2_some_none =
      show_reencode
        "opt2_some_none->str"
        opt2_some_none
        (option_ty (option_ty Type.string))
    in
    Value.release opt2_none;
    Value.release opt2_some_none;
    let list_u_nil =
      make_value
        state
        rt
        (list_ty Type.unit)
        ~init:(fun ~layout ~dst_s ~dst_p ->
          write_case layout ~case:0 ~dst_s ~dst_p ~fields:[])
    in
    let r_list_int =
      show_reencode "nil->list[int]" list_u_nil (list_ty Type.int)
    in
    let r_list_str =
      show_reencode "nil->list[string]" list_u_nil (list_ty Type.string)
    in
    Value.release list_u_nil;
    let wrap_u = Type.TCon ("wrapper", [ Type.ATy Type.unit ]) in
    let wrap_s = Type.TCon ("wrapper", [ Type.ATy Type.string ]) in
    let v_nested =
      make_value
        state
        rt
        (Type.TTuple [ box_ty (option_ty Type.unit); wrap_u ])
        ~init:(fun ~layout ~dst_s ~dst_p ->
          write_struct
            layout
            ~dst_s
            ~dst_p
            ~fields:
              [ (fun ~layout:_ ~dst_s:_ ~dst_p ->
                  write_box
                    state
                    (layout_exn rt (option_ty Type.unit))
                    ~dst_p
                    ~init:(fun ~layout ~dst_s ~dst_p ->
                      write_case layout ~case:0 ~dst_s ~dst_p ~fields:[]))
              ; (fun ~layout ~dst_s ~dst_p ->
                  write_struct
                    layout
                    ~dst_s
                    ~dst_p
                    ~fields:
                      [ (fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s 7)
                      ; (fun ~layout ~dst_s ~dst_p ->
                          write_case layout ~case:0 ~dst_s ~dst_p ~fields:[])
                      ])
              ])
    in
    let r_nested =
      show_reencode
        "nested_tuple_box_rec"
        v_nested
        (Type.TTuple [ box_ty (option_ty Type.string); wrap_s ])
    in
    Value.release v_nested;
    let pr_src =
      poly_record_ty (-100) [ "a", option_ty Type.unit; "b", Type.int ]
    in
    let pr_dst =
      poly_record_ty (-101) [ "b", Type.int; "a", option_ty Type.string ]
    in
    let v_pr =
      make_value state rt pr_src ~init:(fun ~layout ~dst_s ~dst_p ->
        write_struct
          layout
          ~dst_s
          ~dst_p
          ~fields:
            [ (fun ~layout ~dst_s ~dst_p ->
                write_case layout ~case:0 ~dst_s ~dst_p ~fields:[])
            ; (fun ~layout:_ ~dst_s ~dst_p:_ -> write_int dst_s 9)
            ])
    in
    let r_pr = show_reencode "poly_rec_reencode" v_pr pr_dst in
    let r_pr_missing =
      show_reencode
        "poly_rec_missing_field"
        v_pr
        (poly_record_ty (-102) [ "a", option_ty Type.string; "c", Type.int ])
    in
    Value.release v_pr;
    let pv_src =
      poly_variant_ty (-110) [ "A", Type.unit; "B", option_ty Type.unit ]
    in
    let pv_dst =
      poly_variant_ty
        (-111)
        [ "A", Type.unit; "B", option_ty Type.string; "C", Type.int ]
    in
    let pv_narrow = poly_variant_ty (-112) [ "A", Type.unit ] in
    let v_pv_b =
      make_value state rt pv_src ~init:(fun ~layout ~dst_s ~dst_p ->
        write_case
          layout
          ~case:1
          ~dst_s
          ~dst_p
          ~fields:
            [ (fun ~layout ~dst_s ~dst_p ->
                write_case layout ~case:0 ~dst_s ~dst_p ~fields:[])
            ])
    in
    let r_pv_ok = show_reencode "poly_var_widen" v_pv_b pv_dst in
    let r_pv_err = show_reencode "poly_var_missing_tag" v_pv_b pv_narrow in
    Value.release v_pv_b;
    let cyc_u = Type.TCon ("cyc", [ Type.ATy Type.unit ]) in
    let cyc_s = Type.TCon ("cyc", [ Type.ATy Type.string ]) in
    let cyc_u_layout = layout_exn rt cyc_u in
    let v_cyc =
      make_value state rt (ptr_ty cyc_u) ~init:(fun ~layout:_ ~dst_s:_ ~dst_p ->
        let blk = Runtime_state.alloc_heap_block state cyc_u_layout in
        Memory.store_addr dst_p blk;
        write_struct
          cyc_u_layout
          ~dst_s:blk
          ~dst_p:(Layout_mem.block_ptrs cyc_u_layout blk)
          ~fields:
            [ (fun ~layout ~dst_s ~dst_p ->
                write_case layout ~case:0 ~dst_s ~dst_p ~fields:[])
            ; (fun ~layout ~dst_s ~dst_p ->
                write_case
                  layout
                  ~case:1
                  ~dst_s
                  ~dst_p
                  ~fields:
                    [ (fun ~layout:_ ~dst_s:_ ~dst_p ->
                        Memory.store_addr dst_p blk)
                    ])
            ])
    in
    let r_cyc_ptr_err =
      show_reencode "cyclic_ptr_diff_elem" v_cyc (ptr_ty cyc_s)
    in
    let cyc_pair_src_ty = Type.TTuple [ option_ty Type.unit; ptr_ty cyc_u ] in
    let cyc_pair_dst_ty = Type.TTuple [ option_ty Type.string; ptr_ty cyc_u ] in
    let v_cyc_pair =
      make_value state rt cyc_pair_src_ty ~init:(fun ~layout ~dst_s ~dst_p ->
        write_struct
          layout
          ~dst_s
          ~dst_p
          ~fields:
            [ (fun ~layout ~dst_s ~dst_p ->
                write_case layout ~case:0 ~dst_s ~dst_p ~fields:[])
            ; (fun ~layout:_ ~dst_s ~dst_p ->
                Value.write_to_memory v_cyc ~dst_s ~dst_p)
            ])
    in
    let r_cyc_same_ptr =
      show_reencode "cyclic_ptr_same_elem_sibling" v_cyc_pair cyc_pair_dst_ty
    in
    Value.release v_cyc_pair;
    Value.release v_cyc;
    let ptr_int_layout = layout_exn rt Type.int in
    let ptr_blk_word = ref Nativeint.zero in
    let v_ptr_int =
      make_value
        state
        rt
        (ptr_ty Type.int)
        ~init:(fun ~layout:_ ~dst_s:_ ~dst_p ->
          let blk = Runtime_state.alloc_heap_block state ptr_int_layout in
          write_int blk 10;
          ptr_blk_word := Nativeint_u.to_nativeint (Addr.to_word blk);
          Memory.store_addr dst_p blk)
    in
    let v_ptr_alias_reencoded =
      reencode_val v_ptr_int (ptr_ty (Type.TCon ("alias_int", [])))
      |> Or_error.ok_exn
    in
    let ptr_before_mut = Value.to_string_hum v_ptr_alias_reencoded in
    write_int (Addr.of_word (Nativeint_u.of_nativeint !ptr_blk_word)) 99;
    let ptr_after_mut =
      Value.to_string_hum v_ptr_int, Value.to_string_hum v_ptr_alias_reencoded
    in
    Value.release v_ptr_alias_reencoded;
    Value.release v_ptr_int;
    let v_ptr_opt_u =
      make_value
        state
        rt
        (ptr_ty (option_ty Type.unit))
        ~init:(fun ~layout:_ ~dst_s:_ ~dst_p ->
          write_box
            state
            (layout_exn rt (option_ty Type.unit))
            ~dst_p
            ~init:(fun ~layout ~dst_s ~dst_p ->
              write_case layout ~case:0 ~dst_s ~dst_p ~fields:[]))
    in
    let r_ptr_diff_err =
      show_reencode "ptr_diff_elem" v_ptr_opt_u (ptr_ty (option_ty Type.int))
    in
    Value.release v_ptr_opt_u;
    let opt_u_layout = layout_exn rt (option_ty Type.unit) in
    let shared_box_pair_ty =
      Type.TTuple [ box_ty (option_ty Type.unit); box_ty (option_ty Type.unit) ]
    in
    let v_shared_boxes =
      make_value state rt shared_box_pair_ty ~init:(fun ~layout ~dst_s ~dst_p ->
        let blk = Runtime_state.alloc_heap_block state opt_u_layout in
        write_case
          opt_u_layout
          ~case:0
          ~dst_s:blk
          ~dst_p:(Layout_mem.block_ptrs opt_u_layout blk)
          ~fields:[];
        write_struct
          layout
          ~dst_s
          ~dst_p
          ~fields:
            [ (fun ~layout:_ ~dst_s:_ ~dst_p -> Memory.store_addr dst_p blk)
            ; (fun ~layout:_ ~dst_s:_ ~dst_p -> Memory.store_addr dst_p blk)
            ])
    in
    let v_box_dag_same =
      reencode_val
        v_shared_boxes
        (Type.TTuple
           [ box_ty (option_ty Type.int); box_ty (option_ty Type.int) ])
      |> Or_error.ok_exn
    in
    let box_dag_same_shared =
      let snap = Value.snapshot v_box_dag_same in
      Addr.equal snap.ptrs.(0) snap.ptrs.(1)
    in
    let box_dag_same_sexp = Value.sexp_of_t v_box_dag_same in
    Value.release v_box_dag_same;
    let v_box_dag_diff =
      reencode_val
        v_shared_boxes
        (Type.TTuple
           [ box_ty (option_ty Type.int); box_ty (option_ty Type.string) ])
      |> Or_error.ok_exn
    in
    let box_dag_diff_distinct =
      let snap = Value.snapshot v_box_dag_diff in
      not (Addr.equal snap.ptrs.(0) snap.ptrs.(1))
    in
    let box_dag_diff_sexp = Value.sexp_of_t v_box_dag_diff in
    Value.release v_box_dag_diff;
    Value.release v_shared_boxes;
    let arrow_int_int = Type.TArrow (Type.int, Type.int, Arrow_modes.default) in
    let arrow_str_int =
      Type.TArrow (Type.string, Type.int, Arrow_modes.default)
    in
    let v_fn =
      make_value state rt arrow_int_int ~init:(fun ~layout:_ ~dst_s:_ ~dst_p ->
        let h =
          Runtime_state.alloc_handle
            state
            Runtime_objects.Callable.handle_kind
            (Intrinsic { intrinsic = Intrinsic.Box_make; intrinsic_info = None })
        in
        Memory.store_addr dst_p h)
    in
    let r_fn_same = show_reencode "fn_same" v_fn arrow_int_int in
    let r_fn_diff = show_reencode "fn_diff" v_fn arrow_str_int in
    Value.release v_fn;
    let opt_u_some =
      make_value
        state
        rt
        (option_ty Type.unit)
        ~init:(fun ~layout ~dst_s ~dst_p ->
          write_case
            layout
            ~case:1
            ~dst_s
            ~dst_p
            ~fields:[ (fun ~layout:_ ~dst_s:_ ~dst_p:_ -> ()) ])
    in
    let r_incompat_some =
      show_reencode "some_unit->opt_int" opt_u_some (option_ty Type.int)
    in
    let r_incompat_prim =
      show_reencode "opt_unit->string" opt_u_some Type.string
    in
    Value.release opt_u_some;
    ignore (Runtime_state.collect state : Rt.Gc_stats.t);
    let inv = Runtime_state.check_invariants state in
    let reencode_gc_ok =
      let gc_config : Rt.Gc_config.t = { space_overhead = 1; min_words = 16 } in
      with_state ~gc_config (fun st ->
        let src_ty = list_ty (option_ty Type.unit) in
        let dst_ty = list_ty (option_ty Type.string) in
        let v_list =
          make_value
            st
            rt
            src_ty
            ~init:
              (write_list
                 st
                 rt
                 (option_ty Type.unit)
                 (fun () ~layout ~dst_s ~dst_p ->
                   write_case layout ~case:0 ~dst_s ~dst_p ~fields:[])
                 (List.init 40 ~f:(fun _ -> ())))
        in
        let dst_layout = layout_exn rt dst_ty in
        let gcs_before = Rt.gc_collections (Runtime_state.rt st) in
        let out_v =
          Runtime_state.with_temp_value st dst_layout ~f:(fun ~scalars ~ptrs ->
            Value.write_as v_list ~dst_ty ~dst_layout ~dst_s:scalars ~dst_p:ptrs
            |> Or_error.ok_exn;
            Value.of_memory
              ~state:st
              ~runtime_types:rt
              ~ty:dst_ty
              ~layout:dst_layout
              ~src_s:scalars
              ~src_p:ptrs)
        in
        let gcs_after = Rt.gc_collections (Runtime_state.rt st) in
        let inv_st = Runtime_state.check_invariants st in
        let same_sexp =
          Sexp.equal (Value.sexp_of_t v_list) (Value.sexp_of_t out_v)
        in
        Value.release v_list;
        Value.release out_v;
        gcs_after > gcs_before && Or_error.is_ok inv_st && same_sexp)
    in
    print_s
      [%message
        ""
          (r_same : string * (Sexp.t * string) Or_error.t)
          (r_alias : string * (Sexp.t * string) Or_error.t)
          (opt_chain : string list)
          (r_opt2_none : string * (Sexp.t * string) Or_error.t)
          (r_opt2_some_none : string * (Sexp.t * string) Or_error.t)
          (r_list_int : string * (Sexp.t * string) Or_error.t)
          (r_list_str : string * (Sexp.t * string) Or_error.t)
          (r_nested : string * (Sexp.t * string) Or_error.t)
          (r_pr : string * (Sexp.t * string) Or_error.t)
          (r_pr_missing : string * (Sexp.t * string) Or_error.t)
          (r_pv_ok : string * (Sexp.t * string) Or_error.t)
          (r_pv_err : string * (Sexp.t * string) Or_error.t)
          (r_cyc_ptr_err : string * (Sexp.t * string) Or_error.t)
          (r_cyc_same_ptr : string * (Sexp.t * string) Or_error.t)
          (ptr_before_mut : string)
          (ptr_after_mut : string * string)
          (r_ptr_diff_err : string * (Sexp.t * string) Or_error.t)
          (box_dag_same_shared : bool)
          (box_dag_same_sexp : Sexp.t)
          (box_dag_diff_distinct : bool)
          (box_dag_diff_sexp : Sexp.t)
          (r_fn_same : string * (Sexp.t * string) Or_error.t)
          (r_fn_diff : string * (Sexp.t * string) Or_error.t)
          (r_incompat_some : string * (Sexp.t * string) Or_error.t)
          (r_incompat_prim : string * (Sexp.t * string) Or_error.t)
          (reencode_gc_ok : bool)
          (inv : unit Or_error.t)]);
  [%expect
    {|
    ((r_same (int->int (Ok (42 42)))) (r_alias (int->alias_int (Ok (42 42))))
     (opt_chain (None None None))
     (r_opt2_none (opt2_none->str (Ok ((None) None))))
     (r_opt2_some_none (opt2_some_none->str (Ok ((Some (None)) "Some None"))))
     (r_list_int (nil->list[int] (Ok ((Nil) Nil))))
     (r_list_str (nil->list[string] (Ok ((Nil) Nil))))
     (r_nested
      (nested_tuple_box_rec
       (Ok
        ((Tuple (Box (None)) (wrapper (tag 7) (payload (None))))
         "(Box.make None, {tag = 7; payload = None})"))))
     (r_pr (poly_rec_reencode (Ok (((a (None)) (b 9)) "{`a = None; `b = 9}"))))
     (r_pr_missing
      (poly_rec_missing_field
       (Error ("Value.reencode: missing record field" (label c)))))
     (r_pv_ok (poly_var_widen (Ok ((`B (None)) "`B None"))))
     (r_pv_err
      (poly_var_missing_tag
       (Error ("Value.reencode: variant tag not in target type" (label B)))))
     (r_cyc_ptr_err
      (cyclic_ptr_diff_elem
       (Error
        ("Value.reencode: cannot reencode mutable pointer or array across differing element types"
         (src cyc[unit]) (dst cyc[string])))))
     (r_cyc_same_ptr
      (cyclic_ptr_same_elem_sibling
       (Ok
        ((Tuple (None) (Ptr (cyc (item (None)) (next (Some <cycle>)))))
         "(None, Ptr.make {item = None; next = Some <cycle>})"))))
     (ptr_before_mut "Ptr.make 10") (ptr_after_mut ("Ptr.make 99" "Ptr.make 99"))
     (r_ptr_diff_err
      (ptr_diff_elem
       (Error
        ("Value.reencode: cannot reencode mutable pointer or array across differing element types"
         (src option[unit]) (dst option[int])))))
     (box_dag_same_shared true)
     (box_dag_same_sexp (Tuple (Box (None)) (Box (None))))
     (box_dag_diff_distinct true)
     (box_dag_diff_sexp (Tuple (Box (None)) (Box (None))))
     (r_fn_same (fn_same (Ok (<fun> <fun>))))
     (r_fn_diff
      (fn_diff
       (Error
        ("Value.reencode: incompatible function types" (src "int -> int")
         (dst "string -> int")))))
     (r_incompat_some
      (some_unit->opt_int
       (Error ("Value.reencode: incompatible types" (src unit) (dst int)))))
     (r_incompat_prim
      (opt_unit->string
       (Error
        ("Value.reencode: incompatible types" (src option[unit]) (dst string)))))
     (reencode_gc_ok true) (inv (Ok ())))
    |}]
;;

let check_syntax_parity ~state ~rt ~label ~lift ~tw_lift ~decode ~sexp_of_ast x =
  let rv = lift ~state ~runtime_types:rt x in
  let tv = tw_lift x in
  let rs = Value.sexp_of_t rv in
  let ts = Treewalk.Value.sexp_of_t tv in
  let rh = Value.to_string_hum rv in
  let th = Treewalk.Value.to_string_hum tv in
  if (not (Sexp.equal rs ts)) || not (String.equal rh th)
  then
    raise_s
      [%message
        "Syntax lift parity mismatch"
          (label : string)
          ~runtime_sexp:(rs : Sexp.t)
          ~treewalk_sexp:(ts : Sexp.t)
          ~runtime_hum:(rh : string)
          ~treewalk_hum:(th : string)];
  let decoded_rt = decode rv in
  Value.release rv;
  match decoded_rt with
  | Error err ->
    raise_s [%message "Value.to_syntax failed" (label : string) (err : Error.t)]
  | Ok ast ->
    (* Compare against Treewalk's round-tripped AST at Loc.none so locs match. *)
    sexp_of_ast ast
;;

let%expect_test "Syntax_lift & Value.to_syntax: Type_expr, Type_decl.Kind, \
                 Pattern, Expr, Toplevel, Program"
  =
  let rt = force prelude_runtime_types in
  with_state (fun state ->
    let type_expr_cases =
      [ "'a"
      ; "int"
      ; ".M.N.t[int, { `x : bool; ..'r }, local const]"
      ; "int @ local -> string @ global"
      ; "()"
      ; "(int * bool * char)"
      ; "<int>{ x : mut int; y : immut bool; ..'r }"
      ; "{ `a : int; `b : string }"
      ; "[ `A | `B of int; ..'r ]"
      ; ".~(x)"
      ; "ptr[int @@ external]"
      ]
    in
    let parse_type_exn src =
      match Parser.type_expr ~file:"t" src with
      | Ok t -> t
      | Error err ->
        raise_s
          [%message
            "parse type_expr failed" (src : string) (err : Parser.Error.t)]
    in
    let parse_pat_exn src =
      match Parser.pattern ~file:"t" src with
      | Ok p -> p
      | Error err ->
        raise_s
          [%message
            "parse pattern failed" (src : string) (err : Parser.Error.t)]
    in
    let parse_expr_exn src =
      match Parser.expr ~file:"t" src with
      | Ok e -> e
      | Error err ->
        raise_s
          [%message "parse expr failed" (src : string) (err : Parser.Error.t)]
    in
    let parse_prog_exn src =
      match Parser.program ~file:"t" src with
      | Ok p -> p
      | Error err ->
        raise_s
          [%message
            "parse program failed" (src : string) (err : Parser.Error.t)]
    in
    let type_expr_ok =
      List.for_all type_expr_cases ~f:(fun src ->
        let parsed = parse_type_exn src in
        let expected =
          Treewalk.Syntax_value.Type_expr.to_value parsed
          |> Treewalk.Syntax_value.Type_expr.of_value ~loc:Loc.none
          |> Or_error.ok_exn
          |> Syntax.Type_expr.sexp_of_t
        in
        let actual =
          check_syntax_parity
            ~state
            ~rt
            ~label:("type_expr:" ^ src)
            ~lift:Syntax_lift.type_expr
            ~tw_lift:Treewalk.Syntax_value.Type_expr.to_value
            ~decode:(Value.to_syntax Type_expr ~loc:Loc.none)
            ~sexp_of_ast:Syntax.Type_expr.sexp_of_t
            parsed
        in
        Sexp.equal expected actual)
    in
    let resolved_te : Syntax.Type_expr.t =
      Located.create
        ~loc:Loc.none
        (Syntax.Type_expr.Con
           (Located.create ~loc:Loc.none (Syntax.Decl_path.resolved "M.t"), []))
    in
    let resolved_te_sexp =
      check_syntax_parity
        ~state
        ~rt
        ~label:"type_expr:resolved"
        ~lift:Syntax_lift.type_expr
        ~tw_lift:Treewalk.Syntax_value.Type_expr.to_value
        ~decode:(Value.to_syntax Type_expr ~loc:Loc.none)
        ~sexp_of_ast:Syntax.Type_expr.sexp_of_t
        resolved_te
    in
    let resolved_te_matches =
      Sexp.equal resolved_te_sexp (Syntax.Type_expr.sexp_of_t resolved_te)
    in
    let decl_program =
      parse_prog_exn
        {|
type v = A | B of int * string @@ external
type r = { x : int; y : bool @@ global }
type a = int * string
type abs
type sp = .~(mk_kind ())
|}
    in
    let decl_kinds_ok =
      List.for_all decl_program ~f:(fun item ->
        match item.txt with
        | Type { kind; name; _ } ->
          let expected =
            Treewalk.Syntax_value.Type_decl.Kind.to_value kind
            |> Treewalk.Syntax_value.Type_decl.Kind.of_value ~loc:Loc.none
            |> Or_error.ok_exn
            |> Syntax.Type_decl.Kind.sexp_of_t
          in
          let actual =
            check_syntax_parity
              ~state
              ~rt
              ~label:("type_decl_kind:" ^ name.txt)
              ~lift:Syntax_lift.type_decl_kind
              ~tw_lift:Treewalk.Syntax_value.Type_decl.Kind.to_value
              ~decode:(Value.to_syntax Type_decl_kind ~loc:Loc.none)
              ~sexp_of_ast:Syntax.Type_decl.Kind.sexp_of_t
              kind
          in
          Sexp.equal expected actual
        | _ -> assert false)
    in
    let pattern_cases =
      [ "_"
      ; "x"
      ; "42"
      ; "true"
      ; "'z'"
      ; "\"hi\""
      ; "()"
      ; "(a, b, _)"
      ; "*p"
      ; "M.C (x, y)"
      ; "{ M.x = a; y = b }"
      ; "`Tag (Some x)"
      ; "`Unit"
      ; "{ `a = 1; `b = x }"
      ; "{ `a = 1; .. }"
      ; "{ `a = 1; ..rest }"
      ; "exception E x"
      ; "A | B"
      ]
    in
    let patterns_ok =
      List.for_all pattern_cases ~f:(fun src ->
        let p = parse_pat_exn src in
        let rv = Syntax_lift.pattern ~state ~runtime_types:rt p in
        let tv = Treewalk.Syntax_value.Pattern.to_value p in
        let ok =
          Sexp.equal (Value.sexp_of_t rv) (Treewalk.Value.sexp_of_t tv)
          && String.equal
               (Value.to_string_hum rv)
               (Treewalk.Value.to_string_hum tv)
        in
        Value.release rv;
        ok)
    in
    let expr_src =
      {|
let f (x : int @ local) =
  let nonrec y : int = 1 in
  let mut z = 0 in
  z <- Int.add z y;
  p.* <- z;
  let r = { M.a = x; b = "s" } in
  let r2 = { r with a = 2 } in
  let pr = { `k = 1; `m = 'c' } in
  let pr2 = { `n = true | pr } in
  let pr3 = { pr2 with `k = 2 } in
  let pr4 = pr3 \ `m in
  let pv = `Tag (Some pr4.`k) in
  let q = .< Int.add .~e .~e2.{a = 1; b} >. in
  let sq = .< struct let u = () end >. in
  let m =
    match (x, pv) with
    | (0, `Tag None) -> region_ (exclave_ stack_ (f 1 [@nontail]))
    | (n, _) -> forget y in (n : int)
  in
  let _ = [%expect "ok"] in
  let _ = type (int -> bool) in
  (fun a b -> (r2.a, p.*, q, sq, m, a, b)) 1 2 [@warning "-all"]
in
f 0
|}
    in
    let parsed_expr = parse_expr_exn expr_src in
    let expected_expr =
      Treewalk.Syntax_value.Expr.to_value parsed_expr
      |> Treewalk.Syntax_value.Expr.of_value ~loc:Loc.none
      |> Or_error.ok_exn
      |> Syntax.Expr.sexp_of_t
    in
    let actual_expr =
      check_syntax_parity
        ~state
        ~rt
        ~label:"rich_expr"
        ~lift:Syntax_lift.expr
        ~tw_lift:Treewalk.Syntax_value.Expr.to_value
        ~decode:(Value.to_syntax Expr ~loc:Loc.none)
        ~sexp_of_ast:Syntax.Expr.sexp_of_t
        parsed_expr
    in
    let expr_roundtrip_ok = Sexp.equal expected_expr actual_expr in
    (* Also test Mode_expr.Constraint (Submode + Pointer_free) and
       Mode_expr.Term/Var_at *)
    let constrained_expr : Syntax.Expr.t =
      let l x = Located.create ~loc:Loc.none x in
      let m_var = l (Syntax.Mode_expr.Var "m") in
      let n_var = l (Syntax.Mode_expr.Var "n") in
      let m_var_at = l (Syntax.Mode_expr.Var_at (Local, "m")) in
      let constraints : Syntax.Mode_expr.Constraint.t list =
        [ Submode
            { lower = Axis (Provenance, m_var)
            ; upper = Static_if_const (Axis (Stage, n_var))
            }
        ; Submode
            { lower = Axis (Stage, m_var)
            ; upper = Const_if_static (Axis (Provenance, n_var))
            }
        ; Submode
            { lower = Release (Meet (Axis (Locality, m_var), Global))
            ; upper = Axis (Locality, n_var)
            }
        ; Submode
            { lower = Mode m_var
            ; upper = Mode (l (Syntax.Mode_expr.Atoms [ Local; Const ]))
            }
        ; Pointer_free "a"
        ]
      in
      let te =
        l
          (Syntax.Type_expr.Constrained
             (l (Syntax.Type_expr.Var "a" : Syntax.Type_expr.desc), constraints))
      in
      l
        (Syntax.Expr.annotated
           (l (Syntax.Expr.Lit Unit))
           { ty = Some te; mode = Some m_var_at })
    in
    let constrained_actual =
      check_syntax_parity
        ~state
        ~rt
        ~label:"constrained_expr"
        ~lift:Syntax_lift.expr
        ~tw_lift:Treewalk.Syntax_value.Expr.to_value
        ~decode:(Value.to_syntax Expr ~loc:Loc.none)
        ~sexp_of_ast:Syntax.Expr.sexp_of_t
        constrained_expr
    in
    let constrained_roundtrip_ok =
      Sexp.equal constrained_actual (Syntax.Expr.sexp_of_t constrained_expr)
    in
    let prog_src =
      {|
[@@@warning "-all"]
let x = 1
let nonrec y (a : int) : int = a
let mut counter = 0
type t['a] = A | B of 'a
type nonrec u = t[int]
exception Boom of string * int
external c_abs : int -> int = "abs"
module Sub = struct
  let z = 2
end
module Gen = .~(mk_mod ())
include .~(mk_inc ())
let%expect_test "sample" = ()
let%bench "b1" = ()
let%bench "b2" n in [1; 2] = n
let f (x : int) = x [@@warning "-all"]
|}
    in
    let parsed_prog = parse_prog_exn prog_src in
    let expected_prog =
      Treewalk.Syntax_value.Program.to_value parsed_prog
      |> Treewalk.Syntax_value.Program.of_value ~loc:Loc.none
      |> Or_error.ok_exn
      |> Syntax.Program.sexp_of_t
    in
    let actual_prog =
      check_syntax_parity
        ~state
        ~rt
        ~label:"full_program"
        ~lift:Syntax_lift.program
        ~tw_lift:Treewalk.Syntax_value.Program.to_value
        ~decode:(Value.to_syntax Program ~loc:Loc.none)
        ~sexp_of_ast:Syntax.Program.sexp_of_t
        parsed_prog
    in
    let prog_roundtrip_ok = Sexp.equal expected_prog actual_prog in
    let top_item = List.hd_exn parsed_prog in
    let rv_top = Syntax_lift.toplevel ~state ~runtime_types:rt top_item in
    let tv_top = Treewalk.Syntax_value.Toplevel.to_value top_item in
    let toplevel_parity =
      Sexp.equal (Value.sexp_of_t rv_top) (Treewalk.Value.sexp_of_t tv_top)
      && String.equal
           (Value.to_string_hum rv_top)
           (Treewalk.Value.to_string_hum tv_top)
    in
    Value.release rv_top;
    let inv = Runtime_state.check_invariants state in
    print_s
      [%message
        ""
          (type_expr_ok : bool)
          (resolved_te_matches : bool)
          (decl_kinds_ok : bool)
          (patterns_ok : bool)
          (expr_roundtrip_ok : bool)
          (constrained_roundtrip_ok : bool)
          (prog_roundtrip_ok : bool)
          (toplevel_parity : bool)
          (inv : unit Or_error.t)]);
  [%expect
    {|
    ((type_expr_ok true) (resolved_te_matches true) (decl_kinds_ok true)
     (patterns_ok true) (expr_roundtrip_ok true) (constrained_roundtrip_ok true)
     (prog_roundtrip_ok true) (toplevel_parity true) (inv (Ok ())))
    |}]
;;

let%expect_test "Syntax_lift: type_ref_path, reflected_decl, and Prim.Value \
                 parity with Treewalk"
  =
  let rt = force prelude_runtime_types in
  with_state (fun state ->
    let check_pair label rv tv =
      let rs = Value.sexp_of_t rv in
      let ts = Treewalk.Value.sexp_of_t tv in
      let rh = Value.to_string_hum rv in
      let th = Treewalk.Value.to_string_hum tv in
      Value.release rv;
      if (not (Sexp.equal rs ts)) || not (String.equal rh th)
      then
        raise_s
          [%message
            "Parity mismatch"
              (label : string)
              (rs : Sexp.t)
              (ts : Sexp.t)
              (rh : string)
              (th : string)];
      label, rh
    in
    let trp_results =
      List.map
        [ "prelude", `Prelude [ "Stag"; "Expr"; "t" ]
        ; "program", `Program [ "M"; "t" ]
        ]
        ~f:(fun (label, p) ->
          check_pair
            label
            (Syntax_lift.type_ref_path ~state ~runtime_types:rt p)
            (Treewalk.Syntax_value.type_ref_path p))
    in
    let decl_type : Typed.Record_type.t =
      { name = Prelude_path.canonical "Stag.Type.Decl.t"
      ; fields =
          [| Prelude_path.canonical "Stag.Type.Decl.params"
           ; Prelude_path.canonical "Stag.Type.Decl.kind"
          |]
      }
    in
    let te_int =
      Located.create
        ~loc:Loc.none
        (Syntax.Type_expr.Con
           (Located.create ~loc:Loc.none (Syntax.Decl_path.resolved "int"), []))
    in
    let te_str =
      Located.create
        ~loc:Loc.none
        (Syntax.Type_expr.Con
           ( Located.create ~loc:Loc.none (Syntax.Decl_path.resolved "string")
           , [] ))
    in
    let param_a =
      Located.create ~loc:Loc.none (Syntax.Type_decl.Param.Ty "a")
    in
    let reflected_cases =
      [ "none", None
      ; ( "variant"
        , Some
            { Reflected_decl.params = [ param_a ]
            ; kind =
                Variant
                  [ Syntax.Decl_name.canonical "M.A", []
                  ; Syntax.Decl_name.canonical "M.B", [ te_int; te_str ]
                  ]
            } )
      ; ( "record"
        , Some
            { Reflected_decl.params = []
            ; kind =
                Record
                  [ Syntax.Decl_name.canonical "M.x", te_int
                  ; Syntax.Decl_name.canonical "M.y", te_str
                  ]
            } )
      ; "alias", Some { Reflected_decl.params = []; kind = Alias te_int }
      ]
    in
    let reflected_results =
      List.map reflected_cases ~f:(fun (label, decl) ->
        check_pair
          label
          (Syntax_lift.reflected_decl ~state ~runtime_types:rt ~decl_type decl)
          (Treewalk.Syntax_value.reflected_decl ~decl_type decl))
    in
    let prim_cases : (string * Prim.Value.t) list =
      [ "int", Int (-123)
      ; "bool_t", Bool true
      ; "bool_f", Bool false
      ; "string", String "hello"
      ; "char", Char 'q'
      ; "unit", Unit
      ; "str_list_empty", String_list []
      ; "str_list", String_list [ "a"; "bb"; "ccc" ]
      ; "str_opt_none", String_option None
      ; "str_opt_some", String_option (Some "yes")
      ]
    in
    let prim_results =
      List.map prim_cases ~f:(fun (label, pv) ->
        check_pair
          label
          (Syntax_lift.of_prim ~state ~runtime_types:rt pv)
          (Treewalk.Syntax_value.of_prim pv))
    in
    let write_prim_ok =
      let sl_ty = list_ty Type.string in
      let sl_layout = layout_exn rt sl_ty in
      Runtime_state.with_temp_value state sl_layout ~f:(fun ~scalars ~ptrs ->
        Syntax_lift.write_prim
          ~state
          ~runtime_types:rt
          ~dst_s:scalars
          ~dst_p:ptrs
          (String_list [ "x"; "y" ]);
        let v =
          Value.of_memory
            ~state
            ~runtime_types:rt
            ~ty:sl_ty
            ~layout:sl_layout
            ~src_s:scalars
            ~src_p:ptrs
        in
        let ok =
          String.equal
            (Value.to_string_hum v)
            (Treewalk.Value.to_string_hum
               (Treewalk.Syntax_value.of_prim (String_list [ "x"; "y" ])))
        in
        Value.release v;
        ok)
    in
    let write_expr_ok =
      let expr_ty = prelude_con "Stag.Expr.t" [] in
      let expr_layout = layout_exn rt expr_ty in
      let e =
        Parser.expr ~file:"t" "(1, \"ok\")" |> Result.ok |> Option.value_exn
      in
      Runtime_state.with_temp_value state expr_layout ~f:(fun ~scalars ~ptrs ->
        Syntax_lift.write_expr
          ~state
          ~runtime_types:rt
          ~dst_s:scalars
          ~dst_p:ptrs
          e;
        let v =
          Value.of_memory
            ~state
            ~runtime_types:rt
            ~ty:expr_ty
            ~layout:expr_layout
            ~src_s:scalars
            ~src_p:ptrs
        in
        let decoded = Value.to_syntax Expr v ~loc:Loc.none |> Or_error.ok_exn in
        let expected =
          Treewalk.Syntax_value.Expr.to_value e
          |> Treewalk.Syntax_value.Expr.of_value ~loc:Loc.none
          |> Or_error.ok_exn
        in
        Value.release v;
        Sexp.equal
          (Syntax.Expr.sexp_of_t decoded)
          (Syntax.Expr.sexp_of_t expected))
    in
    let inv = Runtime_state.check_invariants state in
    print_s
      [%message
        ""
          (trp_results : (string * string) list)
          (reflected_results : (string * string) list)
          (prim_results : (string * string) list)
          (write_prim_ok : bool)
          (write_expr_ok : bool)
          (inv : unit Or_error.t)]);
  [%expect
    {|
    ((trp_results
      ((prelude
        "Stag.Type_ref.Path.Prelude (Cons (Box.make (\"Stag\", Cons (Box.make (\"Expr\", Cons (Box.make (\"t\", Nil)))))))")
       (program
        "Stag.Type_ref.Path.Program (Cons (Box.make (\"M\", Cons (Box.make (\"t\", Nil)))))")))
     (reflected_results
      ((none None)
       (variant
        "Some {Stag.Type.Decl.params = Cons (Box.make (Stag.Type_decl.Param.Ty \"a\", Nil)); kind = Stag.Type.Kind.Variant (Cons (Box.make ((<constructor M.A>, Nil), Cons (Box.make ((<constructor M.B>, Cons (Box.make (Stag.Type_expr.Con (Stag.Path.Ref <type int>, Nil), Cons (Box.make (Stag.Type_expr.Con (Stag.Path.Ref <type string>, Nil), Nil))))), Nil)))))}")
       (record
        "Some {Stag.Type.Decl.params = Nil; kind = Stag.Type.Kind.Record (Cons (Box.make ((<field M.x>, Stag.Type_expr.Con (Stag.Path.Ref <type int>, Nil)), Cons (Box.make ((<field M.y>, Stag.Type_expr.Con (Stag.Path.Ref <type string>, Nil)), Nil)))))}")
       (alias
        "Some {Stag.Type.Decl.params = Nil; kind = Stag.Type.Kind.Alias (Stag.Type_expr.Con (Stag.Path.Ref <type int>, Nil))}")))
     (prim_results
      ((int -123) (bool_t true) (bool_f false) (string "\"hello\"") (char 'q')
       (unit "()") (str_list_empty Nil)
       (str_list
        "Cons (Box.make (\"a\", Cons (Box.make (\"bb\", Cons (Box.make (\"ccc\", Nil))))))")
       (str_opt_none None) (str_opt_some "Some \"yes\"")))
     (write_prim_ok true) (write_expr_ok true) (inv (Ok ())))
    |}]
;;

let%expect_test "Syntax_lift: mid-lift GC stress test and Value.to_syntax \
                 malformed errors"
  =
  let rt = force prelude_runtime_types in
  (* Very aggressive GC threshold so collections fire repeatedly mid-lift! *)
  let gc_config : Rt.Gc_config.t = { space_overhead = 1; min_words = 16 } in
  with_state ~gc_config (fun state ->
    let big_src =
      String.concat
        ~sep:"\n"
        (List.init 15 ~f:(fun i ->
           sprintf
             {|
let fn_%d (x : int) (y : string) : (int * string) =
  match (x, y) with
  | (0, "zero") -> (0, "done")
  | (n, s) ->
    let loop (k : int) =
      match k with
      | 0 -> (n, s)
      | _ -> loop (Int.sub k 1)
    in
    loop n
|}
             i))
    in
    let parsed =
      Parser.program ~file:"stress.stag" big_src
      |> Result.ok
      |> Option.value_exn
    in
    let expected =
      Treewalk.Syntax_value.Program.to_value parsed
      |> Treewalk.Syntax_value.Program.of_value ~loc:Loc.none
      |> Or_error.ok_exn
      |> Syntax.Program.sexp_of_t
    in
    let before_gcs = Rt.gc_collections (Runtime_state.rt state) in
    let lifted = Syntax_lift.program ~state ~runtime_types:rt parsed in
    let after_gcs = Rt.gc_collections (Runtime_state.rt state) in
    let inv_after_lift = Runtime_state.check_invariants state in
    let decoded =
      Value.to_syntax Program lifted ~loc:Loc.none |> Or_error.ok_exn
    in
    let exact_match = Sexp.equal expected (Syntax.Program.sexp_of_t decoded) in
    Value.release lifted;
    let stats_after_release = Runtime_state.collect state in
    let inv_after_release = Runtime_state.check_invariants state in
    let bad_type_val =
      make_value state rt Type.int ~init:(fun ~layout:_ ~dst_s ~dst_p:_ ->
        write_int dst_s 42)
    in
    let err_wrong_type = Value.to_syntax Expr bad_type_val ~loc:Loc.none in
    Value.release bad_type_val;
    let bad_ident_expr : Syntax.Expr.t =
      Located.create
        ~loc:Loc.none
        (Syntax.Expr.Var
           (Path (Syntax.Path.of_list_exn [ "NotLower" ]), Syntax.Annot.none))
    in
    let bad_ident_val =
      Syntax_lift.expr ~state ~runtime_types:rt bad_ident_expr
    in
    let err_bad_ident = Value.to_syntax Expr bad_ident_val ~loc:Loc.none in
    Value.release bad_ident_val;
    print_s
      [%message
        ""
          ~gcs_triggered_mid_lift:(after_gcs - before_gcs > 0 : bool)
          (inv_after_lift : unit Or_error.t)
          (exact_match : bool)
          ~all_reclaimed:(stats_after_release.marked_blocks = 0 : bool)
          (inv_after_release : unit Or_error.t)
          (err_wrong_type : Syntax.Expr.t Or_error.t)
          (err_bad_ident : Syntax.Expr.t Or_error.t)]);
  [%expect
    {|
    ((gcs_triggered_mid_lift true) (inv_after_lift (Ok ())) (exact_match true)
     (all_reclaimed true) (inv_after_release (Ok ()))
     (err_wrong_type (Error "Malformed syntax: expected Stag.Expr.t, got 42"))
     (err_bad_ident
      (Error
       "Malformed syntax: expected a path, optionally from the root ([.M.x]), of capitalized identifiers ending in a lowercase identifier, got \"NotLower\", within Stag.Expr.Var argument 0 > Stag.Path.Name")))
    |}]
;;

let%expect_test "Array_mem: 64-bit signed bounds reject values that truncate \
                 to small ints"
  =
  let module Array_mem = Stag_runtime_eval.Array_mem in
  with_state (fun state ->
    let elem_layout =
      shape_layout_exn (Scalar { scalar = I64; valid = None })
    in
    let unit_layout =
      shape_layout_exn (Struct { repr = Default; fields = [] })
    in
    let ptr_layout = shape_layout_exn Ptr in
    let min_i64 = Int64.min_value in
    let min_i64_plus_1 = Int64.(min_value + 1L) in
    let max_i64 = Int64.max_value in
    let bit_62 = Int64.shift_left 1L 62 in
    Runtime_state.with_temp_value
      state
      ptr_layout
      ~f:(fun ~scalars:_ ~ptrs:arr_p ->
        Runtime_state.with_temp_value
          state
          elem_layout
          ~f:(fun ~scalars:val_s ~ptrs:val_p ->
            Memory.store_64 val_s (Int64_u.of_int 42);
            let make_ok =
              Array_mem.make
                state
                ~placement:Heap
                ~elem_layout
                ~len:(Int64_u.of_int 3)
                ~val_s
                ~val_p
                ~dst_p:arr_p
            in
            let get_min =
              Array_mem.get
                ~elem_layout
                ~arr_p
                ~idx:(Int64_u.of_int64 min_i64)
                ~dst_s:val_s
                ~dst_p:val_p
            in
            let get_min1 =
              Array_mem.get
                ~elem_layout
                ~arr_p
                ~idx:(Int64_u.of_int64 min_i64_plus_1)
                ~dst_s:val_s
                ~dst_p:val_p
            in
            let get_max =
              Array_mem.get
                ~elem_layout
                ~arr_p
                ~idx:(Int64_u.of_int64 max_i64)
                ~dst_s:val_s
                ~dst_p:val_p
            in
            let get_bit62 =
              Array_mem.get
                ~elem_layout
                ~arr_p
                ~idx:(Int64_u.of_int64 bit_62)
                ~dst_s:val_s
                ~dst_p:val_p
            in
            let set_min =
              Array_mem.set
                ~elem_layout
                ~arr_p
                ~idx:(Int64_u.of_int64 min_i64)
                ~val_s
                ~val_p
            in
            let set_min1 =
              Array_mem.set
                ~elem_layout
                ~arr_p
                ~idx:(Int64_u.of_int64 min_i64_plus_1)
                ~val_s
                ~val_p
            in
            let make_min =
              Array_mem.make
                state
                ~placement:Heap
                ~elem_layout
                ~len:(Int64_u.of_int64 min_i64)
                ~val_s
                ~val_p
                ~dst_p:arr_p
            in
            let make_min1 =
              Array_mem.make
                state
                ~placement:Heap
                ~elem_layout
                ~len:(Int64_u.of_int64 min_i64_plus_1)
                ~val_s
                ~val_p
                ~dst_p:arr_p
            in
            let make_max =
              Array_mem.make
                state
                ~placement:Heap
                ~elem_layout
                ~len:(Int64_u.of_int64 max_i64)
                ~val_s
                ~val_p
                ~dst_p:arr_p
            in
            let make_unit_min =
              Array_mem.make
                state
                ~placement:Heap
                ~elem_layout:unit_layout
                ~len:(Int64_u.of_int64 min_i64)
                ~val_s
                ~val_p
                ~dst_p:arr_p
            in
            let make_unit_max =
              Array_mem.make
                state
                ~placement:Heap
                ~elem_layout:unit_layout
                ~len:(Int64_u.of_int64 max_i64)
                ~val_s
                ~val_p
                ~dst_p:arr_p
            in
            let inv = Runtime_state.check_invariants state in
            print_s
              [%message
                ""
                  (make_ok : (unit, [ `Invalid_length ]) Result.t)
                  (get_min : bool)
                  (get_min1 : bool)
                  (get_max : bool)
                  (get_bit62 : bool)
                  (set_min : bool)
                  (set_min1 : bool)
                  (make_min : (unit, [ `Invalid_length ]) Result.t)
                  (make_min1 : (unit, [ `Invalid_length ]) Result.t)
                  (make_max : (unit, [ `Invalid_length ]) Result.t)
                  (make_unit_min : (unit, [ `Invalid_length ]) Result.t)
                  (make_unit_max : (unit, [ `Invalid_length ]) Result.t)
                  (inv : unit Or_error.t)])));
  [%expect
    {|
    ((make_ok (Ok ())) (get_min false) (get_min1 false) (get_max false)
     (get_bit62 false) (set_min false) (set_min1 false)
     (make_min (Error Invalid_length)) (make_min1 (Error Invalid_length))
     (make_max (Error Invalid_length)) (make_unit_min (Error Invalid_length))
     (make_unit_max (Error Invalid_length)) (inv (Ok ())))
    |}]
;;
