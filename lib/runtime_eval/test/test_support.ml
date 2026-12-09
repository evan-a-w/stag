open! Import
module Addr = Memory.Addr

let test_loc = Loc.none

let with_state ?gc_config f =
  let state = Runtime_state.create ?gc_config () in
  Exn.protect
    ~f:(fun () -> f state)
    ~finally:(fun () -> Runtime_state.destroy state)
;;

let make_prelude_rt () =
  let module Capture = struct
    module Value = Treewalk.Value

    type t =
      { inner : Treewalk.t
      ; rt : Runtime_types.t
      }

    let type_id : t Type_equal.Id.t =
      Type_equal.Id.create ~name:"Capture_rt" sexp_of_opaque
    ;;

    let create ~stamps () =
      { inner = Treewalk.create ~stamps ()
      ; rt = Runtime_types.create Runtime_types.Resolver.empty
      }
    ;;

    let set_output t = Treewalk.set_output t.inner
    let set_argv t = Treewalk.set_argv t.inner
    let with_output t = Treewalk.with_output t.inner
    let set_limits t = Treewalk.set_limits t.inner
    let set_check_code t = Treewalk.set_check_code t.inner
    let set_viewpoint_seal t = Treewalk.set_viewpoint_seal t.inner
    let set_fresh_type_id t = Treewalk.set_fresh_type_id t.inner
    let add_ident_info t = Treewalk.add_ident_info t.inner

    let add_type_decl t ~name ~decl =
      Runtime_types.add_decl t.rt ~name ~decl;
      Treewalk.add_type_decl t.inner ~name ~decl
    ;;

    let add_scc t = Treewalk.add_scc t.inner
    let splice t = Treewalk.splice t.inner
    let run t = Treewalk.run t.inner
    let global_info t = Treewalk.global_info t.inner
    let run_expect_test t = Treewalk.run_expect_test t.inner
    let eval_expr ?bindings t = Treewalk.eval_expr ?bindings t.inner
    let eval_toplevel t = Treewalk.eval_toplevel t.inner
    let find t = Treewalk.find t.inner
  end
  in
  let program =
    Parser.program
      ~file:"empty.stag"
      "let _refs (_ : list[int]) (_ : option[int]) = ()"
    |> Result.ok
    |> Option.value_exn
  in
  let driver =
    Driver.check ~interpreter:(module Capture : Interpreter_intf.S) program
    |> Result.ok
    |> Option.value_exn
  in
  (Interpreter.state (Driver.interpreter driver) Capture.type_id
   |> Option.value_exn)
    .rt
;;

let%expect_test "Budget: fuel, max_depth, time_limit, unlimited fast path, and \
                 set_limits"
  =
  let b = Budget.create Limits.unlimited in
  for _ = 1 to 10_000 do
    Or_error.ok_exn (Budget.tail_step b ~loc:test_loc)
  done;
  Or_error.ok_exn (Budget.enter b ~loc:test_loc);
  print_s [%message "unlimited_depth" ~depth:(Budget.depth b : int)];
  Budget.exit b;
  Budget.set_limits b { Limits.unlimited with fuel = Some 3 };
  let fuel_results =
    Array.init 4 ~f:(fun _ ->
      match Budget.tail_step b ~loc:test_loc with
      | Ok () -> "Ok"
      | Error err ->
        (match Runtime_error.of_error err with
         | Some re -> Runtime_error.message re
         | None -> Error.to_string_hum err))
    |> Array.to_list
  in
  print_s [%message (fuel_results : string list)];
  Budget.set_limits b { Limits.unlimited with max_depth = Some 2 };
  let depth_results =
    let r1 = Budget.enter b ~loc:test_loc in
    let r2 = Budget.enter b ~loc:test_loc in
    let r_tail = Budget.tail_step b ~loc:test_loc in
    let r3 = Budget.enter b ~loc:test_loc in
    [ r1; r2; r_tail; r3 ]
    |> List.map ~f:(function
      | Ok () -> "Ok"
      | Error err ->
        (match Runtime_error.of_error err with
         | Some re -> Runtime_error.message re
         | None -> Error.to_string_hum err))
  in
  print_s [%message (depth_results : string list) ~depth:(Budget.depth b : int)];
  (try
     Budget.protect_depth b ~f:(fun () ->
       Budget.set_limits b Limits.unlimited;
       Or_error.ok_exn (Budget.enter b ~loc:test_loc);
       Or_error.ok_exn (Budget.enter b ~loc:test_loc);
       failwith "boom")
   with
   | Failure _ -> ());
  print_s [%message "after_protect_depth" ~depth:(Budget.depth b : int)];
  Budget.set_limits
    b
    { Limits.unlimited with time_limit = Some (Time_ns.Span.of_int_ns 0) };
  let rec spin n =
    match Budget.tail_step b ~loc:test_loc with
    | Ok () -> if n > 100_000 then "did not expire" else spin (n + 1)
    | Error err ->
      (match Runtime_error.of_error err with
       | Some re -> Runtime_error.message re
       | None -> Error.to_string_hum err)
  in
  print_s [%message "time_limit" ~msg:(spin 0 : string)];
  [%expect
    {|
    (unlimited_depth (depth 1))
    (fuel_results (Ok Ok Ok "Out of fuel: evaluation took more than 3 steps"))
    ((depth_results
      (Ok Ok "Stack depth exceeded: evaluation nested more than 2 steps deep"
       "Stack depth exceeded: evaluation nested more than 2 steps deep"))
     (depth 2))
    (after_protect_depth (depth 2))
    (time_limit (msg "Time limit exceeded: evaluation took more than 0ns"))
    |}]
;;

let%expect_test "Runtime_error, Runtime_state idempotence, immortal closures, \
                 and region formatting"
  =
  let rt = make_prelude_rt () in
  with_state (fun state ->
    (* Immortal closure block *)
    let fn_id = Compiled.Fn_id.of_int 42 in
    let closure = Runtime_state.alloc_immortal_closure_block state ~fn_id in
    let tag = Runtime_objects.closure_tag closure in
    let hdr = Header.load closure in
    ignore (Runtime_state.collect state : Rt.Gc_stats.t);
    let inv = Runtime_state.check_invariants state in
    print_s
      [%message
        "immortal_closure"
          (tag : int)
          ~color:(Header.color hdr : Header.Color.t)
          ~after_gc_tag:(Runtime_objects.closure_tag closure : int)
          (inv : unit Or_error.t)];
    (* Region-allocated value formatted with to_string_for_message_mem *)
    let box_int_ty = Type.TCon (Type.box_name, [ ATy Type.int ]) in
    let int_layout =
      Runtime_types.layout rt Type.int |> Result.ok |> Option.value_exn
    in
    let box_layout =
      Runtime_types.layout rt box_int_ty |> Result.ok |> Option.value_exn
    in
    let mark = Rt.region_enter (Runtime_state.rt state) in
    let region_block = Runtime_state.alloc_region_block state int_layout in
    Memory.store_64 region_block (Int64_u.of_int 12345);
    let msg_str =
      Runtime_state.with_temp_value state box_layout ~f:(fun ~scalars ~ptrs ->
        Memory.store_addr ptrs region_block;
        Value.to_string_for_message_mem
          ~state
          ~runtime_types:rt
          ~ty:box_int_ty
          ~layout:box_layout
          ~src_s:scalars
          ~src_p:ptrs)
    in
    Rt.region_exit (Runtime_state.rt state) mark;
    print_s [%message "region_formatted" (msg_str : string)];
    (* Runtime_error wrapping a Value.t exception *)
    let exn_val =
      Runtime_state.with_temp_value
        state
        Slot.ptr_layout
        ~f:(fun ~scalars ~ptrs ->
          Prim_eval.store_prim_exn ~state ~dst_p:ptrs (Failure "kaboom");
          Value.of_memory
            ~state
            ~runtime_types:rt
            ~ty:Type.exn
            ~layout:Slot.ptr_layout
            ~src_s:scalars
            ~src_p:ptrs)
    in
    let re = Runtime_error.raise_exn ~loc:test_loc exn_val in
    let err = Runtime_error.to_error re in
    let extracted =
      Runtime_error.raised err |> Option.map ~f:Value.to_string_for_message
    in
    print_s
      [%message
        "runtime_error"
          ~msg:(Runtime_error.message re : string)
          (extracted : string option)];
    Value.release exn_val;
    (* Idempotent destroy + deferred unregister after destroy *)
    let root_id = Runtime_state.register_root state [| closure |] in
    Runtime_state.destroy state;
    Runtime_state.destroy state;
    Runtime_state.defer_unregister_root state root_id;
    print_s [%message "destroy_idempotent_ok"]);
  [%expect
    {|
    (immortal_closure (tag 42) (color Immortal) (after_gc_tag 42) (inv (Ok ())))
    (region_formatted (msg_str "Box.make 12345"))
    (runtime_error (msg "Uncaught exception Failure \"kaboom\"")
     (extracted ("Failure \"kaboom\"")))
    destroy_idempotent_ok
    |}]
;;

let%expect_test "C_call: slots, snapshots, policy, missing symbol, ranges, \
                 NUL, and 64-bit overflow"
  =
  with_state (fun state ->
    let c = C_call.create () in
    let call_int_to_int
      ~symbol
      ~arg_kind
      ~res_kind
      ?(is_compile_time = false)
      ?(at_compile_time = Compile_time_c_calls.Policy.Allowed)
      n
      =
      let sig_ : C_signature.t = { args = [ arg_kind ]; result = res_kind } in
      let int_layout =
        Layout.of_shape (Scalar { scalar = I64; valid = None })
        |> Or_error.ok_exn
      in
      let b = Frame_layout.Builder.create () in
      let s0 = Frame_layout.Builder.alloc b int_layout in
      let dst = Frame_layout.Builder.alloc b int_layout in
      let frame = Frame_layout.Builder.finalize b in
      let mark = Scalar_stack.enter (Runtime_state.scalar_stack state) in
      Exn.protect
        ~finally:(fun () ->
          Scalar_stack.exit (Runtime_state.scalar_stack state) mark)
        ~f:(fun () ->
          let fs =
            Scalar_stack.alloc
              (Runtime_state.scalar_stack state)
              frame.scalar_bytes
          in
          Memory.store_64 (Addr.add fs s0.scalar_offset) (Int64_u.of_int64 n);
          match
            C_call.call_slots
              c
              ~symbol
              ~signature:sig_
              ~at_compile_time
              ~is_compile_time
              ~frame_s:fs
              ~frame_p:(Addr.null ())
              ~arg_slots:[| s0 |]
              ~dst_s:(Addr.add fs dst.scalar_offset)
              ~dst_p:(Addr.null ())
          with
          | Ok () ->
            Ok
              (Int64_u.to_int64
                 (Memory.load_64 (Addr.add fs dst.scalar_offset)))
          | Error err -> Error err)
    in
    let call_str_to_int ~symbol ~res_kind s =
      let sig_ : C_signature.t = { args = [ String ]; result = res_kind } in
      let int_layout =
        Layout.of_shape (Scalar { scalar = I64; valid = None })
        |> Or_error.ok_exn
      in
      let b = Frame_layout.Builder.create () in
      let s0 = Frame_layout.Builder.alloc b Slot.ptr_layout in
      let dst = Frame_layout.Builder.alloc b int_layout in
      let frame = Frame_layout.Builder.finalize b in
      let mark = Scalar_stack.enter (Runtime_state.scalar_stack state) in
      let fp = Rt.shadow_push (Runtime_state.rt state) ~slots:frame.ptr_words in
      Exn.protect
        ~finally:(fun () ->
          Rt.shadow_pop_frame (Runtime_state.rt state);
          Scalar_stack.exit (Runtime_state.scalar_stack state) mark)
        ~f:(fun () ->
          let fs =
            Scalar_stack.alloc
              (Runtime_state.scalar_stack state)
              frame.scalar_bytes
          in
          Memory.store_addr
            (Addr.add fp (s0.ptr_index * 8))
            (Runtime_state.alloc_string state s);
          match
            C_call.call_slots
              c
              ~symbol
              ~signature:sig_
              ~at_compile_time:Allowed
              ~is_compile_time:false
              ~frame_s:fs
              ~frame_p:fp
              ~arg_slots:[| s0 |]
              ~dst_s:(Addr.add fs dst.scalar_offset)
              ~dst_p:(Addr.null ())
          with
          | Ok () ->
            Ok
              (Int64_u.to_int64
                 (Memory.load_64 (Addr.add fs dst.scalar_offset)))
          | Error err -> Error err)
    in
    let abs_ok =
      call_int_to_int
        ~symbol:"abs"
        ~arg_kind:(C_int Int)
        ~res_kind:(C_int Int)
        (-42L)
    in
    let abs_hi =
      call_int_to_int
        ~symbol:"abs"
        ~arg_kind:(C_int Int)
        ~res_kind:(C_int Int)
        2147483648L
    in
    let abs_u8_neg =
      call_int_to_int
        ~symbol:"abs"
        ~arg_kind:(C_int Uint8)
        ~res_kind:(C_int Int)
        (-1L)
    in
    let denied =
      call_int_to_int
        ~symbol:"abs"
        ~arg_kind:(C_int Int)
        ~res_kind:(C_int Int)
        ~is_compile_time:true
        ~at_compile_time:
          (Denied
             { external_ =
                 Canonical_name.create
                   (Module_path.of_names Program [ "Foo" ])
                   "abs"
             ; library = Some "foo"
             })
        (-1L)
    in
    let missing =
      call_int_to_int
        ~symbol:"stag_no_such_symbol_xyz"
        ~arg_kind:(C_int Int)
        ~res_kind:(C_int Int)
        0L
    in
    let strlen_ok =
      call_str_to_int ~symbol:"strlen" ~res_kind:(C_int Size_t) "hello"
    in
    let strlen_nul =
      call_str_to_int ~symbol:"strlen" ~res_kind:(C_int Size_t) "a\000b"
    in
    let strlen_long_nul =
      call_str_to_int
        ~symbol:"strlen"
        ~res_kind:(C_int Size_t)
        "a string longer than is shown in full\000tail"
    in
    let atoll_big =
      call_str_to_int ~symbol:"atoll" ~res_kind:Int "4611686018427387904"
    in
    let atoll_max =
      call_str_to_int ~symbol:"atoll" ~res_kind:Int "9223372036854775807"
    in
    let atoll_min =
      call_str_to_int ~symbol:"atoll" ~res_kind:Int "-9223372036854775808"
    in
    let labs_64 =
      call_int_to_int
        ~symbol:"labs"
        ~arg_kind:Int
        ~res_kind:Int
        (-9223372036854775807L)
    in
    let uint64_overflow =
      let sig_ : C_signature.t =
        { args = [ String; Raw_ptr; C_int Int ]; result = C_int Uint64 }
      in
      let int_layout =
        Layout.of_shape (Scalar { scalar = I64; valid = None })
        |> Or_error.ok_exn
      in
      let b = Frame_layout.Builder.create () in
      let s0 = Frame_layout.Builder.alloc b Slot.ptr_layout in
      let s1 = Frame_layout.Builder.alloc b int_layout in
      let s2 = Frame_layout.Builder.alloc b int_layout in
      let dst = Frame_layout.Builder.alloc b int_layout in
      let frame = Frame_layout.Builder.finalize b in
      let mark = Scalar_stack.enter (Runtime_state.scalar_stack state) in
      let fp = Rt.shadow_push (Runtime_state.rt state) ~slots:frame.ptr_words in
      Exn.protect
        ~finally:(fun () ->
          Rt.shadow_pop_frame (Runtime_state.rt state);
          Scalar_stack.exit (Runtime_state.scalar_stack state) mark)
        ~f:(fun () ->
          let fs =
            Scalar_stack.alloc
              (Runtime_state.scalar_stack state)
              frame.scalar_bytes
          in
          Memory.store_addr
            (Addr.add fp (s0.ptr_index * 8))
            (Runtime_state.alloc_string state "9223372036854775808");
          Memory.store_64 (Addr.add fs s1.scalar_offset) #0L;
          Memory.store_64 (Addr.add fs s2.scalar_offset) #10L;
          match
            C_call.call_slots
              c
              ~symbol:"strtoull"
              ~signature:sig_
              ~at_compile_time:Allowed
              ~is_compile_time:false
              ~frame_s:fs
              ~frame_p:fp
              ~arg_slots:[| s0; s1; s2 |]
              ~dst_s:(Addr.add fs dst.scalar_offset)
              ~dst_p:(Addr.null ())
          with
          | Ok () ->
            Ok
              (Int64_u.to_int64
                 (Memory.load_64 (Addr.add fs dst.scalar_offset)))
          | Error err -> Error err)
    in
    (* Curried call_snapshots with strcmp("abc", "abd") *)
    let strcmp_snap =
      let sig_ : C_signature.t =
        { args = [ String; String ]; result = C_int Int }
      in
      let int_layout =
        Layout.of_shape (Scalar { scalar = I64; valid = None })
        |> Or_error.ok_exn
      in
      let fp = Rt.shadow_push (Runtime_state.rt state) ~slots:2 in
      Exn.protect
        ~finally:(fun () -> Rt.shadow_pop_frame (Runtime_state.rt state))
        ~f:(fun () ->
          Memory.store_addr fp (Runtime_state.alloc_string state "abc");
          Memory.store_addr
            (Addr.add fp 8)
            (Runtime_state.alloc_string state "abd");
          let snap0 =
            Runtime_objects.Value_snapshot.of_memory
              ~ty:Type.string
              ~layout:Slot.ptr_layout
              ~src_s:(Addr.null ())
              ~src_p:fp
          in
          Runtime_state.with_temp_value
            state
            int_layout
            ~f:(fun ~scalars ~ptrs ->
              match
                C_call.call_snapshots
                  c
                  ~symbol:"strcmp"
                  ~signature:sig_
                  ~at_compile_time:Allowed
                  ~is_compile_time:false
                  ~applied:[ snap0 ]
                  ~last_s:(Addr.null ())
                  ~last_p:(Addr.add fp 8)
                  ~dst_s:scalars
                  ~dst_p:ptrs
              with
              | Ok () ->
                let n = Int64_u.to_int (Memory.load_64 scalars) in
                Ok (Int.sign n)
              | Error err -> Error err))
    in
    print_s
      [%message
        (abs_ok : (int64, C_call.Call_error.t) Result.t)
          (abs_hi : (int64, C_call.Call_error.t) Result.t)
          (abs_u8_neg : (int64, C_call.Call_error.t) Result.t)
          (denied : (int64, C_call.Call_error.t) Result.t)
          (missing : (int64, C_call.Call_error.t) Result.t)
          (strlen_ok : (int64, C_call.Call_error.t) Result.t)
          (strlen_nul : (int64, C_call.Call_error.t) Result.t)
          (strlen_long_nul : (int64, C_call.Call_error.t) Result.t)
          (atoll_big : (int64, C_call.Call_error.t) Result.t)
          (atoll_max : (int64, C_call.Call_error.t) Result.t)
          (atoll_min : (int64, C_call.Call_error.t) Result.t)
          (labs_64 : (int64, C_call.Call_error.t) Result.t)
          (uint64_overflow : (int64, C_call.Call_error.t) Result.t)
          (strcmp_snap : (Sign.t, C_call.Call_error.t) Result.t)]);
  [%expect
    {|
    ((abs_ok (Ok 42))
     (abs_hi
      (Error (Failure "The external abs: argument 1 is out of range of C.int")))
     (abs_u8_neg
      (Error (Failure "The external abs: argument 1 is out of range of C.uint8")))
     (denied
      (Error
       (Runtime_error
        "The external Foo.abs can't be called at compile time: its library foo doesn't allow C calls at compile time (add (compile_time_c_calls) to its stanza)")))
     (missing
      (Error
       (Runtime_error
        "The external stag_no_such_symbol_xyz could not be called: there is no such C symbol")))
     (strlen_ok (Ok 5))
     (strlen_nul
      (Error (Failure "The external strlen: argument 1 contains a NUL byte")))
     (strlen_long_nul
      (Error (Failure "The external strlen: argument 1 contains a NUL byte")))
     (atoll_big (Ok 4611686018427387904)) (atoll_max (Ok 9223372036854775807))
     (atoll_min (Ok -9223372036854775808)) (labs_64 (Ok 9223372036854775807))
     (uint64_overflow
      (Error
       (Failure
        "The external strtoull: returned value out of signed 64-bit int range")))
     (strcmp_snap (Ok Neg)))
    |}]
;;

let%expect_test "Prim_eval: all 21 fast-path Prim_ops, store_prim_exn GC \
                 safety, slots and snapshots"
  =
  let rt = make_prelude_rt () in
  let gc_config = { Rt.Gc_config.space_overhead = 1; min_words = 1 } in
  with_state ~gc_config (fun state ->
    let int_layout =
      Layout.of_shape (Scalar { scalar = I64; valid = None }) |> Or_error.ok_exn
    in
    let byte_layout =
      Layout.of_shape (Scalar { scalar = I8; valid = None }) |> Or_error.ok_exn
    in
    (* Test store_prim_exn for all 4 prelude exceptions + Value formatting after
       GC *)
    let formatted_exns =
      List.map
        [ Prim.Exception.Division_by_zero
        ; Invalid_argument "bad arg"
        ; Failure "boom"
        ; Sys_error "enoent"
        ]
        ~f:(fun exn ->
          Runtime_state.with_temp_value
            state
            Slot.ptr_layout
            ~f:(fun ~scalars ~ptrs ->
              Prim_eval.store_prim_exn ~state ~dst_p:ptrs exn;
              ignore (Runtime_state.collect state : Rt.Gc_stats.t);
              Value.to_string_for_message_mem
                ~state
                ~runtime_types:rt
                ~ty:Type.exn
                ~layout:Slot.ptr_layout
                ~src_s:scalars
                ~src_p:ptrs))
    in
    print_s [%message (formatted_exns : string list)];
    (* Fast-path Prim_ops *)
    let run_int_binop op a b =
      let bld = Frame_layout.Builder.create () in
      let s0 = Frame_layout.Builder.alloc bld int_layout in
      let s1 = Frame_layout.Builder.alloc bld int_layout in
      let dst = Frame_layout.Builder.alloc bld int_layout in
      let frame = Frame_layout.Builder.finalize bld in
      let mark = Scalar_stack.enter (Runtime_state.scalar_stack state) in
      Exn.protect
        ~finally:(fun () ->
          Scalar_stack.exit (Runtime_state.scalar_stack state) mark)
        ~f:(fun () ->
          let fs =
            Scalar_stack.alloc
              (Runtime_state.scalar_stack state)
              frame.scalar_bytes
          in
          Memory.store_64 (Addr.add fs s0.scalar_offset) (Int64_u.of_int a);
          Memory.store_64 (Addr.add fs s1.scalar_offset) (Int64_u.of_int b);
          let raised = ref None in
          Prim_eval.eval_prim_op
            op
            ~frame_s:fs
            ~frame_p:(Addr.null ())
            ~arg_slots:[| s0; s1 |]
            ~dst_s:(Addr.add fs dst.scalar_offset)
            ~dst_p:(Addr.null ())
            ~raise_prim_exn:(fun e -> raised := Some e);
          match !raised with
          | Some e -> Error e
          | None ->
            Ok (Int64_u.to_int (Memory.load_64 (Addr.add fs dst.scalar_offset))))
    in
    let run_str_op op s1 s2 =
      let bld = Frame_layout.Builder.create () in
      let p0 = Frame_layout.Builder.alloc bld Slot.ptr_layout in
      let p1 = Frame_layout.Builder.alloc bld Slot.ptr_layout in
      let dst = Frame_layout.Builder.alloc bld int_layout in
      let frame = Frame_layout.Builder.finalize bld in
      let mark = Scalar_stack.enter (Runtime_state.scalar_stack state) in
      let fp = Rt.shadow_push (Runtime_state.rt state) ~slots:frame.ptr_words in
      Exn.protect
        ~finally:(fun () ->
          Rt.shadow_pop_frame (Runtime_state.rt state);
          Scalar_stack.exit (Runtime_state.scalar_stack state) mark)
        ~f:(fun () ->
          let fs =
            Scalar_stack.alloc
              (Runtime_state.scalar_stack state)
              frame.scalar_bytes
          in
          Memory.store_addr
            (Addr.add fp (p0.ptr_index * 8))
            (Runtime_state.alloc_string state s1);
          Memory.store_addr
            (Addr.add fp (p1.ptr_index * 8))
            (Runtime_state.alloc_string state s2);
          Prim_eval.eval_prim_op
            op
            ~frame_s:fs
            ~frame_p:fp
            ~arg_slots:[| p0; p1 |]
            ~dst_s:(Addr.add fs dst.scalar_offset)
            ~dst_p:(Addr.null ())
            ~raise_prim_exn:(fun e ->
              raise_s [%message "unexpected" (e : Prim.Exception.t)]);
          match op with
          | String_equal ->
            `Bool
              (Layout_mem.load_scalar_int I8 (Addr.add fs dst.scalar_offset)
               <> 0)
          | String_compare ->
            `Int
              (Int64_u.to_int (Memory.load_64 (Addr.add fs dst.scalar_offset)))
          | _ -> assert false)
    in
    let run_char_of_code n =
      let bld = Frame_layout.Builder.create () in
      let s0 = Frame_layout.Builder.alloc bld int_layout in
      let dst = Frame_layout.Builder.alloc bld byte_layout in
      let frame = Frame_layout.Builder.finalize bld in
      let mark = Scalar_stack.enter (Runtime_state.scalar_stack state) in
      Exn.protect
        ~finally:(fun () ->
          Scalar_stack.exit (Runtime_state.scalar_stack state) mark)
        ~f:(fun () ->
          let fs =
            Scalar_stack.alloc
              (Runtime_state.scalar_stack state)
              frame.scalar_bytes
          in
          Memory.store_64 (Addr.add fs s0.scalar_offset) (Int64_u.of_int n);
          let raised = ref None in
          Prim_eval.eval_prim_op
            Char_of_code
            ~frame_s:fs
            ~frame_p:(Addr.null ())
            ~arg_slots:[| s0 |]
            ~dst_s:(Addr.add fs dst.scalar_offset)
            ~dst_p:(Addr.null ())
            ~raise_prim_exn:(fun e -> raised := Some e);
          match !raised with
          | Some e -> Error e
          | None ->
            Ok (Layout_mem.load_scalar_int I8 (Addr.add fs dst.scalar_offset)))
    in
    let run_string_get s i =
      let bld = Frame_layout.Builder.create () in
      let p0 = Frame_layout.Builder.alloc bld Slot.ptr_layout in
      let s1 = Frame_layout.Builder.alloc bld int_layout in
      let dst = Frame_layout.Builder.alloc bld byte_layout in
      let frame = Frame_layout.Builder.finalize bld in
      let mark = Scalar_stack.enter (Runtime_state.scalar_stack state) in
      let fp = Rt.shadow_push (Runtime_state.rt state) ~slots:frame.ptr_words in
      Exn.protect
        ~finally:(fun () ->
          Rt.shadow_pop_frame (Runtime_state.rt state);
          Scalar_stack.exit (Runtime_state.scalar_stack state) mark)
        ~f:(fun () ->
          let fs =
            Scalar_stack.alloc
              (Runtime_state.scalar_stack state)
              frame.scalar_bytes
          in
          Memory.store_addr
            (Addr.add fp (p0.ptr_index * 8))
            (Runtime_state.alloc_string state s);
          Memory.store_64 (Addr.add fs s1.scalar_offset) (Int64_u.of_int i);
          let raised = ref None in
          Prim_eval.eval_prim_op
            String_get
            ~frame_s:fs
            ~frame_p:fp
            ~arg_slots:[| p0; s1 |]
            ~dst_s:(Addr.add fs dst.scalar_offset)
            ~dst_p:(Addr.null ())
            ~raise_prim_exn:(fun e -> raised := Some e);
          match !raised with
          | Some e -> Error e
          | None ->
            Ok
              (Char.of_int_exn
                 (Layout_mem.load_scalar_int I8 (Addr.add fs dst.scalar_offset))))
    in
    print_s
      [%message
        "fast_ops"
          ~add:(run_int_binop Int_add 10 32 : (int, Prim.Exception.t) Result.t)
          ~div_zero:
            (run_int_binop Int_div 10 0 : (int, Prim.Exception.t) Result.t)
          ~rem_zero:
            (run_int_binop Int_rem 10 0 : (int, Prim.Exception.t) Result.t)
          ~cmp_lt:
            (run_int_binop Int_compare 1 99 : (int, Prim.Exception.t) Result.t)
          ~cmp_eq:
            (run_int_binop Int_compare 5 5 : (int, Prim.Exception.t) Result.t)
          ~cmp_gt:
            (run_int_binop Int_compare 99 1 : (int, Prim.Exception.t) Result.t)
          ~str_eq_long:
            (run_str_op String_equal "0123456789abcdef" "0123456789abcdef"
             : [ `Bool of bool | `Int of int ])
          ~str_neq_tail:
            (run_str_op String_equal "0123456789abcdef" "0123456789abcdeg"
             : [ `Bool of bool | `Int of int ])
          ~str_cmp_unsigned:
            (run_str_op String_compare "\x7f" "\x80"
             : [ `Bool of bool | `Int of int ])
          ~str_cmp_prefix:
            (run_str_op String_compare "abc" "abcd"
             : [ `Bool of bool | `Int of int ])
          ~char_255:(run_char_of_code 255 : (int, Prim.Exception.t) Result.t)
          ~char_256:(run_char_of_code 256 : (int, Prim.Exception.t) Result.t)
          ~sget_ok:
            (run_string_get "hi\xff" 2 : (char, Prim.Exception.t) Result.t)
          ~sget_oob:(run_string_get "hi" 2 : (char, Prim.Exception.t) Result.t)];
    (* General eval_prim_slots & eval_prim_snapshots: String.concat + argv
       compile-time denial *)
    let concat_prim =
      Prim.find (Syntax.Path.of_list_exn [ "String"; "concat" ])
      |> Option.value_exn
    in
    let list_str_ty = Type.TCon (Prelude_name.list, [ ATy Type.string ]) in
    let list_layout =
      Runtime_types.layout rt list_str_ty |> Result.ok |> Option.value_exn
    in
    let io : Prim.Io.t = { output = ignore; argv = [ "a"; "b" ] } in
    let concat_res =
      let bld = Frame_layout.Builder.create () in
      let sep_slot = Frame_layout.Builder.alloc bld Slot.ptr_layout in
      let lst_slot = Frame_layout.Builder.alloc bld list_layout in
      let dst_slot = Frame_layout.Builder.alloc bld Slot.ptr_layout in
      let frame = Frame_layout.Builder.finalize bld in
      let mark = Scalar_stack.enter (Runtime_state.scalar_stack state) in
      let fp = Rt.shadow_push (Runtime_state.rt state) ~slots:frame.ptr_words in
      Exn.protect
        ~finally:(fun () ->
          Rt.shadow_pop_frame (Runtime_state.rt state);
          Scalar_stack.exit (Runtime_state.scalar_stack state) mark)
        ~f:(fun () ->
          let fs =
            Scalar_stack.alloc
              (Runtime_state.scalar_stack state)
              frame.scalar_bytes
          in
          Memory.store_addr
            (Addr.add fp (sep_slot.ptr_index * 8))
            (Runtime_state.alloc_string state ", ");
          Syntax_lift.write_prim
            ~state
            ~runtime_types:rt
            ~dst_s:(Addr.add fs lst_slot.scalar_offset)
            ~dst_p:(Addr.add fp (lst_slot.ptr_index * 8))
            (String_list [ "one"; "two"; "three" ]);
          Or_error.ok_exn
            (Prim_eval.eval_prim_slots
               ~state
               ~runtime_types:rt
               ~io
               ~is_compile_time:false
               ~loc:test_loc
               concat_prim
               ~frame_s:fs
               ~frame_p:fp
               ~arg_slots:[| sep_slot; lst_slot |]
               ~dst_s:(Addr.add fs dst_slot.scalar_offset)
               ~dst_p:(Addr.add fp (dst_slot.ptr_index * 8))
               ~raise_prim_exn:(fun e ->
                 raise_s [%message (e : Prim.Exception.t)]));
          let via_slots =
            Runtime_state.read_string
              (Memory.load_addr (Addr.add fp (dst_slot.ptr_index * 8)))
          in
          let sep_snap =
            Runtime_objects.Value_snapshot.of_memory
              ~ty:Type.string
              ~layout:Slot.ptr_layout
              ~src_s:(Addr.null ())
              ~src_p:(Addr.add fp (sep_slot.ptr_index * 8))
          in
          Or_error.ok_exn
            (Prim_eval.eval_prim_snapshots
               ~state
               ~runtime_types:rt
               ~io
               ~is_compile_time:false
               ~loc:test_loc
               concat_prim
               ~applied:[ sep_snap ]
               ~last_s:(Addr.add fs lst_slot.scalar_offset)
               ~last_p:(Addr.add fp (lst_slot.ptr_index * 8))
               ~dst_s:(Addr.add fs dst_slot.scalar_offset)
               ~dst_p:(Addr.add fp (dst_slot.ptr_index * 8))
               ~raise_prim_exn:(fun e ->
                 raise_s [%message (e : Prim.Exception.t)]));
          let via_snapshots =
            Runtime_state.read_string
              (Memory.load_addr (Addr.add fp (dst_slot.ptr_index * 8)))
          in
          via_slots, via_snapshots)
    in
    let argv_prim =
      Prim.find (Syntax.Path.of_list_exn [ "argv" ]) |> Option.value_exn
    in
    let argv_ct =
      Prim_eval.eval_prim_slots
        ~state
        ~runtime_types:rt
        ~io
        ~is_compile_time:true
        ~loc:test_loc
        argv_prim
        ~frame_s:(Addr.null ())
        ~frame_p:(Addr.null ())
        ~arg_slots:
          [| { Slot.scalar_offset = 0
             ; ptr_index = 0
             ; layout = Slot.unit_layout
             }
          |]
        ~dst_s:(Addr.null ())
        ~dst_p:(Addr.null ())
        ~raise_prim_exn:(fun _ -> ())
      |> Result.map_error ~f:(fun err ->
        match Runtime_error.of_error err with
        | Some re -> Runtime_error.message re
        | None -> Error.to_string_hum err)
    in
    print_s
      [%message
        (concat_res : string * string)
          (argv_ct : (unit, string) Result.t)
          ~invariants:(Runtime_state.check_invariants state : unit Or_error.t)]);
  [%expect
    {|
    (formatted_exns
     (Division_by_zero "Invalid_argument \"bad arg\"" "Failure \"boom\""
      "Sys_error \"enoent\""))
    (fast_ops (add (Ok 42)) (div_zero (Error Division_by_zero))
     (rem_zero (Error Division_by_zero)) (cmp_lt (Ok -1)) (cmp_eq (Ok 0))
     (cmp_gt (Ok 1)) (str_eq_long (Bool true)) (str_neq_tail (Bool false))
     (str_cmp_unsigned (Int -1)) (str_cmp_prefix (Int -1)) (char_255 (Ok 255))
     (char_256
      (Error (Invalid_argument "Char.of_code: invalid character code 256")))
     (sget_ok (Ok "\255"))
     (sget_oob
      (Error
       (Invalid_argument
        "String.get: index 2 out of bounds of a string of length 2"))))
    ((concat_res ("one, two, three" "one, two, three"))
     (argv_ct (Error "argv can't be called at compile time"))
     (invariants (Ok ())))
    |}]
;;

let%expect_test "Lower Part A: persistent Poly_fn capture isolation, Mut/mono \
                 dedup, level, Type.error"
  =
  let stamps = Stamp_counter.create () in
  let lower = Lower.create () in
  let x_id = Typed.Ident.fresh stamps "x" in
  let y_id = Typed.Ident.fresh stamps "y" in
  let f_orig = Typed.Ident.fresh stamps "f" in
  let f1 = Typed.Ident.fresh stamps "f" in
  let f2 = Typed.Ident.fresh stamps "f" in
  let pv_id = Typed.Ident.fresh stamps "pv" in
  let alpha = Type.TVar (Type.Var.create 10001 Generic) in
  let scheme_f =
    Type.TArrow (alpha, Type.TTuple [ Type.int; alpha ], Arrow_modes.default)
  in
  let scheme_pv = Type.TTuple [ alpha; alpha ] in
  Lower.add_ident_info
    lower
    ~ident:x_id
    ~info:{ ty = Type.int; level = 0; mode = None };
  Lower.add_ident_info
    lower
    ~ident:y_id
    ~info:{ ty = alpha; level = 0; mode = None };
  Lower.add_ident_info
    lower
    ~ident:f_orig
    ~info:{ ty = scheme_f; level = 0; mode = None };
  Lower.add_ident_info
    lower
    ~ident:f1
    ~info:{ ty = scheme_f; level = 0; mode = None };
  Lower.add_ident_info
    lower
    ~ident:f2
    ~info:{ ty = scheme_f; level = 0; mode = None };
  Lower.add_ident_info
    lower
    ~ident:pv_id
    ~info:{ ty = scheme_pv; level = 0; mode = None };
  let make_int_snap n =
    let scalars = Bytes.create 8 in
    Stdlib.Bytes.set_int64_le scalars 0 (Int64.of_int n);
    let int_layout =
      Layout.of_shape (Scalar { scalar = I64; valid = None }) |> Or_error.ok_exn
    in
    { Runtime_objects.Value_snapshot.ty = Type.int
    ; layout = int_layout
    ; scalars
    ; ptrs = [||]
    }
  in
  let mk_expr desc ty : Typed.Expr.t =
    { desc; ty; loc = test_loc; made = Typed.Expr.Made.none }
  in
  let f_body =
    mk_expr
      (Tuple
         [ mk_expr (Var (Bound (Local x_id), [])) Type.int
         ; mk_expr (Var (Bound (Local y_id), [])) alpha
         ])
      (Type.TTuple [ Type.int; alpha ])
  in
  (* Two distinct Poly_fn entries both capturing original ident [x_id] with
     different snapshots *)
  Lower.add_persistent
    lower
    ~ident:f1
    ~entry:
      (Poly_fn
         { ident = f_orig
         ; params = [ y_id ]
         ; body = f_body
         ; partials = []
         ; made = None
         ; scheme = scheme_f
         ; captures =
             [ ( x_id
               , Value
                   { snap = make_int_snap 10
                   ; capture_ty = Type.int
                   ; capture_modes = Stag_eval.Captures.Modes.compile_time
                   } )
             ]
         ; mode = Stag_mode.Const.min
         ; parent_subst = Mono_type.Subst.empty
         ; level = 1
         });
  Lower.add_persistent
    lower
    ~ident:f2
    ~entry:
      (Poly_fn
         { ident = f_orig
         ; params = [ y_id ]
         ; body = f_body
         ; partials = []
         ; made = None
         ; scheme = scheme_f
         ; captures =
             [ ( x_id
               , Value
                   { snap = make_int_snap 20
                   ; capture_ty = Type.int
                   ; capture_modes = Stag_eval.Captures.Modes.compile_time
                   } )
             ]
         ; mode = Stag_mode.Const.min
         ; parent_subst = Mono_type.Subst.empty
         ; level = 1
         });
  (* Poly_value evaluated at most once per concrete instantiation *)
  let pv_body =
    mk_expr
      (Tuple [ mk_expr (Lit Unit) Type.unit; mk_expr (Lit Unit) Type.unit ])
      (Type.TTuple [ Type.unit; Type.unit ])
  in
  Lower.add_persistent
    lower
    ~ident:pv_id
    ~entry:
      (Poly_value
         { body = pv_body
         ; scheme = scheme_pv
         ; captures = []
         ; mode = Stag_mode.Const.min
         ; parent_subst = Mono_type.Subst.empty
         ; level = 0
         });
  let f_int_ty =
    Type.TArrow
      (Type.int, Type.TTuple [ Type.int; Type.int ], Arrow_modes.default)
  in
  let call_f ident =
    mk_expr
      (App
         ( mk_expr (Var (Persistent (Local ident), [])) f_int_ty
         , mk_expr (Lit (Int 1L)) Type.int ))
      (Type.TTuple [ Type.int; Type.int ])
  in
  let use_pv =
    mk_expr
      (Var (Persistent (Local pv_id), []))
      (Type.TTuple [ Type.unit; Type.unit ])
  in
  let quote_at_2 =
    mk_expr
      (Quote
         { body = mk_expr (Lit (Int 7L)) Type.int
         ; viewpoint = Module_path.program []
         })
      (Type.code ~inner:Type.int ~context:REmpty)
  in
  let err_expr = mk_expr (Error []) Type.error in
  let root_expr =
    mk_expr
      (Tuple [ call_f f1; call_f f2; use_pv; use_pv; quote_at_2; err_expr ])
      (Type.TTuple
         [ Type.TTuple [ Type.int; Type.int ]
         ; Type.TTuple [ Type.int; Type.int ]
         ; Type.TTuple [ Type.unit; Type.unit ]
         ; Type.TTuple [ Type.unit; Type.unit ]
         ; Type.code ~inner:Type.int ~context:REmpty
         ; Type.error
         ])
  in
  let unit_ = Lower.compile_expr lower ~level:2 root_expr |> Or_error.ok_exn in
  let persistent_globals =
    Lower.globals lower
    |> List.filter_map ~f:(fun g ->
      match g.kind with
      | Persistent pid ->
        let v =
          match Lower.persistent_entry lower pid with
          | Some (Value { snap; capture_ty = _ }) ->
            Int64.to_int_trunc (Stdlib.Bytes.get_int64_le snap.scalars 0)
          | _ -> -1
        in
        Some (g.id, pid.name, v)
      | _ -> None)
  in
  let pv_globals =
    Lower.globals lower
    |> List.filter_map ~f:(fun g ->
      match g.kind with
      | Value _ -> Some (g.id, g.name)
      | _ -> None)
  in
  let quote_level =
    match unit_.body with
    | Tuple arr ->
      (match snd arr.(4) with
       | Quote { level; _ } -> level
       | _ -> -1)
    | _ -> -1
  in
  print_s
    [%message
      "persistent_lowering"
        ~fn_count:(List.length (Lower.fns lower) : int)
        (persistent_globals : (Compiled.Global_id.t * Value_name.t * int) list)
        (pv_globals : (Compiled.Global_id.t * string) list)
        (quote_level : int)];
  [%expect
    {|
    (persistent_lowering (fn_count 2) (persistent_globals ((0 x 10) (1 x 20)))
     (pv_globals ((2 pv))) (quote_level 2))
    |}]
;;

let%expect_test "Quote_eval: Value, is_cell, Fn GC-rooting, Generic_fn, \
                 splice_code, and instantiate"
  =
  let rt = make_prelude_rt () in
  let gc_config = { Rt.Gc_config.space_overhead = 1; min_words = 1 } in
  with_state ~gc_config (fun state ->
    let stamps = Stamp_counter.create () in
    let budget = Budget.create Limits.unlimited in
    let ident_info = Typed.Ident.Table.create () in
    let find_ident_info id = Ok (Hashtbl.find_exn ident_info id) in
    let add_ident_info ~ident ~(info : Typed.Ident_info.t) =
      Hashtbl.set ident_info ~key:ident ~data:info
    in
    let mk_expr desc ty : Typed.Expr.t =
      { desc; ty; loc = test_loc; made = Typed.Expr.Made.none }
    in
    let x_cell_id = Typed.Ident.fresh stamps "x_cell" in
    let fn_id_ident = Typed.Ident.fresh stamps "my_fn" in
    let inner_param = Typed.Ident.fresh stamps "p" in
    add_ident_info
      ~ident:x_cell_id
      ~info:{ ty = Type.string; level = 0; mode = None };
    add_ident_info
      ~ident:fn_id_ident
      ~info:
        { ty = Type.TArrow (Type.int, Type.int, Arrow_modes.default)
        ; level = 0
        ; mode = None
        };
    add_ident_info
      ~ident:inner_param
      ~info:{ ty = Type.int; level = 1; mode = None };
    (* Inner code handle for depth-1 splice: <| let p = $a in p |> *)
    let inner_code_expr =
      mk_expr
        (Let
           { ident = inner_param
           ; args = []
           ; annots = []
           ; result_annot = None
           ; mode = None
           ; generalized = false
           ; body = mk_expr (Var (Free "a", [])) Type.int
           ; in_ = mk_expr (Var (Bound (Local inner_param), [])) Type.int
           })
        Type.int
    in
    (* Outer quote body: (x_cell, my_fn, $(inner_code)[a = 42]) *)
    let outer_body =
      mk_expr
        (Tuple
           [ mk_expr (Var (Persistent (Local x_cell_id), [])) Type.string
           ; mk_expr
               (Var (Persistent (Local fn_id_ident), []))
               (Type.TArrow (Type.int, Type.int, Arrow_modes.default))
           ; mk_expr
               (Splice
                  { code = mk_expr (Lit Unit) Type.unit
                  ; subs = Explicit [ "a", mk_expr (Lit (Int 42L)) Type.int ]
                  })
               Type.int
           ])
        Type.unit
    in
    (* Frame has 1 ptr slot holding a cell block containing a string *)
    let bld = Frame_layout.Builder.create () in
    let cell_slot = Frame_layout.Builder.alloc bld Slot.ptr_layout in
    let dst_slot = Frame_layout.Builder.alloc bld Slot.ptr_layout in
    let frame = Frame_layout.Builder.finalize bld in
    let fp = Rt.shadow_push (Runtime_state.rt state) ~slots:frame.ptr_words in
    Exn.protect
      ~finally:(fun () -> Rt.shadow_pop_frame (Runtime_state.rt state))
      ~f:(fun () ->
        let cell = Runtime_state.alloc_heap_block state Slot.ptr_layout in
        Memory.store_addr (Addr.add fp (cell_slot.ptr_index * 8)) cell;
        let str = Runtime_state.alloc_string state "from_cell" in
        Memory.store_addr cell str;
        let captures : Compiled.Quote_capture.t array =
          [| { ident = x_cell_id
             ; kind =
                 Value
                   { src = Local cell_slot
                   ; is_cell = true
                   ; ty = Type.string
                   ; capture_ty = Type.string
                   ; capture_modes = Stag_eval.Captures.Modes.compile_time
                   }
             }
           ; { ident = fn_id_ident
             ; kind =
                 Fn
                   { fn_id = Compiled.Fn_id.of_int 7
                   ; ty = Type.TArrow (Type.int, Type.int, Arrow_modes.default)
                   ; capture_ty =
                       Type.TArrow (Type.int, Type.int, Arrow_modes.default)
                   ; capture_modes = Stag_eval.Captures.Modes.compile_time
                   }
             }
          |]
        in
        Or_error.ok_exn
          (Quote_eval.eval_quote
             ~state
             ~runtime_types:rt
             ~stamps
             ~budget
             ~find_ident_info
             ~held_infos:Typed.Ident.Map.empty
             ~find_persistent:(fun _ -> None)
             ~frame_s:(Addr.null ())
             ~frame_p:fp
             ~env_s:(Addr.null ())
             ~env_p:(Addr.null ())
             ~self_closure:(Addr.null ())
             ~body:outer_body
             ~viewpoint:(Module_path.program [])
             ~captures
             ~level:0
             ~eval_splice:(fun idx ~dst_p ->
               assert (idx = 0);
               let h =
                 Runtime_state.alloc_handle
                   state
                   Runtime_objects.Code.handle_kind
                   { expr = inner_code_expr
                   ; persistent = Typed.Ident.Map.empty
                   ; level = 1
                   ; viewpoint = Module_path.program []
                   ; infos = Typed.Ident.Map.empty
                   }
               in
               Memory.store_addr dst_p h;
               (* Trigger GC mid-quote to verify Fn closure block and cell
                  string stay rooted *)
               ignore (Runtime_state.collect state : Rt.Gc_stats.t);
               Ok ())
             ~splice_sealed_ty:(fun _ -> Type.int)
             ~dst_p:(Addr.add fp (dst_slot.ptr_index * 8)));
        ignore (Runtime_state.collect state : Rt.Gc_stats.t);
        let code_addr =
          Memory.load_addr (Addr.add fp (dst_slot.ptr_index * 8))
        in
        let code =
          Runtime_state.get_handle
            state
            Runtime_objects.Code.handle_kind
            code_addr
          |> Option.value_exn
        in
        let entries =
          Map.to_alist code.persistent
          |> List.map ~f:(fun (id, entry) ->
            match entry with
            | Runtime_objects.Persistent_entry.Value { snap; capture_ty = _ } ->
              if Value_name.equal id.name x_cell_id.name
              then id.name, Runtime_state.read_string snap.ptrs.(0)
              else
                ( id.name
                , sprintf "fn_id=%d" (Runtime_objects.closure_tag snap.ptrs.(0))
                )
            | _ -> id.name, "other")
        in
        print_s
          [%message
            "quote_eval_result"
              (entries : (Value_name.t * string) list)
              ~invariants:
                (Runtime_state.check_invariants state : unit Or_error.t)]));
  [%expect
    {|
    (quote_eval_result (entries ((my_fn fn_id=7) (x_cell from_cell)))
     (invariants (Ok ())))
    |}]
;;

let%expect_test "Lower Part A: Mut and monomorphic Value toplevel \
                 deduplication and call-site subst on Poly_fn"
  =
  let module Capture_lower = struct
    module Value = Treewalk.Value

    type t =
      { inner : Treewalk.t
      ; lower : Lower.t
      }

    let type_id : t Type_equal.Id.t =
      Type_equal.Id.create ~name:"Capture_lower" sexp_of_opaque
    ;;

    let create ~stamps () =
      { inner = Treewalk.create ~stamps (); lower = Lower.create () }
    ;;

    let set_output t = Treewalk.set_output t.inner
    let set_argv t = Treewalk.set_argv t.inner
    let with_output t = Treewalk.with_output t.inner
    let set_limits t = Treewalk.set_limits t.inner
    let set_check_code t = Treewalk.set_check_code t.inner

    let set_viewpoint_seal t seal =
      Lower.set_viewpoint_seal t.lower seal;
      Treewalk.set_viewpoint_seal t.inner seal
    ;;

    let set_fresh_type_id t = Treewalk.set_fresh_type_id t.inner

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

    let splice t = Treewalk.splice t.inner
    let run t = Treewalk.run t.inner
    let global_info t = Treewalk.global_info t.inner
    let run_expect_test t = Treewalk.run_expect_test t.inner
    let eval_expr ?bindings t = Treewalk.eval_expr ?bindings t.inner
    let eval_toplevel t = Treewalk.eval_toplevel t.inner
    let find t = Treewalk.find t.inner
  end
  in
  let source =
    {|
let mut counter : int = 0
let mono_val : int = 100

let use_both (x : box[int] @ local) =
  counter <- Int.add counter 1;
  Int.add (Int.add mono_val counter) x.*

let caller (u : unit) =
  let a = use_both (Box.make 1) in
  let b = region_ (use_both (stack_ (Box.make 2))) in
  Int.add a b
|}
  in
  let program =
    Parser.program ~file:"dedup.stag" source |> Result.ok |> Option.value_exn
  in
  let driver =
    Driver.check
      ~interpreter:(module Capture_lower : Interpreter_intf.S)
      program
    |> Result.ok
    |> Option.value_exn
  in
  let cap =
    Interpreter.state (Driver.interpreter driver) Capture_lower.type_id
    |> Option.value_exn
  in
  let checked = Driver.checked driver in
  let find_top name =
    List.find_map_exn checked.program.sccs ~f:(fun scc ->
      List.find_map scc.members ~f:(fun top ->
        Option.some_if
          (Canonical_name.equal top.ident.name (Canonical_name.toplevel name))
          top.ident))
  in
  let _ =
    Lower.specialize_toplevel cap.lower ~ident:(find_top "caller") ()
    |> Or_error.ok_exn
  in
  let _ =
    Lower.specialize_toplevel cap.lower ~ident:(find_top "counter") ()
    |> Or_error.ok_exn
  in
  let _ =
    Lower.specialize_toplevel cap.lower ~ident:(find_top "mono_val") ()
    |> Or_error.ok_exn
  in
  let counter_globals =
    Lower.globals cap.lower
    |> List.filter ~f:(fun g ->
      Typed.Ident.equal
        g.ident
        (Typed.Toplevel_ident.to_ident (find_top "counter")))
    |> List.length
  in
  let mono_val_globals =
    Lower.globals cap.lower
    |> List.filter ~f:(fun g ->
      Typed.Ident.equal
        g.ident
        (Typed.Toplevel_ident.to_ident (find_top "mono_val")))
    |> List.length
  in
  (* Also test Poly_fn called from inside a generic local function with
     call-site type var *)
  let stamps = Stamp_counter.create () in
  let lower = Lower.create () in
  let alpha = Type.TVar (Type.Var.create 20001 Generic) in
  let beta = Type.TVar (Type.Var.create 20002 Generic) in
  let p_param = Typed.Ident.fresh stamps "p" in
  let poly_id = Typed.Ident.fresh stamps "poly_id" in
  let wrapper_id = Typed.Ident.fresh stamps "wrap" in
  let wrap_param = Typed.Ident.fresh stamps "w" in
  let scheme_poly = Type.TArrow (alpha, alpha, Arrow_modes.default) in
  let scheme_wrap = Type.TArrow (beta, beta, Arrow_modes.default) in
  Lower.add_ident_info
    lower
    ~ident:p_param
    ~info:{ ty = alpha; level = 0; mode = None };
  Lower.add_ident_info
    lower
    ~ident:poly_id
    ~info:{ ty = scheme_poly; level = 0; mode = None };
  Lower.add_ident_info
    lower
    ~ident:wrapper_id
    ~info:{ ty = scheme_wrap; level = 0; mode = None };
  Lower.add_ident_info
    lower
    ~ident:wrap_param
    ~info:{ ty = beta; level = 0; mode = None };
  let mk desc ty : Typed.Expr.t =
    { desc; ty; loc = test_loc; made = Typed.Expr.Made.none }
  in
  Lower.add_persistent
    lower
    ~ident:poly_id
    ~entry:
      (Poly_fn
         { ident = poly_id
         ; params = [ p_param ]
         ; body = mk (Var (Bound (Local p_param), [])) alpha
         ; partials = []
         ; made = None
         ; scheme = scheme_poly
         ; captures = []
         ; mode = Stag_mode.Const.min
         ; parent_subst = Mono_type.Subst.empty
         ; level = 0
         });
  let expr =
    mk
      (Let
         { ident = wrapper_id
         ; args = [ wrap_param ]
         ; annots = []
         ; result_annot = None
         ; mode = None
         ; generalized = true
         ; body =
             mk
               (App
                  ( mk
                      (Var (Persistent (Local poly_id), []))
                      (Type.TArrow (beta, beta, Arrow_modes.default))
                  , mk (Var (Bound (Local wrap_param), [])) beta ))
               beta
         ; in_ =
             mk
               (Tuple
                  [ mk
                      (App
                         ( mk
                             (Var (Bound (Local wrapper_id), []))
                             (Type.TArrow
                                (Type.int, Type.int, Arrow_modes.default))
                         , mk (Lit (Int 1L)) Type.int ))
                      Type.int
                  ; mk
                      (App
                         ( mk
                             (Var (Bound (Local wrapper_id), []))
                             (Type.TArrow
                                (Type.string, Type.string, Arrow_modes.default))
                         , mk (Lit (String "hi")) Type.string ))
                      Type.string
                  ])
               (Type.TTuple [ Type.int; Type.string ])
         })
      (Type.TTuple [ Type.int; Type.string ])
  in
  let _ = Lower.compile_expr lower expr |> Or_error.ok_exn in
  let poly_fn_tys =
    Lower.fns lower
    |> List.filter ~f:(fun f -> String.equal f.name "poly_id")
    |> List.map ~f:(fun f -> f.result_ty)
  in
  print_s
    [%message
      "dedup_and_callsite_subst"
        (counter_globals : int)
        (mono_val_globals : int)
        (poly_fn_tys : Mono_type.Mono_ty.t list)];
  [%expect
    {|
    (dedup_and_callsite_subst (counter_globals 1) (mono_val_globals 1)
     (poly_fn_tys (int string)))
    |}]
;;
