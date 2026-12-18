open! Import

let with_driver source ~f =
  let program =
    match Parser.program ~file:"test.stag" source with
    | Ok p -> p
    | Error err -> raise_s [%message "Parse error" (err : Parser.Error.t)]
  in
  let driver =
    match Driver.check ~interpreter:Runtime_eval.interpreter program with
    | Ok d -> d
    | Error failed ->
      raise_s
        [%message
          "Typecheck error"
            (failed.errors : Stag_typecheck.Typecheck_error.t list)]
  in
  let rt = Runtime_eval.of_interpreter (Driver.interpreter driver) in
  Exn.protect
    ~finally:(fun () -> Runtime_eval.destroy rt)
    ~f:(fun () ->
      let checked = Driver.checked driver in
      let toplevels =
        List.concat_map checked.program.items ~f:Typed.Program.Item.toplevels
      in
      f rt checked ~toplevels)
;;

let lower_source source =
  with_driver source ~f:(fun rt checked ~toplevels ->
    let extra_exprs =
      List.map checked.program.expect_tests ~f:(fun t ->
        sprintf "expect_%s" t.name.txt, t.body)
    in
    Core_ir.Lower.of_lower
      (Runtime_eval.lower rt)
      ~state:(Runtime_eval.runtime_state rt)
      ~toplevels
      ~extra_exprs
      ())
;;

let lower_and_verify_exn source =
  let prog = lower_source source |> Or_error.ok_exn in
  Or_error.ok_exn (Core_ir.Verify.check_program prog);
  prog
;;

let%expect_test "JIT verification tracks earlier live runs, not freed runs" =
  let module Jit = Core_ir.Lower.Jit in
  let source = {|let%expect_test "run" = ()|} in
  let check ~free =
    with_driver source ~f:(fun rt checked ~toplevels ->
      let lower = Runtime_eval.lower rt in
      let jit =
        Jit.create
          lower
          ~state:(Runtime_eval.runtime_state rt)
          ~toplevels
          { program = source; lib = "unused" }
        |> Or_error.ok_exn
      in
      let expr = (List.hd_exn checked.program.expect_tests).body in
      let add () =
        Jit.add
          jit
          expr
          ~num_refs:0
          ~static_bufs:(Jit.Static_bufs.create ())
          ~load:(fun _ -> Ok ())
      in
      let run, () = Or_error.ok_exn (add ()) in
      let first = Jit.Run.module_ run in
      if free then Jit.free jit run;
      let first_live_before_second =
        Set.mem (Jit.For_testing.verifier_live_fns jit) first.entry
      in
      let second, () = Or_error.ok_exn (add ()) in
      let first_live_after_second =
        Set.mem (Jit.For_testing.verifier_live_fns jit) first.entry
      in
      let second_live =
        Set.mem
          (Jit.For_testing.verifier_live_fns jit)
          (Jit.Run.module_ second).entry
      in
      if not free then Jit.free jit run;
      Jit.free jit second;
      print_s
        [%message
          (free : bool)
            (first_live_before_second : bool)
            (first_live_after_second : bool)
            (second_live : bool)])
  in
  check ~free:false;
  check ~free:true;
  [%expect
    {|
    ((free false) (first_live_before_second true) (first_live_after_second true)
     (second_live true))
    ((free true) (first_live_before_second false) (first_live_after_second false)
     (second_live true))
    |}]
;;

let%expect_test "incremental JIT verification does not re-analyse unchanged \
                 functions"
  =
  let module Jit = Core_ir.Lower.Jit in
  let source =
    {|
let f1 x = Int.add x 1
let f2 x = Int.add (f1 x) 2
let f3 x = Int.add (f2 x) 3
let f4 x = Int.add (f3 x) 4
let%expect_test "run" = ()
|}
  in
  with_driver source ~f:(fun rt checked ~toplevels ->
    let jit =
      Jit.create
        (Runtime_eval.lower rt)
        ~state:(Runtime_eval.runtime_state rt)
        ~toplevels
        { program = source; lib = "unused" }
      |> Or_error.ok_exn
    in
    let expr = (List.hd_exn checked.program.expect_tests).body in
    let add () =
      Jit.add
        jit
        expr
        ~num_refs:0
        ~static_bufs:(Jit.Static_bufs.create ())
        ~load:(fun _ -> Ok ())
      |> Or_error.ok_exn
    in
    let host_fns = Map.length (Jit.program jit).functions in
    let before = Jit.For_testing.verifier_analyses_performed jit in
    let run1, () = add () in
    let after1 = Jit.For_testing.verifier_analyses_performed jit in
    let run2, () = add () in
    let after2 = Jit.For_testing.verifier_analyses_performed jit in
    Jit.free jit run1;
    Jit.free jit run2;
    let delta1 = after1 - before in
    let delta2 = after2 - after1 in
    print_s
      [%message
        ""
          ~host_has_many_fns:(host_fns >= 4 : bool)
          (delta1 : int)
          (delta2 : int)]);
  [%expect {| ((host_has_many_fns true) (delta1 1) (delta2 1)) |}]
;;

let%expect_test "JIT recovers from pre-prepare check error" =
  let module Jit = Core_ir.Lower.Jit in
  let source = {|let%expect_test "run" = ()|} in
  with_driver source ~f:(fun rt checked ~toplevels ->
    let jit =
      Jit.create
        (Runtime_eval.lower rt)
        ~state:(Runtime_eval.runtime_state rt)
        ~toplevels
        { program = source; lib = "unused" }
      |> Or_error.ok_exn
    in
    let expr = (List.hd_exn checked.program.expect_tests).body in
    let failed =
      Jit.add
        jit
        expr
        ~check:(fun _ -> Or_error.error_string "bad capture layout")
        ~num_refs:0
        ~static_bufs:(Jit.Static_bufs.create ())
        ~load:(fun _ -> Ok ())
    in
    let recovered =
      Jit.add
        jit
        expr
        ~num_refs:0
        ~static_bufs:(Jit.Static_bufs.create ())
        ~load:(fun _ -> Ok ())
    in
    let run, () = Or_error.ok_exn recovered in
    Jit.free jit run;
    print_s
      [%message
        ""
          ~failed:(Or_error.ignore_m failed : unit Or_error.t)
          ~recovered:(Or_error.ignore_m recovered : unit Or_error.t)]);
  [%expect {| ((failed (Error "bad capture layout")) (recovered (Ok ()))) |}]
;;

let%expect_test "JIT rejects free while an addition is in progress" =
  let module Jit = Core_ir.Lower.Jit in
  let source = {|let%expect_test "run" = ()|} in
  with_driver source ~f:(fun rt checked ~toplevels ->
    let jit =
      Jit.create
        (Runtime_eval.lower rt)
        ~state:(Runtime_eval.runtime_state rt)
        ~toplevels
        { program = source; lib = "unused" }
      |> Or_error.ok_exn
    in
    let expr = (List.hd_exn checked.program.expect_tests).body in
    let first, () =
      Jit.add
        jit
        expr
        ~num_refs:0
        ~static_bufs:(Jit.Static_bufs.create ())
        ~load:(fun _ -> Ok ())
      |> Or_error.ok_exn
    in
    let during_check =
      Jit.add
        jit
        expr
        ~num_refs:0
        ~static_bufs:(Jit.Static_bufs.create ())
        ~check:(fun _ ->
          Jit.free jit first;
          Ok ())
        ~load:(fun _ -> Ok ())
    in
    let is_broken = Jit.is_broken jit in
    Jit.free jit first;
    print_s
      [%message
        ""
          ~during_check:(Or_error.ignore_m during_check : unit Or_error.t)
          (is_broken : bool)]);
  [%expect
    {|
    ((during_check
      (Error
       (Invalid_argument
        "Core_ir.Lower.Jit.free: cannot free while a JIT addition is in progress")))
     (is_broken false))
    |}]
;;

let%expect_test "JIT aborts a failed load and never commits a dead handle" =
  let module Jit = Core_ir.Lower.Jit in
  let source = {|let%expect_test "run" = ()|} in
  with_driver source ~f:(fun rt checked ~toplevels ->
    let lower = Runtime_eval.lower rt in
    let create () =
      Jit.create
        lower
        ~state:(Runtime_eval.runtime_state rt)
        ~toplevels
        { program = source; lib = "unused" }
      |> Or_error.ok_exn
    in
    let expr = (List.hd_exn checked.program.expect_tests).body in
    let add jit ~load =
      Jit.add
        jit
        expr
        ~num_refs:0
        ~static_bufs:(Jit.Static_bufs.create ())
        ~load
    in
    let ok _ = Ok () in
    let a, b = create (), create () in
    let first, () = Or_error.ok_exn (add a ~load:ok) in
    let other, () = Or_error.ok_exn (add b ~load:ok) in
    let attempt_free jit run =
      match Jit.free jit run with
      | exception Invalid_argument msg -> print_endline msg
      | () -> print_endline "freed"
    in
    attempt_free b first;
    attempt_free a first;
    attempt_free a first;
    let second, () = Or_error.ok_exn (add a ~load:ok) in
    attempt_free a second;
    let fail _ = Or_error.error_string "loader failed" in
    print_s [%sexp (Or_error.ignore_m (add b ~load:fail) : unit Or_error.t)];
    print_s [%sexp (Or_error.ignore_m (add b ~load:ok) : unit Or_error.t)];
    attempt_free b other);
  [%expect
    {|
    Core_ir.Lower.Jit.free: run not live in this session
    freed
    Core_ir.Lower.Jit.free: run not live in this session
    freed
    (Error "loader failed")
    (Error "an earlier JIT addition failed")
    freed
    |}]
;;

let%expect_test "Jit.is_broken stays false after check failure and becomes \
                 true after load failure"
  =
  let module Jit = Core_ir.Lower.Jit in
  let source = {|let%expect_test "run" = ()|} in
  with_driver source ~f:(fun rt checked ~toplevels ->
    let jit =
      Jit.create
        (Runtime_eval.lower rt)
        ~state:(Runtime_eval.runtime_state rt)
        ~toplevels
        { program = source; lib = "unused" }
      |> Or_error.ok_exn
    in
    let expr = (List.hd_exn checked.program.expect_tests).body in
    let initial = Jit.is_broken jit in
    let (_ : (Jit.Run.t * unit) Or_error.t) =
      Jit.add
        jit
        expr
        ~check:(fun _ -> Or_error.error_string "bad capture layout")
        ~num_refs:0
        ~static_bufs:(Jit.Static_bufs.create ())
        ~load:(fun _ -> Ok ())
    in
    let after_check_failure = Jit.is_broken jit in
    let run, () =
      Jit.add
        jit
        expr
        ~num_refs:0
        ~static_bufs:(Jit.Static_bufs.create ())
        ~load:(fun _ -> Ok ())
      |> Or_error.ok_exn
    in
    let after_recovery = Jit.is_broken jit in
    Jit.free jit run;
    let (_ : (Jit.Run.t * unit) Or_error.t) =
      Jit.add
        jit
        expr
        ~num_refs:0
        ~static_bufs:(Jit.Static_bufs.create ())
        ~load:(fun _ -> Or_error.error_string "loader failed")
    in
    let after_load_failure = Jit.is_broken jit in
    printf "initial: %b\n" initial;
    printf "after_check_failure: %b\n" after_check_failure;
    printf "after_recovery: %b\n" after_recovery;
    printf "after_load_failure: %b\n" after_load_failure);
  [%expect
    {|
    initial: false
    after_check_failure: false
    after_recovery: false
    after_load_failure: true
    |}]
;;

let find_fn_exn (prog : Core_ir.Program.t) name =
  List.find_exn (Map.data prog.functions) ~f:(fun (f : Core_ir.Fn.t) ->
    String.equal f.name name)
;;

let%expect_test "direct JIT links across object lifetimes" =
  let module Jit = Core_ir.Lower.Jit in
  let source = {|let f x = Int.add x 1
let%expect_test "run" = ()|} in
  with_driver source ~f:(fun rt checked ~toplevels ->
    let jit =
      Jit.create
        (Runtime_eval.lower rt)
        ~state:(Runtime_eval.runtime_state rt)
        ~toplevels
        { program = source; lib = "unused" }
      |> Or_error.ok_exn
    in
    let host = (find_fn_exn (Jit.program jit) "f").id in
    let add ~load =
      Jit.add
        jit
        (List.hd_exn checked.program.expect_tests).body
        ~num_refs:0
        ~static_bufs:(Jit.Static_bufs.create ())
        ~load
      |> Or_error.ok_exn
    in
    let first, () = add ~load:(fun _ -> Ok ()) in
    let old = Jit.Run.module_ first in
    let second, () =
      add ~load:(fun m ->
        let forbidden =
          Jit.For_testing.not_linkable
            jit
            ~run_fns:m.run_object.fns
            ~run_globals:m.run_object.globals
        in
        List.iter [ `Run; `Program ] ~f:(fun from ->
          let allows name = not (forbidden ~from name) in
          let links =
            List.map
              [ Core_ir.Name.Fn host
              ; Fn old.entry
              ; Global old.owner_cell
              ; Fn m.entry
              ; Global m.owner_cell
              ]
              ~f:allows
          in
          print_s [%message (from : [ `Run | `Program ]) (links : bool list)]);
        Ok ())
    in
    Jit.free jit first;
    Jit.free jit second);
  [%expect
    {|
    ((from Run) (links (true false false true true)))
    ((from Program) (links (true false false false false)))
    |}]
;;

let print_fn prog name =
  print_string
    (Core_ir.Printer.fn_to_string ~program:prog (find_fn_exn prog name))
;;

let has_op (fn : Core_ir.Fn.t) ~f =
  Array.exists fn.blocks ~f:(fun bb ->
    Array.exists bb.instrs ~f:(fun ins -> f ins.op))
;;

let has_term (fn : Core_ir.Fn.t) ~f =
  Array.exists fn.blocks ~f:(fun bb -> f bb.term)
;;

let%expect_test "arithmetic and fib" =
  let prog =
    lower_and_verify_exn
      {|
let fib n =
  match Int.lt n 2 with
  | true -> n
  | false -> Int.add (fib (Int.sub n 1)) (fib (Int.sub n 2))
|}
  in
  print_fn prog "fib";
  [%expect
    {|
    fn @fib(fn0) (v0: i64) -> i64 [scalars=[ss0:104@8, ss1:8@8]] {
      bb0:
        v1: ptr = scalar_slot_addr ss0
        v2: i64 = const.i64 8
        v3: ptr = ptr_add v1, v2
        store.i64 [v3 + 0], v0
        jump bb1
      bb1:
        v4: ptr = scalar_slot_addr ss1
        v5: ptr = scalar_slot_addr ss0
        v6: i64 = const.i64 16
        v7: ptr = ptr_add v5, v6
        v8: ptr = scalar_slot_addr ss0
        v9: i64 = const.i64 24
        v10: ptr = ptr_add v8, v9
        v11: ptr = scalar_slot_addr ss0
        v12: i64 = const.i64 8
        v13: ptr = ptr_add v11, v12
        v14: i64 = load.i64 [v13 + 0]
        store.i64 [v10 + 0], v14
        v15: ptr = scalar_slot_addr ss0
        v16: i64 = const.i64 32
        v17: ptr = ptr_add v15, v16
        v18: i64 = const.i64 2
        store.i64 [v17 + 0], v18
        v19: ptr = scalar_slot_addr ss0
        v20: i64 = const.i64 24
        v21: ptr = ptr_add v19, v20
        v22: ptr = scalar_slot_addr ss0
        v23: i64 = const.i64 32
        v24: ptr = ptr_add v22, v23
        v25: i64 = load.i64 [v24 + 0]
        v26: i64 = load.i64 [v21 + 0]
        v27: i8 = icmp.slt v26, v25
        store.i8 [v7 + 0], v27
        v28: ptr = scalar_slot_addr ss0
        v29: i64 = const.i64 16
        v30: ptr = ptr_add v28, v29
        v31: i8 = load.i8 [v30 + 0]
        v32: i8 = const.i8 0
        v33: i8 = icmp.ne v31, v32
        br v33, bb3, bb2
      bb2:
        v38: i8 = load.i8 [v30 + 0]
        v39: i8 = const.i8 0
        v40: i8 = icmp.eq v38, v39
        br v40, bb6, bb5
      bb3:
        v34: ptr = scalar_slot_addr ss0
        v35: i64 = const.i64 8
        v36: ptr = ptr_add v34, v35
        v37: i64 = load.i64 [v36 + 0]
        store.i64 [v4 + 0], v37
        jump bb4
      bb4:
        v113: i64 = load.i64 [v4 + 0]
        ret v113
      bb5:
        v112: ptr = static_addr s1
        rt_call stag_match_failure(v112)
        unreachable
      bb6:
        v41: ptr = scalar_slot_addr ss0
        v42: i64 = const.i64 40
        v43: ptr = ptr_add v41, v42
        v44: ptr = scalar_slot_addr ss0
        v45: i64 = const.i64 48
        v46: ptr = ptr_add v44, v45
        v47: ptr = scalar_slot_addr ss0
        v48: i64 = const.i64 56
        v49: ptr = ptr_add v47, v48
        v50: ptr = scalar_slot_addr ss0
        v51: i64 = const.i64 8
        v52: ptr = ptr_add v50, v51
        v53: i64 = load.i64 [v52 + 0]
        store.i64 [v49 + 0], v53
        v54: ptr = scalar_slot_addr ss0
        v55: i64 = const.i64 64
        v56: ptr = ptr_add v54, v55
        v57: i64 = const.i64 1
        store.i64 [v56 + 0], v57
        v58: ptr = scalar_slot_addr ss0
        v59: i64 = const.i64 56
        v60: ptr = ptr_add v58, v59
        v61: ptr = scalar_slot_addr ss0
        v62: i64 = const.i64 64
        v63: ptr = ptr_add v61, v62
        v64: i64 = load.i64 [v63 + 0]
        v65: i64 = load.i64 [v60 + 0]
        v66: i64 = sub v65, v64
        store.i64 [v46 + 0], v66
        v67: ptr = scalar_slot_addr ss0
        v68: i64 = const.i64 48
        v69: ptr = ptr_add v67, v68
        v70: i64 = load.i64 [v69 + 0]
        v71: i64 = call @fib(fn0)(v70)
        store.i64 [v43 + 0], v71
        v72: ptr = scalar_slot_addr ss0
        v73: i64 = const.i64 72
        v74: ptr = ptr_add v72, v73
        v75: ptr = scalar_slot_addr ss0
        v76: i64 = const.i64 80
        v77: ptr = ptr_add v75, v76
        v78: ptr = scalar_slot_addr ss0
        v79: i64 = const.i64 88
        v80: ptr = ptr_add v78, v79
        v81: ptr = scalar_slot_addr ss0
        v82: i64 = const.i64 8
        v83: ptr = ptr_add v81, v82
        v84: i64 = load.i64 [v83 + 0]
        store.i64 [v80 + 0], v84
        v85: ptr = scalar_slot_addr ss0
        v86: i64 = const.i64 96
        v87: ptr = ptr_add v85, v86
        v88: i64 = const.i64 2
        store.i64 [v87 + 0], v88
        v89: ptr = scalar_slot_addr ss0
        v90: i64 = const.i64 88
        v91: ptr = ptr_add v89, v90
        v92: ptr = scalar_slot_addr ss0
        v93: i64 = const.i64 96
        v94: ptr = ptr_add v92, v93
        v95: i64 = load.i64 [v94 + 0]
        v96: i64 = load.i64 [v91 + 0]
        v97: i64 = sub v96, v95
        store.i64 [v77 + 0], v97
        v98: ptr = scalar_slot_addr ss0
        v99: i64 = const.i64 80
        v100: ptr = ptr_add v98, v99
        v101: i64 = load.i64 [v100 + 0]
        v102: i64 = call @fib(fn0)(v101)
        store.i64 [v74 + 0], v102
        v103: ptr = scalar_slot_addr ss0
        v104: i64 = const.i64 40
        v105: ptr = ptr_add v103, v104
        v106: ptr = scalar_slot_addr ss0
        v107: i64 = const.i64 72
        v108: ptr = ptr_add v106, v107
        v109: i64 = load.i64 [v108 + 0]
        v110: i64 = load.i64 [v105 + 0]
        v111: i64 = add v110, v109
        store.i64 [v4 + 0], v111
        jump bb4
    }
    |}]
;;

let%expect_test "self-tail-recursive loop compiles to Jump without recursive \
                 call"
  =
  let prog =
    lower_and_verify_exn
      {|
let count n acc =
  match Int.equal n 0 with
  | true -> acc
  | false -> count (Int.sub n 1) (Int.add acc 1)

let count_with_region n acc =
  match Int.equal n 0 with
  | true -> acc
  | false ->
    let b = stack_ (Box.make n) in
    count_with_region (Int.sub n 1) (Int.add acc b.*)
|}
  in
  let fn = find_fn_exn prog "count" in
  let has_direct_call =
    has_op fn ~f:(function
      | Direct_call _ -> true
      | _ -> false)
  in
  let has_tail_call =
    has_term fn ~f:(function
      | Tail_call _ -> true
      | _ -> false)
  in
  let jumps_to_loop_header =
    has_term fn ~f:(function
      | Jump { target; _ } -> Core_ir.Block_id.to_int target = 1
      | _ -> false)
  in
  let reg_fn = find_fn_exn prog "count_with_region" in
  let reg_has_region_exit =
    has_op reg_fn ~f:(function
      | Region_exit _ -> true
      | _ -> false)
  in
  let reg_clears_dead_ptrs =
    has_op reg_fn ~f:(function
      | Clear_all_dead_region_ptrs -> true
      | _ -> false)
  in
  let reg_jumps_to_loop_header =
    has_term reg_fn ~f:(function
      | Jump { target; _ } -> Core_ir.Block_id.to_int target = 1
      | _ -> false)
  in
  print_s
    [%message
      (has_direct_call : bool)
        (has_tail_call : bool)
        (jumps_to_loop_header : bool)
        (reg_has_region_exit : bool)
        (reg_clears_dead_ptrs : bool)
        (reg_jumps_to_loop_header : bool)];
  print_fn prog "count";
  [%expect
    {|
    ((has_direct_call false) (has_tail_call false) (jumps_to_loop_header true)
     (reg_has_region_exit true) (reg_clears_dead_ptrs true)
     (reg_jumps_to_loop_header true))
    fn @count(fn0) (v0: i64, v1: i64) -> i64 [scalars=[ss0:96@8, ss1:8@8]] {
      bb0:
        v2: ptr = scalar_slot_addr ss0
        v3: i64 = const.i64 8
        v4: ptr = ptr_add v2, v3
        store.i64 [v4 + 0], v0
        v5: ptr = scalar_slot_addr ss0
        v6: i64 = const.i64 16
        v7: ptr = ptr_add v5, v6
        store.i64 [v7 + 0], v1
        jump bb1
      bb1:
        v8: ptr = scalar_slot_addr ss1
        v9: ptr = scalar_slot_addr ss0
        v10: i64 = const.i64 24
        v11: ptr = ptr_add v9, v10
        v12: ptr = scalar_slot_addr ss0
        v13: i64 = const.i64 32
        v14: ptr = ptr_add v12, v13
        v15: ptr = scalar_slot_addr ss0
        v16: i64 = const.i64 8
        v17: ptr = ptr_add v15, v16
        v18: i64 = load.i64 [v17 + 0]
        store.i64 [v14 + 0], v18
        v19: ptr = scalar_slot_addr ss0
        v20: i64 = const.i64 40
        v21: ptr = ptr_add v19, v20
        v22: i64 = const.i64 0
        store.i64 [v21 + 0], v22
        v23: ptr = scalar_slot_addr ss0
        v24: i64 = const.i64 32
        v25: ptr = ptr_add v23, v24
        v26: ptr = scalar_slot_addr ss0
        v27: i64 = const.i64 40
        v28: ptr = ptr_add v26, v27
        v29: i64 = load.i64 [v28 + 0]
        v30: i64 = load.i64 [v25 + 0]
        v31: i8 = icmp.eq v30, v29
        store.i8 [v11 + 0], v31
        v32: ptr = scalar_slot_addr ss0
        v33: i64 = const.i64 24
        v34: ptr = ptr_add v32, v33
        v35: i8 = load.i8 [v34 + 0]
        v36: i8 = const.i8 0
        v37: i8 = icmp.ne v35, v36
        br v37, bb3, bb2
      bb2:
        v42: i8 = load.i8 [v34 + 0]
        v43: i8 = const.i8 0
        v44: i8 = icmp.eq v42, v43
        br v44, bb6, bb5
      bb3:
        v38: ptr = scalar_slot_addr ss0
        v39: i64 = const.i64 16
        v40: ptr = ptr_add v38, v39
        v41: i64 = load.i64 [v40 + 0]
        store.i64 [v8 + 0], v41
        jump bb4
      bb4:
        v106: i64 = load.i64 [v8 + 0]
        ret v106
      bb5:
        v105: ptr = static_addr s2
        rt_call stag_match_failure(v105)
        unreachable
      bb6:
        v45: ptr = scalar_slot_addr ss0
        v46: i64 = const.i64 48
        v47: ptr = ptr_add v45, v46
        v48: ptr = scalar_slot_addr ss0
        v49: i64 = const.i64 56
        v50: ptr = ptr_add v48, v49
        v51: ptr = scalar_slot_addr ss0
        v52: i64 = const.i64 8
        v53: ptr = ptr_add v51, v52
        v54: i64 = load.i64 [v53 + 0]
        store.i64 [v50 + 0], v54
        v55: ptr = scalar_slot_addr ss0
        v56: i64 = const.i64 64
        v57: ptr = ptr_add v55, v56
        v58: i64 = const.i64 1
        store.i64 [v57 + 0], v58
        v59: ptr = scalar_slot_addr ss0
        v60: i64 = const.i64 56
        v61: ptr = ptr_add v59, v60
        v62: ptr = scalar_slot_addr ss0
        v63: i64 = const.i64 64
        v64: ptr = ptr_add v62, v63
        v65: i64 = load.i64 [v64 + 0]
        v66: i64 = load.i64 [v61 + 0]
        v67: i64 = sub v66, v65
        store.i64 [v47 + 0], v67
        v68: ptr = scalar_slot_addr ss0
        v69: i64 = const.i64 72
        v70: ptr = ptr_add v68, v69
        v71: ptr = scalar_slot_addr ss0
        v72: i64 = const.i64 80
        v73: ptr = ptr_add v71, v72
        v74: ptr = scalar_slot_addr ss0
        v75: i64 = const.i64 16
        v76: ptr = ptr_add v74, v75
        v77: i64 = load.i64 [v76 + 0]
        store.i64 [v73 + 0], v77
        v78: ptr = scalar_slot_addr ss0
        v79: i64 = const.i64 88
        v80: ptr = ptr_add v78, v79
        v81: i64 = const.i64 1
        store.i64 [v80 + 0], v81
        v82: ptr = scalar_slot_addr ss0
        v83: i64 = const.i64 80
        v84: ptr = ptr_add v82, v83
        v85: ptr = scalar_slot_addr ss0
        v86: i64 = const.i64 88
        v87: ptr = ptr_add v85, v86
        v88: i64 = load.i64 [v87 + 0]
        v89: i64 = load.i64 [v84 + 0]
        v90: i64 = add v89, v88
        store.i64 [v70 + 0], v90
        v91: ptr = scalar_slot_addr ss0
        v92: i64 = const.i64 8
        v93: ptr = ptr_add v91, v92
        v94: ptr = scalar_slot_addr ss0
        v95: i64 = const.i64 48
        v96: ptr = ptr_add v94, v95
        v97: i64 = load.i64 [v96 + 0]
        store.i64 [v93 + 0], v97
        v98: ptr = scalar_slot_addr ss0
        v99: i64 = const.i64 16
        v100: ptr = ptr_add v98, v99
        v101: ptr = scalar_slot_addr ss0
        v102: i64 = const.i64 72
        v103: ptr = ptr_add v101, v102
        v104: i64 = load.i64 [v103 + 0]
        store.i64 [v100 + 0], v104
        jump bb1
    }
    |}]
;;

let%expect_test "higher-order closures, captures, and multi-arg partial \
                 applications"
  =
  let prog =
    lower_and_verify_exn
      {|
let add3 a b c = Int.add (Int.add a b) c

let make_adder x =
  let f y = Int.add x y in
  f

let apply (f : int -> int) (x : int) = f x

let run (_ : unit) =
  let p1 = add3 1 in
  let p2 = p1 2 in
  let r1 = p2 3 in
  let add10 = make_adder 10 in
  Int.add r1 (apply add10 5)
|}
  in
  let fn_names = Map.data prog.functions |> List.map ~f:(fun f -> f.name) in
  let static_closures =
    Map.count prog.statics ~f:(fun s ->
      match s.kind with
      | Scanned _ -> true
      | Bytes _ | Type_desc _ | Array_desc _ | C_string _ | Zero_buf _ -> false)
  in
  let has_indirect_call =
    has_op (find_fn_exn prog "apply") ~f:(function
      | Indirect_call _ -> true
      | _ -> false)
    || has_term (find_fn_exn prog "apply") ~f:(function
      | Tail_call { callee = Indirect _; _ } -> true
      | _ -> false)
  in
  print_s
    [%message
      (fn_names : string list)
        (static_closures : int)
        (has_indirect_call : bool)];
  print_fn prog "apply";
  print_fn prog "add3_apply_0";
  [%expect
    {|
    ((fn_names
      (add3 add3_apply_0 add3_apply_1 add3_apply_2 make_adder make_adder_apply_0
       f f_apply_0 apply apply_apply_0 apply_apply_1 run run_apply_0 add3
       add3_apply_0 add3_apply_1 add3_apply_2 make_adder make_adder_apply_0 f
       f_apply_0 apply apply_apply_0 apply_apply_1 stag_main))
     (static_closures 7) (has_indirect_call true))
    fn @apply(fn8) (v0: gcptr, v1: i64) -> i64 [scalars=[ss0:8@8], frame=40B[1,3]] {
      bb0:
        v2: ptr = frame_addr
        v3: i64 = const.i64 8
        v4: ptr = ptr_add v2, v3
        store.gcptr [v4 + 0], v0
        v5: ptr = frame_addr
        v6: i64 = const.i64 16
        v7: ptr = ptr_add v5, v6
        store.i64 [v7 + 0], v1
        jump bb1
      bb1:
        v8: ptr = scalar_slot_addr ss0
        v9: ptr = frame_addr
        v10: i64 = const.i64 24
        v11: ptr = ptr_add v9, v10
        v12: ptr = frame_addr
        v13: i64 = const.i64 8
        v14: ptr = ptr_add v12, v13
        v15: gcptr = load.gcptr [v14 + 0]
        store.gcptr [v11 + 0], v15
        v16: ptr = frame_addr
        v17: i64 = const.i64 32
        v18: ptr = ptr_add v16, v17
        v19: ptr = frame_addr
        v20: i64 = const.i64 16
        v21: ptr = ptr_add v19, v20
        v22: i64 = load.i64 [v21 + 0]
        store.i64 [v18 + 0], v22
        v23: ptr = frame_addr
        v24: i64 = const.i64 24
        v25: ptr = ptr_add v23, v24
        v26: gcptr = load.gcptr [v25 + 0]
        v27: ptr = addrspace_cast.raw v26
        v28: ptr = load.ptr [v27 + 0]
        v29: ptr = frame_addr
        v30: i64 = const.i64 32
        v31: ptr = ptr_add v29, v30
        v32: i64 = load.i64 [v31 + 0]
        tail_call_indirect<i64> v28(v26, v32)
    }
    fn @add3_apply_0(fn1) (v0: gcptr, v1: i64) -> gcptr [scalars=[ss0:8@8], frame=8B[0]] {
      bb0:
        v2: ptr = frame_addr
        store.gcptr [v2 + 0], v0
        v3: ptr = scalar_slot_addr ss0
        store.i64 [v3 + 0], v1
        v4: i64 = const.i64 4100
        v5: gcptr = gc_alloc v4
        v6: ptr = addrspace_cast.raw v5
        v7: ptr = fn_addr @add3_apply_1(fn2)
        store.ptr [v6 + 0], v7
        v8: i64 = const.i64 8
        v9: ptr = ptr_add v6, v8
        v10: ptr = frame_addr
        v11: gcptr = load.gcptr [v10 + 0]
        v12: ptr = addrspace_cast.raw v11
        v13: i64 = const.i64 8
        v14: ptr = ptr_add v12, v13
        v15: i64 = load.i64 [v3 + 0]
        store.i64 [v9 + 0], v15
        ret v5
    }
    |}]
;;

let%expect_test "ADTs with tagged and niche-optimised discriminants" =
  let prog =
    lower_and_verify_exn
      {|
type tree = Leaf of int | Node of box[tree * tree]

let opt_int x =
  match x with
  | None -> 0
  | Some n -> n

let opt_str x =
  match x with
  | None -> ""
  | Some s -> s

let rec_sum t =
  match t with
  | Leaf n -> n
  | Node *(l, r) -> Int.add (rec_sum l) (rec_sum r)

let use (_ : unit) =
  let _ = opt_int (Some 42) in
  let _ = opt_str (Some "hi") in
  rec_sum (Node (Box.make (Leaf 1, Leaf 2)))
|}
  in
  print_fn prog "opt_str";
  print_fn prog "opt_int";
  [%expect
    {|
    fn @opt_str(fn2) (v0: gcptr) -> gcptr [frame=40B[1,2,3,4]] {
      bb0:
        v1: ptr = frame_addr
        v2: i64 = const.i64 8
        v3: ptr = ptr_add v1, v2
        store.gcptr [v3 + 0], v0
        jump bb1
      bb1:
        v4: ptr = frame_addr
        v5: i64 = const.i64 32
        v6: ptr = ptr_add v4, v5
        v7: ptr = frame_addr
        v8: i64 = const.i64 16
        v9: ptr = ptr_add v7, v8
        v10: ptr = frame_addr
        v11: i64 = const.i64 8
        v12: ptr = ptr_add v10, v11
        v13: gcptr = load.gcptr [v12 + 0]
        store.gcptr [v9 + 0], v13
        v14: ptr = frame_addr
        v15: i64 = const.i64 16
        v16: ptr = ptr_add v14, v15
        v17: i64 = const.i64 1
        v18: gcptr = load.gcptr [v16 + 0]
        v19: i64 = ptr_to_int v18
        v20: i64 = const.i64 4096
        v21: i8 = icmp.ult v19, v20
        br v21, bb3, bb5(v17)
      bb2:
        v32: i64 = const.i64 1
        v33: gcptr = load.gcptr [v16 + 0]
        v34: i64 = ptr_to_int v33
        v35: i64 = const.i64 4096
        v36: i8 = icmp.ult v34, v35
        br v36, bb9, bb11(v32)
      bb3:
        v23: i64 = const.i64 0
        v24: i64 = sub v19, v23
        v25: i64 = const.i64 0
        v26: i8 = icmp.ule v24, v25
        br v26, bb4, bb5(v17)
      bb4:
        v27: i64 = const.i64 0
        v28: i64 = add v27, v24
        jump bb5(v28)
      bb5(v22: i64):
        v29: i64 = const.i64 0
        v30: i8 = icmp.eq v22, v29
        br v30, bb6, bb2
      bb6:
        v31: gcptr = static_addr s8
        store.gcptr [v6 + 0], v31
        jump bb7
      bb7:
        v55: gcptr = load.gcptr [v6 + 0]
        ret v55
      bb8:
        v54: ptr = static_addr s9
        rt_call stag_match_failure(v54)
        unreachable
      bb9:
        v38: i64 = const.i64 0
        v39: i64 = sub v34, v38
        v40: i64 = const.i64 0
        v41: i8 = icmp.ule v39, v40
        br v41, bb10, bb11(v32)
      bb10:
        v42: i64 = const.i64 0
        v43: i64 = add v42, v39
        jump bb11(v43)
      bb11(v37: i64):
        v44: i64 = const.i64 1
        v45: i8 = icmp.eq v37, v44
        br v45, bb12, bb8
      bb12:
        v46: ptr = frame_addr
        v47: i64 = const.i64 24
        v48: ptr = ptr_add v46, v47
        v49: gcptr = load.gcptr [v16 + 0]
        store.gcptr [v48 + 0], v49
        v50: ptr = frame_addr
        v51: i64 = const.i64 24
        v52: ptr = ptr_add v50, v51
        v53: gcptr = load.gcptr [v52 + 0]
        store.gcptr [v6 + 0], v53
        jump bb7
    }
    fn @opt_int(fn0) (v0: ptr) -> i64 [scalars=[ss0:48@8, ss1:8@8]] {
      bb0:
        v1: ptr = scalar_slot_addr ss0
        v2: i64 = const.i64 8
        v3: ptr = ptr_add v1, v2
        v4: i64 = const.i64 16
        memcpy v3, v0, v4
        jump bb1
      bb1:
        v5: ptr = scalar_slot_addr ss1
        v6: ptr = scalar_slot_addr ss0
        v7: i64 = const.i64 24
        v8: ptr = ptr_add v6, v7
        v9: ptr = scalar_slot_addr ss0
        v10: i64 = const.i64 8
        v11: ptr = ptr_add v9, v10
        v12: i64 = const.i64 16
        memcpy v8, v11, v12
        v13: ptr = scalar_slot_addr ss0
        v14: i64 = const.i64 24
        v15: ptr = ptr_add v13, v14
        v16: i8 = load.i8 [v15 + 0]
        v17: i64 = zext.i64 v16
        v18: i64 = const.i64 0
        v19: i8 = icmp.eq v17, v18
        br v19, bb3, bb2
      bb2:
        v21: i8 = load.i8 [v15 + 0]
        v22: i64 = zext.i64 v21
        v23: i64 = const.i64 1
        v24: i8 = icmp.eq v22, v23
        br v24, bb6, bb5
      bb3:
        v20: i64 = const.i64 0
        store.i64 [v5 + 0], v20
        jump bb4
      bb4:
        v36: i64 = load.i64 [v5 + 0]
        ret v36
      bb5:
        v35: ptr = static_addr s7
        rt_call stag_match_failure(v35)
        unreachable
      bb6:
        v25: i64 = const.i64 8
        v26: ptr = ptr_add v15, v25
        v27: ptr = scalar_slot_addr ss0
        v28: i64 = const.i64 40
        v29: ptr = ptr_add v27, v28
        v30: i64 = load.i64 [v26 + 0]
        store.i64 [v29 + 0], v30
        v31: ptr = scalar_slot_addr ss0
        v32: i64 = const.i64 40
        v33: ptr = ptr_add v31, v32
        v34: i64 = load.i64 [v33 + 0]
        store.i64 [v5 + 0], v34
        jump bb4
    }
    |}]
;;

let%expect_test "pattern matching: nested, or-patterns, and Match_failure" =
  let prog =
    lower_and_verify_exn
      {|
let classify p =
  match p with
  | (0, _) | (_, 0) -> 0
  | (1, n) -> n
  | (a, b) -> Int.add a b
|}
  in
  let has_match_failure =
    has_op (find_fn_exn prog "classify") ~f:(function
      | Runtime_call { fn = Match_failure; _ } -> true
      | _ -> false)
  in
  print_s [%message (has_match_failure : bool)];
  print_fn prog "classify";
  [%expect
    {|
    (has_match_failure true)
    fn @classify(fn0) (v0: ptr) -> i64 [scalars=[ss0:80@8, ss1:8@8]] {
      bb0:
        v1: ptr = scalar_slot_addr ss0
        v2: i64 = const.i64 8
        v3: ptr = ptr_add v1, v2
        v4: i64 = const.i64 16
        memcpy v3, v0, v4
        jump bb1
      bb1:
        v5: ptr = scalar_slot_addr ss1
        v6: ptr = scalar_slot_addr ss0
        v7: i64 = const.i64 24
        v8: ptr = ptr_add v6, v7
        v9: ptr = scalar_slot_addr ss0
        v10: i64 = const.i64 8
        v11: ptr = ptr_add v9, v10
        v12: i64 = const.i64 16
        memcpy v8, v11, v12
        v13: ptr = scalar_slot_addr ss0
        v14: i64 = const.i64 24
        v15: ptr = ptr_add v13, v14
        v16: i64 = load.i64 [v15 + 0]
        v17: i64 = const.i64 0
        v18: i8 = icmp.eq v16, v17
        br v18, bb4, bb3
      bb2:
        v27: i64 = load.i64 [v15 + 0]
        v28: i64 = const.i64 1
        v29: i8 = icmp.eq v27, v28
        br v29, bb9, bb8
      bb3:
        v21: i64 = const.i64 8
        v22: ptr = ptr_add v15, v21
        v23: i64 = load.i64 [v22 + 0]
        v24: i64 = const.i64 0
        v25: i8 = icmp.eq v23, v24
        br v25, bb6, bb2
      bb4:
        v19: i64 = const.i64 8
        v20: ptr = ptr_add v15, v19
        jump bb5
      bb5:
        v26: i64 = const.i64 0
        store.i64 [v5 + 0], v26
        jump bb7
      bb6:
        jump bb5
      bb7:
        v74: i64 = load.i64 [v5 + 0]
        ret v74
      bb8:
        v40: ptr = scalar_slot_addr ss0
        v41: i64 = const.i64 48
        v42: ptr = ptr_add v40, v41
        v43: i64 = load.i64 [v15 + 0]
        store.i64 [v42 + 0], v43
        v44: i64 = const.i64 8
        v45: ptr = ptr_add v15, v44
        v46: ptr = scalar_slot_addr ss0
        v47: i64 = const.i64 56
        v48: ptr = ptr_add v46, v47
        v49: i64 = load.i64 [v45 + 0]
        store.i64 [v48 + 0], v49
        v50: ptr = scalar_slot_addr ss0
        v51: i64 = const.i64 64
        v52: ptr = ptr_add v50, v51
        v53: ptr = scalar_slot_addr ss0
        v54: i64 = const.i64 48
        v55: ptr = ptr_add v53, v54
        v56: i64 = load.i64 [v55 + 0]
        store.i64 [v52 + 0], v56
        v57: ptr = scalar_slot_addr ss0
        v58: i64 = const.i64 72
        v59: ptr = ptr_add v57, v58
        v60: ptr = scalar_slot_addr ss0
        v61: i64 = const.i64 56
        v62: ptr = ptr_add v60, v61
        v63: i64 = load.i64 [v62 + 0]
        store.i64 [v59 + 0], v63
        v64: ptr = scalar_slot_addr ss0
        v65: i64 = const.i64 64
        v66: ptr = ptr_add v64, v65
        v67: ptr = scalar_slot_addr ss0
        v68: i64 = const.i64 72
        v69: ptr = ptr_add v67, v68
        v70: i64 = load.i64 [v69 + 0]
        v71: i64 = load.i64 [v66 + 0]
        v72: i64 = add v71, v70
        store.i64 [v5 + 0], v72
        jump bb7
      bb9:
        v30: i64 = const.i64 8
        v31: ptr = ptr_add v15, v30
        v32: ptr = scalar_slot_addr ss0
        v33: i64 = const.i64 40
        v34: ptr = ptr_add v32, v33
        v35: i64 = load.i64 [v31 + 0]
        store.i64 [v34 + 0], v35
        v36: ptr = scalar_slot_addr ss0
        v37: i64 = const.i64 40
        v38: ptr = ptr_add v36, v37
        v39: i64 = load.i64 [v38 + 0]
        store.i64 [v5 + 0], v39
        jump bb7
      bb10:
        v73: ptr = static_addr s1
        rt_call stag_match_failure(v73)
        unreachable
    }
    |}]
;;

let%expect_test "resizable arrays: literal, indexing, push, pop, patterns" =
  let prog =
    lower_and_verify_exn
      {|
let array_ops (_ : unit) =
  let a = [|1; 2; 3|] in
  let x = a.[1] in
  a.[0] <- Int.add x 10;
  Array.push a 99;
  let popped = Array.pop a in
  let s = [|"a"; "b"|] in
  Array.push s "c";
  let _ = Array.pop s in
  let matched =
    match a with
    | [|first; second; ..|] -> Int.add first second
    | [|only|] -> only
    | _ -> 0
  in
  match popped with
  | Some v -> Int.add v matched
  | None -> matched
|}
  in
  let fn = find_fn_exn prog "array_ops" in
  let has_gc_alloc =
    has_op fn ~f:(function
      | Gc_alloc _ -> true
      | _ -> false)
  in
  let has_memcpy =
    has_op fn ~f:(function
      | Memcpy _ -> true
      | _ -> false)
  in
  let has_memzero =
    has_op fn ~f:(function
      | Memzero _ -> true
      | _ -> false)
  in
  let has_invalid_arg_raise =
    has_term fn ~f:(function
      | Raise _ -> true
      | _ -> false)
  in
  print_s
    [%message
      (has_gc_alloc : bool)
        (has_memcpy : bool)
        (has_memzero : bool)
        (has_invalid_arg_raise : bool)
        ~blocks:(Array.length fn.blocks : int)];
  [%expect
    {|
    ((has_gc_alloc true) (has_memcpy true) (has_memzero true)
     (has_invalid_arg_raise true) (blocks 43))
    |}]
;;

let%expect_test "stack_ regions, exclave_, and Clear_region_ptrs" =
  let prog =
    lower_and_verify_exn
      {|
let make_local (x : int) = exclave_ (stack_ (Box.make x))

let use_region (_ : unit) =
  region_ (
    let b = stack_ (Box.make (1, "hello")) in
    let c = make_local 42 in
    match b.* with
    | n, _ -> Int.add n c.*
  )
|}
  in
  let use_fn = find_fn_exn prog "use_region" in
  let mk_fn = find_fn_exn prog "make_local" in
  let has_region_enter =
    has_op use_fn ~f:(function
      | Region_enter -> true
      | _ -> false)
  in
  let has_region_exit =
    has_op use_fn ~f:(function
      | Region_exit _ -> true
      | _ -> false)
  in
  let has_region_alloc =
    has_op use_fn ~f:(function
      | Region_alloc _ -> true
      | _ -> false)
    && has_op mk_fn ~f:(function
      | Region_alloc _ -> true
      | _ -> false)
  in
  let has_clear_ptrs =
    has_op use_fn ~f:(function
      | Clear_region_ptrs _ -> true
      | _ -> false)
  in
  print_s
    [%message
      (has_region_enter : bool)
        (has_region_exit : bool)
        (has_region_alloc : bool)
        (has_clear_ptrs : bool)];
  print_fn prog "make_local";
  [%expect
    {|
    ((has_region_enter true) (has_region_exit true) (has_region_alloc true)
     (has_clear_ptrs true))
    fn @make_local(fn0) (v0: i64) -> gcptr [scalars=[ss0:24@8, ss1:8@8], frame=8B[0]] {
      bb0:
        v1: ptr = scalar_slot_addr ss0
        v2: i64 = const.i64 8
        v3: ptr = ptr_add v1, v2
        store.i64 [v3 + 0], v0
        jump bb1
      bb1:
        v4: i64 = region_enter
        v5: ptr = scalar_slot_addr ss1
        store.i64 [v5 + 0], v4
        v6: ptr = frame_addr
        v7: ptr = scalar_slot_addr ss1
        v8: i64 = load.i64 [v7 + 0]
        v9: i64 = const.i64 0
        v10: i8 = icmp.ne v8, v9
        br v10, bb2, bb3
      bb2:
        region_exit v8
        store.i64 [v7 + 0], v9
        jump bb3
      bb3:
        clear_all_dead_region_ptrs
        v11: ptr = scalar_slot_addr ss0
        v12: i64 = const.i64 16
        v13: ptr = ptr_add v11, v12
        v14: ptr = scalar_slot_addr ss0
        v15: i64 = const.i64 8
        v16: ptr = ptr_add v14, v15
        v17: i64 = load.i64 [v16 + 0]
        store.i64 [v13 + 0], v17
        v18: i64 = const.i64 2052
        v19: gcptr = region_alloc v18
        store.gcptr [v6 + 0], v19
        v20: ptr = addrspace_cast.raw v19
        v21: ptr = scalar_slot_addr ss0
        v22: i64 = const.i64 16
        v23: ptr = ptr_add v21, v22
        v24: i64 = load.i64 [v23 + 0]
        store.i64 [v20 + 0], v24
        v25: ptr = scalar_slot_addr ss1
        v26: i64 = load.i64 [v25 + 0]
        v27: i64 = const.i64 0
        v28: i8 = icmp.ne v26, v27
        br v28, bb4, bb5
      bb4:
        region_exit v26
        store.i64 [v25 + 0], v27
        jump bb5
      bb5:
        v29: gcptr = load.gcptr [v6 + 0]
        ret v29
    }
    |}]
;;

let%expect_test "exceptions: try/catch and tail value arm popping handler" =
  let prog =
    lower_and_verify_exn
      {|
exception Boom of int

let rec_loop n =
  match Int.equal n 0 with
  | true -> 0
  | false ->
    match Int.sub n 1 with
    | m -> rec_loop m
    | exception Boom k -> k

let test_raise x =
  match
    match Int.equal x 0 with
    | true -> raise (Boom 7)
    | false -> x
  with
  | v -> v
  | exception Boom k -> k
|}
  in
  let loop_fn = find_fn_exn prog "rec_loop" in
  let has_exn_push =
    has_op loop_fn ~f:(function
      | Exn_push _ -> true
      | _ -> false)
  in
  let has_exn_pop =
    has_op loop_fn ~f:(function
      | Exn_pop _ -> true
      | _ -> false)
  in
  let has_exn_setjmp =
    has_op loop_fn ~f:(function
      | Exn_setjmp _ -> true
      | _ -> false)
  in
  print_s
    [%message
      (has_exn_push : bool)
        (has_exn_pop : bool)
        (has_exn_setjmp : bool)
        ~exn_names:(prog.exn_names : string array)];
  print_fn prog "rec_loop";
  [%expect
    {|
    ((has_exn_push true) (has_exn_pop true) (has_exn_setjmp true)
     (exn_names (Division_by_zero Invalid_argument Failure Sys_error Boom)))
    fn @rec_loop(fn0) (v0: i64) -> i64 [scalars=[ss0:88@8, ss1:8@8], frame=8B[0], exns=1] {
      bb0:
        v1: ptr = scalar_slot_addr ss0
        v2: i64 = const.i64 8
        v3: ptr = ptr_add v1, v2
        store.i64 [v3 + 0], v0
        jump bb1
      bb1:
        v4: ptr = scalar_slot_addr ss1
        v5: ptr = scalar_slot_addr ss0
        v6: i64 = const.i64 16
        v7: ptr = ptr_add v5, v6
        v8: ptr = scalar_slot_addr ss0
        v9: i64 = const.i64 24
        v10: ptr = ptr_add v8, v9
        v11: ptr = scalar_slot_addr ss0
        v12: i64 = const.i64 8
        v13: ptr = ptr_add v11, v12
        v14: i64 = load.i64 [v13 + 0]
        store.i64 [v10 + 0], v14
        v15: ptr = scalar_slot_addr ss0
        v16: i64 = const.i64 32
        v17: ptr = ptr_add v15, v16
        v18: i64 = const.i64 0
        store.i64 [v17 + 0], v18
        v19: ptr = scalar_slot_addr ss0
        v20: i64 = const.i64 24
        v21: ptr = ptr_add v19, v20
        v22: ptr = scalar_slot_addr ss0
        v23: i64 = const.i64 32
        v24: ptr = ptr_add v22, v23
        v25: i64 = load.i64 [v24 + 0]
        v26: i64 = load.i64 [v21 + 0]
        v27: i8 = icmp.eq v26, v25
        store.i8 [v7 + 0], v27
        v28: ptr = scalar_slot_addr ss0
        v29: i64 = const.i64 16
        v30: ptr = ptr_add v28, v29
        v31: i8 = load.i8 [v30 + 0]
        v32: i8 = const.i8 0
        v33: i8 = icmp.ne v31, v32
        br v33, bb3, bb2
      bb2:
        v35: i8 = load.i8 [v30 + 0]
        v36: i8 = const.i8 0
        v37: i8 = icmp.eq v35, v36
        br v37, bb6, bb5
      bb3:
        v34: i64 = const.i64 0
        store.i64 [v4 + 0], v34
        jump bb4
      bb4:
        v107: i64 = load.i64 [v4 + 0]
        ret v107
      bb5:
        v106: ptr = static_addr s3
        rt_call stag_match_failure(v106)
        unreachable
      bb6:
        exn_push ex0
        v38: i32 = exn_setjmp ex0
        v39: i32 = const.i32 0
        v40: i8 = icmp.eq v38, v39
        br v40, bb7, bb8
      bb7:
        v41: ptr = scalar_slot_addr ss0
        v42: i64 = const.i64 40
        v43: ptr = ptr_add v41, v42
        v44: ptr = scalar_slot_addr ss0
        v45: i64 = const.i64 48
        v46: ptr = ptr_add v44, v45
        v47: ptr = scalar_slot_addr ss0
        v48: i64 = const.i64 8
        v49: ptr = ptr_add v47, v48
        v50: i64 = load.i64 [v49 + 0]
        store.i64 [v46 + 0], v50
        v51: ptr = scalar_slot_addr ss0
        v52: i64 = const.i64 56
        v53: ptr = ptr_add v51, v52
        v54: i64 = const.i64 1
        store.i64 [v53 + 0], v54
        v55: ptr = scalar_slot_addr ss0
        v56: i64 = const.i64 48
        v57: ptr = ptr_add v55, v56
        v58: ptr = scalar_slot_addr ss0
        v59: i64 = const.i64 56
        v60: ptr = ptr_add v58, v59
        v61: i64 = load.i64 [v60 + 0]
        v62: i64 = load.i64 [v57 + 0]
        v63: i64 = sub v62, v61
        store.i64 [v43 + 0], v63
        exn_pop ex0
        v64: ptr = scalar_slot_addr ss0
        v65: i64 = const.i64 40
        v66: ptr = ptr_add v64, v65
        v67: ptr = scalar_slot_addr ss0
        v68: i64 = const.i64 64
        v69: ptr = ptr_add v67, v68
        v70: i64 = load.i64 [v66 + 0]
        store.i64 [v69 + 0], v70
        v71: ptr = scalar_slot_addr ss0
        v72: i64 = const.i64 72
        v73: ptr = ptr_add v71, v72
        v74: ptr = scalar_slot_addr ss0
        v75: i64 = const.i64 64
        v76: ptr = ptr_add v74, v75
        v77: i64 = load.i64 [v76 + 0]
        store.i64 [v73 + 0], v77
        v78: ptr = scalar_slot_addr ss0
        v79: i64 = const.i64 8
        v80: ptr = ptr_add v78, v79
        v81: ptr = scalar_slot_addr ss0
        v82: i64 = const.i64 72
        v83: ptr = ptr_add v81, v82
        v84: i64 = load.i64 [v83 + 0]
        store.i64 [v80 + 0], v84
        jump bb1
      bb8:
        v86: gcptr = rt_call stag_take_pending_exn()
        v87: ptr = frame_addr
        store.gcptr [v87 + 0], v86
        v88: ptr = frame_addr
        v89: gcptr = load.gcptr [v88 + 0]
        v90: i64 = rt_call stag_exn_id(v89)
        v91: i64 = const.i64 4
        v92: i8 = icmp.eq v90, v91
        br v92, bb11, bb10
      bb9:
        v85: ptr = static_addr s2
        rt_call stag_match_failure(v85)
        unreachable
      bb10:
        v104: ptr = frame_addr
        v105: gcptr = load.gcptr [v104 + 0]
        raise v105
      bb11:
        v93: ptr = addrspace_cast.raw v89
        v94: i64 = const.i64 8
        v95: ptr = ptr_add v93, v94
        v96: ptr = scalar_slot_addr ss0
        v97: i64 = const.i64 80
        v98: ptr = ptr_add v96, v97
        v99: i64 = load.i64 [v95 + 0]
        store.i64 [v98 + 0], v99
        v100: ptr = scalar_slot_addr ss0
        v101: i64 = const.i64 80
        v102: ptr = ptr_add v100, v101
        v103: i64 = load.i64 [v102 + 0]
        store.i64 [v4 + 0], v103
        jump bb12
      bb12:
        jump bb4
    }
    |}]
;;

let%expect_test "let mut, ptr, box, and Unsafe.assume_global" =
  let prog =
    lower_and_verify_exn
      {|
let mut global_count = 0

let mutate (_ : unit) =
  let mut x = 1 in
  let p = Ptr.make (10, 20) in
  let b = Box.make 5 in
  x <- Int.add x b.*;
  p.* <- (x, 30);
  global_count <- Int.add global_count x;
  let r =
    region_ (
      let s = stack_ (Box.make 9) in
      let g = Unsafe.assume_global s.* in
      g
    )
  in
  match p.* with
  | a, _ -> Int.add (Int.add a r) global_count
|}
  in
  let fn = find_fn_exn prog "mutate" in
  let has_global_access =
    has_op fn ~f:(function
      | Global_addr _ -> true
      | _ -> false)
  in
  print_s
    [%message
      (has_global_access : bool)
        ~globals:(Map.length prog.globals : int)
        ~init_fns:(List.length prog.init_fns : int)];
  [%expect {| ((has_global_access true) (globals 2) (init_fns 1)) |}]
;;

let%expect_test "strings and I/O primitives" =
  let prog =
    lower_and_verify_exn
      {|
let greet name =
  let msg = String.append "hello, " name in
  print_endline msg;
  print_int (String.length msg);
  print_char (String.get msg 0);
  flush ()
|}
  in
  let fn = find_fn_exn prog "greet" in
  let rt_calls =
    Array.to_list fn.blocks
    |> List.concat_map ~f:(fun bb ->
      Array.to_list bb.instrs
      |> List.filter_map ~f:(fun ins ->
        match ins.op with
        | Runtime_call { fn; _ } -> Some (Core_ir.Runtime_fn.c_name fn)
        | _ -> None))
  in
  print_s [%message (rt_calls : string list)];
  [%expect
    {|
    (rt_calls
     (stag_string_append stag_print_endline stag_string_len stag_print_int
      stag_string_get stag_print_char stag_flush))
    |}]
;;

let%expect_test "external C function calls" =
  let prog =
    lower_and_verify_exn
      {|
external c_abs : C.int -> C.int = "abs"
external c_strlen : string -> C.size_t = "strlen"

let call_c (_ : unit) =
  let a = c_abs (-42) in
  let n = c_strlen "hello" in
  Int.add a n
|}
  in
  let externs =
    Array.to_list prog.externs
    |> List.map ~f:(fun (e : Core_ir.Extern_decl.t) ->
      ( e.symbol
      , List.map e.param_tys ~f:Core_ir.Ty.to_string
      , Option.map e.ret_ty ~f:Core_ir.Ty.to_string ))
  in
  let extern_call_fns =
    Map.data prog.functions
    |> List.filter_map ~f:(fun fn ->
      if has_op fn ~f:(function
           | Extern_c_call _ -> true
           | _ -> false)
      then Some fn.name
      else None)
  in
  print_s
    [%message
      (externs : (string * string list * string option) list)
        (extern_call_fns : string list)];
  print_fn prog "extern_abs_apply_0";
  [%expect
    {|
    ((externs ((abs (i32) (i32)) (strlen (ptr) (i64))))
     (extern_call_fns (call_c extern_abs_apply_0 extern_strlen_apply_0)))
    fn @extern_abs_apply_0(fn6) (v0: gcptr, v1: i64) -> i64 [scalars=[ss0:8@8, ss1:8@8], frame=8B[0]] {
      bb0:
        v2: ptr = frame_addr
        store.gcptr [v2 + 0], v0
        v3: ptr = scalar_slot_addr ss0
        store.i64 [v3 + 0], v1
        v4: ptr = frame_addr
        v5: gcptr = load.gcptr [v4 + 0]
        v6: ptr = addrspace_cast.raw v5
        v7: i64 = const.i64 8
        v8: ptr = ptr_add v6, v7
        v9: ptr = scalar_slot_addr ss1
        v10: i64 = load.i64 [v3 + 0]
        v11: i64 = const.i64 -2147483648
        v12: i8 = icmp.slt v10, v11
        v13: i64 = const.i64 2147483647
        v14: i8 = icmp.sgt v10, v13
        v15: i8 = or v12, v14
        br v15, bb1, bb2
      bb1:
        v16: i64 = const.i64 2
        v17: ptr = static_addr s1
        v18: gcptr = rt_call stag_alloc_exn_string(v16, v17)
        raise v18
      bb2:
        v19: i32 = trunc.i32 v10
        rt_call stag_flush()
        v20: i32 = extern_call extern.abs(ext0)(v19)
        v21: i64 = sext.i64 v20
        store.i64 [v9 + 0], v21
        v22: i64 = load.i64 [v9 + 0]
        ret v22
    }
    |}]
;;

let%expect_test "runtime quote lowers and verifies" =
  let prog =
    lower_and_verify_exn {|
let make_code (_ : unit) = .< Int.add 1 2 >.
|}
  in
  let make_code = find_fn_exn prog "make_code" in
  let calls_quote_build =
    has_op make_code ~f:(function
      | Runtime_call { fn = Quote_build; _ } -> true
      | _ -> false)
  in
  print_s [%message (calls_quote_build : bool)];
  [%expect {| (calls_quote_build true) |}]
;;

let%expect_test "stack_ partial intrinsic allocates closure in region and \
                 saturated result on heap"
  =
  let prog =
    lower_and_verify_exn
      {|
let make_arr (_ : unit) =
  let mk = stack_ (Array.make 5) in
  let res = mk 42 in
  res
|}
  in
  let make_arr = find_fn_exn prog "make_arr" in
  let apply_1 = find_fn_exn prog "intrinsic_Array.make_apply_1" in
  let partial_uses_region_alloc =
    has_op make_arr ~f:(function
      | Region_alloc _ -> true
      | _ -> false)
  in
  let saturated_uses_gc_alloc =
    has_op apply_1 ~f:(function
      | Gc_alloc _ -> true
      | _ -> false)
  in
  let saturated_uses_region_alloc =
    has_op apply_1 ~f:(function
      | Region_alloc _ -> true
      | _ -> false)
  in
  print_s
    [%message
      (partial_uses_region_alloc : bool)
        (saturated_uses_gc_alloc : bool)
        (saturated_uses_region_alloc : bool)];
  [%expect
    {|
    ((partial_uses_region_alloc true) (saturated_uses_gc_alloc true)
     (saturated_uses_region_alloc false))
    |}]
;;

let%expect_test "exclave_ inside explicit region_ targets fn_region without \
                 marking uses_caller_region"
  =
  let prog =
    lower_and_verify_exn
      {|
let g (n : int) =
  let r = region_ (exclave_ (stack_ (Box.make n))) in
  match Int.le n 0 with
  | true -> r.*
  | false -> g (Int.sub n 1)

let caller (_ : unit) = g 10
let caller_nontail (_ : unit) = Int.add (g 10) 1
|}
  in
  let g_fn = find_fn_exn prog "g" in
  let caller_fn = find_fn_exn prog "caller" in
  let caller_nontail_fn = find_fn_exn prog "caller_nontail" in
  (* In g, bb1 is the loop header; fn_region must be entered at bb1 and exited
     + cleared on the self-tail jump back to bb1. *)
  let g_loop_header_enters_region =
    Array.exists g_fn.blocks.(1).instrs ~f:(fun ins ->
      match ins.op with
      | Region_enter -> true
      | _ -> false)
  in
  let g_clears_all_dead_ptrs =
    has_op g_fn ~f:(function
      | Clear_all_dead_region_ptrs -> true
      | _ -> false)
  in
  let g_jumps_to_loop_header =
    has_term g_fn ~f:(function
      | Jump { target; _ } -> Core_ir.Block_id.to_int target = 1
      | _ -> false)
  in
  (* Because g's exclave_ only exited the inner region_, g must NOT be marked
     uses_caller_region, so neither [caller] nor [caller_nontail] needs
     region_enter, and [caller] can tail-call g. *)
  let caller_enters_region =
    has_op caller_fn ~f:(function
      | Region_enter -> true
      | _ -> false)
  in
  let caller_nontail_enters_region =
    has_op caller_nontail_fn ~f:(function
      | Region_enter -> true
      | _ -> false)
  in
  let caller_tail_calls_g =
    has_term caller_fn ~f:(function
      | Tail_call { callee = Direct fid; _ } ->
        String.equal (Map.find_exn prog.functions fid).name "g"
      | _ -> false)
  in
  print_s
    [%message
      (g_loop_header_enters_region : bool)
        (g_clears_all_dead_ptrs : bool)
        (g_jumps_to_loop_header : bool)
        (caller_enters_region : bool)
        (caller_nontail_enters_region : bool)
        (caller_tail_calls_g : bool)];
  [%expect
    {|
    ((g_loop_header_enters_region true) (g_clears_all_dead_ptrs true)
     (g_jumps_to_loop_header true) (caller_enters_region false)
     (caller_nontail_enters_region false) (caller_tail_calls_g true))
    |}]
;;

let%expect_test "Self_closure with pointer captures guards Region_alloc vs \
                 Gc_alloc with stag_data_stack_contains"
  =
  let prog =
    lower_and_verify_exn
      {|
let apply_local (f : int -> int @ local) x = f x

let run (n : int) =
  let b = stack_ (Box.make 10) in
  let loop (k : int) : int =
    match Int.le k 0 with
    | true -> b.*
    | false ->
      let r = apply_local loop (Int.sub k 1) in
      r
  in
  let res = loop n in
  res
|}
  in
  let loop_fn = find_fn_exn prog "loop" in
  let has_ds_check =
    has_op loop_fn ~f:(function
      | Runtime_call { fn = Data_stack_contains; _ } -> true
      | _ -> false)
  in
  let has_region_alloc =
    has_op loop_fn ~f:(function
      | Region_alloc _ -> true
      | _ -> false)
  in
  let has_gc_alloc =
    has_op loop_fn ~f:(function
      | Gc_alloc _ -> true
      | _ -> false)
  in
  print_s
    [%message
      (has_ds_check : bool) (has_region_alloc : bool) (has_gc_alloc : bool)];
  [%expect
    {| ((has_ds_check true) (has_region_alloc true) (has_gc_alloc true)) |}]
;;

let%expect_test "build_callable_apply_chain guards pointer-capturing partials \
                 with stag_data_stack_contains"
  =
  let prog =
    lower_and_verify_exn
      {|
let get_elem (arr : array[int]) (i : int) =
  let getter = Array.get in
  getter arr i
|}
  in
  let apply_0 = find_fn_exn prog "intrinsic_Array.get_apply_0" in
  let has_ds_check =
    has_op apply_0 ~f:(function
      | Runtime_call { fn = Data_stack_contains; _ } -> true
      | _ -> false)
  in
  let has_region_alloc =
    has_op apply_0 ~f:(function
      | Region_alloc _ -> true
      | _ -> false)
  in
  let has_gc_alloc =
    has_op apply_0 ~f:(function
      | Gc_alloc _ -> true
      | _ -> false)
  in
  print_s
    [%message
      (has_ds_check : bool) (has_region_alloc : bool) (has_gc_alloc : bool)];
  [%expect
    {| ((has_ds_check true) (has_region_alloc true) (has_gc_alloc true)) |}]
;;

let%expect_test "array pattern with always-failing element pattern does not \
                 crash"
  =
  let prog =
    lower_and_verify_exn
      {|
type empty = |
type t = A of empty | B

let f (arr : array[t]) =
  match arr with
  | [| A _; x |] -> 1
  | _ -> 0
|}
  in
  let fn = find_fn_exn prog "f" in
  let has_blocks = Array.length fn.blocks > 0 in
  print_s [%message (has_blocks : bool)];
  [%expect {| (has_blocks true) |}]
;;

let%expect_test "a bench's constants and argument are opaque to the optimiser" =
  let prog =
    with_driver
      {|
let sq x = Int.mul x x
let k = 7
let%bench "sq" = sq 5
let%bench "sqk" = sq k
let%bench "sqn" n in [5] = sq n
|}
      ~f:(fun rt checked ~toplevels ->
        Core_ir.Lower.with_harness
          (Runtime_eval.lower rt)
          ~state:(Runtime_eval.runtime_state rt)
          ~toplevels
          (Bench_server
             (List.concat_map checked.program.benches ~f:(fun bench ->
                match bench.param with
                | None ->
                  [ { Core_ir.Lower.Harness.Bench_session.param = None
                    ; body = bench.body
                    }
                  ]
                | Some (ident, args) ->
                  List.map args ~f:(fun arg ->
                    { Core_ir.Lower.Harness.Bench_session.param =
                        Some (ident, arg)
                    ; body = bench.body
                    }))))
        |> Or_error.ok_exn
        |> fun (program, _, _) -> program)
  in
  Or_error.ok_exn (Core_ir.Verify.check_program prog);
  List.iter [ "bench_body_0"; "bench_body_1"; "bench_body_2" ] ~f:(fun name ->
    print_fn prog name);
  [%expect
    {|
    fn @bench_body_0(fn2) () -> void [scalars=[ss0:8@8, ss1:8@8]] {
      bb0:
        v0: ptr = scalar_slot_addr ss1
        v1: ptr = scalar_slot_addr ss0
        v2: i64 = const.i64 5
        store.i64 [v1 + 0], v2
        opaque v1
        v3: ptr = scalar_slot_addr ss0
        v4: i64 = load.i64 [v3 + 0]
        v5: i64 = call @sq(fn0)(v4)
        store.i64 [v0 + 0], v5
        opaque v0
        ret
    }
    fn @bench_body_1(fn4) () -> void [scalars=[ss0:8@8, ss1:8@8]] {
      bb0:
        v0: ptr = scalar_slot_addr ss1
        v1: ptr = scalar_slot_addr ss0
        v2: ptr = global_addr $k(g0)
        v3: i64 = load.i64 [v2 + 0]
        store.i64 [v1 + 0], v3
        opaque v1
        v4: ptr = scalar_slot_addr ss0
        v5: i64 = load.i64 [v4 + 0]
        v6: i64 = call @sq(fn0)(v5)
        store.i64 [v0 + 0], v6
        opaque v0
        ret
    }
    fn @bench_body_2(fn6) (v0: ptr) -> void [scalars=[ss0:16@8, ss1:8@8]] {
      bb0:
        v1: ptr = scalar_slot_addr ss0
        v2: i64 = load.i64 [v0 + 0]
        store.i64 [v1 + 0], v2
        opaque v1
        v3: ptr = scalar_slot_addr ss1
        v4: ptr = scalar_slot_addr ss0
        v5: i64 = const.i64 8
        v6: ptr = ptr_add v4, v5
        v7: ptr = scalar_slot_addr ss0
        v8: i64 = load.i64 [v7 + 0]
        store.i64 [v6 + 0], v8
        v9: ptr = scalar_slot_addr ss0
        v10: i64 = const.i64 8
        v11: ptr = ptr_add v9, v10
        v12: i64 = load.i64 [v11 + 0]
        v13: i64 = call @sq(fn0)(v12)
        store.i64 [v3 + 0], v13
        opaque v3
        ret
    }
    |}]
;;

let%expect_test "Caller_region partial-application closure uses Region_alloc \
                 and zero Gc_alloc"
  =
  let prog =
    lower_and_verify_exn
      {|
let add (x : int @ local) (y : int) : int = Int.add x y

let apply1
    (f : int @ local -> (int -> int) @ local)
    (x : int @ local)
  : (int -> int) @ local
  =
  exclave_ (f x)

let run (n : int) : int =
  let f = apply1 add n in
  let r = f 1 in
  r
|}
  in
  let apply_0 = find_fn_exn prog "add_apply_0" in
  let has_region_alloc =
    has_op apply_0 ~f:(function
      | Region_alloc _ -> true
      | _ -> false)
  in
  let has_gc_alloc =
    has_op apply_0 ~f:(function
      | Gc_alloc _ -> true
      | _ -> false)
  in
  print_s [%message (has_region_alloc : bool) (has_gc_alloc : bool)];
  [%expect {| ((has_region_alloc true) (has_gc_alloc false)) |}]
;;

let%expect_test "intrinsic and extern memo tables distinguish distinct types \
                 and deduplicate identical signatures"
  =
  let prog =
    with_driver
      {|
external ext_a : int -> int = "my_ext"
external ext_b : int -> int = "my_ext"

module M1 = struct
  type t = { x : int }
end

module M2 = struct
  type t = { y : int }
end

let run_m1 (c : <M1.t>{}) =
  let r = Stag.Code.run in
  r c

let run_m2 (c : <M2.t>{}) =
  let r = Stag.Code.run in
  r c

let pop_int1 (a : array[int]) =
  let p = Array.pop in
  p a

let pop_int2 (a : array[int]) =
  let p = Array.pop in
  p a

let pop_str (a : array[string]) =
  let p = Array.pop in
  p a

let use_ext (n : int) =
  let f = ext_a in
  let g = ext_b in
  Int.add (f n) (g n)
|}
      ~f:(fun rt _ ~toplevels ->
        Core_ir.Lower.of_lower
          (Runtime_eval.lower rt)
          ~state:(Runtime_eval.runtime_state rt)
          ~toplevels
          ~runtime_codegen:{ program = ""; lib = "" }
          ()
        |> Or_error.ok_exn)
  in
  Or_error.ok_exn (Core_ir.Verify.check_program prog);
  let extern_count = Array.length prog.externs in
  let ext_apply_fns =
    Map.data prog.functions
    |> List.filter ~f:(fun (fn : Core_ir.Fn.t) ->
      String.is_prefix fn.name ~prefix:"extern_my_ext_apply_")
    |> List.length
  in
  let run_apply_fns =
    Map.data prog.functions
    |> List.filter ~f:(fun (fn : Core_ir.Fn.t) ->
      String.is_prefix fn.name ~prefix:"intrinsic_Stag.Code.run_apply_")
    |> List.length
  in
  let pop_apply_fns =
    Map.data prog.functions
    |> List.filter ~f:(fun (fn : Core_ir.Fn.t) ->
      String.is_prefix fn.name ~prefix:"intrinsic_Array.pop_apply_")
    |> List.length
  in
  print_s
    [%message
      (extern_count : int)
        (ext_apply_fns : int)
        (run_apply_fns : int)
        (pop_apply_fns : int)];
  [%expect
    {| ((extern_count 1) (ext_apply_fns 1) (run_apply_fns 2) (pop_apply_fns 2)) |}]
;;

(* The functions of [source] once lowered, by name: all its specializations. *)
let with_fns source ~f =
  with_driver source ~f:(fun rt _ ~toplevels ->
    let lower = Runtime_eval.lower rt in
    ignore
      (Core_ir.Lower.of_lower
         lower
         ~state:(Runtime_eval.runtime_state rt)
         ~toplevels
         ~extra_exprs:[]
         ()
       |> Or_error.ok_exn
       : Core_ir.Program.t);
    f (fun name ->
      List.filter (Runtime_eval.Lower.fns lower) ~f:(fun fn ->
        String.equal fn.name name)))
;;

let%expect_test "region summaries have every callee summarised before or with \
                 its callers"
  =
  with_fns
    {|
let leaf (x : int) = exclave_ [| x |]
let caller (x : int) = let a @ local = leaf x in Int.add (Array.length a) 0
let main = print_int (caller 1)
|}
    ~f:(fun fns ->
      let leaves = fns "leaf" in
      let callers = fns "caller" in
      let module Region_summary = Core_ir.Region_summary in
      let show name summary =
        print_s
          [%message
            name
              ~_:
                (List.map callers ~f:(fun caller ->
                   ( Region_summary.needs_region summary caller.id
                   , Region_summary.uses_caller_region summary caller.id ))
                 : (bool * bool) list)]
      in
      show "together" (Region_summary.compute (leaves @ callers));
      let summary = Region_summary.compute leaves in
      Region_summary.extend summary callers;
      show "callees first" summary;
      let show_raise name f =
        print_s
          [%message
            name
              ~_:
                (Or_error.try_with f
                 |> Result.error
                 |> Option.map ~f:Error.sexp_of_t
                 : Sexp.t option)]
      in
      show_raise "callees missing" (fun () ->
        ignore (Region_summary.compute callers : Region_summary.t));
      show_raise "callers added without their callees" (fun () ->
        Region_summary.extend (Region_summary.compute []) callers);
      show_raise "a function not summarised" (fun () ->
        ignore
          (Region_summary.needs_region
             (Region_summary.compute [])
             (List.hd_exn leaves).id
           : bool)));
  [%expect
    {|
    (together ((true false) (true false)))
    ("callees first" ((true false) (true false)))
    ("callees missing"
     (("Region_summary.extend: a callee neither summarised nor added" (callee 2))))
    ("callers added without their callees"
     (("Region_summary.extend: a callee neither summarised nor added" (callee 2))))
    ("a function not summarised"
     (("Region_summary: a function not summarised" needs_region (id 0))))
    |}]
;;

let%expect_test "Core_ir.Verify and Local_provenance accept unsized heap and \
                 stack_ packages"
  =
  let prog =
    lower_and_verify_exn
      {|
module type WORKER = sig
  type t : unsized
  val mut state : t
  val fresh : t
  val step : ptr[t] @ local -> int
  val peek : ptr[t] @ local read_only -> int
end

type payload = { n : int; label : string }

let make_heap (k : int) : (module WORKER) =
  (module struct
    type t = payload
    let mut state = { n = k; label = "heap" }
    let fresh = { n = Int.add k 10; label = "fresh" }
    let step (p : ptr[t] @ local) =
      let v = p.*.n in
      p.* <- { n = Int.add v 1; label = p.*.label };
      v
    let peek (p : ptr[t] @ local read_only) = p.*.n
  end : WORKER)

module type LOCAL_WORKER = sig
  type t : unsized
  val mut state : t
  val tag : int
  val step : ptr[t] @ local -> int
end

let run_local (k : int) : int =
  region_ (
    let p =
      stack_ (module struct
        type t = payload
        let mut state = { n = k; label = "stack" }
        let tag = Int.add k 5
        let step (p : ptr[t] @ local) =
          let v = p.*.n in
          p.* <- { n = Int.add v 1; label = p.*.label };
          v
      end : LOCAL_WORKER)
    in
    let module W = (val p) in
    let a = W.step (&W.state) in
    let b = W.step (&W.state) in
    let p_tag = &W.tag in
    Int.add a (Int.add b p_tag.*)
  )

let%expect_test "check" =
  let p = make_heap 3 in
  let module W = (val p) in
  let r1 = W.step (&W.state) in
  let r2 = run_local 10 in
  let _ = Int.add r1 r2 in
  ()
|}
  in
  printf
    "verified: functions=%d globals=%d\n"
    (Map.length prog.functions)
    (Map.length prog.globals);
  [%expect {| verified: functions=12 globals=0 |}]
;;

let%expect_test "core_ir lower cleanly rejects reachable js externals" =
  let show label source =
    match lower_source source with
    | Ok _ -> print_s [%message label "unexpected ok"]
    | Error err -> print_s [%message label (err : Error.t)]
  in
  show
    "direct_call"
    {|
external now : unit -> int = "Date.now" [@@js]
let%expect_test "run" =
  let _ = now () in
  ()
|};
  show
    "first_class_val"
    {|
external log : string -> unit = "console.log" [@@js]
let%expect_test "run" =
  let _ = log in
  ()
|};
  show
    "zero_arg_val"
    {|
external doc : string = "document" [@@js]
let%expect_test "run" =
  let _ = doc in
  ()
|};
  [%expect
    {|
    (direct_call
     (err ("Cannot compile JS external to native code" (symbol Date.now))))
    (first_class_val
     (err ("Cannot compile JS external to native code" (symbol console.log))))
    (zero_arg_val
     (err ("Cannot compile JS external to native code" (symbol document))))
    |}]
;;
