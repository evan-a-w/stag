open! Import

let tests_dir = "../../../tests"
let bench_dir = "../../../bench/programs"

(* Deterministic limits only: a wall-clock limit fails whenever the machine is
   loaded, and fuel bounds a runaway evaluation as surely. *)
let corpus_limits =
  { Limits.fuel = Some 100_000_000
  ; max_depth = Some 100_000
  ; time_limit = None
  }
;;

let sorted_stag_files dir =
  Stdlib.Sys.readdir dir
  |> Array.to_list
  |> List.filter ~f:(String.is_suffix ~suffix:".stag")
  |> List.sort ~compare:String.compare
;;

let read_source_file ~dir filename =
  let full_path = Filename.concat dir filename in
  { Source_file.path = filename; contents = In_channel.read_all full_path }
;;

let non_prelude_toplevels (driver : Driver.t) =
  List.concat_map (Driver.checked driver).program.sccs ~f:(fun scc ->
    scc.members)
  |> List.filter ~f:(fun (top : Typed.Toplevel.t) ->
    match Typed.Toplevel_ident.name top.ident with
    | { module_ = { root = Prelude | Self _ | Local _; _ }; _ } -> false
    | { module_ = { root = Program; _ }; _ } -> true)
;;

let error_summary err =
  match Runtime_error.of_error err with
  | Some re ->
    let kind_tag =
      match re.kind with
      | Message _ -> "Message"
      | Raised _ -> "Raised"
      | Reached_error -> "Reached_error"
      | Exited code -> sprintf "Exited(%d)" code
      | Abstract_type { name; _ } ->
        sprintf "Abstract_type(%s)" (Canonical_name.to_string name)
    in
    kind_tag, Runtime_error.message re, Loc.to_string re.loc
  | None -> "Other", Error.to_string_hum err, ""
;;

let check_runtime_invariants
  ?(require_zero_roots = false)
  ~context
  (rt : Runtime_eval.t)
  =
  let depth = Runtime_eval.shadow_stack_depth rt in
  if depth <> 0
  then
    raise_s
      [%message "Non-zero shadow_stack_depth" (context : string) (depth : int)];
  if require_zero_roots
  then (
    let roots = Runtime_eval.live_root_count rt in
    if roots <> 0
    then
      raise_s
        [%message "Non-zero live_root_count" (context : string) (roots : int)]);
  (match Runtime_eval.check_invariants rt with
   | Ok () -> ()
   | Error err ->
     raise_s
       [%message
         "check_invariants failed before collect"
           (context : string)
           (err : Error.t)]);
  let _stats = Runtime_eval.collect rt in
  match Runtime_eval.check_invariants rt with
  | Ok () -> ()
  | Error err ->
    raise_s
      [%message
        "check_invariants failed after collect"
          (context : string)
          (err : Error.t)]
;;

let compare_toplevels ~file ~(tw_driver : Driver.t) ~(rt_driver : Driver.t) =
  let tw_tops = non_prelude_toplevels tw_driver in
  let rt_tops = non_prelude_toplevels rt_driver in
  let tw_names =
    List.map tw_tops ~f:(fun t -> Typed.Toplevel_ident.name t.ident)
  in
  let rt_names =
    List.map rt_tops ~f:(fun t -> Typed.Toplevel_ident.name t.ident)
  in
  if not ([%equal: Canonical_name.t list] tw_names rt_names)
  then
    raise_s
      [%message
        "Toplevel list mismatch"
          (file : string)
          (tw_names : Canonical_name.t list)
          (rt_names : Canonical_name.t list)];
  let tw_interp = Driver.interpreter tw_driver in
  let rt = Runtime_eval.of_interpreter (Driver.interpreter rt_driver) in
  let compared = ref 0 in
  List.iter2_exn tw_tops rt_tops ~f:(fun tw_top rt_top ->
    let tw_res =
      Interpreter.find
        tw_interp
        ~ident:(Typed.Toplevel_ident.to_ident tw_top.ident)
    in
    let rt_res =
      Runtime_eval.find rt ~ident:(Typed.Toplevel_ident.to_ident rt_top.ident)
    in
    match tw_res, rt_res with
    | Error _, Error _ -> ()
    | Ok tw_val, Ok rt_val ->
      Exn.protect
        ~finally:(fun () -> Value.release rt_val)
        ~f:(fun () ->
          incr compared;
          let tw_hum = Interpreter.Value.to_string_hum tw_val in
          let rt_hum = Value.to_string_hum rt_val in
          if not (String.equal tw_hum rt_hum)
          then
            raise_s
              [%message
                "Toplevel to_string_hum mismatch"
                  (file : string)
                  ~name:
                    (Typed.Toplevel_ident.name tw_top.ident : Canonical_name.t)
                  (tw_hum : string)
                  (rt_hum : string)];
          let tw_sexp = Interpreter.Value.sexp_of_t tw_val in
          let rt_sexp = Value.sexp_of_t rt_val in
          if not (Sexp.equal tw_sexp rt_sexp)
          then
            raise_s
              [%message
                "Toplevel sexp_of_t mismatch"
                  (file : string)
                  ~name:
                    (Typed.Toplevel_ident.name tw_top.ident : Canonical_name.t)
                  (tw_sexp : Sexp.t)
                  (rt_sexp : Sexp.t)])
    | Ok tw_val, Error err ->
      raise_s
        [%message
          "Runtime_eval missing evaluated toplevel"
            (file : string)
            ~name:(Typed.Toplevel_ident.name tw_top.ident : Canonical_name.t)
            ~tw:(Interpreter.Value.to_string_hum tw_val : string)
            (err : Error.t)]
    | Error err, Ok rt_val ->
      let rt_hum = Value.to_string_hum rt_val in
      Value.release rt_val;
      raise_s
        [%message
          "Treewalk missing evaluated toplevel"
            (file : string)
            ~name:(Typed.Toplevel_ident.name rt_top.ident : Canonical_name.t)
            (rt_hum : string)
            (err : Error.t)]);
  !compared
;;

let run_file_diff ?rt_interpreter ~dir filename =
  let rt_interpreter =
    Option.value rt_interpreter ~default:Runtime_eval.interpreter
  in
  let source_file = read_source_file ~dir filename in
  let tw_out = Buffer.create 256 in
  let rt_out = Buffer.create 256 in
  let tw_checked =
    Driver.check_files
      ~interpreter:Treewalk.interpreter
      ~limits:corpus_limits
      ~output:(Buffer.add_string tw_out)
      [ source_file ]
  in
  let rt_checked =
    Driver.check_files
      ~interpreter:rt_interpreter
      ~limits:corpus_limits
      ~output:(Buffer.add_string rt_out)
      [ source_file ]
  in
  match tw_checked, rt_checked with
  | Error tw_errs, Error rt_errs ->
    let tw_s = [%sexp (tw_errs : Driver.Error.t list)] in
    let rt_s = [%sexp (rt_errs : Driver.Error.t list)] in
    if not (Sexp.equal tw_s rt_s)
    then
      raise_s
        [%message
          "Check error mismatch"
            (filename : string)
            (tw_s : Sexp.t)
            (rt_s : Sexp.t)];
    `Check_error (List.length tw_errs)
  | Ok _, Error rt_errs ->
    raise_s
      [%message
        "Runtime_eval check failed while Treewalk succeeded"
          (filename : string)
          (rt_errs : Driver.Error.t list)]
  | Error tw_errs, Ok rt_driver ->
    Runtime_eval.destroy
      (Runtime_eval.of_interpreter (Driver.interpreter rt_driver));
    raise_s
      [%message
        "Runtime_eval check succeeded while Treewalk failed"
          (filename : string)
          (tw_errs : Driver.Error.t list)]
  | Ok tw_driver, Ok rt_driver ->
    let rt = Runtime_eval.of_interpreter (Driver.interpreter rt_driver) in
    Exn.protect
      ~finally:(fun () -> Runtime_eval.destroy rt)
      ~f:(fun () ->
        let tw_eval = Driver.eval ~limits:corpus_limits tw_driver in
        let rt_eval = Driver.eval ~limits:corpus_limits rt_driver in
        (match tw_eval, rt_eval with
         | Ok (), Ok () -> ()
         | Error tw_err, Error rt_err ->
           let tw_sum = error_summary tw_err in
           let rt_sum = error_summary rt_err in
           if not ([%equal: string * string * string] tw_sum rt_sum)
           then
             raise_s
               [%message
                 "Eval error mismatch"
                   (filename : string)
                   (tw_sum : string * string * string)
                   (rt_sum : string * string * string)]
         | Ok (), Error rt_err ->
           raise_s
             [%message
               "Runtime_eval eval failed while Treewalk succeeded"
                 (filename : string)
                 (rt_err : Error.t)]
         | Error tw_err, Ok () ->
           raise_s
             [%message
               "Runtime_eval eval succeeded while Treewalk failed"
                 (filename : string)
                 (tw_err : Error.t)]);
        let tw_stdout = Buffer.contents tw_out in
        let rt_stdout = Buffer.contents rt_out in
        if not (String.equal tw_stdout rt_stdout)
        then
          raise_s
            [%message
              "Stdout mismatch"
                (filename : string)
                (tw_stdout : string)
                (rt_stdout : string)];
        let tw_tests = Expect_test_runner.run ~limits:corpus_limits tw_driver in
        let rt_tests = Expect_test_runner.run ~limits:corpus_limits rt_driver in
        let tw_tests_s =
          [%sexp (tw_tests : Expect_test_runner.Test_result.t list)]
        in
        let rt_tests_s =
          [%sexp (rt_tests : Expect_test_runner.Test_result.t list)]
        in
        if not (Sexp.equal tw_tests_s rt_tests_s)
        then
          raise_s
            [%message
              "Expect test results mismatch"
                (filename : string)
                (tw_tests_s : Sexp.t)
                (rt_tests_s : Sexp.t)];
        let failed_tests =
          List.filter rt_tests ~f:(Fn.non Expect_test_runner.Test_result.passed)
        in
        if not (List.is_empty failed_tests)
        then
          raise_s
            [%message
              "Expect test failed"
                (filename : string)
                (failed_tests : Expect_test_runner.Test_result.t list)];
        let tops_compared =
          compare_toplevels ~file:filename ~tw_driver ~rt_driver
        in
        check_runtime_invariants ~context:filename rt;
        `Ok (List.length rt_tests, tops_compared))
;;

let%expect_test "direct calls to synthesised Copy initialise its global once" =
  let file = "pair.stag" in
  let contents = {|
    let a = copy (1, 2)
    let b = copy (3, 4)
  |} in
  let check interpreter =
    match
      Driver.check_files ~interpreter [ { Source_file.path = file; contents } ]
    with
    | Ok driver -> driver
    | Error errors -> raise_s [%sexp (errors : Driver.Error.t list)]
  in
  let tw_driver = check Treewalk.interpreter in
  let rt_driver = check Runtime_eval.interpreter in
  let rt = Runtime_eval.of_interpreter (Driver.interpreter rt_driver) in
  Exn.protect
    ~finally:(fun () -> Runtime_eval.destroy rt)
    ~f:(fun () ->
      Or_error.ok_exn (Driver.eval tw_driver);
      Or_error.ok_exn (Driver.eval rt_driver);
      let checked = non_prelude_toplevels rt_driver in
      let order = Driver.eval_order rt_driver in
      let scheduled_once =
        List.count checked ~f:(fun top ->
          List.count order ~f:(Typed.Toplevel_ident.equal top.ident) = 1)
      in
      let compared = compare_toplevels ~file ~tw_driver ~rt_driver in
      let checked = List.length checked in
      print_s [%message (checked : int) (scheduled_once : int) (compared : int)]);
  [%expect {| ((checked 3) (scheduled_once 3) (compared 3)) |}]
;;

let%expect_test "differential corpus: all tests/*.stag" =
  let files = sorted_stag_files tests_dir in
  let summaries =
    List.map files ~f:(fun file ->
      match Or_error.try_with (fun () -> run_file_diff ~dir:tests_dir file) with
      | Ok (`Ok (expect_tests, toplevels)) -> file, Ok (expect_tests, toplevels)
      | Ok (`Check_error n) ->
        file, Error (Error.create_s [%message "Check_error" (n : int)])
      | Error err -> file, Error err)
  in
  print_s
    [%message
      "tests/*.stag differential"
        ~files:(List.length summaries : int)
        (summaries : (string * (int * int) Or_error.t) list)];
  [%expect
    {|
    ("tests/*.stag differential" (files 26)
     (summaries
      ((arrays.stag (Ok (9 7))) (basics.stag (Ok (12 8)))
       (code_run.stag (Ok (14 17))) (core_basics.stag (Ok (6 4)))
       (core_derive_copy.stag (Ok (5 21))) (core_derive_sexp.stag (Ok (31 269)))
       (core_exn.stag (Ok (4 5))) (core_list.stag (Ok (18 9)))
       (core_lru.stag (Ok (8 13))) (core_map.stag (Ok (10 27)))
       (core_option.stag (Ok (8 8))) (core_sexp.stag (Ok (15 8)))
       (core_sexp_conv.stag (Ok (10 55))) (core_shadowing.stag (Ok (2 3)))
       (core_string.stag (Ok (10 7))) (evaluation.stag (Ok (9 35)))
       (functor_instances.stag (Ok (2 22))) (functor_interfaces.stag (Ok (1 6)))
       (functor_signatures.stag (Ok (1 6))) (functor_splices.stag (Ok (5 122)))
       (functors.stag (Ok (9 46))) (interfaces.stag (Ok (1 6)))
       (list_literals.stag (Ok (4 3))) (places.stag (Ok (23 9)))
       (sealing.stag (Ok (4 15))) (splice_scope.stag (Ok (8 44))))))
    |}]
;;

let run_bench_file_diff ~iterations filename =
  let source_file = read_source_file ~dir:bench_dir filename in
  let tw_out = Buffer.create 128 in
  let rt_out = Buffer.create 128 in
  let tw_driver =
    Driver.check_files
      ~interpreter:Treewalk.interpreter
      ~limits:corpus_limits
      ~output:(Buffer.add_string tw_out)
      [ source_file ]
    |> Result.ok
    |> Option.value_exn
  in
  let rt_driver =
    Driver.check_files
      ~interpreter:Runtime_eval.interpreter
      ~limits:corpus_limits
      ~output:(Buffer.add_string rt_out)
      [ source_file ]
    |> Result.ok
    |> Option.value_exn
  in
  let rt = Runtime_eval.of_interpreter (Driver.interpreter rt_driver) in
  let tw =
    Interpreter.state (Driver.interpreter tw_driver) Treewalk.type_id
    |> Option.value_exn
  in
  Exn.protect
    ~finally:(fun () -> Runtime_eval.destroy rt)
    ~f:(fun () ->
      Or_error.ok_exn (Driver.eval ~limits:corpus_limits tw_driver);
      Or_error.ok_exn (Driver.eval ~limits:corpus_limits rt_driver);
      let tw_tests = Expect_test_runner.run ~limits:corpus_limits tw_driver in
      let rt_tests = Expect_test_runner.run ~limits:corpus_limits rt_driver in
      if not
           (Sexp.equal
              [%sexp (tw_tests : Expect_test_runner.Test_result.t list)]
              [%sexp (rt_tests : Expect_test_runner.Test_result.t list)])
      then raise_s [%message "Bench expect test mismatch" (filename : string)];
      if not (List.for_all rt_tests ~f:Expect_test_runner.Test_result.passed)
      then raise_s [%message "Bench expect test failed" (filename : string)];
      ignore (compare_toplevels ~file:filename ~tw_driver ~rt_driver : int);
      check_runtime_invariants ~require_zero_roots:true ~context:filename rt;
      let tw_benches = (Driver.checked tw_driver).program.benches in
      let rt_benches = (Driver.checked rt_driver).program.benches in
      Interpreter.set_limits (Driver.interpreter tw_driver) Limits.unlimited;
      Interpreter.set_limits (Driver.interpreter rt_driver) Limits.unlimited;
      let cases = ref 0 in
      let compare_eval ~label ~tw_bindings ~rt_bindings ~tw_body ~rt_body =
        incr cases;
        let tw_val =
          Treewalk.eval_expr ~bindings:tw_bindings tw tw_body |> Or_error.ok_exn
        in
        let tw_hum = Treewalk.Value.to_string_hum tw_val in
        let tw_sexp = Treewalk.Value.sexp_of_t tw_val in
        for iter = 1 to iterations do
          let rt_val =
            Runtime_eval.eval_expr ~bindings:rt_bindings rt rt_body
            |> Or_error.ok_exn
          in
          Exn.protect
            ~finally:(fun () -> Value.release rt_val)
            ~f:(fun () ->
              let rt_hum = Value.to_string_hum rt_val in
              if not (String.equal tw_hum rt_hum)
              then
                raise_s
                  [%message
                    "Bench to_string_hum mismatch"
                      (filename : string)
                      (label : string)
                      (iter : int)
                      (tw_hum : string)
                      (rt_hum : string)];
              let rt_sexp = Value.sexp_of_t rt_val in
              if not (Sexp.equal tw_sexp rt_sexp)
              then
                raise_s
                  [%message
                    "Bench sexp_of_t mismatch"
                      (filename : string)
                      (label : string)
                      (iter : int)
                      (tw_sexp : Sexp.t)
                      (rt_sexp : Sexp.t)])
        done
      in
      List.iter2_exn tw_benches rt_benches ~f:(fun tw_b rt_b ->
        match tw_b.param, rt_b.param with
        | None, None ->
          compare_eval
            ~label:rt_b.name.txt
            ~tw_bindings:[]
            ~rt_bindings:[]
            ~tw_body:tw_b.body
            ~rt_body:rt_b.body
        | Some (tw_id, tw_args), Some (rt_id, rt_args) ->
          List.iter2_exn tw_args rt_args ~f:(fun tw_arg rt_arg ->
            let tw_v = Treewalk.eval_expr tw tw_arg |> Or_error.ok_exn in
            let rt_v = Runtime_eval.eval_expr rt rt_arg |> Or_error.ok_exn in
            Exn.protect
              ~finally:(fun () -> Value.release rt_v)
              ~f:(fun () ->
                let tw_arg_s = Treewalk.Value.to_string_hum tw_v in
                let rt_arg_s = Value.to_string_hum rt_v in
                if not (String.equal tw_arg_s rt_arg_s)
                then
                  raise_s
                    [%message
                      "Bench arg mismatch"
                        (filename : string)
                        (tw_arg_s : string)
                        (rt_arg_s : string)];
                compare_eval
                  ~label:(sprintf "%s/%s" rt_b.name.txt rt_arg_s)
                  ~tw_bindings:[ tw_id, tw_v ]
                  ~rt_bindings:[ rt_id, rt_v ]
                  ~tw_body:tw_b.body
                  ~rt_body:rt_b.body))
        | _ -> raise_s [%message "Bench param mismatch" (filename : string)]);
      check_runtime_invariants ~require_zero_roots:true ~context:filename rt;
      filename, List.length rt_tests, !cases)
;;

let%expect_test "differential corpus: all bench/programs/*.stag" =
  let files = sorted_stag_files bench_dir in
  let summaries =
    List.map files ~f:(fun file ->
      let iterations = if String.equal file "loops.stag" then 2 else 5 in
      run_bench_file_diff ~iterations file)
  in
  print_s
    [%message
      "bench/programs/*.stag differential"
        ~files:(List.length summaries : int)
        (summaries : (string * int * int) list)];
  [%expect
    {|
    ("bench/programs/*.stag differential" (files 6)
     (summaries
      ((fib.stag 1 3) (loops.stag 1 2) (matching.stag 1 3) (power.stag 1 3)
       (sort.stag 1 3) (strings.stag 1 3))))
    |}]
;;

let run_error_parity
  ?(check_loc = true)
  ?limits
  ?compile_time_c_calls
  ~name
  source
  =
  let program =
    match Parser.program ~file:"err.stag" source with
    | Ok p -> p
    | Error err ->
      raise_s [%message "Parse error" (name : string) (err : Parser.Error.t)]
  in
  let tw_res =
    match
      Driver.check
        ~interpreter:Treewalk.interpreter
        ?limits
        ?compile_time_c_calls
        program
    with
    | Error failed -> `Check_error failed.errors
    | Ok driver ->
      (match Driver.eval ?limits driver with
       | Ok () -> `Ok
       | Error err -> `Eval_error (error_summary err))
  in
  let rt_res =
    match
      Driver.check
        ~interpreter:Runtime_eval.interpreter
        ?limits
        ?compile_time_c_calls
        program
    with
    | Error failed -> `Check_error failed.errors
    | Ok driver ->
      let rt = Runtime_eval.of_interpreter (Driver.interpreter driver) in
      Exn.protect
        ~finally:(fun () -> Runtime_eval.destroy rt)
        ~f:(fun () ->
          let outcome =
            match Driver.eval ?limits driver with
            | Ok () -> `Ok
            | Error err -> `Eval_error (error_summary err)
          in
          check_runtime_invariants ~context:name rt;
          outcome)
  in
  match tw_res, rt_res with
  | `Eval_error (tw_k, tw_m, tw_l), `Eval_error (rt_k, rt_m, rt_l) ->
    let loc_ok = (not check_loc) || String.equal tw_l rt_l in
    if not (String.equal tw_k rt_k && String.equal tw_m rt_m && loc_ok)
    then
      raise_s
        [%message
          "Error parity mismatch"
            (name : string)
            ~tw:((tw_k, tw_m, tw_l) : string * string * string)
            ~rt:((rt_k, rt_m, rt_l) : string * string * string)];
    name, rt_k, rt_m, if check_loc then rt_l else "<any-loc>"
  | `Check_error tw_errs, `Check_error rt_errs ->
    let tw_s = [%sexp (tw_errs : Typecheck_error.t list)] in
    let rt_s = [%sexp (rt_errs : Typecheck_error.t list)] in
    if not (Sexp.equal tw_s rt_s)
    then
      raise_s
        [%message
          "Compile-time error parity mismatch"
            (name : string)
            (tw_s : Sexp.t)
            (rt_s : Sexp.t)];
    let msg =
      List.map rt_errs ~f:(fun e ->
        Sexp.to_string [%sexp (e : Typecheck_error.t)])
      |> String.concat ~sep:"; "
    in
    name, "Compile_time_error", msg, ""
  | _ ->
    raise_s
      [%message
        "Error parity outcome mismatch"
          (name : string)
          (tw_res
           : [ `Ok
             | `Eval_error of string * string * string
             | `Check_error of Typecheck_error.t list
             ])
          (rt_res
           : [ `Ok
             | `Eval_error of string * string * string
             | `Check_error of Typecheck_error.t list
             ])]
;;

let%expect_test "negative and error parity against Treewalk" =
  let cases =
    [ run_error_parity
        ~name:"match_failure"
        {|let x = match 2 with 1 -> 10 [@@warning "-non-exhaustive"]|}
    ; run_error_parity ~name:"div_by_zero" {|let x = Int.div 1 0|}
    ; run_error_parity ~name:"rem_by_zero" {|let x = Int.rem 5 0|}
    ; run_error_parity ~name:"string_get_oob" {|let x = String.get "abc" 5|}
    ; run_error_parity ~name:"string_sub_oob" {|let x = String.sub "abc" 2 5|}
    ; run_error_parity ~name:"char_of_code_oob" {|let x = Char.of_code 300|}
    ; run_error_parity
        ~name:"int_of_string_bad"
        {|let x = Int.of_string_exn "nope"|}
    ; run_error_parity
        ~name:"uncaught_user_exn_0"
        {|exception Boom
let x = raise Boom|}
    ; run_error_parity
        ~name:"uncaught_user_exn_2"
        {|exception Pair_boom of int * string
let x = raise (Pair_boom (7, "hi"))|}
    ; run_error_parity
        ~name:"uncaught_failure"
        {|let x = raise (Failure "bad")|}
    ; run_error_parity ~name:"exit_code" {|let x : int = exit 42|}
    ; run_error_parity
        ~name:"exit_at_compile_time"
        {|let x = .~(let _ : int = exit 1 in .< 0 >.)|}
    ; run_error_parity
        ~name:"argv_at_compile_time"
        {|let x = .~(let _ = argv () in .< 0 >.)|}
    ; run_error_parity
        ~name:"reflect_at_runtime"
        {|type t = int
let x =
  match Stag.Type.expr (type t) with
  | Con (Ref r, _) -> Stag.Type.decl r
  | _ -> None|}
    ; run_error_parity
        ~name:"c_call_at_compile_time_denied"
        {|external c_abs : int -> int = "abs"
let x = .~(let _ = c_abs (-3) in .< 0 >.)|}
    ; run_error_parity
        ~check_loc:false
        ~limits:{ Limits.unlimited with fuel = Some 50 }
        ~name:"fuel_limit"
        {|let loop n = loop (Int.add n 1)
let x = loop 0|}
    ; run_error_parity
        ~check_loc:false
        ~limits:{ Limits.unlimited with max_depth = Some 10 }
        ~name:"depth_limit"
        {|let rec_sum n = Int.add 1 (rec_sum (Int.add n 1))
let x = rec_sum 0|}
    ; run_error_parity
        ~check_loc:false
        ~limits:
          { Limits.unlimited with time_limit = Some (Time_ns.Span.of_int_ns 0) }
        ~name:"time_limit"
        {|let loop n = loop (Int.add n 1)
let x = loop 0|}
    ; run_error_parity
        ~name:"cyclic_toplevel_static"
        {|let a = Int.add b 1
let b = Int.add a 1|}
    ; run_error_parity
        ~name:"cyclic_toplevel_runtime"
        {|let h : int = let k _ = h in k ()|}
    ]
  in
  List.iter cases ~f:(fun (name, kind, msg, loc) ->
    print_s [%message name (kind : string) (msg : string) (loc : string)]);
  (* Reached_error parity via Typed.Expr.Desc.Error *)
  let err_loc = Loc.none in
  let err_expr : Typed.Expr.t =
    { desc = Typed.Expr.Desc.Error []
    ; ty = Type.int
    ; loc = err_loc
    ; made = Typed.Expr.Made.none
    }
  in
  let tw = Treewalk.create ~stamps:(Stamp_counter.create ()) () in
  let rt = Runtime_eval.create ~stamps:(Stamp_counter.create ()) () in
  Exn.protect
    ~finally:(fun () -> Runtime_eval.destroy rt)
    ~f:(fun () ->
      let tw_err =
        match Treewalk.eval_expr tw err_expr with
        | Ok _ -> raise_s [%message "Treewalk unexpectedly succeeded on Error"]
        | Error err -> error_summary err
      in
      let rt_err =
        match Runtime_eval.eval_expr rt err_expr with
        | Ok _ ->
          raise_s [%message "Runtime_eval unexpectedly succeeded on Error"]
        | Error err -> error_summary err
      in
      if not ([%equal: string * string * string] tw_err rt_err)
      then
        raise_s
          [%message
            "Reached_error mismatch"
              (tw_err : string * string * string)
              (rt_err : string * string * string)];
      check_runtime_invariants
        ~require_zero_roots:true
        ~context:"reached_error"
        rt;
      let kind, msg, loc = rt_err in
      print_s
        [%message "reached_error" (kind : string) (msg : string) (loc : string)]);
  [%expect
    {|
    (match_failure (kind Message)
     (msg "Match failure: no case matches the value 2") (loc err.stag:1:8-28))
    (div_by_zero (kind Raised) (msg "Uncaught exception Division_by_zero")
     (loc err.stag:1:8-19))
    (rem_by_zero (kind Raised) (msg "Uncaught exception Division_by_zero")
     (loc err.stag:1:8-19))
    (string_get_oob (kind Raised)
     (msg
      "Uncaught exception Invalid_argument \"String.get: index 5 out of bounds of a string of length 3\"")
     (loc err.stag:1:8-26))
    (string_sub_oob (kind Raised)
     (msg
      "Uncaught exception Invalid_argument \"String.sub: invalid substring (position 2, length 5) of a string of length 3\"")
     (loc err.stag:1:8-28))
    (char_of_code_oob (kind Raised)
     (msg
      "Uncaught exception Invalid_argument \"Char.of_code: invalid character code 300\"")
     (loc err.stag:1:8-24))
    (int_of_string_bad (kind Raised)
     (msg
      "Uncaught exception Failure \"Int.of_string_exn: invalid integer \\\"nope\\\"\"")
     (loc err.stag:1:8-32))
    (uncaught_user_exn_0 (kind Raised) (msg "Uncaught exception Boom")
     (loc err.stag:2:8-18))
    (uncaught_user_exn_2 (kind Raised)
     (msg "Uncaught exception Pair_boom (7, \"hi\")") (loc err.stag:2:8-35))
    (uncaught_failure (kind Raised) (msg "Uncaught exception Failure \"bad\"")
     (loc err.stag:1:8-29))
    (exit_code (kind "Exited(42)") (msg "Exited with code 42")
     (loc err.stag:1:14-21))
    (exit_at_compile_time (kind Compile_time_error)
     (msg
      "((Splice_evaluation_failed(code(Let(ident _/1)(args())(result_annot((Con(<int> @ err.stag:1:19-22)())@ err.stag:1:19-22))(generalized false)(body(App(Var(Bound(Toplevel prelude.exit)):\"int -> int\")(Lit(Int 1): int): int))(in_(Quote(Lit(Int 0): int):\"<int @ const static>{}\")):\"<int @ const static>{}\"))(error(\"exit can't be called at compile time\"@ err.stag:1:25-31)))@ err.stag:1:8-43)")
     (loc ""))
    (argv_at_compile_time (kind Compile_time_error)
     (msg
      "((Splice_evaluation_failed(code(Let(ident _/1)(args())(generalized false)(body(App(Var(Prim argv):\"unit -> list[string]\")(Lit Unit : unit): list[string]))(in_(Quote(Lit(Int 0): int):\"<int @ const static>{}\")):\"<int @ const static>{}\"))(error(\"argv can't be called at compile time\"@ err.stag:1:19-26)))@ err.stag:1:8-38)")
     (loc ""))
    (reflect_at_runtime (kind Message)
     (msg "Stag.Type.decl is only available at compile time")
     (loc err.stag:4:22-38))
    (c_call_at_compile_time_denied (kind Compile_time_error)
     (msg
      "((Splice_evaluation_failed(code(Let(ident _/2)(args())(generalized false)(body(App(Var(Bound(Toplevel c_abs/0)):\"int -> int\")(Lit(Int -3): int): int))(in_(Quote(Lit(Int 0): int):\"<int @ const static>{}\")):\"<int @ const static>{}\"))(error(\"The external c_abs can't be called at compile time: C calls at compile time are only allowed in libraries that allow them\"@ err.stag:2:19-29)))@ err.stag:2:8-41)")
     (loc ""))
    (fuel_limit (kind Message)
     (msg "Out of fuel: evaluation took more than 50 steps") (loc <any-loc>))
    (depth_limit (kind Message)
     (msg "Stack depth exceeded: evaluation nested more than 10 steps deep")
     (loc <any-loc>))
    (time_limit (kind Message)
     (msg "Time limit exceeded: evaluation took more than 0ns") (loc <any-loc>))
    (cyclic_toplevel_static (kind Compile_time_error)
     (msg "((Toplevel_initialization_cycle(b a b))@ err.stag:2:16-17)") (loc ""))
    (cyclic_toplevel_runtime (kind Compile_time_error)
     (msg "((Toplevel_initialization_cycle(h h))@ err.stag:1:24-25)") (loc ""))
    (reached_error (kind Reached_error) (msg "Reached code that did not check")
     (loc _none_))
    |}]
;;

let aggressive_gc_config = { Rt.Gc_config.space_overhead = 1; min_words = 16 }

let run_gc_stress_source ~name ~tops source =
  let program =
    match Parser.program ~file:(name ^ ".stag") source with
    | Ok p -> p
    | Error err ->
      raise_s [%message "Parse error" (name : string) (err : Parser.Error.t)]
  in
  let tw_out = Buffer.create 64 in
  let rt_out = Buffer.create 64 in
  let tw_driver =
    match
      Driver.check
        ~interpreter:Treewalk.interpreter
        ~limits:corpus_limits
        ~output:(Buffer.add_string tw_out)
        program
    with
    | Ok d -> d
    | Error failed ->
      raise_s
        [%message
          "Treewalk check failed in GC stress"
            (name : string)
            (failed.errors : Typecheck_error.t list)]
  in
  let rt_driver =
    match
      Driver.check
        ~interpreter:
          (Runtime_eval.interpreter_with_config
             ~gc_config:aggressive_gc_config
             ())
        ~limits:corpus_limits
        ~output:(Buffer.add_string rt_out)
        program
    with
    | Ok d -> d
    | Error failed ->
      raise_s
        [%message
          "Runtime_eval check failed in GC stress"
            (name : string)
            (failed.errors : Typecheck_error.t list)]
  in
  let rt = Runtime_eval.of_interpreter (Driver.interpreter rt_driver) in
  Exn.protect
    ~finally:(fun () -> Runtime_eval.destroy rt)
    ~f:(fun () ->
      Or_error.ok_exn (Driver.eval ~limits:corpus_limits tw_driver);
      Or_error.ok_exn (Driver.eval ~limits:corpus_limits rt_driver);
      let tw_tests = Expect_test_runner.run ~limits:corpus_limits tw_driver in
      let rt_tests = Expect_test_runner.run ~limits:corpus_limits rt_driver in
      if not
           (Sexp.equal
              [%sexp (tw_tests : Expect_test_runner.Test_result.t list)]
              [%sexp (rt_tests : Expect_test_runner.Test_result.t list)])
      then raise_s [%message "GC stress expect test mismatch" (name : string)];
      if not (List.for_all rt_tests ~f:Expect_test_runner.Test_result.passed)
      then raise_s [%message "GC stress expect test failed" (name : string)];
      let tw_s = Buffer.contents tw_out in
      let rt_s = Buffer.contents rt_out in
      if not (String.equal tw_s rt_s)
      then
        raise_s
          [%message
            "GC stress stdout mismatch"
              (name : string)
              (tw_s : string)
              (rt_s : string)];
      let vals =
        List.map tops ~f:(fun top_name ->
          let find_in d =
            List.find_map_exn (Driver.checked d).program.sccs ~f:(fun scc ->
              List.find_map scc.members ~f:(fun m ->
                Option.some_if
                  (Canonical_name.equal
                     (Typed.Toplevel_ident.name m.ident)
                     (Canonical_name.toplevel top_name))
                  m.ident))
          in
          let tw_v =
            Interpreter.find_toplevel
              (Driver.interpreter tw_driver)
              ~ident:(find_in tw_driver)
            |> Or_error.ok_exn
          in
          let rt_v =
            Runtime_eval.find
              rt
              ~ident:(Typed.Toplevel_ident.to_ident (find_in rt_driver))
            |> Or_error.ok_exn
          in
          Exn.protect
            ~finally:(fun () -> Value.release rt_v)
            ~f:(fun () ->
              let tw_hum = Interpreter.Value.to_string_hum tw_v in
              let rt_hum = Value.to_string_hum rt_v in
              if not (String.equal tw_hum rt_hum)
              then
                raise_s
                  [%message
                    "GC stress value mismatch"
                      (name : string)
                      (top_name : string)
                      (tw_hum : string)
                      (rt_hum : string)];
              top_name, rt_hum))
      in
      let collections_before_explicit = Runtime_eval.gc_collections rt in
      check_runtime_invariants ~context:name rt;
      name, collections_before_explicit > 0, vals)
;;

let%expect_test "aggressive GC stress: bench programs (sort, fib, matching)" =
  let aggressive_interp =
    Runtime_eval.interpreter_with_config ~gc_config:aggressive_gc_config ()
  in
  let results =
    List.map [ "fib.stag"; "matching.stag"; "sort.stag" ] ~f:(fun file ->
      let source_file = read_source_file ~dir:bench_dir file in
      let tw_driver =
        Driver.check_files
          ~interpreter:Treewalk.interpreter
          ~limits:corpus_limits
          [ source_file ]
        |> Result.ok
        |> Option.value_exn
      in
      let rt_driver =
        Driver.check_files
          ~interpreter:aggressive_interp
          ~limits:corpus_limits
          [ source_file ]
        |> Result.ok
        |> Option.value_exn
      in
      let rt = Runtime_eval.of_interpreter (Driver.interpreter rt_driver) in
      Exn.protect
        ~finally:(fun () -> Runtime_eval.destroy rt)
        ~f:(fun () ->
          Or_error.ok_exn (Driver.eval ~limits:corpus_limits tw_driver);
          Or_error.ok_exn (Driver.eval ~limits:corpus_limits rt_driver);
          let tw_tests =
            Expect_test_runner.run ~limits:corpus_limits tw_driver
          in
          let rt_tests =
            Expect_test_runner.run ~limits:corpus_limits rt_driver
          in
          if not
               (Sexp.equal
                  [%sexp (tw_tests : Expect_test_runner.Test_result.t list)]
                  [%sexp (rt_tests : Expect_test_runner.Test_result.t list)])
          then
            raise_s [%message "Aggressive GC expect mismatch" (file : string)];
          if not
               (List.for_all rt_tests ~f:Expect_test_runner.Test_result.passed)
          then raise_s [%message "Aggressive GC expect failed" (file : string)];
          ignore (compare_toplevels ~file ~tw_driver ~rt_driver : int);
          let fired = Runtime_eval.gc_collections rt > 0 in
          check_runtime_invariants ~require_zero_roots:true ~context:file rt;
          file, fired))
  in
  print_s [%message "aggressive_gc_benches" (results : (string * bool) list)];
  [%expect
    {|
    (aggressive_gc_benches
     (results ((fib.stag false) (matching.stag true) (sort.stag true))))
    |}]
;;

let%expect_test "aggressive GC stress: closures, partials, tail calls, \
                 regions, exclaves, quotes/splices, nested exceptions"
  =
  let r1 =
    run_gc_stress_source
      ~name:"closures_partials_tail"
      ~tops:[ "result" ]
      {|
let add3 a b c = Int.add a (Int.add b c)

let build_chain n =
  let go i acc =
    match Int.equal i 0 with
    | true -> acc
    | false ->
      let label = String.append "k=" (Int.to_string i) in
      let boxed = Box.make (i, label) in
      let f = add3 i in
      let g = f (Int.rem i 7) in
      let next x =
        match boxed.* with
        | _, s -> Int.add (g x) (Int.add (String.length s) (acc 0))
      in
      go (Int.sub i 1) next
  in
  go n (fun x -> x)

let tail_alloc n acc =
  match Int.equal n 0 with
  | true -> acc
  | false ->
    let pair = Box.make (Int.to_string n, n) in
    let len = match pair.* with s, _ -> String.length s in
    let partial = add3 len n in
    tail_alloc (Int.sub n 1) (Int.add acc (partial 1))

let result = (build_chain 40 5, tail_alloc 250 0)
|}
  in
  let r2 =
    run_gc_stress_source
      ~name:"regions_exclaves_caller_region"
      ~tops:[ "result" ]
      {|
type pair = { tag : string; n : int }

let make_local (i : int) : box[pair] @ local =
  let s = String.append "item-" (Int.to_string i) in
  exclave_ (Box.make { tag = s; n = i })

let sum_via_regions n =
  let go i acc =
    match Int.equal i 0 with
    | true -> acc
    | false ->
      let delta =
        region_ (
          let local_box = make_local i in
          let inner =
            region_ (
              let tmp = stack_ (Box.make (String.append local_box.*.tag "!")) in
              String.length tmp.*
            )
          in
          Int.add local_box.*.n inner
        )
      in
      go (Int.sub i 1) (Int.add acc delta)
  in
  go n 0

let result = sum_via_regions 150
|}
  in
  let r3 =
    run_gc_stress_source
      ~name:"quotes_and_splices"
      ~tops:[ "spliced_val"; "runtime_code_len" ]
      {|
let rec_build (n : int) (acc : <int>{}) : <int>{} =
  match Int.equal n 0 with
  | true -> acc
  | false ->
    let msg = String.append "v" (Int.to_string n) in
    let len = String.length msg in
    let payload @ portable = Cons (Box.make (len, Cons (Box.make (n, Nil)))) in
    let step =
      .<
        let delta =
          match payload with
          | Cons *(a, Cons *(b, Nil)) -> Int.add a b
          | _ -> 0
        in
        Int.add delta .~acc
      >.
    in
    rec_build (Int.sub n 1) step

let spliced_val = .~(rec_build 40 .< 0 >.)

let build_many_codes n =
  let go i acc =
    match Int.equal i 0 with
    | true -> acc
    | false ->
      let s = String.append "s" (Int.to_string i) in
      let len = String.length s in
      let tag @ portable = Box.make (i, len) in
      let c = .< match tag.* with a, b -> Int.add a b >. in
      go (Int.sub i 1) (Cons (Box.make (c, acc)))
  in
  go n []

let length l =
  match l with
  | [] -> 0
  | Cons *(_, rest) -> Int.add 1 (length rest)

let runtime_code_len = length (build_many_codes 80)
|}
  in
  let r4 =
    run_gc_stress_source
      ~name:"nested_exceptions_across_regions"
      ~tops:[ "result" ]
      {|
exception Layer of int * string * box[int]

let dive depth =
  region_ (
    let local_pad = stack_ (Box.make (depth, String.append "pad-" (Int.to_string depth))) in
    let pad_s = match local_pad.* with _, s -> s in
    match Int.equal depth 0 with
    | true ->
      raise (Layer (depth, String.append "boom:" pad_s, Box.make 42))
    | false ->
      match dive (Int.sub depth 1) with
      | n -> Int.add n 1
      | exception Layer (d, msg, b) ->
        match Int.equal (Int.rem depth 3) 0 with
        | true -> Int.add (Int.add d b.*) (String.length msg)
        | false ->
          let msg2 = String.append msg (String.append "/" pad_s) in
          raise (Layer (Int.add d 1, msg2, Box.make (Int.add b.* 1)))
  )

let run_many n =
  let go i acc =
    match Int.equal i 0 with
    | true -> acc
    | false ->
      let v =
        match dive 10 with
        | n -> n
        | exception Layer (d, msg, b) -> Int.add (Int.add d b.*) (String.length msg)
      in
      go (Int.sub i 1) (Int.add acc v)
  in
  go n 0

let result = run_many 80
|}
  in
  let r5 =
    run_gc_stress_source
      ~name:"arrays_resize_pop_clear_copy_stack"
      ~tops:[ "result" ]
      {|
let build_and_churn n =
  let outer = [| |] in
  let fill i =
    match Int.lt i n with
    | true ->
      let inner =
        region_ (
          let local_arr = stack_ [| (i, String.append "init-" (Int.to_string i)) |] in
          let grow j =
            match Int.lt j 12 with
            | true ->
              let tag = String.append "s" (Int.to_string (Int.add (Int.mul i 100) j)) in
              Array.push local_arr (j, tag);
              grow (Int.add j 1)
            | false -> ()
          in
          grow 0 [@nontail];
          let popped_len =
            match Array.pop local_arr with
            | Some (_, s) -> String.length s
            | None -> 0
          in
          let copied = Array.copy local_arr in
          Array.clear local_arr;
          Array.push local_arr (popped_len, String.append "after-" (Int.to_string i));
          let copy_out = Array.make 2 (0, "") in
          copy_out.[0] <- copied.[0];
          copy_out.[1] <- local_arr.[0];
          copy_out
        )
      in
      Array.push outer inner;
      fill (Int.add i 1)
    | false -> ()
  in
  fill 0;
  let sum_outer =
    Array.fold_left
      (fun acc sub ->
        let sub_sum =
          Array.fold_left
            (fun a pair ->
              match pair with
              | k, s -> Int.add a (Int.add k (String.length s)))
            0
            sub
        in
        Int.add acc sub_sum)
      0
      outer
  in
  let copy_all = Array.copy outer in
  Array.clear outer;
  let units = Array.make 10 () in
  Array.push units ();
  Int.add sum_outer (Int.add (Array.length copy_all) (Array.length units))

let result = build_and_churn 45
|}
  in
  let r6 =
    run_gc_stress_source
      ~name:"arrays_stack_partials_and_bounds"
      ~tops:[ "result" ]
      {|
let catch_invalid f =
  match f () with
  | _ -> 0
  | exception Invalid_argument _ -> 1

let stress_partials n =
  let loop i acc =
    match Int.lt i n with
    | true ->
      let v1 =
        region_ (
          let a = stack_ [| (i, "a"); (Int.add i 1, "b"); (Int.add i 2, "c") |] in
          let f = Array.get a in
          match f 1 with
          | k, _ -> k
        )
      in
      let v2 =
        region_ (
          let a = stack_ [| 1; 2; 3 |] in
          let f = stack_ (Array.set a 1) in
          f (Int.add i 10);
          a.[1]
        )
      in
      let v3 =
        region_ (
          let a = stack_ [| "x"; "y" |] in
          let f = Array.push a in
          f (String.append "z" (Int.to_string i));
          f "w";
          Array.length a
        )
      in
      let v4 =
        let a = [| 1; 2; 3 |] in
        let g = Array.set in
        let f1 = g a in
        let f2 = f1 2 in
        f2 i;
        a.[2]
      in
      let escaped =
        region_ (
          let f = stack_ (Array.make 2) in
          f (String.append "e" (Int.to_string i))
        )
      in
      loop
        (Int.add i 1)
        (Int.add acc (Int.add (Int.add v1 v2) (Int.add (Int.add v3 v4) (Array.length escaped))))
    | false -> acc
  in
  let total = loop 0 0 in
  let min_int = Int.sub (-4611686018427387903) 1 in
  let max_int = 4611686018427387903 in
  let a = [| 10; 20 |] in
  let errs =
    Int.add
      (Int.add
         (catch_invalid (fun (_ : unit) -> a.[min_int]))
         (catch_invalid (fun (_ : unit) -> a.[min_int] <- 0)))
      (Int.add
         (catch_invalid (fun (_ : unit) -> Array.make min_int 0))
         (catch_invalid (fun (_ : unit) -> Array.make max_int 0)))
  in
  Int.add total errs

let result = stress_partials 30
|}
  in
  print_s
    [%message
      "aggressive_gc_stress"
        ~results:
          ([ r1; r2; r3; r4; r5; r6 ]
           : (string * bool * (string * string) list) list)];
  [%expect
    {|
    (aggressive_gc_stress
     (results
      ((closures_partials_tail true ((result "(1096, 32267)")))
       (regions_exclaves_caller_region true ((result 12567)))
       (quotes_and_splices true ((spliced_val 931) (runtime_code_len 80)))
       (nested_exceptions_across_regions true ((result 6000)))
       (arrays_resize_pop_clear_copy_stack true ((result 1915)))
       (arrays_stack_partials_and_bounds true ((result 1819))))))
    |}]
;;

let%expect_test "differential: 64-bit int error parity (exit, \
                 Unsafe.Int.sdiv/srem, C FFI)"
  =
  let cases =
    [ "exit_min64_lit", {|let main = exit (-9223372036854775808)|}
    ; "exit_min64_shift", {|let main = exit (Unsafe.Int.lsl 1 63)|}
    ; ( "sdiv_min64_neg1"
      , {|let main = Unsafe.Int.sdiv (Unsafe.Int.lsl 1 63) (-1)|} )
    ; ( "srem_min64_neg1"
      , {|let main = Unsafe.Int.srem (Unsafe.Int.lsl 1 63) (-1)|} )
    ; ( "c_uint64_overflow"
      , {|
external strtoull : string -> C.ptr -> C.int -> C.uint64 = "strtoull"
let main = strtoull "9223372036854775808" (Unsafe.Raw_ptr.of_int 0) 10
|}
      )
    ]
  in
  let results =
    List.map cases ~f:(fun (name, source) -> run_error_parity ~name source)
  in
  print_s [%sexp (results : (string * string * string * string) list)];
  [%expect
    {|
    ((exit_min64_lit Message
      "exit -9223372036854775808: the exit code must be in 0..255"
      err.stag:1:11-38)
     (exit_min64_shift Message
      "exit -9223372036854775808: the exit code must be in 0..255"
      err.stag:1:11-37)
     (sdiv_min64_neg1 Message "Unsafe.Int.sdiv: signed division overflow"
      err.stag:1:11-53)
     (srem_min64_neg1 Message "Unsafe.Int.srem: signed remainder overflow"
      err.stag:1:11-53)
     (c_uint64_overflow Raised
      "Uncaught exception Failure \"The external strtoull: returned value out of signed 64-bit int range\""
      err.stag:3:11-70))
    |}]
;;

let%expect_test "differential: C FFI marshalling Failure vs fatal symbol error" =
  let error_cases =
    [ ( "c_nul_in_string"
      , {|
external c_strlen : string -> C.size_t = "strlen"
let main = c_strlen "a\000b"
|}
      )
    ; ( "c_int8_out_of_range"
      , {|
external c_abs8 : C.int8 -> C.int = "abs"
let main = c_abs8 128
|} )
    ; ( "c_uint64_neg_arg"
      , {|
external c_ffsll : C.uint64 -> C.int = "ffsll"
let main = c_ffsll (-1)
|}
      )
    ; ( "c_curried_nul"
      , {|
external c_strcmp : string -> string -> C.int = "strcmp"
let f = c_strcmp "ok"
let main = f "bad\000str"
|}
      )
    ; ( "c_missing_symbol_uncatchable"
      , {|
external missing : int -> int = "stag_no_such_symbol"
let main =
  match missing 1 with
  | n -> n
  | exception _ -> 0
|}
      )
    ]
  in
  let results =
    List.map error_cases ~f:(fun (name, source) ->
      run_error_parity ~name source)
  in
  print_s [%sexp (results : (string * string * string * string) list)];
  [%expect
    {|
    ((c_nul_in_string Raised
      "Uncaught exception Failure \"The external strlen: argument 1 contains a NUL byte\""
      err.stag:3:11-28)
     (c_int8_out_of_range Raised
      "Uncaught exception Failure \"The external abs: argument 1 is out of range of C.int8\""
      err.stag:3:11-21)
     (c_uint64_neg_arg Raised
      "Uncaught exception Failure \"The external ffsll: argument 1 is out of range of C.uint64\""
      err.stag:3:11-23)
     (c_curried_nul Raised
      "Uncaught exception Failure \"The external strcmp: argument 2 contains a NUL byte\""
      err.stag:4:11-25)
     (c_missing_symbol_uncatchable Message
      "The external stag_no_such_symbol could not be called: there is no such C symbol"
      err.stag:4:8-17))
    |}];
  let caught_source =
    {|
external c_strlen : string -> C.size_t = "strlen"
external c_strnlen : string -> C.size_t -> C.size_t = "strnlen"
external c_strcmp : string -> string -> C.int = "strcmp"
external c_abs8 : C.int8 -> C.int = "abs"
external c_ffsll : C.uint64 -> C.int = "ffsll"
external c_strtoull : string -> C.ptr -> C.int -> C.uint64 = "strtoull"

let catch_int f =
  match f () with
  | n -> Int.to_string n
  | exception Failure msg -> String.append "CAUGHT: " msg

let r1 = catch_int (fun _ -> c_strlen "a\000b")
let r2 = catch_int (fun _ -> c_abs8 128)
let r3 = catch_int (fun _ -> c_abs8 (-129))
let r4 = catch_int (fun _ -> c_ffsll (-1))
let r5 = catch_int (fun _ -> c_strtoull "9223372036854775808" (Unsafe.Raw_ptr.of_int 0) 10)
let r6 =
  let f = c_strnlen "abc" in
  catch_int (fun _ -> f (-1))
let r7 =
  let f = c_strcmp "ok" in
  catch_int (fun _ -> f "bad\000str")
let r8 = catch_int (fun _ -> c_strnlen "a\000b" (-1))
|}
  in
  let tw_out = Buffer.create 64 in
  let rt_out = Buffer.create 64 in
  let program =
    match Parser.program ~file:"ffi_caught.stag" caught_source with
    | Ok p -> p
    | Error err -> raise_s [%message "Parse error" (err : Parser.Error.t)]
  in
  let tw_driver =
    match
      Driver.check
        ~interpreter:Treewalk.interpreter
        ~output:(Buffer.add_string tw_out)
        program
    with
    | Ok d -> d
    | Error failed ->
      raise_s
        [%message
          "TW check failed"
            (failed.errors : Stag_typecheck.Typecheck_error.t list)]
  in
  let rt_driver =
    match
      Driver.check
        ~interpreter:Runtime_eval.interpreter
        ~output:(Buffer.add_string rt_out)
        program
    with
    | Ok d -> d
    | Error failed ->
      raise_s
        [%message
          "RT check failed"
            (failed.errors : Stag_typecheck.Typecheck_error.t list)]
  in
  let rt = Runtime_eval.of_interpreter (Driver.interpreter rt_driver) in
  Exn.protect
    ~finally:(fun () -> Runtime_eval.destroy rt)
    ~f:(fun () ->
      Or_error.ok_exn (Driver.eval tw_driver);
      Or_error.ok_exn (Driver.eval rt_driver);
      let checked = Driver.checked tw_driver in
      List.iter checked.program.sccs ~f:(fun scc ->
        List.iter scc.members ~f:(fun member ->
          if match Typed.Toplevel_ident.name member.ident with
             | { module_ = { root = Program; segments = [] }; name } ->
               String.is_prefix name ~prefix:"r"
             | _ -> false
          then (
            let tw_v =
              Interpreter.find_toplevel
                (Driver.interpreter tw_driver)
                ~ident:member.ident
              |> Or_error.ok_exn
            in
            let rt_v =
              Interpreter.find
                (Driver.interpreter rt_driver)
                ~ident:(Typed.Toplevel_ident.to_ident member.ident)
              |> Or_error.ok_exn
            in
            let tw_s = Sexp.to_string (Interpreter.Value.sexp_of_t tw_v) in
            let rt_s = Sexp.to_string (Interpreter.Value.sexp_of_t rt_v) in
            if not (String.equal tw_s rt_s)
            then
              raise_s
                [%message
                  "Treewalk vs Runtime_eval mismatch"
                    ~name:
                      (Typed.Toplevel_ident.name member.ident
                       : Canonical_name.t)
                    (tw_s : string)
                    (rt_s : string)];
            print_s
              [%message
                ""
                  ~name:
                    (Typed.Toplevel_ident.name member.ident : Canonical_name.t)
                  (tw_s : string)]))));
  [%expect
    {|
    ((name r1)
     (tw_s
      "(String\"CAUGHT: The external strlen: argument 1 contains a NUL byte\")"))
    ((name r2)
     (tw_s
      "(String\"CAUGHT: The external abs: argument 1 is out of range of C.int8\")"))
    ((name r3)
     (tw_s
      "(String\"CAUGHT: The external abs: argument 1 is out of range of C.int8\")"))
    ((name r4)
     (tw_s
      "(String\"CAUGHT: The external ffsll: argument 1 is out of range of C.uint64\")"))
    ((name r5)
     (tw_s
      "(String\"CAUGHT: The external strtoull: returned value out of signed 64-bit int range\")"))
    ((name r6)
     (tw_s
      "(String\"CAUGHT: The external strnlen: argument 2 is out of range of C.size_t\")"))
    ((name r7)
     (tw_s
      "(String\"CAUGHT: The external strcmp: argument 2 contains a NUL byte\")"))
    ((name r8)
     (tw_s
      "(String\"CAUGHT: The external strnlen: argument 1 contains a NUL byte\")"))
    |}]
;;
