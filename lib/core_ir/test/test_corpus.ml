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

let lower_and_verify_file ~dir filename =
  let full_path = Filename.concat dir filename in
  let source_file =
    { Source_file.path = filename; contents = In_channel.read_all full_path }
  in
  let out = Buffer.create 64 in
  match
    Driver.check_files
      ~interpreter:Runtime_eval.interpreter
      ~limits:corpus_limits
      ~output:(Buffer.add_string out)
      [ source_file ]
  with
  | Error errs ->
    Error (Error.create_s [%message "Check_error" (errs : Driver.Error.t list)])
  | Ok driver ->
    let rt = Runtime_eval.of_interpreter (Driver.interpreter driver) in
    Exn.protect
      ~finally:(fun () -> Runtime_eval.destroy rt)
      ~f:(fun () ->
        let checked = Driver.checked driver in
        let toplevels =
          List.concat_map checked.program.items ~f:Typed.Program.Item.toplevels
        in
        let expect_exprs =
          List.mapi checked.program.expect_tests ~f:(fun i t ->
            sprintf "expect_%d" i, t.body)
        in
        let bench_exprs =
          List.concat_mapi checked.program.benches ~f:(fun i b ->
            match b.param with
            | None -> [ sprintf "bench_%d" i, b.body ]
            | Some (_param, arg_exprs) ->
              List.mapi arg_exprs ~f:(fun j arg ->
                sprintf "bench_%d_arg_%d" i j, arg))
        in
        match
          Core_ir.Lower.of_lower
            (Runtime_eval.lower rt)
            ~state:(Runtime_eval.runtime_state rt)
            ~toplevels
            ~extra_exprs:(expect_exprs @ bench_exprs)
            ()
        with
        | Error err -> Error err
        | Ok prog ->
          (match Core_ir.Verify.check_program prog with
           | Error verr ->
             Error
               (Error.create_s
                  [%message
                    "VERIFY FAILED" (filename : string) (verr : Error.t)])
           | Ok () -> Ok (Map.length prog.functions, Map.length prog.statics)))
;;

let summarize_result = function
  | Ok (fns, _statics) -> sprintf "Ok (%d fns)" fns
  | Error err -> sprintf "ERROR: %s" (Error.to_string_hum err)
;;

let%expect_test "whole-corpus lowering and verification: tests/*.stag" =
  let files = sorted_stag_files tests_dir in
  let results =
    List.map files ~f:(fun file ->
      let status =
        lower_and_verify_file ~dir:tests_dir file |> summarize_result
      in
      file, status)
  in
  print_s [%message "tests/*.stag" (results : (string * string) list)];
  [%expect
    {|
    (tests/*.stag
     (results
      ((arrays.stag "Ok (269 fns)") (basics.stag "Ok (61 fns)")
       (code_run.stag
        "ERROR: code_run.stag:63:15-45: Stag.Code.run can't be compiled without run-time code generation (the (runtime_codegen) stanza field, or stag compile -runtime-codegen)")
       (core_basics.stag "Ok (445 fns)") (core_derive_copy.stag "Ok (323 fns)")
       (core_derive_sexp.stag "Ok (4091 fns)") (core_exn.stag "Ok (784 fns)")
       (core_list.stag "Ok (1193 fns)") (core_lru.stag "Ok (604 fns)")
       (core_map.stag "Ok (1001 fns)") (core_option.stag "Ok (463 fns)")
       (core_sexp.stag "Ok (871 fns)") (core_sexp_conv.stag "Ok (2321 fns)")
       (core_shadowing.stag "Ok (427 fns)") (core_string.stag "Ok (552 fns)")
       (evaluation.stag "Ok (135 fns)") (functor_instances.stag "Ok (69 fns)")
       (functor_interfaces.stag "Ok (19 fns)")
       (functor_signatures.stag "Ok (23 fns)")
       (functor_splices.stag "Ok (1185 fns)") (functors.stag "Ok (131 fns)")
       (interfaces.stag "Ok (14 fns)") (list_literals.stag "Ok (201 fns)")
       (places.stag "Ok (75 fns)") (sealing.stag "Ok (59 fns)")
       (splice_scope.stag
        "ERROR: splice_scope.stag:22:12-36: Stag.Code.run can't be compiled without run-time code generation (the (runtime_codegen) stanza field, or stag compile -runtime-codegen)"))))
    |}]
;;

let%expect_test "whole-corpus lowering and verification: bench/programs/*.stag" =
  let files = sorted_stag_files bench_dir in
  let results =
    List.map files ~f:(fun file ->
      let status =
        lower_and_verify_file ~dir:bench_dir file |> summarize_result
      in
      file, status)
  in
  print_s [%message "bench/programs/*.stag" (results : (string * string) list)];
  [%expect
    {|
    (bench/programs/*.stag
     (results
      ((fib.stag "Ok (7 fns)") (loops.stag "Ok (10 fns)")
       (matching.stag "Ok (39 fns)") (power.stag "Ok (16 fns)")
       (sort.stag "Ok (45 fns)") (strings.stag "Ok (23 fns)"))))
    |}]
;;

let lower_expect_tests_only ~dir filename =
  let full_path = Filename.concat dir filename in
  let source_file =
    { Source_file.path = filename; contents = In_channel.read_all full_path }
  in
  let out = Buffer.create 64 in
  let driver =
    Driver.check_files
      ~interpreter:Runtime_eval.interpreter
      ~limits:corpus_limits
      ~output:(Buffer.add_string out)
      [ source_file ]
    |> Result.ok
    |> Option.value_exn
  in
  let rt = Runtime_eval.of_interpreter (Driver.interpreter driver) in
  Exn.protect
    ~finally:(fun () -> Runtime_eval.destroy rt)
    ~f:(fun () ->
      let checked = Driver.checked driver in
      let expect_exprs =
        List.mapi checked.program.expect_tests ~f:(fun i t ->
          sprintf "expect_%d" i, t.body)
      in
      let prog =
        Core_ir.Lower.of_lower
          (Runtime_eval.lower rt)
          ~state:(Runtime_eval.runtime_state rt)
          ~toplevels:[]
          ~extra_exprs:expect_exprs
          ()
        |> Or_error.ok_exn
      in
      Or_error.ok_exn (Core_ir.Verify.check_program prog);
      Map.length prog.functions)
;;

let%expect_test "expect tests of quote-containing files lower and verify" =
  let results =
    [ "tests/arrays.stag", lower_expect_tests_only ~dir:tests_dir "arrays.stag"
    ; ( "tests/core_sexp_conv.stag"
      , lower_expect_tests_only ~dir:tests_dir "core_sexp_conv.stag" )
    ; ( "bench/programs/power.stag"
      , lower_expect_tests_only ~dir:bench_dir "power.stag" )
    ]
  in
  print_s [%message "expect_tests_only" (results : (string * int) list)];
  [%expect
    {|
    (expect_tests_only
     (results
      ((tests/arrays.stag 265) (tests/core_sexp_conv.stag 1401)
       (bench/programs/power.stag 7))))
    |}]
;;
