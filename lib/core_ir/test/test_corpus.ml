open! Import
open Corpus_lowering

let%expect_test "whole-corpus lowering and verification: bench/programs/*.stag" =
  Corpus_lowering.bench ();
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
