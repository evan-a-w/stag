open! Import
open Test_helpers

let tests_dir = "../../../tests"
let bench_dir = "../../../bench/programs"

let corpus_limits =
  { Limits.fuel = Some 100_000_000
  ; max_depth = Some 100_000
  ; time_limit = Some (Time_ns.Span.of_int_sec 60)
  }
;;

let sorted_stag_files dir =
  Stdlib.Sys.readdir dir
  |> Array.to_list
  |> List.filter ~f:(String.is_suffix ~suffix:".stag")
  |> List.sort ~compare:String.compare
;;

let diff_file ~expect_only ~dir filename =
  let full_path = Filename.concat dir filename in
  let source_file =
    { Source_file.path = filename; contents = In_channel.read_all full_path }
  in
  (* 1. Run Treewalk reference *)
  let tw_out = Buffer.create 256 in
  let tw_driver =
    Driver.check_files
      ~interpreter:Treewalk.interpreter
      ~limits:corpus_limits
      ~output:(Buffer.add_string tw_out)
      [ source_file ]
    |> Result.ok
    |> Option.value_exn
  in
  Buffer.clear tw_out;
  Or_error.ok_exn (Driver.eval ~limits:corpus_limits tw_driver);
  if expect_only then Buffer.clear tw_out;
  let tw_tests = (Driver.checked tw_driver).program.expect_tests in
  List.iter tw_tests ~f:(fun t ->
    Or_error.ok_exn
      (Interpreter.run_expect_test
         (Driver.interpreter tw_driver)
         t
         ~on_expect:(fun _ -> ())));
  let tw_stdout = Buffer.contents tw_out in
  (* 2. Lower to Core IR via Runtime_eval, compile natively at -O2, and run *)
  let rt_out = Buffer.create 256 in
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
  let prog_or_err =
    Exn.protect
      ~finally:(fun () -> Runtime_eval.destroy rt)
      ~f:(fun () ->
        let checked = Driver.checked rt_driver in
        let toplevels =
          if expect_only then [] else Driver.eval_order rt_driver
        in
        let expect_exprs =
          List.mapi checked.program.expect_tests ~f:(fun i t ->
            sprintf "expect_%d" i, t.body)
        in
        Core_ir.Lower.of_lower
          (Runtime_eval.lower rt)
          ~toplevels
          ~extra_exprs:expect_exprs
          ())
  in
  match prog_or_err with
  | Error err ->
    let s = Error.to_string_hum err in
    if String.is_substring s ~substring:"runtime quotes and reflection"
    then `Unsupported_quote
    else
      raise_s [%message "Lowering failed" (filename : string) (err : Error.t)]
  | Ok prog ->
    Or_error.ok_exn (Core_ir.Verify.check_program prog);
    let res = compile_and_run_program ~opt_level:O2 prog in
    if res.exit_code <> 0 || not (String.is_empty res.stderr)
    then
      raise_s
        [%message
          "Native execution failed" (filename : string) (res : Run_result.t)];
    let equal_stdout =
      if String.equal filename "core_basics.stag"
      then (
        (* Native code uses full 64-bit signed int64_t while Treewalk runs on
           OCaml's 63-bit tagged int, so the 3 explicit 63-bit boundary tests in
           core_basics.stag legitimately differ. Verify all other lines match
           identically. *)
        let normalize_63bit_to_64bit s =
          s
          |> String.substr_replace_all
               ~pattern:"-46116860184273879040 -> (0)"
               ~with_:"46116860184273879040 -> (0)"
          |> String.substr_replace_all
               ~pattern:"4611686018427387904 -> ()"
               ~with_:"4611686018427387904 -> (4611686018427387904)"
          |> String.substr_replace_all
               ~pattern:"-4611686018427387905 -> ()"
               ~with_:"-4611686018427387905 -> (-4611686018427387905)"
        in
        String.equal (normalize_63bit_to_64bit tw_stdout) res.stdout)
      else if String.equal filename "core_sexp.stag"
      then (
        (* Same 64-bit vs 63-bit int_of_sexp boundary in core_sexp.stag. *)
        let normalized =
          String.substr_replace_all
            tw_stdout
            ~pattern:
              "4611686018427387904 -> Error int_of_sexp: integer needed: \
               4611686018427387904"
            ~with_:"4611686018427387904 -> Ok 4611686018427387904"
        in
        String.equal normalized res.stdout)
      else String.equal tw_stdout res.stdout
    in
    if not equal_stdout
    then
      raise_s
        [%message
          "Native vs Treewalk stdout mismatch"
            (filename : string)
            ~tw_len:(String.length tw_stdout : int)
            ~native_len:(String.length res.stdout : int)
            (tw_stdout : string)
            ~native_stdout:(res.stdout : string)];
    `Matched (List.length tw_tests, String.length res.stdout)
;;

let%expect_test "native differential parity: all non-quote tests/*.stag" =
  let results =
    sorted_stag_files tests_dir
    |> List.map ~f:(fun file ->
      file, diff_file ~expect_only:false ~dir:tests_dir file)
  in
  print_s
    [%message
      "tests/*.stag native parity"
        (results
         : (string * [ `Matched of int * int | `Unsupported_quote ]) list)];
  [%expect
    {|
    ("tests/*.stag native parity"
     (results
      ((arrays.stag Unsupported_quote) (basics.stag (Matched (12 223)))
       (core_basics.stag (Matched (5 941)))
       (core_derive_sexp.stag (Matched (26 3915)))
       (core_exn.stag (Matched (4 1088))) (core_list.stag (Matched (18 1112)))
       (core_lru.stag (Matched (8 273))) (core_map.stag (Matched (10 544)))
       (core_option.stag (Matched (8 423))) (core_sexp.stag (Matched (15 4441)))
       (core_sexp_conv.stag Unsupported_quote)
       (core_shadowing.stag (Matched (2 14)))
       (core_string.stag (Matched (10 524))) (evaluation.stag (Matched (9 174)))
       (list_literals.stag (Matched (4 86))))))
    |}]
;;

let%expect_test "native differential parity: expect tests of quote-containing \
                 files"
  =
  let results =
    [ ( "tests/arrays.stag"
      , diff_file ~expect_only:true ~dir:tests_dir "arrays.stag" )
    ; ( "tests/core_sexp_conv.stag"
      , diff_file ~expect_only:true ~dir:tests_dir "core_sexp_conv.stag" )
    ; ( "bench/programs/power.stag"
      , diff_file ~expect_only:true ~dir:bench_dir "power.stag" )
    ]
  in
  print_s
    [%message
      "quote-file expect tests native parity"
        (results
         : (string * [ `Matched of int * int | `Unsupported_quote ]) list)];
  [%expect
    {|
    ("quote-file expect tests native parity"
     (results
      ((tests/arrays.stag (Matched (9 501)))
       (tests/core_sexp_conv.stag (Matched (10 1003)))
       (bench/programs/power.stag (Matched (1 17))))))
    |}]
;;

let%expect_test "native differential parity: all bench/programs/*.stag" =
  let results =
    sorted_stag_files bench_dir
    |> List.map ~f:(fun file ->
      file, diff_file ~expect_only:false ~dir:bench_dir file)
  in
  print_s
    [%message
      "bench/programs/*.stag native parity"
        (results
         : (string * [ `Matched of int * int | `Unsupported_quote ]) list)];
  [%expect
    {|
    ("bench/programs/*.stag native parity"
     (results
      ((fib.stag (Matched (1 4))) (loops.stag (Matched (1 15)))
       (matching.stag (Matched (1 10))) (power.stag Unsupported_quote)
       (sort.stag (Matched (1 11))) (strings.stag (Matched (1 18))))))
    |}]
;;

let%expect_test "native parity: caught runtime exceptions (Division_by_zero, \
                 Invalid_argument)"
  =
  let source =
    {|
let show_exn f =
  match f () with
  | n -> print_string "ok:"; print_int n; print_endline ""
  | exception Division_by_zero -> print_endline "Division_by_zero"
  | exception Invalid_argument msg ->
    print_string "Invalid_argument:"; print_endline msg

let _ =
  show_exn (fun (_ : unit) -> Int.div 10 0);
  show_exn (fun (_ : unit) -> Int.rem 10 0);
  show_exn (fun (_ : unit) -> Int.div 17 (-5));
  show_exn (fun (_ : unit) -> Int.rem 17 (-5));
  show_exn (fun (_ : unit) ->
    let a = [| 1; 2; 3 |] in
    a.[5]);
  show_exn (fun (_ : unit) ->
    let a = [| 1; 2; 3 |] in
    a.[Int.neg 1] <- 9; 0);
  show_exn (fun (_ : unit) ->
    let _ = Array.make (Int.neg 1) 0 in 0);
  show_exn (fun (_ : unit) -> Char.code (String.get "abc" 5));
  show_exn (fun (_ : unit) -> String.length (String.sub "abc" 2 5));
  show_exn (fun (_ : unit) -> Char.code (Char.of_code 300))
|}
  in
  let tw_out, tw_err = run_treewalk_source source in
  let native = compile_and_run_source ~opt_level:O2 source in
  let tw_err = Option.is_some tw_err in
  let exact_stdout_match = String.equal tw_out native.stdout in
  print_s
    [%message
      (tw_err : bool) (exact_stdout_match : bool) (native : Run_result.t)];
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native
      ((exit_code 0)
       (stdout
         "Division_by_zero\
        \nDivision_by_zero\
        \nok:-3\
        \nok:2\
        \nInvalid_argument:index out of bounds\
        \nInvalid_argument:index out of bounds\
        \nInvalid_argument:Array.make\
        \nInvalid_argument:String.get: index 5 out of bounds of a string of length 3\
        \nInvalid_argument:String.sub: invalid substring (position 2, length 5) of a string of length 3\
        \nInvalid_argument:Char.of_code: invalid character code 300\
        \n")
       (stderr ""))))
    |}]
;;

let%expect_test "native parity: uncaught exceptions, exit codes, match \
                 failure, argv"
  =
  let cases =
    [ ( "uncaught_failure"
      , []
      , {| let _ = print_string "hi:"; raise (Failure "boom\n\"q\"") |} )
    ; "uncaught_div0", [], {| let _ = print_int (Int.div 1 0) |}
    ; ( "uncaught_user_string"
      , []
      , {| exception Custom of string
           let _ = raise (Custom "details") |}
      )
    ; ( "uncaught_user_unit"
      , []
      , {| exception Boom
           let _ = raise Boom |} )
    ; "exit_0", [], {| let _ = print_endline "bye"; exit 0 |}
    ; "exit_3", [], {| let _ = print_endline "err"; exit 3 |}
    ; ( "match_failure"
      , []
      , {| [@@@warning "-non-exhaustive"]
           type t = A | B
           let f x = match x with | A -> 1
           let _ = print_int (f B) |}
      )
    ; ( "argv_echo"
      , [ "alpha"; "beta gamma"; "" ]
      , {| let show xs =
             match xs with
             | Nil -> ()
             | Cons b ->
               match b.* with
               | (x, rest) ->
                 print_string "["; print_string x; print_endline "]";
                 show rest
           let _ = show (argv ()) |}
      )
    ]
  in
  List.iter cases ~f:(fun (label, argv, source) ->
    let tw_out, _tw_err = run_treewalk_source ~argv source in
    let native = compile_and_run_source ~opt_level:O2 ~argv source in
    let stdout_matches = String.equal tw_out native.stdout in
    print_s [%message label (stdout_matches : bool) (native : Run_result.t)]);
  [%expect
    {|
    (uncaught_failure (stdout_matches true)
     (native
      ((exit_code 2) (stdout hi:)
       (stderr "Uncaught exception Failure \"boom\\n\\\"q\\\"\"\n"))))
    (uncaught_div0 (stdout_matches true)
     (native
      ((exit_code 2) (stdout "")
       (stderr "Uncaught exception Division_by_zero\n"))))
    (uncaught_user_string (stdout_matches true)
     (native
      ((exit_code 2) (stdout "")
       (stderr "Uncaught exception Custom \"details\"\n"))))
    (uncaught_user_unit (stdout_matches true)
     (native ((exit_code 2) (stdout "") (stderr "Uncaught exception Boom\n"))))
    (exit_0 (stdout_matches true)
     (native ((exit_code 0) (stdout "bye\n") (stderr ""))))
    (exit_3 (stdout_matches true)
     (native ((exit_code 3) (stdout "err\n") (stderr ""))))
    (match_failure (stdout_matches true)
     (native
      ((exit_code 2) (stdout "")
       (stderr "Fatal error: match failure at test.stag:3:21-42\n"))))
    (argv_echo (stdout_matches true)
     (native
      ((exit_code 0) (stdout  "[alpha]\
                             \n[beta gamma]\
                             \n[]\
                             \n") (stderr ""))))
    |}]
;;
