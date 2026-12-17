open! Import
open Test_helpers

let tests_dir = "../../../tests"
let bench_dir = "../../../bench/programs"
let jit_lib = "../../jit/runner/stag_jit_runner.so"

(* Deterministic limits only: a wall-clock limit fails the corpus whenever the
   machine is loaded, and fuel bounds a runaway evaluation as surely. *)
let corpus_limits =
  { Limits.fuel = Some 100_000_000
  ; max_depth = Some 100_000
  ; time_limit = None
  }
;;

let compile_and_run_both_programs
  ?(opt_level = Llvm.Opt_level.O0)
  ?runtime_codegen
  ?argv
  program
  =
  let c_res =
    compile_and_run_program ~opt_level ?runtime_codegen ?argv program
  in
  let stag_res =
    compile_and_run_program
      ~opt_level
      ?runtime_codegen
      ~rt_archive:Stag_runtime_archive.content
      ?argv
      program
  in
  if not (Run_result.equal c_res stag_res)
  then
    raise_s
      [%message
        "C runtime vs Stag runtime mismatch"
          (c_res : Run_result.t)
          (stag_res : Run_result.t)];
  c_res
;;

let compile_and_run_both_sources ?opt_level ?argv source =
  compile_and_run_both_programs ?opt_level ?argv (lower_source_exn source)
;;

let diff_file ~expect_only ~dir filename =
  let full_path = Filename.concat dir filename in
  let source_file =
    { Source_file.path = filename; contents = In_channel.read_all full_path }
  in
  let runtime_codegen =
    if String.is_substring source_file.contents ~substring:"Code.run"
    then (
      let source =
        Stag_jit.Program_source.create ~expect_tests:true [ source_file ]
      in
      Some
        ( source
        , { Core_ir.Runtime_codegen.program =
              Stag_jit.Program_source.to_string source
          ; lib = Filename_unix.realpath jit_lib
          } ))
    else None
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
  (* 2. Lower to Core IR via Runtime_eval, compile natively, and run *)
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
          match runtime_codegen with
          | Some (source, _) ->
            Stag_jit.Program_source.extra_exprs source rt_driver
          | None ->
            List.mapi checked.program.expect_tests ~f:(fun i t ->
              sprintf "expect_%d" i, t.body)
        in
        Core_ir.Lower.of_lower
          (Runtime_eval.lower rt)
          ~state:(Runtime_eval.runtime_state rt)
          ~toplevels
          ~extra_exprs:expect_exprs
          ?runtime_codegen:(Option.map runtime_codegen ~f:snd)
          ())
  in
  let prog =
    match prog_or_err with
    | Error err ->
      raise_s [%message "Lowering failed" (filename : string) (err : Error.t)]
    | Ok prog -> prog
  in
  Or_error.ok_exn (Core_ir.Verify.check_program prog);
  let res =
    compile_and_run_both_programs
      ~runtime_codegen:(Option.is_some runtime_codegen)
      prog
  in
  if res.exit_code <> 0 || not (String.is_empty res.stderr)
  then
    raise_s
      [%message
        "Native execution failed" (filename : string) (res : Run_result.t)];
  if not (String.equal tw_stdout res.stdout)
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

let print_parity ~label ~dir files =
  let results =
    List.map files ~f:(fun file -> file, diff_file ~expect_only:false ~dir file)
  in
  print_s [%message label (results : (string * [ `Matched of int * int ]) list)]
;;

let tests_shard ~shard ~shards =
  print_parity
    ~label:(sprintf "tests/*.stag native parity, shard %d of %d" shard shards)
    ~dir:tests_dir
    (Corpus.shard tests_dir ~shard ~shards)
;;

let bench () =
  print_parity
    ~label:"bench/programs/*.stag native parity"
    ~dir:bench_dir
    (Corpus.stag_files bench_dir)
;;
