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
      | Exceeded _ -> "Exceeded"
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

let run_file_diff ~dir filename =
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
      ~interpreter:Runtime_eval.interpreter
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

let corpus_shard ~shard ~shards =
  let summaries =
    List.map (Corpus.shard tests_dir ~shard ~shards) ~f:(fun file ->
      match Or_error.try_with (fun () -> run_file_diff ~dir:tests_dir file) with
      | Ok (`Ok (expect_tests, toplevels)) -> file, Ok (expect_tests, toplevels)
      | Ok (`Check_error n) ->
        file, Error (Error.create_s [%message "Check_error" (n : int)])
      | Error err -> file, Error err)
  in
  print_s
    [%message
      "tests/*.stag differential"
        (shard : int)
        (shards : int)
        (summaries : (string * (int * int) Or_error.t) list)]
;;
