open! Import

module Outcome = struct
  type t =
    { evaluated : bool
    ; tests : int
    ; failed : int
    ; errors : int
    ; differ : int
    ; stale : int
    ; corrected : int
    ; write_failed : bool
    }

  let print_summary ?target ?(promoted = false) t =
    Out_channel.flush stdout;
    let prefix =
      Option.value_map target ~default:"" ~f:(fun name -> name ^ ": ")
    in
    if t.stale > 0
    then
      eprintf
        "%s%d inline expansion(s) out of date%s\n%!"
        prefix
        t.stale
        (if promoted then " (promoted)" else "");
    if t.failed > 0
    then
      eprintf
        "%s%d of %d test(s) failed%s\n%!"
        prefix
        t.failed
        t.tests
        (if promoted && t.corrected > 0 then " (expectations promoted)" else "");
    if t.differ > 0
    then
      eprintf
        "%s%d difference(s) between compiled and interpreted\n%!"
        prefix
        t.differ
  ;;

  let passed ~mismatches_fail t =
    t.evaluated
    && t.errors = 0
    && t.differ = 0
    && (not t.write_failed)
    && ((not mismatches_fail) || (t.failed = 0 && t.stale = 0))
  ;;
end

module Mode = struct
  type t =
    | Interpreted
    | Compiled of Compiled_binary.Options.t
    | Differential of Compiled_binary.Options.t
    | Js

  let param =
    let%map_open.Command mode =
      choose_one
        ~if_nothing_chosen:Return_none
        [ flag
            "compiled"
            (no_arg_some `Compiled)
            ~doc:" run the tests compiled to a native binary"
        ; flag
            "js"
            (no_arg_some `Js)
            ~doc:" run the tests compiled to JavaScript, by node"
        ; flag
            "differential"
            (no_arg_some `Differential)
            ~doc:
              " run the tests both interpreted and compiled, failing where \
               they differ"
        ]
    and options =
      Compiled_binary.Options.param
        ~default:Compiled_binary.Options.test_default
    in
    let compiled_options () =
      Option.value options ~default:Compiled_binary.Options.test_default
    in
    match mode with
    | Some `Compiled -> Compiled (compiled_options ())
    | Some `Differential -> Differential (compiled_options ())
    | Some `Js ->
      if Option.is_some options
      then failwith "-runtime and -O need -compiled or -differential";
      Js
    | None ->
      if Option.is_some options
      then failwith "-runtime and -O need -compiled or -differential";
      Interpreted
  ;;

  let interpreter = function
    | Js -> Treewalk.interpreter
    | Interpreted | Compiled _ | Differential _ -> Runtime_eval.interpreter
  ;;

  let readme ~cache_dir =
    sprintf
      "With -compiled, the tests run in a native binary, built (see -runtime \
       and -O) and cached in %s/. A test crashing it, or taking longer than \
       -time-limit, fails, and the tests after it run in a new one. -fuel and \
       -max-depth don't apply to them. With -differential, the tests run both \
       interpreted and compiled, and differences between them are errors. With \
       -js, the tests run compiled to JavaScript, by node (from PATH), as \
       -compiled runs them in a binary."
      cache_dir
  ;;
end

let indented text =
  String.split_lines text
  |> List.map ~f:(fun line ->
    if String.is_empty line then line else "  " ^ line)
  |> String.concat ~sep:"\n"
;;

let error_diagnostic error =
  Diagnostic.create ~loc:Loc.none (Error.to_string_hum error)
;;

let run_compiled
  options
  ~jobs
  ~cache_dir
  ?program_source
  ~limits
  ~toplevel_output
  ~paths
  ~tests
  driver
  =
  let%bind.Or_error binary =
    Compiled_binary.build
      options
      ~cache_dir
      ?program_source
      driver
      (Expect_tests (Set.to_list paths))
  in
  Parallel_tests.compiled
    ~jobs
    (Compiled_test_runner.Program.of_binary binary)
    ~time_limit:limits.Limits.time_limit
    ~toplevel_output
    tests
;;

let run_js ~jobs ~js_externals ~limits ~toplevel_output ~tests driver =
  let dir = Filename_unix.temp_dir "stag_js_test" "" in
  let output = dir ^/ "tests.mjs" in
  Exn.protect
    ~finally:(fun () ->
      (try Core_unix.unlink output with
       | Core_unix.Unix_error _ -> ());
      try Core_unix.rmdir dir with
      | Core_unix.Unix_error _ -> ())
    ~f:(fun () ->
      let extern_imports =
        List.map js_externals ~f:(fun (base_dir, spec) ->
          Stag_js.Import_path.resolve_for_output ~base_dir ~output spec)
        |> List.stable_dedup ~compare:String.compare
      in
      let%bind.Or_error source, expect_points =
        Stag_js.Compile.emit_test_runner
          ~extern_imports
          driver
          (List.map tests ~f:(fun (test : Typed.Expect_test.t) -> test.body))
      in
      Out_channel.write_all output ~data:source;
      Parallel_tests.compiled
        ~jobs
        { prog = "node"
        ; use_path = true
        ; args = [ output ]
        ; exceptions = Int.Map.empty
        ; expect_points = Array.of_list expect_points
        }
        ~time_limit:limits.Limits.time_limit
        ~toplevel_output
        tests)
;;

(* What [-differential] compares of a test's result: where an error is is left
   out, as a compiled program only reports where its test is. *)
module Comparable_result = struct
  let same_error a b =
    match
      ( (a : Runtime_error.Report.Kind.t option)
      , (b : Runtime_error.Report.Kind.t option) )
    with
    | Some (Uncaught a), Some (Uncaught b) ->
      Runtime_error.Uncaught.compatible a b
    | _ -> Option.equal Runtime_error.Report.Kind.equal a b
  ;;

  type t =
    { mismatches : (int * string) list
    ; different_outputs : (int * string list) list
    ; error : Runtime_error.Report.Kind.t option [@equal.ignore]
    ; output_before_error : string
    }
  [@@deriving equal, sexp_of]

  let compatible a b = equal a b && same_error a.error b.error

  let of_result
    ({ mismatches; different_outputs; error; output_before_error; _ } :
      Expect_test_runner.Test_result.t)
    =
    let line (loc : Loc.t) = loc.start.#line in
    { mismatches =
        List.map mismatches ~f:(fun { loc; actual; _ } -> line loc, actual)
    ; different_outputs =
        List.map different_outputs ~f:(fun { loc; outputs } ->
          line loc, outputs)
    ; error =
        Option.map error ~f:(fun ({ kind; loc = _ } : Runtime_error.Report.t) ->
          kind)
    ; output_before_error
    }
  ;;
end

let difference ~interpreted ~compiled (test : Typed.Expect_test.t) =
  let interpreted = Comparable_result.of_result interpreted
  and compiled = Comparable_result.of_result compiled in
  Option.some_if
    (not (Comparable_result.compatible interpreted compiled))
    (Diagnostic.create
       ~loc:test.name.loc
       (sprintf
          "Expect test %S differs compiled:\nInterpreted:\n%s\nCompiled:\n%s"
          test.name.txt
          (Sexp.to_string_hum (Comparable_result.sexp_of_t interpreted))
          (Sexp.to_string_hum (Comparable_result.sexp_of_t compiled))))
;;

external stdin_clean : unit -> bool = "stag_build_stdin_clean"
external clear_stdin : unit -> unit = "stag_build_clear_stdin"

let run_with_io
  ~input
  ?(mode = Mode.Interpreted)
  ?(jobs = 1)
  ?(js_externals = [])
  ~cache_dir
  ?program_source
  ~limits
  ~report
  ~write
  ~files
  driver
  =
  let paths =
    List.map files ~f:(fun (file : Source_file.t) -> file.path)
    |> String.Set.of_list
  in
  let expansions =
    List.filter (Inline_expansion.stale driver) ~f:(fun expansion ->
      Set.mem paths (Loc.file_name expansion.loc))
  in
  List.iter expansions ~f:(fun expansion ->
    report (Inline_expansion.diagnostic expansion));
  let tests = Expect_test_runner.tests ~files:paths driver in
  let eval () =
    let clean = stdin_clean () in
    let saved = Core_unix.dup ~close_on_exec:true Core_unix.stdin in
    let result =
      Exn.protect
        ~finally:(fun () ->
          Core_unix.dup2 ~src:saved ~dst:Core_unix.stdin ();
          Core_unix.close saved;
          if clean then clear_stdin ())
        ~f:(fun () ->
          Core_unix.dup2
            ~src:(Core_unix.descr_of_in_channel input)
            ~dst:Core_unix.stdin
            ();
          Driver.eval ~limits driver)
    in
    match result with
    | Ok () -> true
    | Error error ->
      report (Diagnostic.of_runtime_error error);
      false
  in
  let interpreted () = Parallel_tests.interpreted ~jobs ~limits driver tests in
  let compiled options ~toplevel_output =
    match
      run_compiled
        options
        ~jobs
        ~cache_dir
        ?program_source
        ~limits
        ~toplevel_output
        ~paths
        ~tests
        driver
    with
    | Ok results -> Some results
    | Error error ->
      report (error_diagnostic error);
      None
  in
  let evaluated, results, differences =
    match mode with
    | Interpreted ->
      let evaluated = eval () in
      evaluated, (if evaluated then interpreted () else []), []
    | Compiled options ->
      (match compiled options ~toplevel_output:print_string with
       | Some results -> true, results, []
       | None -> false, [], [])
    | Js ->
      (match
         run_js
           ~jobs
           ~js_externals
           ~limits
           ~toplevel_output:print_string
           ~tests
           driver
       with
       | Ok results -> true, results, []
       | Error error ->
         report (error_diagnostic error);
         false, [], [])
    | Differential options ->
      (* Compiled first, as the program isn't evaluated yet. *)
      let compiled_toplevel = Buffer.create 64 in
      let compiled_results =
        compiled options ~toplevel_output:(Buffer.add_string compiled_toplevel)
      in
      let interpreted_toplevel = Buffer.create 64 in
      let evaluated =
        Interpreter.with_output
          (Driver.interpreter driver)
          (Buffer.add_string interpreted_toplevel)
          ~f:eval
      in
      print_string (Buffer.contents interpreted_toplevel);
      let results = if evaluated then interpreted () else [] in
      (match compiled_results with
       | None -> false, results, []
       | Some compiled_results ->
         let toplevel =
           let interpreted = Buffer.contents interpreted_toplevel
           and compiled = Buffer.contents compiled_toplevel in
           Option.some_if
             (evaluated && not (String.equal interpreted compiled))
             (Diagnostic.create
                ~loc:Loc.none
                (sprintf
                   "The toplevel's output differs compiled:\n\
                    Interpreted:\n\
                    %s\n\
                    Compiled:\n\
                    %s"
                   (indented interpreted)
                   (indented compiled)))
         in
         let differences =
           if not evaluated
           then []
           else
             List.map3_exn
               tests
               results
               compiled_results
               ~f:(fun test interpreted compiled ->
                 difference ~interpreted ~compiled test)
             |> List.filter_opt
         in
         evaluated, results, Option.to_list toplevel @ differences)
  in
  List.iter results ~f:(fun result ->
    List.iter (Diagnostic.of_test_result result) ~f:report);
  List.iter differences ~f:report;
  let written =
    List.map files ~f:(fun ({ path; contents } as file) ->
      let corrected =
        Corrected_file.create ~path ~contents ~tests:results ~expansions
      in
      match write file ~corrected with
      | Ok () -> Ok (Option.is_some corrected)
      | Error diagnostic ->
        report diagnostic;
        Error ())
  in
  Out_channel.flush stdout;
  { Outcome.evaluated
  ; tests = List.length results
  ; failed =
      List.count results ~f:(Fn.non Expect_test_runner.Test_result.passed)
  ; errors =
      List.count results ~f:(fun result ->
        Option.is_some result.error
        || not (List.is_empty result.different_outputs))
  ; differ = List.length differences
  ; stale = List.length expansions
  ; corrected =
      List.count written ~f:(fun written ->
        Result.equal Bool.equal Unit.equal written (Ok true))
  ; write_failed = List.exists written ~f:Result.is_error
  }
;;

let run
  ?mode
  ?jobs
  ?js_externals
  ~cache_dir
  ?program_source
  ~limits
  ~report
  ~write
  ~files
  driver
  =
  In_channel.with_file "/dev/null" ~f:(fun input ->
    Interpreter.with_input (Driver.interpreter driver) input ~f:(fun () ->
      run_with_io
        ~input
        ?mode
        ?jobs
        ?js_externals
        ~cache_dir
        ?program_source
        ~limits
        ~report
        ~write
        ~files
        driver))
;;
