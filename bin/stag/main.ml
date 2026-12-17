open! Import

let write_stderr string =
  try
    Out_channel.output_string stderr string;
    Out_channel.flush stderr
  with
  | Sys_error _ -> ()
;;

(* Before writing to stderr, so the two keep their order. A failure is left to
   [exit_flushing]. *)
let flush_before_stderr () =
  try Out_channel.flush stdout with
  | Sys_error _ -> ()
;;

(* Exits with [code], or fails if stdout can't be written. *)
let exit_flushing code =
  match Out_channel.flush stdout with
  | () ->
    (* If a write to stderr failed earlier, [exit] would flush it again and
       raise. *)
    (match Out_channel.flush stderr with
     | () -> exit code
     | exception Sys_error _ -> Core_unix.exit_immediately code)
  | exception Sys_error message ->
    write_stderr (sprintf "Error: Writing to stdout failed: %s\n" message);
    (* [exit] would flush stdout again, raising. *)
    Core_unix.exit_immediately (Int.max code 1)
;;

let dedup paths =
  List.stable_dedup
    paths
    ~compare:(Comparable.lift String.compare ~f:Fs.canonical)
;;

(* A [.stag]'s [.stagi] beside it seals it, given or not. *)
let with_interfaces paths =
  List.concat_map paths ~f:(fun path ->
    let interface = path ^ "i" in
    if String.is_suffix path ~suffix:Source_file.extension
       && Sys_unix.file_exists_exn interface
    then [ path; interface ]
    else [ path ])
;;

(* With [interfaces], each [.stag]'s [.stagi] too. *)
let read_files ?(interfaces = true) paths =
  dedup (if interfaces then with_interfaces paths else paths)
  |> List.map ~f:(fun path ->
    match In_channel.read_all path with
    | contents -> { Source_file.path; contents }
    | exception Sys_error message ->
      write_stderr (sprintf "Error: %s\n" message);
      exit_flushing 2)
;;

(* Files under the current directory, eg. the prelude's sources in a checkout,
   which are absolute, are named relative to it. *)
let relative_loc =
  let cwd = lazy (Sys_unix.getcwd () ^ "/") in
  fun (loc : Loc.t) ->
    match String.chop_prefix (Loc.file_name loc) ~prefix:(force cwd) with
    | Some file -> { loc with file = Loc.File.of_string file }
    | None -> loc
;;

let contents files path =
  match
    List.find_map files ~f:(fun (file : Source_file.t) ->
      Option.some_if (String.equal file.path path) file.contents)
  with
  | Some contents -> Some contents
  | None -> Option.try_with (fun () -> In_channel.read_all path)
;;

let report files diagnostic =
  flush_before_stderr ();
  write_stderr
    (Diagnostic.to_string_hum
       ~contents:(contents files)
       (Diagnostic.relocate diagnostic ~f:relative_loc))
;;

let report_all files diagnostics =
  flush_before_stderr ();
  write_stderr
    (Diagnostic.list_to_string_hum
       ~contents:(contents files)
       (List.map diagnostics ~f:(Diagnostic.relocate ~f:relative_loc)))
;;

let warn_stale files driver =
  List.iter (Inline_expansion.stale driver) ~f:(fun expansion ->
    report files { (Inline_expansion.diagnostic expansion) with warning = true })
;;

(* Prints the diff of each correction of an interface, writing it beside its
   source if [write]. *)
let correct_interfaces
  ~write
  ~print_diffs
  (corrections : Interface_file.Correction.t list)
  =
  List.iter corrections ~f:(fun { file; corrected; stale = _ } ->
    let corrected_path = file.path ^ ".corrected" in
    if print_diffs
    then
      Option.iter
        (Text_diff.unified
           ~old_name:file.path
           ~new_name:corrected_path
           ~old:file.contents
           ~new_:corrected)
        ~f:print_string;
    if write then Out_channel.write_all corrected_path ~data:corrected)
;;

(* The driver of the program, and the prelude it sees. With [write_corrections],
   the correction of an interface with a stale [[%%generated]] block is written
   beside it. *)
let check_with_prelude
  ?interpreter
  ?output
  ?(write_corrections = false)
  ?(print_interface_diffs = true)
  config
  files
  =
  match
    Pipeline.check ?interpreter ?output config (Pipeline.parse_files files)
  with
  | Error diagnostic ->
    report [] diagnostic;
    exit_flushing 1
  | Ok (prelude, checked) ->
    let checked, corrections =
      Pipeline.Checked.with_interfaces checked ~files
    in
    correct_interfaces
      ~write:write_corrections
      ~print_diffs:print_interface_diffs
      corrections;
    report_all files (checked : Pipeline.Checked.t).warnings;
    (match Pipeline.Checked.to_result checked with
     | Ok driver -> driver, prelude
     | Error diagnostics ->
       report_all files diagnostics;
       exit_flushing 1)
;;

let check
  ?interpreter
  ?output
  ?write_corrections
  ?print_interface_diffs
  config
  files
  =
  fst
    (check_with_prelude
       ?interpreter
       ?output
       ?write_corrections
       ?print_interface_diffs
       config
       files)
;;

let eval ?argv ~limits files driver =
  match Driver.eval ?argv ~limits driver with
  | Ok () -> ()
  | Error error ->
    (match Stag_eval.Runtime_error.exit_code error with
     | Some code -> exit_flushing code
     | None ->
       report files (Diagnostic.of_runtime_error error);
       exit_flushing 1)
;;

let files_param =
  Command.Param.(anon (non_empty_sequence_as_list ("FILE" %: string)))
;;

(* The sources of the prelude among [paths] are checked as the prelude of their
   checkout, then the others as a program that sees it. *)
let check_with_prelude_sources ~limits ~warnings ~modes ~sources ~program =
  let checkout = snd (List.hd_exn sources) in
  List.iter sources ~f:(fun (path, other) ->
    if not
         (String.equal
            (Stdlib_checkout.root other)
            (Stdlib_checkout.root checkout))
    then (
      write_stderr
        (sprintf
           "Error: %s and %s are sources of the preludes of different \
            checkouts, which are not checked together\n"
           (fst (List.hd_exn sources))
           path);
      exit_flushing 1));
  let prelude =
    match Stdlib_checkout.prelude checkout with
    | Ok prelude -> prelude
    | Error diagnostic ->
      report [] diagnostic;
      exit_flushing 1
  in
  let checked = Pipeline.check_prelude ~warnings ~limits prelude in
  report_all [] checked.warnings;
  match Pipeline.Checked.to_result checked with
  | Error diagnostics ->
    report_all [] diagnostics;
    exit_flushing 1
  | Ok driver ->
    warn_stale [] driver;
    let checked = Driver.checked driver in
    let signature = checked.signature in
    List.iter sources ~f:(fun (path, _) ->
      match
        Stdlib_checkout.signature_of_source
          checkout
          signature
          (Fs.canonical path)
      with
      | Ok signature ->
        print_string
          (Signature.to_string_hum
             ~of_prelude:true
             ~modes
             ~crosses_access:checked.crosses_access
             signature)
      | Error diagnostic ->
        report [] diagnostic;
        exit_flushing 1);
    if not (List.is_empty program)
    then (
      let files = read_files program in
      let driver =
        match
          Pipeline.check_sources
            ~warnings
            ~prelude:(Parsed prelude)
            ~limits
            (Pipeline.parse_files files)
          |> fun checked ->
          report_all files (checked : Pipeline.Checked.t).warnings;
          Pipeline.Checked.to_result checked
        with
        | Ok driver -> driver
        | Error diagnostics ->
          report_all files diagnostics;
          exit_flushing 1
      in
      warn_stale files driver;
      let checked = Driver.checked driver in
      print_string
        (Signature.to_string_hum
           ~modes
           ~crosses_access:checked.crosses_access
           checked.signature))
;;

let check_command =
  Command.basic
    ~summary:"Typecheck the program of the files and print its signature"
    ~readme:(fun () ->
      Pipeline_config.limits_readme ~phases:"compile time and evaluation"
      ^ sprintf
          "\n\n\
           Files of the prelude in a stag checkout (a directory with a %s \
           file), %s and %s/*.stag, are checked as the prelude, and their \
           signatures printed, then the other files as a program that sees it. \
           A program in a checkout sees the prelude of its sources, not the \
           embedded one."
          Stdlib_checkout.marker_file
          Stdlib_checkout.prelude_file
          Stdlib_checkout.core_dir)
    (let%map_open.Command paths = files_param
     and limits = Pipeline_config.limits_param ()
     and warnings = Pipeline_config.warnings_param
     and () = Timings.param
     and modes =
       flag
         "modes"
         no_arg
         ~doc:
           " print the modes of the signature in full: each mode written, and \
            the constraints between them"
     in
     fun () ->
       let sources, program =
         List.partition_map (dedup paths) ~f:(fun path ->
           match Stdlib_checkout.of_source (Fs.canonical path) with
           | Some checkout -> First (path, checkout)
           | None -> Second path)
       in
       (match sources with
        | _ :: _ ->
          check_with_prelude_sources ~limits ~warnings ~modes ~sources ~program
        | [] ->
          let files = read_files paths in
          let driver =
            check
              ~write_corrections:true
              (Pipeline_config.create ~warnings ~limits paths)
              files
          in
          warn_stale files driver;
          let checked = Driver.checked driver in
          print_string
            (Signature.to_string_hum
               ~modes
               ~crosses_access:checked.crosses_access
               checked.signature));
       exit_flushing 0)
;;

(* The interface of a source of [checkout]'s [Core], ignoring its [.stagi]. *)
let print_prelude_interface ~limits ~warnings checkout path ~module_name =
  let sources =
    match Stdlib_checkout.sources checkout with
    | Ok sources -> sources
    | Error diagnostic ->
      report [] diagnostic;
      exit_flushing 1
  in
  let sources =
    { sources with
      interfaces =
        List.filter sources.interfaces ~f:(fun (file : Source_file.t) ->
          not
            ([%equal: (string, string) Result.t]
               (Source_file.module_name file.path)
               (Ok module_name)))
    }
  in
  let prelude =
    match Prelude.parse sources with
    | Ok prelude -> prelude
    | Error error ->
      report [] (Diagnostic.of_source_file_error error);
      exit_flushing 1
  in
  let checked = Pipeline.check_prelude ~warnings ~limits prelude in
  report_all [] checked.warnings;
  match Pipeline.Checked.to_result checked with
  | Error diagnostics ->
    report_all [] diagnostics;
    exit_flushing 1
  | Ok driver ->
    (match
       Interface_file.print
         ~of_prelude:true
         (Driver.checked driver)
         ~path:[ "Core"; module_name ]
     with
     | Some interface -> print_string interface
     | None ->
       write_stderr
         (sprintf "Error: %s is not a module of the prelude's Core\n" path);
       exit_flushing 1)
;;

let print_interface_command =
  Command.basic
    ~summary:"Print the inferred interface of a file, as a .stagi"
    ~readme:(fun () ->
      "The interface of FILE is the signature its definitions have, ignoring \
       its .stagi, if any, printed as the items of a .stagi. The other files \
       are the rest of the program, which FILE may use. With -corrected, \
       prints FILE's .stagi with its [%%generated] blocks regenerated instead, \
       which a dune rule can diff against it.")
    (let%map_open.Command path = anon ("FILE" %: string)
     and others = anon (sequence ("OTHER" %: string))
     and limits = Pipeline_config.limits_param ()
     and warnings = Pipeline_config.warnings_param
     and corrected =
       flag
         "corrected"
         no_arg
         ~doc:" print FILE's .stagi with its [%%generated] blocks regenerated"
     in
     fun () ->
       let interface = path ^ "i" in
       let module_name =
         match Source_file.module_name path with
         | Ok name -> name
         | Error message ->
           write_stderr (sprintf "Error: %s\n" message);
           exit_flushing 2
       in
       let files =
         read_files (path :: others)
         |> List.filter ~f:(fun (file : Source_file.t) ->
           corrected || not (String.equal file.path interface))
       in
       let config = Pipeline_config.create ~warnings ~limits (path :: others) in
       match Stdlib_checkout.of_source (Fs.canonical path) with
       | Some checkout when not corrected ->
         print_prelude_interface ~limits ~warnings checkout path ~module_name;
         exit_flushing 0
       | Some _ | None ->
         if corrected
         then (
           match Pipeline.check config (Pipeline.parse_files files) with
           | Error diagnostic ->
             report [] diagnostic;
             exit_flushing 1
           | Ok (_, checked) ->
             let checked, corrections =
               Pipeline.Checked.with_interfaces
                 checked
                 ~files:
                   (List.filter files ~f:(fun (file : Source_file.t) ->
                      String.equal file.path interface))
             in
             (match
                ( corrections
                , List.find files ~f:(fun file ->
                    String.equal file.path interface) )
              with
              | { corrected; _ } :: _, _ -> print_string corrected
              | [], Some file -> print_string file.contents
              | [], None ->
                write_stderr (sprintf "Error: %s does not exist\n" interface);
                exit_flushing 2);
             (* Stale blocks are what the output corrects. *)
             let stale =
               List.concat_map corrections ~f:(fun correction ->
                 correction.stale)
             in
             (match
                List.filter checked.diagnostics ~f:(fun diagnostic ->
                  not (List.mem stale diagnostic.loc ~equal:Loc.equal))
              with
              | [] -> ()
              | errors ->
                report_all files errors;
                exit_flushing 1))
         else (
           let driver = check config files in
           let checked = Driver.checked driver in
           match Interface_file.print checked ~path:[ module_name ] with
           | Some interface -> print_string interface
           | None ->
             write_stderr
               (sprintf "Error: %s is not a module of the program\n" path);
             exit_flushing 1);
         exit_flushing 0)
;;

let run_command =
  Command.basic
    ~summary:"Typecheck and evaluate the program of the files"
    ~readme:(fun () ->
      Pipeline_config.limits_readme ~phases:"compile time and evaluation")
    (let%map_open.Command paths = files_param
     and limits = Pipeline_config.limits_param ()
     and warnings = Pipeline_config.warnings_param
     and () = Timings.param
     and argv =
       flag
         "--"
         escape
         ~doc:"ARG... the program's arguments, as [argv ()] returns them"
     in
     fun () ->
       let files = read_files paths in
       let driver =
         check (Pipeline_config.create ~warnings ~limits paths) files
       in
       warn_stale files driver;
       eval ?argv ~limits files driver;
       exit_flushing 0)
;;

let compile_command =
  Command.basic
    ~summary:
      "Compile the program of the files to a native executable/object or \
       JavaScript"
    ~readme:(fun () -> Pipeline_config.limits_readme ~phases:"compile time")
    (let%map_open.Command paths = files_param
     and target =
       flag
         "target"
         ~aliases:[ "--target" ]
         (optional_with_default "native" string)
         ~doc:"TARGET compilation target: native (default) or js"
     and output =
       flag
         "o"
         (optional string)
         ~doc:
           "PATH output path (default: a.out, a.o with -c/--freestanding, or \
            a.mjs with --target=js)"
     and js_externs =
       flag
         "js-extern"
         ~aliases:[ "--js-extern" ]
         (listed string)
         ~doc:
           "PATH JS external .mjs module path or ESM specifier (repeatable, \
            --target=js only)"
     and compile_only =
       flag
         "c"
         no_arg
         ~doc:
           " compile to a relocatable object file (.o) without linking (native \
            only)"
     and freestanding =
       flag
         "freestanding"
         ~aliases:[ "--freestanding" ]
         no_arg
         ~doc:
           " compile freestanding (zero Stag runtime dependency; implies -c; \
            native only)"
     and emit_llvm =
       flag
         "emit-llvm"
         ~aliases:[ "--emit-llvm" ]
         (optional string)
         ~doc:"PATH write emitted LLVM IR to PATH (native only)"
     and opt =
       flag
         "O"
         (optional int)
         ~doc:"LEVEL optimization level 0..3 (default: 2; native only)"
     and runtime =
       flag
         "runtime"
         ~aliases:[ "--runtime" ]
         (optional string)
         ~doc:
           "RUNTIME runtime archive to link: c (default) or stag (native only; \
            ignored with -c/--freestanding)"
     and runtime_codegen =
       flag
         "runtime-codegen"
         ~aliases:[ "--runtime-codegen" ]
         no_arg
         ~doc:
           " compile the code Stag.Code.run runs when it runs (needs clang at \
            run time; native only)"
     and limits = Pipeline_config.limits_param ()
     and warnings = Pipeline_config.warnings_param
     and () = Timings.param in
     fun () ->
       let fail_with err =
         write_stderr (sprintf "Error: %s\n" (Error.to_string_hum err));
         exit_flushing 1
       in
       let target =
         match Compile_target.of_string target with
         | Ok target -> target
         | Error err ->
           write_stderr (sprintf "Error: %s\n" (Error.to_string_hum err));
           exit_flushing 2
       in
       match target with
       | Js ->
         let invalid_js_flags =
           List.filter_opt
             [ Option.some_if compile_only "-c"
             ; Option.some_if freestanding "--freestanding"
             ; Option.map emit_llvm ~f:(Fn.const "--emit-llvm")
             ; Option.map runtime ~f:(Fn.const "--runtime")
             ; Option.some_if runtime_codegen "--runtime-codegen"
             ; Option.map opt ~f:(Fn.const "-O")
             ]
         in
         if not (List.is_empty invalid_js_flags)
         then (
           write_stderr
             (sprintf
                "Error: %s can't be used with --target=js\n"
                (String.concat ~sep:", " invalid_js_flags));
           exit_flushing 2);
         let output = Option.value output ~default:"a.mjs" in
         let files = read_files paths in
         let config = Pipeline_config.create ~warnings ~limits paths in
         let driver = check ~interpreter:Treewalk.interpreter config files in
         warn_stale files driver;
         let cwd = Sys_unix.getcwd () in
         let extern_imports =
           List.map js_externs ~f:(fun spec ->
             Js.Import_path.resolve_for_output ~cwd ~base_dir:cwd ~output spec)
           |> List.stable_dedup ~compare:String.compare
         in
         (match Js.Compile.compile_to_file ~extern_imports driver ~output with
          | Ok () -> exit_flushing 0
          | Error err -> fail_with err)
       | Native ->
         if not (List.is_empty js_externs)
         then (
           write_stderr
             "Error: --js-extern can't be used with --target=native\n";
           exit_flushing 2);
         let object_only = compile_only || freestanding in
         if runtime_codegen && object_only
         then (
           write_stderr
             "Error: -runtime-codegen can't be used with -c or --freestanding\n";
           exit_flushing 2);
         let output =
           Option.value output ~default:(if object_only then "a.o" else "a.out")
         in
         let opt_level =
           match Llvm.Opt_level.of_int (Option.value opt ~default:2) with
           | Ok level -> level
           | Error err ->
             write_stderr (sprintf "Error: %s\n" (Error.to_string_hum err));
             exit_flushing 2
         in
         let runtime_kind =
           match
             Compiled_binary.Runtime.of_string
               (Option.value runtime ~default:"c")
           with
           | Ok kind -> kind
           | Error err ->
             write_stderr (sprintf "Error: %s\n" (Error.to_string_hum err));
             exit_flushing 2
         in
         let files = read_files paths in
         let config = Pipeline_config.create ~warnings ~limits paths in
         let driver =
           check ~interpreter:Runtime_eval.interpreter config files
         in
         warn_stale files driver;
         let runtime_codegen =
           if not runtime_codegen
           then None
           else (
             let prelude =
               match config.prelude with
               | Embedded -> Ok None
               | Checkout checkout ->
                 Stdlib_checkout.sources checkout
                 |> Result.map ~f:Option.some
                 |> Result.map_error ~f:(fun diagnostic ->
                   Error.of_string
                     (Diagnostic.to_string_hum
                        ~contents:(Fn.const None)
                        diagnostic))
             in
             match Or_error.both prelude (Stag_jit.Jit_lib.find ()) with
             | Error err -> fail_with err
             | Ok (prelude, lib) ->
               Some
                 { Core_ir.Runtime_codegen.program =
                     Stag_jit.Program_source.to_string
                       (Stag_jit.Program_source.create ?prelude files)
                 ; lib
                 })
         in
         let rt = Runtime_eval.of_interpreter (Driver.interpreter driver) in
         let lowered =
           Exn.protect
             ~finally:(fun () -> Runtime_eval.destroy rt)
             ~f:(fun () ->
               Core_ir.Lower.of_lower
                 (Runtime_eval.lower rt)
                 ~state:(Runtime_eval.runtime_state rt)
                 ~freestanding
                 ?runtime_codegen
                 ~toplevels:(Driver.eval_order driver)
                 ())
         in
         let program =
           match lowered with
           | Ok program -> program
           | Error err ->
             write_stderr (sprintf "Error: %s\n" (Error.to_string_hum err));
             exit_flushing 1
         in
         if freestanding
         then (
           match Core_ir.Verify.check_freestanding program with
           | Ok () -> ()
           | Error err ->
             write_stderr (sprintf "Error: %s\n" (Error.to_string_hum err));
             exit_flushing 1)
         else (
           match Core_ir.Verify.check_program program with
           | Ok () -> ()
           | Error err ->
             write_stderr
               (sprintf "Internal error: %s\n" (Error.to_string_hum err));
             exit_flushing 1);
         let compiled =
           if object_only
           then
             Llvm.Compile.compile_to_object
               ~opt_level
               ~freestanding
               ?emit_llvm
               program
               ~output
           else
             Llvm.Compile.compile_to_exe
               ~opt_level
               ~runtime_codegen:(Option.is_some runtime_codegen)
               ?rt_archive:(Compiled_binary.Runtime.rt_archive runtime_kind)
               ?emit_llvm
               program
               ~output
         in
         (match compiled with
          | Ok () -> ()
          | Error err ->
            write_stderr (sprintf "Error: %s\n" (Error.to_string_hum err));
            exit_flushing 1);
         exit_flushing 0)
;;

let compiled_dir = "_stag/compiled"

let test_command =
  Command.basic
    ~summary:"Run the expect tests of the program of the files"
    ~readme:(fun () ->
      "Each failing FILE is corrected into FILE.corrected, or in place with \
       -promote, and the diff printed. With -print-corrected, the program is \
       one FILE, printed to stdout corrected (or as it is if it passes), \
       without writing any file, eg. for a dune rule diffing it with FILE. "
      ^ "Stale inline expansions ([include%inline] and [module%inline]) are \
         corrected likewise. "
      ^ Test_and_correct.Mode.readme ~cache_dir:compiled_dir
      ^ " "
      ^ Pipeline_config.limits_readme
          ~phases:"compile time, evaluation and each test")
    (let%map_open.Command paths = files_param
     and limits = Pipeline_config.limits_param ()
     and warnings = Pipeline_config.warnings_param
     and () = Timings.param
     and mode =
       choose_one
         ~if_nothing_chosen:(Default_to `Write_corrected)
         [ flag
             "promote"
             ~aliases:[ "--promote" ]
             (no_arg_some `Promote)
             ~doc:" correct the files in place"
         ; flag
             "print-corrected"
             (no_arg_some `Print_corrected)
             ~doc:" print the corrected FILE to stdout"
         ]
     and test_mode = Test_and_correct.Mode.param in
     fun () ->
       let files = read_files paths in
       let implementations =
         List.filter files ~f:(fun (file : Source_file.t) ->
           not (Source_file.is_interface file.path))
       in
       (match mode, implementations with
        | `Print_corrected, _ :: _ :: _ ->
          eprintf "Error: -print-corrected takes one FILE\n%!";
          exit 2
        | _ -> ());
       let driver =
         check
           ~interpreter:(Test_and_correct.Mode.interpreter test_mode)
           ~print_interface_diffs:
             (match mode with
              | `Print_corrected -> false
              | `Promote | `Write_corrected -> true)
           (Pipeline_config.create ~warnings ~limits paths)
           files
       in
       let outcome =
         Test_and_correct.run
           ~mode:test_mode
           ~cache_dir:compiled_dir
           ~limits
           ~report:(report files)
           ~write:(fun { path; contents } ~corrected ->
             let corrected_path = path ^ ".corrected" in
             Fs.try_ ~path (fun () ->
               let remove_corrected () =
                 if Sys_unix.file_exists_exn corrected_path
                 then Sys_unix.remove corrected_path
               in
               match mode, corrected with
               | `Print_corrected, _ ->
                 print_string (Option.value corrected ~default:contents)
               | (`Promote | `Write_corrected), None -> remove_corrected ()
               | ((`Promote | `Write_corrected) as mode), Some corrected ->
                 Option.iter
                   (Text_diff.unified
                      ~old_name:path
                      ~new_name:corrected_path
                      ~old:contents
                      ~new_:corrected)
                   ~f:print_string;
                 (match mode with
                  | `Promote ->
                    Out_channel.write_all path ~data:corrected;
                    remove_corrected ()
                  | `Write_corrected ->
                    Out_channel.write_all corrected_path ~data:corrected)))
           ~files:implementations
           driver
       in
       Test_and_correct.Outcome.print_summary
         ~promoted:
           (match mode with
            | `Promote -> true
            | `Print_corrected | `Write_corrected -> false)
         outcome;
       if not
            (Test_and_correct.Outcome.passed
               ~mismatches_fail:
                 (match mode with
                  | `Write_corrected -> true
                  | `Promote | `Print_corrected -> false)
               outcome)
       then exit 1)
;;

let bench_command ~fake_clock =
  Command.basic
    ~summary:"Run the benchmarks of the program of the files"
    ~readme:(fun () ->
      "Runs the let%bench benchmarks whose names contain any -filter (all \
       without), or with -phases benchmarks the interpreter on the program: \
       parsing, typechecking and evaluating it. Output of the program is \
       discarded. Baselines are saved in -baseline-dir. Benchmarks are \
       unlimited; limits apply to compile time and evaluation. "
      ^ Compiled_bench.readme ~cache_dir:compiled_dir)
    (let%map_open.Command paths = files_param
     and limits = Pipeline_config.limits_param ()
     and warnings = Pipeline_config.warnings_param
     and options = Bench_command.Options.param ~fake_clock
     and filters =
       flag
         "filter"
         (listed string)
         ~doc:"SUBSTRING run only the benchmarks whose names contain it"
     and phases =
       flag "phases" no_arg ~doc:" benchmark the phases of the interpreter"
     and compiled = Compiled_bench.param
     and baseline_dir =
       flag
         "baseline-dir"
         (optional_with_default "_stag/bench" string)
         ~doc:"DIR where baselines are saved (default: _stag/bench)"
     in
     if phases && Option.is_some compiled
     then failwith "-phases and -compiled are exclusive";
     fun () ->
       let files = read_files paths in
       let driver, prelude =
         check_with_prelude
           ~output:ignore
           (Pipeline_config.create ~warnings ~limits paths)
           files
       in
       warn_stale files driver;
       let or_exit = function
         | Ok benches -> benches
         | Error diagnostic ->
           report files diagnostic;
           exit 1
       in
       let benches, mode, close =
         match phases, compiled with
         | true, _ ->
           ( Phase_bench.benches
               ~prelude:(Pipeline_config.Loaded_prelude.toplevels prelude)
               (Phase_bench.parse_files files)
           , Measure.Baseline.Mode.Interpreted
           , Fn.id )
         | false, None ->
           eval ~limits files driver;
           ( or_exit (Bench_runner.benches driver)
           , Measure.Baseline.Mode.Interpreted
           , Fn.id )
         | false, Some compiled_options ->
           let compiled =
             or_exit
               (Compiled_bench.create
                  compiled_options
                  ~cache_dir:compiled_dir
                  ~fake_clock:options.fake_clock
                  ~source:(Compiled_bench.read_source ~root:".")
                  driver)
           in
           ( Compiled_bench.benches compiled
           , Compiled_binary.Options.baseline_mode compiled_options
           , fun () -> Compiled_bench.close compiled )
       in
       let ok =
         Exn.protect ~finally:close ~f:(fun () ->
           Bench_command.run
             ~filters
             ~mode
             options
             ~baseline_dir
             ~report:(report files)
             benches)
       in
       if not ok then exit 1)
;;

let fmt_command =
  Command.basic
    ~summary:"Format the files"
    ~readme:(fun () ->
      "With one FILE and no flag, prints it formatted to stdout. With \
       -inplace, rewrites each FILE that is not formatted. With -check, writes \
       nothing, lists each FILE that is not formatted on stdout, and fails if \
       there is one. Several FILEs need -inplace or -check.")
    (let%map_open.Command paths = files_param
     and mode =
       choose_one
         ~if_nothing_chosen:(Default_to `Print)
         [ flag
             "inplace"
             ~aliases:[ "--inplace" ]
             (no_arg_some (`Run Format.Mode.Inplace))
             ~doc:" rewrite the files that are not formatted"
         ; flag
             "check"
             ~aliases:[ "--check" ]
             (no_arg_some (`Run Format.Mode.Check))
             ~doc:" list the files that are not formatted, writing nothing"
         ]
     in
     fun () ->
       let files = read_files ~interfaces:false paths in
       match mode, files with
       | `Print, [ file ] ->
         (match Format.file file with
          | Ok formatted -> print_string formatted
          | Error diagnostic ->
            report files diagnostic;
            exit 1)
       | `Print, _ ->
         eprintf "Error: several FILEs need -inplace or -check\n%!";
         exit 2
       | `Run mode, files ->
         let { Format.Summary.unformatted; errors } = Format.run ~mode files in
         List.iter errors ~f:(report files);
         (match mode with
          | Inplace -> ()
          | Check ->
            List.iter unformatted ~f:(fun { file; formatted = _ } ->
              print_endline file.path));
         let unformatted_fails =
           match mode with
           | Check -> not (List.is_empty unformatted)
           | Inplace -> false
         in
         if unformatted_fails || not (List.is_empty errors) then exit 1)
;;

let dump_tokens_command =
  Command.basic
    ~summary:"Print the tokens of a file with their byte offsets"
    ~readme:(fun () ->
      "For tests of editor grammars against the lexer: one (kind start stop) \
       per token and comment.")
    (let%map_open.Command path = anon ("FILE" %: string) in
     fun () ->
       match read_files ~interfaces:false [ path ] with
       | [ file ] -> Dump_tokens.print file.contents
       | _ -> assert false)
;;

let lsp_command =
  Command.basic
    ~summary:"Serve the Language Server Protocol on stdin and stdout"
    ~readme:(fun () ->
      "Each check of a document is limited (by default to a nesting of 100000 \
       and 5s; `none` lifts a limit), so a compile-time splice cannot hang the \
       editor.")
    (let%map_open.Command limits =
       Pipeline_config.limits_param ~default:Stag_lsp.Server.default_limits ()
     in
     fun () ->
       Stag_lsp.Server.run ~limits (Stag_lsp.Transport.of_stdio ()) |> exit)
;;

let normalize_compile_flags =
  let value_flags : Cli_flags.Value_flag.t list =
    Cli_flags.shared_compile_value_flags
    @ [ { name = "-O"; aliases = []; allow_equals = false }
      ; { name = "-w"; aliases = []; allow_equals = false }
      ; { name = "--emit-llvm"
        ; aliases = [ "-emit-llvm" ]
        ; allow_equals = true
        }
      ; { name = "--runtime"; aliases = [ "-runtime" ]; allow_equals = true }
      ]
  in
  Cli_flags.normalize_subcommand_flags ~subcommand:"compile" ~value_flags
;;

let () =
  let argv, fake_clock =
    Bench_command.take_fake_clock
      (normalize_compile_flags (Array.to_list (Sys.get_argv ())))
  in
  Command.group
    ~summary:"The stag language"
    [ "check", check_command
    ; "print-interface", print_interface_command
    ; "run", run_command
    ; "compile", compile_command
    ; "test", test_command
    ; "bench", bench_command ~fake_clock
    ; "fmt", fmt_command
    ; "dump-tokens", dump_tokens_command
    ; "lsp", lsp_command
    ]
  |> Command_unix.run ~argv
;;
