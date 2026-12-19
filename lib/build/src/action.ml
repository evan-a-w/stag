open! Import

let corrections_dir = "_stag"

let contents project path =
  Option.try_with (fun () -> In_channel.read_all (Project.root project ^/ path))
;;

(* Files outside the project, eg. a checkout's prelude, are named relative to it
   too. *)
let relative project =
  let root = lazy (Fs.canonical (Project.root project)) in
  fun (loc : Loc.t) ->
    let file = Loc.file_name loc in
    if Filename.is_absolute file
    then
      { loc with
        file = Loc.File.of_string (Fs.relative_path ~from:(force root) file)
      }
    else loc
;;

let report project diagnostics =
  Out_channel.flush stdout;
  eprintf
    "%s%!"
    (Diagnostic.list_to_string_hum
       ~contents:(contents project)
       (List.map diagnostics ~f:(Diagnostic.relocate ~f:(relative project))))
;;

let warn project diagnostic =
  Out_channel.flush stdout;
  eprintf
    "%s%!"
    (Diagnostic.to_string_hum
       ~contents:(contents project)
       { (Diagnostic.relocate diagnostic ~f:(relative project)) with
         warning = true
       })
;;

let error message =
  Out_channel.flush stdout;
  eprintf "Error: %s\n%!" message;
  false
;;

let all list ~f = List.map list ~f |> List.for_all ~f:Fn.id

let files (target : Project.Target.t) =
  List.map target.files ~f:(fun file -> file.path) |> String.Set.of_list
;;

let warn_unrun_tests project (target : Project.Target.t) driver =
  match target.stanza.kind with
  | Library | Test -> ()
  | Executable ->
    let files = files target in
    List.iter
      (Driver.checked driver).program.expect_tests
      ~f:(fun (test : Typed.Expect_test.t) ->
        if Set.mem files (Loc.file_name test.name.loc)
        then
          warn
            project
            (Diagnostic.create
               ~loc:test.name.loc
               (sprintf
                  "This expect test is in the executable %s, whose tests are \
                   never run"
                  (Project.Target.name target))))
;;

let stale_expansions (target : Project.Target.t) driver =
  let files = files target in
  List.filter (Inline_expansion.stale driver) ~f:(fun expansion ->
    Set.mem files (Loc.file_name expansion.loc))
;;

(* Loads each checkout's prelude once, reporting its error then. *)
let prelude_loader project =
  let preludes = String.Table.create () in
  function
  | Pipeline_config.Prelude_choice.Embedded ->
    Ok Pipeline_config.Loaded_prelude.Embedded
  | Checkout checkout as choice ->
    Hashtbl.findi_or_add
      preludes
      (Stdlib_checkout.root checkout)
      ~default:(fun _ ->
        let loaded = Pipeline_config.Loaded_prelude.load choice in
        Result.iter_error loaded ~f:(fun diagnostic ->
          report project [ diagnostic ]);
        loaded)
;;

(* The correction of [source] is [corrections_dir/source.corrected], beside the
   digest of the version of [source] it corrects. *)
module Correction = struct
  let path source = corrections_dir ^/ source ^ ".corrected"
  let digest_path source = corrections_dir ^/ source ^ ".digest"
  let digest contents = Md5.to_hex (Md5.digest_string contents)

  let source_of_path path =
    let%bind.Option path =
      String.chop_prefix path ~prefix:(corrections_dir ^ "/")
    in
    String.chop_suffix path ~suffix:".corrected"
  ;;

  let rec remove_empty_dirs ~root dir =
    if String.is_prefix dir ~prefix:(corrections_dir ^ "/")
    then (
      match Sys_unix.readdir (root ^/ dir) with
      | [||] ->
        Core_unix.rmdir (root ^/ dir);
        remove_empty_dirs ~root (Filename.dirname dir)
      | _ | (exception _) -> ())
  ;;

  let remove ~root source =
    Fs.try_ ~path:(path source) (fun () ->
      List.iter
        [ path source; digest_path source ]
        ~f:(fun path ->
          if Sys_unix.file_exists_exn (root ^/ path)
          then Sys_unix.remove (root ^/ path));
      remove_empty_dirs ~root (Filename.dirname (path source)))
  ;;

  let write ~root ({ path = source; contents } : Source_file.t) ~corrected =
    Fs.try_ ~path:(path source) (fun () ->
      Core_unix.mkdir_p (root ^/ Filename.dirname (path source));
      Out_channel.write_all (root ^/ path source) ~data:corrected;
      Out_channel.write_all
        (root ^/ digest_path source)
        ~data:(digest contents ^ "\n"))
  ;;

  (* Whether [contents] is the version of [source] the correction corrects. *)
  let corrects ~root source ~contents =
    match In_channel.read_all (root ^/ digest_path source) with
    | recorded -> String.equal (String.strip recorded) (digest contents)
    | exception _ -> false
  ;;
end

(* Writes the correction of each interface of [target] with a stale
   [[%%generated]] block, printing its diff, and removes those of the others. *)
let correct_interfaces project (target : Project.Target.t) corrections =
  let root = Project.root project in
  List.filter target.files ~f:(fun file -> Source_file.is_interface file.path)
  |> List.map ~f:(fun (file : Source_file.t) ->
    match
      List.find
        corrections
        ~f:(fun (correction : Interface_file.Correction.t) ->
          String.equal correction.file.path file.path)
    with
    | None -> Correction.remove ~root file.path
    | Some { corrected; _ } ->
      Option.iter
        (Text_diff.unified
           ~old_name:file.path
           ~new_name:(Correction.path file.path)
           ~old:file.contents
           ~new_:corrected)
        ~f:print_string;
      Correction.write ~root file ~corrected)
  |> Result.combine_errors_unit
  |> Result.iter_error ~f:(report project)
;;

module Outcome = struct
  type t =
    | Failed
    | Checked of Driver.t
    | Up_to_date
    (** Checked before against the same interfaces, see [Check_cache]. *)

  let ok = function
    | Failed -> false
    | Checked _ | Up_to_date -> true
  ;;

  let driver = function
    | Checked driver -> Some driver
    | Failed | Up_to_date -> None
  ;;
end

(* The program of a target, checked once, reporting its errors once, and its
   stale expansions as warnings unless [stale_are_errors]. A target is not
   checked if a library it depends on fails. Output at compile time is
   discarded.

   With [against_interfaces], a target is checked against the interfaces of the
   libraries it depends on ([Program.against_interfaces]), which were checked
   themselves first, and so can't be run; not at all if it was before against
   the same ones ([Check_cache]); and as the whole program only if its
   compile-time code hits a stubbed library interface. [explain] prints how. *)
let outcomes
  ?interpreter
  ?(stale_are_errors = false)
  ?(against_interfaces = false)
  ?(explain = false)
  ?load_prelude
  ~limits
  project
  =
  let load_prelude =
    match load_prelude with
    | Some load_prelude -> load_prelude
    | None -> prelude_loader project
  in
  let say format =
    ksprintf (fun line -> if explain then print_endline line) format
  in
  (* Reports what [checked] has to say about [target], and whether it said
     nothing. *)
  let finish (target : Project.Target.t) (checked : Pipeline.Checked.t) =
    let checked, corrections =
      Pipeline.Checked.with_interfaces checked ~files:target.files
    in
    correct_interfaces project target corrections;
    let files = files target in
    let warnings =
      List.filter checked.warnings ~f:(fun (diagnostic : Diagnostic.t) ->
        Loc.is_none diagnostic.loc
        || Set.mem files (Loc.file_name diagnostic.loc))
    in
    if not (List.is_empty warnings) then report project warnings;
    let quiet = List.is_empty corrections && List.is_empty warnings in
    match Pipeline.Checked.to_result checked with
    | Ok driver ->
      let unrun =
        match target.stanza.kind with
        | Executable ->
          List.exists
            (Driver.checked driver).program.expect_tests
            ~f:(fun (test : Typed.Expect_test.t) ->
              Set.mem files (Loc.file_name test.name.loc))
        | Library | Test -> false
      in
      warn_unrun_tests project target driver;
      let stale = stale_expansions target driver in
      if not stale_are_errors
      then
        List.iter stale ~f:(fun expansion ->
          warn project (Inline_expansion.diagnostic expansion));
      Outcome.Checked driver, quiet && (not unrun) && List.is_empty stale
    | Error diagnostics ->
      report project diagnostics;
      Failed, false
  in
  let whole (target : Project.Target.t) : Outcome.t =
    match
      Program.check
        ?interpreter
        ~load_prelude
        ~output:ignore
        ~limits
        project
        target
    with
    | Error (_ : Diagnostic.t) ->
      (* The prelude's, which [load_prelude] reported. *)
      Failed
    | Ok ((_ : Pipeline_config.Loaded_prelude.t), checked) ->
      fst (finish target checked)
  in
  let separately (target : Project.Target.t) : Outcome.t =
    let name = Project.Target.name target in
    let parsed, hidden = Program.against_interfaces project target in
    if Set.is_empty hidden
    then (
      let outcome = whole target in
      if Outcome.ok outcome then say "%s: checked" name;
      outcome)
    else (
      let key = Check_cache.Key.create project target ~hidden ~limits in
      if Option.exists key ~f:(Check_cache.is_current project target)
      then (
        say "%s: up to date" name;
        Up_to_date)
      else (
        match
          Program.check
            ?interpreter
            ~load_prelude
            ~output:ignore
            ~parsed
            ~limits
            project
            target
        with
        | Ok ((_ : Pipeline_config.Loaded_prelude.t), checked)
          when List.is_empty checked.diagnostics ->
          say
            "%s: checked without %s"
            name
            (Set.to_list hidden
             |> List.map ~f:(fun path ->
               String.chop_prefix_if_exists
                 path
                 ~prefix:(Project.root project ^ "/"))
             |> String.concat ~sep:", ");
          let outcome, quiet = finish target checked in
          if quiet then Option.iter key ~f:(Check_cache.record project target);
          outcome
        | Ok (_, checked) when checked.hit_interface_stub ->
          say "%s: checked as the whole program" name;
          whole target
        | Ok (_, checked) -> fst (finish target checked)
        | Error (_ : Diagnostic.t) -> Failed))
  in
  let status = String.Table.create () in
  let rec check (target : Project.Target.t) =
    let name = Project.Target.name target in
    match Hashtbl.find status name with
    | Some outcome -> outcome
    | None ->
      let deps_ok =
        all (Project.closure project target) ~f:(fun dep ->
          Outcome.ok (check dep))
      in
      let outcome : Outcome.t =
        if not deps_ok
        then Failed
        else if against_interfaces
        then separately target
        else whole target
      in
      Hashtbl.set status ~key:name ~data:outcome;
      outcome
  in
  check
;;

let checker ?interpreter ?stale_are_errors ?load_prelude ~limits project =
  let check =
    outcomes ?interpreter ?stale_are_errors ?load_prelude ~limits project
  in
  fun target -> Outcome.driver (check target)
;;

let build ?explain ~limits project =
  let check = outcomes ~against_interfaces:true ?explain ~limits project in
  all (Project.targets project) ~f:(fun target -> Outcome.ok (check target))
;;

let eval ~limits project driver =
  Interpreter.set_output (Driver.interpreter driver) print_string;
  match Driver.eval ~limits driver with
  | Ok () -> true
  | Error error ->
    report project [ Diagnostic.of_runtime_error error ];
    false
;;

let exec ~limits project name =
  match Project.find project name with
  | None -> error (sprintf "Unknown executable %s" name)
  | Some ({ stanza = { kind = Executable; _ }; _ } as target) ->
    let ok =
      match checker ~limits project target with
      | None -> false
      | Some driver -> eval ~limits project driver
    in
    Out_channel.flush stdout;
    ok
  | Some { stanza = { kind = (Library | Test) as kind; _ }; _ } ->
    error
      (sprintf
         "%s is %s, not an executable"
         name
         (Stanza.Kind.to_string_with_article kind))
;;

module Target = struct
  type t =
    | Native
    | Js
  [@@deriving sexp_of, equal, enumerate]

  let to_string = function
    | Native -> "native"
    | Js -> "js"
  ;;

  let of_string = function
    | "native" -> Ok Native
    | "js" -> Ok Js
    | target ->
      Or_error.error_s
        [%message
          "Invalid target (expected \"native\" or \"js\")" (target : string)]
  ;;
end

let compile ~target ~output ~js_externs ~limits project name =
  match target, js_externs with
  | Target.Native, _ :: _ ->
    error "--js-extern can't be used with --target=native"
  | _ ->
    (match Project.find project name with
     | None -> error (sprintf "Unknown executable %s" name)
     | Some ({ stanza = { kind = Executable; _ }; _ } as exec_target) ->
       (match target with
        | Js ->
          (match
             checker
               ~interpreter:Treewalk.interpreter
               ~limits
               project
               exec_target
           with
           | None -> false
           | Some driver ->
             let cwd = Sys_unix.getcwd () in
             let stanza_imports =
               Program.js_externals project exec_target
               |> List.map ~f:(fun (base_dir, spec) ->
                 Js.Import_path.resolve_for_output ~cwd ~base_dir ~output spec)
             in
             let cli_imports =
               List.map js_externs ~f:(fun spec ->
                 Js.Import_path.resolve_for_output
                   ~cwd
                   ~base_dir:cwd
                   ~output
                   spec)
             in
             let extern_imports =
               List.stable_dedup
                 (stanza_imports @ cli_imports)
                 ~compare:String.compare
             in
             (match
                Js.Compile.compile_to_file ~extern_imports driver ~output
              with
              | Ok () -> true
              | Error err -> error (Error.to_string_hum err)))
        | Native ->
          (match
             checker
               ~interpreter:Runtime_eval.interpreter
               ~limits
               project
               exec_target
           with
           | None -> false
           | Some driver ->
             let runtime_codegen =
               match Program.program_source project exec_target with
               | None -> Ok None
               | Some program_source ->
                 let%bind.Or_error program_source in
                 let%map.Or_error lib = Stag_jit.Jit_lib.find () in
                 Some
                   { Core_ir.Runtime_codegen.program =
                       Stag_jit.Program_source.to_string program_source
                   ; lib
                   }
             in
             let rt = Runtime_eval.of_interpreter (Driver.interpreter driver) in
             let lowered =
               Exn.protect
                 ~finally:(fun () -> Runtime_eval.destroy rt)
                 ~f:(fun () ->
                   let%bind.Or_error runtime_codegen in
                   Core_ir.Lower.of_lower
                     (Runtime_eval.lower rt)
                     ~state:(Runtime_eval.runtime_state rt)
                     ?runtime_codegen
                     ~toplevels:(Driver.eval_order driver)
                     ()
                   |> Or_error.map ~f:(fun program ->
                     program, Option.is_some runtime_codegen))
             in
             (match lowered with
              | Error err -> error (Error.to_string_hum err)
              | Ok (program, has_runtime_codegen) ->
                (match Core_ir.Verify.check_program program with
                 | Error err ->
                   Out_channel.flush stdout;
                   eprintf "Internal error: %s\n%!" (Error.to_string_hum err);
                   false
                 | Ok () ->
                   (match
                      Llvm.Compile.compile_to_exe
                        ~runtime_codegen:has_runtime_codegen
                        program
                        ~output
                    with
                    | Ok () -> true
                    | Error err -> error (Error.to_string_hum err))))))
     | Some { stanza = { kind = (Library | Test) as kind; _ }; _ } ->
       error
         (sprintf
            "%s is %s, not an executable"
            name
            (Stanza.Kind.to_string_with_article kind)))
;;

let compiled_dir = corrections_dir ^/ "compiled"

let test_target project ~mode ~jobs ~limits ~check (target : Project.Target.t) =
  let root = Project.root project in
  match check target with
  | None ->
    List.filter target.files ~f:(fun file ->
      not (Source_file.is_interface file.path))
    |> List.map ~f:(fun file -> Correction.remove ~root file.path)
    |> Result.combine_errors_unit
    |> Result.iter_error ~f:(report project);
    false
  | Some (_ : Driver.t)
    when target.stanza.compiled_only
         &&
         match (mode : Test_and_correct.Mode.t) with
         | Interpreted | Differential _ -> true
         | Compiled _ | Js -> false ->
    printf
      "%s: tests skipped: (compiled_only) runs them with -compiled or -js only\n"
      (Project.Target.name target);
    true
  | Some driver ->
    Interpreter.set_output (Driver.interpreter driver) print_string;
    let outcome =
      Test_and_correct.run
        ~mode
        ~jobs
        ~js_externals:(Program.js_externals project target)
        ~cache_dir:(root ^/ compiled_dir)
        ?program_source:(Program.program_source project target)
        ~limits
        ~report:(fun diagnostic -> report project [ diagnostic ])
        ~write:(fun ({ path; contents } as file) ~corrected ->
          match corrected with
          | None -> Correction.remove ~root path
          | Some corrected ->
            Option.iter
              (Text_diff.unified
                 ~old_name:path
                 ~new_name:(Correction.path path)
                 ~old:contents
                 ~new_:corrected)
              ~f:print_string;
            Correction.write ~root file ~corrected)
        ~files:
          (List.filter target.files ~f:(fun file ->
             not (Source_file.is_interface file.path)))
        driver
    in
    Test_and_correct.Outcome.print_summary
      ~target:(Project.Target.name target)
      outcome;
    Test_and_correct.Outcome.passed ~mismatches_fail:true outcome
;;

(* Whether [corrections_dir] exists, erring if it is not a directory. *)
let corrections_dir_exists project =
  match Fs.Kind.of_path (Project.root project ^/ corrections_dir) with
  | Directory -> Ok true
  | File | Other -> Error ()
  | exception Core_unix.Unix_error (ENOENT, _, _) -> Ok false
;;

let not_a_directory () = error (sprintf "%s is not a directory" corrections_dir)

let test
  ?(mode = Test_and_correct.Mode.Interpreted)
  ?(jobs = 1)
  ~limits
  project
  names
  =
  let has_tests (target : Project.Target.t) =
    match target.stanza.kind with
    | Library | Test -> true
    | Executable -> false
  in
  let targets =
    match names with
    | [] -> Ok (List.filter (Project.targets project) ~f:has_tests)
    | names ->
      List.stable_dedup names ~compare:String.compare
      |> List.map ~f:(fun name ->
        match Project.find project name with
        | None -> Error (sprintf "Unknown test or library %s" name)
        | Some target when has_tests target -> Ok target
        | Some _ ->
          Error (sprintf "%s is an executable, whose tests are not run" name))
      |> Result.combine_errors
  in
  match targets, corrections_dir_exists project with
  | Error messages, _ ->
    List.iter messages ~f:(fun message -> ignore (error message : bool));
    false
  | Ok _, Error () -> not_a_directory ()
  | Ok targets, Ok (_ : bool) ->
    all
      targets
      ~f:
        (test_target
           project
           ~mode
           ~jobs
           ~limits
           ~check:
             (checker
                ~interpreter:(Test_and_correct.Mode.interpreter mode)
                ~stale_are_errors:true
                ~limits
                project))
;;

let bench_dir = corrections_dir ^/ "bench"

let bench ?compiled ~limits project options ~filters ~phases =
  let closers = ref [] in
  let load_prelude = prelude_loader project in
  let check = checker ~load_prelude ~limits project in
  let benches (target : Project.Target.t) =
    let name = Project.Target.name target in
    let prefix = name ^ "/" in
    if phases
    then (
      let%bind.Option (_ : Driver.t) = check target in
      (* Loaded, and so cached, by [check]. *)
      let%map.Option prelude =
        load_prelude (Program.prelude_choice project target) |> Result.ok
      in
      Phase_bench.benches
        ~prefix
        ~compile_time_c_calls:(Program.compile_time_c_calls project target)
        ~prelude:(Pipeline_config.Loaded_prelude.toplevels prelude)
        (fun () -> Program.parse project target))
    else (
      let%bind.Option driver = check target in
      Interpreter.set_output (Driver.interpreter driver) ignore;
      match
        match compiled with
        | Some compiled ->
          let%map.Result compiled =
            Compiled_bench.create
              ~files:(files target)
              ?program_source:(Program.program_source project target)
              compiled
              ~cache_dir:(Project.root project ^/ compiled_dir)
              ~fake_clock:(options : Bench_command.Options.t).fake_clock
              ~source:(Compiled_bench.read_source ~root:(Project.root project))
              driver
          in
          closers := (fun () -> Compiled_bench.close compiled) :: !closers;
          Compiled_bench.benches compiled
        | None ->
          let%bind.Result () =
            Driver.eval ~limits driver
            |> Result.map_error ~f:Diagnostic.of_runtime_error
          in
          Bench_runner.benches ~files:(files target) driver
      with
      | Ok benches ->
        Some
          (List.map benches ~f:(fun bench ->
             Measure.Suite.Bench.add_prefix bench prefix))
      | Error diagnostic ->
        report project [ diagnostic ];
        None)
  in
  let ok, benches =
    Exn.protect
      ~finally:(fun () -> List.iter !closers ~f:(fun close -> close ()))
      ~f:(fun () ->
        let benches = List.map (Project.targets project) ~f:benches in
        ( Bench_command.run
            ~filters
            ~mode:
              (Option.value_map
                 compiled
                 ~default:Measure.Baseline.Mode.Interpreted
                 ~f:Compiled_binary.Options.baseline_mode)
            options
            ~baseline_dir:(Project.root project ^/ bench_dir)
            ~report:(fun diagnostic -> report project [ diagnostic ])
            (List.concat_map benches ~f:(Option.value ~default:[]))
        , benches ))
  in
  ok && List.for_all benches ~f:Option.is_some
;;

let corrections ~root ~error =
  let rec walk dir =
    Fs.read_dir ~error ~root dir
    |> List.concat_map ~f:(fun (name, (kind : Fs.Kind.t)) ->
      let path = dir ^/ name in
      match kind with
      | Directory -> walk path
      | File -> Option.to_list (Correction.source_of_path path)
      | Other -> [])
  in
  walk corrections_dir
;;

let promote_one project ~sources source =
  let root = Project.root project in
  let correction = Correction.path source in
  let refuse reason =
    error (sprintf "Not promoting %s: %s" correction reason)
  in
  match Map.find sources source with
  | None ->
    if Sys_unix.file_exists_exn (root ^/ source)
    then refuse (sprintf "%s is not a source of the project" source)
    else refuse (sprintf "%s does not exist" source)
  | Some contents when not (Correction.corrects ~root source ~contents) ->
    refuse
      (sprintf
         "%s has changed since its tests ran; run stag-build test again"
         source)
  | Some _ ->
    eprintf "Promoting %s to %s.\n%!" correction source;
    (match
       let%bind.Result corrected =
         Fs.try_ ~path:correction (fun () ->
           In_channel.read_all (root ^/ correction))
       in
       let%bind.Result () =
         Fs.try_ ~path:source (fun () ->
           Out_channel.write_all (root ^/ source) ~data:corrected)
       in
       Correction.remove ~root source
     with
     | Ok () -> true
     | Error diagnostic ->
       report project [ diagnostic ];
       false)
;;

let promote project =
  match corrections_dir_exists project with
  | Error () -> not_a_directory ()
  | Ok false -> true
  | Ok true ->
    let sources =
      List.concat_map (Project.targets project) ~f:(fun target -> target.files)
      |> List.map ~f:(fun (file : Source_file.t) -> file.path, file.contents)
      |> String.Map.of_alist_exn
    in
    let errors = Queue.create () in
    let corrections =
      corrections ~root:(Project.root project) ~error:(Queue.enqueue errors)
    in
    report project (Queue.to_list errors);
    let promoted = all corrections ~f:(promote_one project ~sources) in
    promoted && Queue.is_empty errors
;;

let fmt project ~(mode : Format.Mode.t) =
  let { Format.Summary.unformatted; errors } =
    Format.run
      ~root:(Project.root project)
      ~mode
      (List.concat_map (Project.targets project) ~f:(fun target -> target.files))
  in
  List.iter unformatted ~f:(fun unformatted ->
    print_string (Format.Unformatted.diff unformatted));
  report project errors;
  let unformatted_fails =
    match mode with
    | Check -> not (List.is_empty unformatted)
    | Inplace -> false
  in
  List.is_empty errors && not unformatted_fails
;;
