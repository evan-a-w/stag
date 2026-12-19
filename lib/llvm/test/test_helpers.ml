open! Import

module Run_result = struct
  type t =
    { exit_code : int
    ; stdout : string
    ; stderr : string
    }
  [@@deriving sexp_of, equal]
end

let with_temp_dir ~f =
  let dir = Filename_unix.temp_dir "stag_llvm_test_" "" in
  Exn.protect
    ~f:(fun () -> f dir)
    ~finally:(fun () ->
      let rec rm_rf path =
        match Sys_unix.is_directory ~follow_symlinks:false path with
        | `Yes ->
          Array.iter (Sys_unix.readdir path) ~f:(fun entry ->
            rm_rf (Filename.concat path entry));
          Core_unix.rmdir path
        | `No | `Unknown ->
          (try Core_unix.unlink path with
           | _ -> ())
      in
      try rm_rf dir with
      | _ -> ())
;;

let print_check_errors source =
  match Parser.program ~file:"test.stag" source with
  | Error err -> print_s [%message "Parse error" (err : Parser.Error.t)]
  | Ok program ->
    (match Driver.check ~interpreter:Runtime_eval.interpreter program with
     | Ok _ -> print_endline "checks"
     | Error failed ->
       List.iter failed.errors ~f:(fun error ->
         print_endline (Stag_typecheck.Typecheck_error.message error)))
;;

let lower_source_exn source =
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
      let toplevels = Driver.eval_order driver in
      let extra_exprs =
        List.mapi checked.program.expect_tests ~f:(fun i t ->
          sprintf "expect_%d" i, t.body)
      in
      let prog =
        Core_ir.Lower.of_lower
          (Runtime_eval.lower rt)
          ~state:(Runtime_eval.runtime_state rt)
          ~toplevels
          ~extra_exprs
          ()
        |> Or_error.ok_exn
      in
      Or_error.ok_exn (Core_ir.Verify.check_program prog);
      prog)
;;

let run_process_impl ~env ~dir ~prog ~args =
  let stdout_path = Filename.concat dir "proc.stdout" in
  let stderr_path = Filename.concat dir "proc.stderr" in
  let stdout_fd =
    Core_unix.openfile
      stdout_path
      ~mode:[ O_WRONLY; O_CREAT; O_TRUNC ]
      ~perm:0o600
  in
  let pid =
    Exn.protect
      ~finally:(fun () -> Core_unix.close stdout_fd)
      ~f:(fun () ->
        let stderr_fd =
          Core_unix.openfile
            stderr_path
            ~mode:[ O_WRONLY; O_CREAT; O_TRUNC ]
            ~perm:0o600
        in
        Exn.protect
          ~finally:(fun () -> Core_unix.close stderr_fd)
          ~f:(fun () ->
            match Core_unix.fork () with
            | `In_the_child ->
              (try
                 let stderr_fd =
                   if Core_unix.File_descr.equal stderr_fd Core_unix.stdout
                   then Core_unix.dup stderr_fd
                   else stderr_fd
                 in
                 if not (Core_unix.File_descr.equal stdout_fd Core_unix.stdout)
                 then Core_unix.dup2 ~src:stdout_fd ~dst:Core_unix.stdout ();
                 if not (Core_unix.File_descr.equal stderr_fd Core_unix.stderr)
                 then Core_unix.dup2 ~src:stderr_fd ~dst:Core_unix.stderr ();
                 if (not
                       (Core_unix.File_descr.equal stdout_fd Core_unix.stdout))
                    && not
                         (Core_unix.File_descr.equal stdout_fd Core_unix.stderr)
                 then Core_unix.close stdout_fd;
                 if (not
                       (Core_unix.File_descr.equal stderr_fd Core_unix.stdout))
                    && not
                         (Core_unix.File_descr.equal stderr_fd Core_unix.stderr)
                 then Core_unix.close stderr_fd;
                 let env = Option.map env ~f:(fun entries -> `Extend entries) in
                 never_returns
                   (Core_unix.exec ~prog ~argv:(prog :: args) ?env ())
               with
               | exn ->
                 eprintf "Failed to execute %s: %s\n%!" prog (Exn.to_string exn);
                 Core_unix.exit_immediately 127)
            | `In_the_parent pid -> pid))
  in
  let status = Core_unix.waitpid pid in
  let exit_code =
    match status with
    | Ok () -> 0
    | Error (`Exit_non_zero n) -> n
    | Error (`Signal s) -> 128 + Signal.to_caml_int s
  in
  { Run_result.exit_code
  ; stdout = In_channel.read_all stdout_path
  ; stderr = In_channel.read_all stderr_path
  }
;;

let run_process ~dir ~prog ~args = run_process_impl ~env:None ~dir ~prog ~args

let run_exe ?(argv = []) exe =
  with_temp_dir ~f:(fun dir -> run_process ~dir ~prog:exe ~args:argv)
;;

let compile_and_run_program
  ?(opt_level = Llvm.Opt_level.O0)
  ?runtime_codegen
  ?rt_archive
  ?extra_objects
  ?argv
  ?env
  program
  =
  with_temp_dir ~f:(fun dir ->
    let exe = Filename.concat dir "prog" in
    Or_error.ok_exn
      (Llvm.Compile.compile_to_exe
         ~opt_level
         ?runtime_codegen
         ?rt_archive
         ?extra_objects
         program
         ~output:exe);
    run_process_impl ~env ~dir ~prog:exe ~args:(Option.value argv ~default:[]))
;;

let compile_and_run_source ?opt_level ?rt_archive ?argv ?env source =
  compile_and_run_program
    ?opt_level
    ?rt_archive
    ?argv
    ?env
    (lower_source_exn source)
;;

let run_interpreted_source ~interpreter ~destroy ?(argv = []) source =
  let program =
    match Parser.program ~file:"test.stag" source with
    | Ok p -> p
    | Error err -> raise_s [%message "Parse error" (err : Parser.Error.t)]
  in
  let out = Buffer.create 128 in
  let driver =
    match Driver.check ~interpreter ~output:(Buffer.add_string out) program with
    | Ok d -> d
    | Error failed ->
      raise_s
        [%message
          "Typecheck error"
            (failed.errors : Stag_typecheck.Typecheck_error.t list)]
  in
  Buffer.clear out;
  Exn.protect
    ~finally:(fun () -> destroy (Driver.interpreter driver))
    ~f:(fun () ->
      let err =
        match Driver.eval ~argv driver with
        | Error e -> Some e
        | Ok () ->
          List.fold_until
            (Driver.checked driver).program.expect_tests
            ~init:()
            ~finish:(fun () -> None)
            ~f:(fun () t ->
              match
                Interpreter.run_expect_test
                  (Driver.interpreter driver)
                  t
                  ~on_expect:(fun _ -> ())
              with
              | Ok () -> Continue ()
              | Error e -> Stop (Some e))
      in
      Buffer.contents out, err)
;;

let run_treewalk_source =
  run_interpreted_source ~interpreter:Treewalk.interpreter ~destroy:ignore
;;

let run_runtime_eval_source =
  run_interpreted_source
    ~interpreter:Runtime_eval.interpreter
    ~destroy:(fun interpreter ->
      Runtime_eval.destroy (Runtime_eval.of_interpreter interpreter))
;;

let check_zero_clang_warnings ~opt_level program =
  let%bind.Or_error ir = Llvm.Compile.emit_llvm_ir program in
  with_temp_dir ~f:(fun dir ->
    let ll = Filename.concat dir "check.ll" in
    let obj = Filename.concat dir "check.o" in
    Out_channel.write_all ll ~data:ir;
    let res =
      run_process
        ~dir
        ~prog:"clang"
        ~args:
          [ Llvm.Opt_level.to_flag opt_level
          ; "-Wno-override-module"
          ; "-Wno-unused-command-line-argument"
          ; "-c"
          ; ll
          ; "-o"
          ; obj
          ]
    in
    if res.exit_code <> 0 || not (String.is_empty res.stderr)
    then
      Or_error.error_s
        [%message
          "clang emitted errors or warnings"
            (opt_level : Llvm.Opt_level.t)
            (res : Run_result.t)]
    else Ok ())
;;

let diff_jit_lib = "../../jit/runner/stag_jit_runner.so"

let run_js_source source =
  let program =
    match Parser.program ~file:"test.stag" source with
    | Ok p -> p
    | Error err -> raise_s [%message "Parse error" (err : Parser.Error.t)]
  in
  let driver =
    match
      Driver.check ~interpreter:Treewalk.interpreter ~output:ignore program
    with
    | Ok d -> d
    | Error failed ->
      raise_s
        [%message
          "Typecheck error"
            (failed.errors : Stag_typecheck.Typecheck_error.t list)]
  in
  let js = Stag_js.Compile.emit_program driver |> Or_error.ok_exn in
  with_temp_dir ~f:(fun dir ->
    let script = Filename.concat dir "test.mjs" in
    Out_channel.write_all script ~data:js;
    run_process ~dir ~prog:"node" ~args:[ script ])
;;

let diff_source
  ?(runtime_codegen = false)
  ?(test_o2 = true)
  ?(js = false)
  source
  =
  let tw_out, tw_err = run_treewalk_source source in
  (match tw_err with
   | None -> ()
   | Some err -> raise_s [%message "Treewalk failed" (err : Error.t)]);
  if js
  then (
    let res = run_js_source source in
    if not
         (Run_result.equal res { exit_code = 0; stdout = tw_out; stderr = "" })
    then
      raise_s
        [%message
          "Treewalk vs JS mismatch" (tw_out : string) (res : Run_result.t)]);
  let re_out, re_err = run_runtime_eval_source source in
  (match re_err with
   | None -> ()
   | Some err -> raise_s [%message "Runtime_eval failed" (err : Error.t)]);
  if not (String.equal tw_out re_out)
  then
    raise_s
      [%message
        "Treewalk vs Runtime_eval stdout mismatch"
          (tw_out : string)
          (re_out : string)];
  let prog =
    if not runtime_codegen
    then lower_source_exn source
    else (
      let source_file = { Source_file.path = "test.stag"; contents = source } in
      let prog_src =
        Stag_jit.Program_source.create ~expect_tests:true [ source_file ]
      in
      let rt_driver =
        match
          Driver.check_files
            ~interpreter:Runtime_eval.interpreter
            [ source_file ]
        with
        | Ok d -> d
        | Error errors ->
          raise_s [%message "Check_files error" (errors : Driver.Error.t list)]
      in
      let rt = Runtime_eval.of_interpreter (Driver.interpreter rt_driver) in
      let prog =
        Exn.protect
          ~finally:(fun () -> Runtime_eval.destroy rt)
          ~f:(fun () ->
            let toplevels = Driver.eval_order rt_driver in
            let extra_exprs =
              Stag_jit.Program_source.extra_exprs prog_src rt_driver
            in
            Core_ir.Lower.of_lower
              (Runtime_eval.lower rt)
              ~state:(Runtime_eval.runtime_state rt)
              ~toplevels
              ~extra_exprs
              ~runtime_codegen:
                { Core_ir.Runtime_codegen.program =
                    Stag_jit.Program_source.to_string prog_src
                ; lib = Filename_unix.realpath diff_jit_lib
                }
              ()
            |> Or_error.ok_exn)
      in
      Or_error.ok_exn (Core_ir.Verify.check_program prog);
      prog)
  in
  let opt_levels =
    if test_o2 then [ Llvm.Opt_level.O0; Llvm.Opt_level.O2 ] else [ O0 ]
  in
  List.iter opt_levels ~f:(fun opt_level ->
    let c_res = compile_and_run_program ~opt_level ~runtime_codegen prog in
    let stag_res =
      compile_and_run_program
        ~opt_level
        ~runtime_codegen
        ~rt_archive:Stag_runtime_archive.content
        prog
    in
    List.iter
      [ "C runtime", c_res; "Stag runtime", stag_res ]
      ~f:(fun (rt_name, res) ->
        if not
             (Run_result.equal
                res
                { exit_code = 0; stdout = tw_out; stderr = "" })
        then
          raise_s
            [%message
              "Differential mismatch"
                (rt_name : string)
                (opt_level : Llvm.Opt_level.t)
                (tw_out : string)
                (res : Run_result.t)]));
  print_string tw_out
;;

let ir_definitions ir =
  let defs = ref String.Map.empty in
  let current = ref None in
  List.iter (String.split_lines ir) ~f:(fun line ->
    (match !current with
     | None ->
       if String.is_prefix line ~prefix:"define "
       then (
         let symbol =
           String.lsplit2_exn line ~on:'@'
           |> snd
           |> String.lsplit2_exn ~on:'('
           |> fst
         in
         current := Some (symbol, Queue.create ()))
     | Some _ -> ());
    match !current with
    | None -> ()
    | Some (symbol, lines) ->
      Queue.enqueue lines line;
      if String.equal line "}"
      then (
        defs
        := Map.add_exn
             !defs
             ~key:symbol
             ~data:(String.concat ~sep:"\n" (Queue.to_list lines));
        current := None));
  !defs
;;
