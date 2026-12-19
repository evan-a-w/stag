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
  let dir = Filename_unix.temp_dir "stag_js_test_" "" in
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

let is_executable_file path =
  match Sys_unix.is_file path with
  | `Yes ->
    (match Core_unix.access path [ `Exec ] with
     | Ok () -> true
     | Error _ -> false)
  | `No | `Unknown -> false
;;

let find_node () =
  let path_env = Sys.getenv "PATH" |> Option.value ~default:"" in
  let dirs = String.split path_env ~on:':' in
  List.find_map dirs ~f:(fun dir ->
    if String.is_empty dir
    then None
    else (
      let candidate = Filename.concat dir "node" in
      Option.some_if (is_executable_file candidate) candidate))
  |> Option.value_exn ~message:"node executable not found on PATH"
;;

let run_node ?(stdin = "") ?(args = []) ?(extra_files = []) script_contents =
  let node = find_node () in
  with_temp_dir ~f:(fun dir ->
    List.iter extra_files ~f:(fun (name, content) ->
      let full_path = Filename.concat dir name in
      Core_unix.mkdir_p (Filename.dirname full_path);
      Out_channel.write_all full_path ~data:content);
    let script_path = Filename.concat dir "test.mjs" in
    let stdin_path = Filename.concat dir "stdin.bin" in
    let stdout_path = Filename.concat dir "stdout.bin" in
    let stderr_path = Filename.concat dir "stderr.bin" in
    Out_channel.write_all script_path ~data:script_contents;
    Out_channel.write_all stdin_path ~data:stdin;
    let stdin_fd = Core_unix.openfile stdin_path ~mode:[ O_RDONLY ] in
    let stdout_fd =
      Core_unix.openfile
        stdout_path
        ~mode:[ O_WRONLY; O_CREAT; O_TRUNC ]
        ~perm:0o600
    in
    let stderr_fd =
      Core_unix.openfile
        stderr_path
        ~mode:[ O_WRONLY; O_CREAT; O_TRUNC ]
        ~perm:0o600
    in
    let pid =
      Exn.protect
        ~finally:(fun () ->
          Core_unix.close stdin_fd;
          Core_unix.close stdout_fd;
          Core_unix.close stderr_fd)
        ~f:(fun () ->
          match Core_unix.fork () with
          | `In_the_child ->
            (try
               Core_unix.dup2 ~src:stdin_fd ~dst:Core_unix.stdin ();
               Core_unix.dup2 ~src:stdout_fd ~dst:Core_unix.stdout ();
               Core_unix.dup2 ~src:stderr_fd ~dst:Core_unix.stderr ();
               Core_unix.close stdin_fd;
               Core_unix.close stdout_fd;
               Core_unix.close stderr_fd;
               never_returns
                 (Core_unix.exec
                    ~prog:node
                    ~argv:(node :: script_path :: args)
                    ())
             with
             | exn ->
               eprintf "Failed to execute %s: %s\n%!" node (Exn.to_string exn);
               Core_unix.exit_immediately 127)
          | `In_the_parent pid -> pid)
    in
    let exit_code =
      match Core_unix.waitpid pid with
      | Ok () -> 0
      | Error (`Exit_non_zero code) -> code
      | Error (`Signal sig_) ->
        raise_s [%message "node killed by signal" (sig_ : Signal.t)]
    in
    { Run_result.exit_code
    ; stdout = In_channel.read_all stdout_path
    ; stderr = In_channel.read_all stderr_path
    })
;;

let check_source ?output source =
  let program =
    match Parser.program ~file:"test.stag" source with
    | Ok p -> p
    | Error err -> raise_s [%message "Parse error" (err : Parser.Error.t)]
  in
  match Driver.check ~interpreter:Treewalk.interpreter ?output program with
  | Ok driver -> driver
  | Error failed ->
    raise_s
      [%message
        "Typecheck error"
          (failed.errors : Stag_typecheck.Typecheck_error.t list)]
;;

let compile_source ?extern_imports source =
  let driver = check_source source in
  Compile.emit_program ?extern_imports driver
;;

let compile_body_only source =
  let full = compile_source source |> Or_error.ok_exn in
  let prelude = Runtime.prelude ~extern_imports:[] in
  match String.chop_prefix full ~prefix:prelude with
  | Some body -> String.lstrip body
  | None -> full
;;

let run_js ?stdin ?args ?extern_imports ?extra_files source =
  let js = compile_source ?extern_imports source |> Or_error.ok_exn in
  run_node ?stdin ?args ?extra_files js
;;

let run_treewalk ?(argv = []) source =
  let buf = Buffer.create 64 in
  let driver = check_source ~output:(Buffer.add_string buf) source in
  match Driver.eval ~argv driver with
  | Ok () -> Ok (Buffer.contents buf)
  | Error err -> Error err
;;

let check_same ?(argv = []) source =
  let tw_out =
    match run_treewalk ~argv source with
    | Ok s -> s
    | Error err ->
      raise_s [%message "Treewalk evaluation failed" (err : Error.t)]
  in
  let js_res = run_js ~args:argv source in
  if js_res.exit_code <> 0 || not (String.is_empty js_res.stderr)
  then
    raise_s
      [%message
        "Node execution failed"
          (js_res : Run_result.t)
          (tw_out : string)
          ~js_body:(compile_body_only source : string)];
  if not (String.equal tw_out js_res.stdout)
  then
    raise_s
      [%message
        "Treewalk vs JS output mismatch"
          ~treewalk:(tw_out : string)
          ~js:(js_res.stdout : string)
          ~js_body:(compile_body_only source : string)];
  print_string js_res.stdout
;;

let check_each ?(argv = []) source =
  let tw_out =
    match run_treewalk ~argv source with
    | Ok s -> s
    | Error err ->
      raise_s [%message "Treewalk evaluation failed" (err : Error.t)]
  in
  let js_res = run_js ~args:argv source in
  if js_res.exit_code <> 0 || not (String.is_empty js_res.stderr)
  then
    raise_s
      [%message
        "Node execution failed"
          (js_res : Run_result.t)
          ~js_body:(compile_body_only source : string)];
  print_endline "treewalk:";
  print_string tw_out;
  print_endline "js:";
  print_string js_res.stdout
;;
