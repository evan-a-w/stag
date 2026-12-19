open! Import

let emit_llvm_ir
  ?(freestanding = false)
  ?(runtime_codegen = false)
  ?gc_debug
  program
  =
  Emit.emit_text
    ?gc_debug
    ~freestanding
    ~linking:(if runtime_codegen then Exported_program else Program)
    program
;;

let is_darwin =
  lazy (String.equal (Core_unix.uname () |> Core_unix.Utsname.sysname) "Darwin")
;;

(* Lets modules loaded at run time link against the program. *)
let runtime_codegen_link_flags () =
  if force is_darwin then [ "-rdynamic" ] else [ "-rdynamic"; "-ldl" ]
;;

(* So that every runtime function a module loaded at run time may call is the
   program's own. *)
let whole_archive path =
  if force is_darwin
  then [ "-Wl,-force_load," ^ path ]
  else [ "-Wl,--whole-archive"; path; "-Wl,--no-whole-archive" ]
;;

let embedded_rt_archive () =
  match List.Assoc.find Rt_archive.files ~equal:String.equal "libstag_rt.a" with
  | Some contents -> contents
  | None ->
    raise_s [%message "Stag_llvm.Compile: embedded libstag_rt.a missing"]
;;

let rm_rf path =
  let rec go path =
    match Sys_unix.is_directory ~follow_symlinks:false path with
    | `Yes ->
      Array.iter (Sys_unix.readdir path) ~f:(fun entry ->
        go (Filename.concat path entry));
      Core_unix.rmdir path
    | `No | `Unknown ->
      (try Core_unix.unlink path with
       | _ -> ())
  in
  try go path with
  | _ -> ()
;;

let with_temp_dir ~f =
  let dir = Filename_unix.temp_dir "stag_llvm_" "" in
  Exn.protect ~f:(fun () -> f dir) ~finally:(fun () -> rm_rf dir)
;;

(* Process-scoped on-disk cache of extracted runtime [.a] archives so repeated
   links don't rewrite a ~1 MB archive on every [ir_to_exe] call. *)
module Cached_archive = struct
  let max_phys_entries = 16
  let cache_dir : (Pid.t * string) option ref = ref None
  let by_phys : (string * string) list ref = ref []
  let by_digest : string String.Table.t = String.Table.create ()

  let ensure_dir () =
    let pid = Core_unix.getpid () in
    match !cache_dir with
    | Some (owner, dir) when Pid.equal owner pid && Stdlib.Sys.file_exists dir
      -> dir
    | _ ->
      by_phys := [];
      Hashtbl.clear by_digest;
      let dir = Filename_unix.temp_dir "stag_rt_cache_" "" in
      cache_dir := Some (pid, dir);
      Stdlib.at_exit (fun () ->
        if Pid.equal (Core_unix.getpid ()) pid then rm_rf dir);
      dir
  ;;

  let write_atomic ~dir ~dst ~data =
    let tmp = Filename_unix.temp_file ~in_dir:dir "libstag_rt_" ".tmp" in
    try
      Out_channel.write_all tmp ~data;
      Core_unix.rename ~src:tmp ~dst
    with
    | exn ->
      (try Core_unix.unlink tmp with
       | _ -> ());
      raise exn
  ;;

  let path ~archive =
    let dir = ensure_dir () in
    match
      List.find !by_phys ~f:(fun (bytes, _) -> phys_equal bytes archive)
    with
    | Some (_, path) when Stdlib.Sys.file_exists path -> path
    | _ ->
      let digest = Md5.to_hex (Md5.digest_string archive) in
      let path =
        match Hashtbl.find by_digest digest with
        | Some path when Stdlib.Sys.file_exists path -> path
        | _ ->
          let path = Filename.concat dir (sprintf "libstag_rt_%s.a" digest) in
          write_atomic ~dir ~dst:path ~data:archive;
          Hashtbl.set by_digest ~key:digest ~data:path;
          path
      in
      let rest =
        List.filter !by_phys ~f:(fun (bytes, _) ->
          not (phys_equal bytes archive))
      in
      by_phys := List.take ((archive, path) :: rest) max_phys_entries;
      path
  ;;
end

let run_clang ~dir ~args =
  Timings.record Clang
  @@ fun () ->
  let prog = "clang" in
  let stdout_path = Filename.concat dir "clang.stdout" in
  let stderr_path = Filename.concat dir "clang.stderr" in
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
                 never_returns (Core_unix.exec ~prog ~argv:(prog :: args) ())
               with
               | exn ->
                 eprintf "Failed to execute %s: %s\n%!" prog (Exn.to_string exn);
                 Core_unix.exit_immediately 127)
            | `In_the_parent pid -> pid))
  in
  let status = Core_unix.waitpid pid in
  let stdout_out = In_channel.read_all stdout_path in
  let stderr_out = In_channel.read_all stderr_path in
  match status with
  | Ok () -> Ok stdout_out
  | Error exit_or_signal ->
    Or_error.error_s
      [%message
        "clang compilation failed"
          (exit_or_signal : Core_unix.Exit_or_signal.error)
          (args : string list)
          (stdout_out : string)
          (stderr_out : string)]
;;

let common_clang_flags opt_level =
  [ Opt_level.to_flag opt_level
  ; "-Wno-override-module"
  ; "-Wno-unused-command-line-argument"
  ]
;;

let link_flags = [ "-lm" ]

let clang_version =
  lazy (with_temp_dir ~f:(fun dir -> run_clang ~dir ~args:[ "--version" ]))
;;

let exe_toolchain_key ~opt_level =
  let%map.Or_error version = force clang_version in
  String.concat
    ~sep:"\000"
    ((version :: common_clang_flags opt_level) @ link_flags)
;;

let compile_to_object
  ?(opt_level = Opt_level.O2)
  ?(freestanding = false)
  ?emit_llvm
  program
  ~output
  =
  let%bind.Or_error ir = emit_llvm_ir ~freestanding program in
  let%bind.Or_error () =
    match emit_llvm with
    | None -> Ok ()
    | Some path ->
      (try
         Out_channel.write_all path ~data:ir;
         Ok ()
       with
       | Sys_error message -> Or_error.error_string message)
  in
  with_temp_dir ~f:(fun dir ->
    let ll_path = Filename.concat dir "module.ll" in
    Out_channel.write_all ll_path ~data:ir;
    let args = common_clang_flags opt_level @ [ "-c"; ll_path; "-o"; output ] in
    run_clang ~dir ~args |> Or_error.ignore_m)
;;

let ir_to_exe
  ?(opt_level = Opt_level.O2)
  ?(runtime_codegen = false)
  ?rt_lib
  ?rt_archive
  ?(extra_objects = [])
  ir
  ~output
  =
  with_temp_dir ~f:(fun dir ->
    let ll_path = Filename.concat dir "module.ll" in
    Out_channel.write_all ll_path ~data:ir;
    let rt_path =
      match rt_lib with
      | Some path -> path
      | None ->
        let archive =
          match rt_archive with
          | Some data -> data
          | None -> embedded_rt_archive ()
        in
        Cached_archive.path ~archive
    in
    let args =
      common_clang_flags opt_level
      @ [ ll_path ]
      @ extra_objects
      @ (if runtime_codegen then whole_archive rt_path else [ rt_path ])
      @ link_flags
      @ (if runtime_codegen then runtime_codegen_link_flags () else [])
      @ [ "-o"; output ]
    in
    run_clang ~dir ~args |> Or_error.ignore_m)
;;

let compile_to_exe
  ?opt_level
  ?runtime_codegen
  ?rt_lib
  ?rt_archive
  ?extra_objects
  ?emit_llvm
  program
  ~output
  =
  let%bind.Or_error ir = emit_llvm_ir ?runtime_codegen program in
  let%bind.Or_error () =
    match emit_llvm with
    | None -> Ok ()
    | Some path ->
      (try
         Out_channel.write_all path ~data:ir;
         Ok ()
       with
       | Sys_error message -> Or_error.error_string message)
  in
  ir_to_exe
    ?opt_level
    ?runtime_codegen
    ?rt_lib
    ?rt_archive
    ?extra_objects
    ir
    ~output
;;

let compile_jit_object
  ?(opt_level = Opt_level.O2)
  (m : Core_ir.Lower.Jit.Module.t)
  ~object_
  ~output
  =
  let linking : Linking.t =
    match object_ with
    | `Program -> Jit_program_object m
    | `Run -> Jit_run_object m
  in
  let%bind.Or_error obj =
    match object_ with
    | `Program ->
      Result.of_option
        m.program_object
        ~error:(Error.of_string "Stag_llvm: the module has no program object")
    | `Run -> Ok m.run_object
  in
  let%bind.Or_error ir = Emit.emit_text ~linking obj.program in
  with_temp_dir ~f:(fun dir ->
    let ll_path = Filename.concat dir "module.ll" in
    Out_channel.write_all ll_path ~data:ir;
    let args =
      common_clang_flags opt_level
      @ [ "-shared"; "-fPIC" ]
      @ (if force is_darwin then [ "-undefined"; "dynamic_lookup" ] else [])
      @ [ ll_path; "-o"; output ]
    in
    run_clang ~dir ~args |> Or_error.ignore_m)
;;
