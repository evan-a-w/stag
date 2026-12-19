open! Import

module Runtime = struct
  type t =
    | C
    | Stag
  [@@deriving sexp_of, equal, enumerate]

  let of_string = function
    | "c" -> Ok C
    | "stag" -> Ok Stag
    | runtime ->
      Or_error.error_s
        [%message
          "Invalid runtime (expected \"c\" or \"stag\")" (runtime : string)]
  ;;

  let to_string = function
    | C -> "c"
    | Stag -> "stag"
  ;;

  let rt_archive = function
    | C -> None
    | Stag -> Some Stag_runtime_archive.content
  ;;
end

module Options = struct
  type t =
    { runtime : Runtime.t
    ; opt_level : Llvm.Opt_level.t
    }
  [@@deriving sexp_of]

  let default = { runtime = C; opt_level = O2 }
  let test_default = { runtime = C; opt_level = O0 }

  let baseline_mode { runtime; opt_level } : Measure.Baseline.Mode.t =
    Compiled
      { runtime = Runtime.to_string runtime
      ; opt_level = Llvm.Opt_level.to_int opt_level
      }
  ;;

  let param ~default =
    let%map_open.Command runtime =
      flag
        "runtime"
        (optional
           (Arg_type.create (fun string ->
              Runtime.of_string string |> Or_error.ok_exn)))
        ~doc:
          (sprintf
             "RUNTIME runtime to link with -compiled: c or stag (default: %s)"
             (Runtime.to_string default.runtime))
    and opt_level =
      flag
        "O"
        (optional
           (Arg_type.create (fun string ->
              Llvm.Opt_level.of_int (Int.of_string string) |> Or_error.ok_exn)))
        ~doc:
          (sprintf
             "LEVEL optimization level 0..3 with -compiled (default: %d)"
             (Llvm.Opt_level.to_int default.opt_level))
    in
    if Option.is_none runtime && Option.is_none opt_level
    then None
    else
      Some
        { runtime = Option.value runtime ~default:default.runtime
        ; opt_level = Option.value opt_level ~default:default.opt_level
        }
  ;;
end

type t =
  { path : string
  ; exceptions : Core_ir.Lower.Harness.Exceptions.t
  ; expect_points : string Located.t array
  }

let rec mkdir_p dir =
  if not (Stdlib.Sys.file_exists dir)
  then (
    mkdir_p (Filename.dirname dir);
    try Core_unix.mkdir dir ~perm:0o755 with
    | Core_unix.Unix_error (EEXIST, _, _) -> ())
;;

let lower ?runtime_codegen driver harness =
  let rt = Runtime_eval.of_interpreter (Driver.interpreter driver) in
  Core_ir.Lower.with_harness
    (Runtime_eval.lower rt)
    ~state:(Runtime_eval.runtime_state rt)
    ?runtime_codegen
    ~toplevels:(Driver.eval_order driver)
    harness
;;

let build
  ({ runtime; opt_level } as options : Options.t)
  ~cache_dir
  ?program_source
  driver
  harness
  =
  let%bind.Or_error runtime_codegen =
    match program_source with
    | None -> Ok None
    | Some program_source ->
      let%bind.Or_error program_source in
      let%map.Or_error lib = Stag_jit.Jit_lib.find () in
      Some
        { Core_ir.Runtime_codegen.program =
            Stag_jit.Program_source.to_string
              (Stag_jit.Program_source.with_harness program_source harness)
        ; lib
        }
  in
  let%bind.Or_error program, expect_points, exceptions =
    lower
      ?runtime_codegen
      driver
      (Stag_jit.Program_source.Harness.lower harness driver)
  in
  let%bind.Or_error () =
    Core_ir.Verify.check_program program
    |> Or_error.tag ~tag:"Internal error: the compiled program is malformed"
  in
  let%bind.Or_error ir =
    Llvm.Compile.emit_llvm_ir
      ~runtime_codegen:(Option.is_some runtime_codegen)
      program
  in
  let rt_archive = Runtime.rt_archive runtime in
  let%bind.Or_error toolchain = Llvm.Compile.exe_toolchain_key ~opt_level in
  let digest =
    Md5.digest_string
      (String.concat
         ~sep:"\000"
         [ ir
         ; Sexp.to_string (Options.sexp_of_t options)
         ; toolchain
         ; Md5.to_hex
             (Md5.digest_string
                (Option.value_or_thunk
                   rt_archive
                   ~default:Llvm.Compile.embedded_rt_archive))
         ])
  in
  let path = cache_dir ^/ Md5.to_hex digest in
  let%map.Or_error () =
    if Stdlib.Sys.file_exists path
    then Ok ()
    else (
      let%bind.Or_error tmp =
        Or_error.try_with (fun () ->
          mkdir_p cache_dir;
          Filename_unix.temp_file ~in_dir:cache_dir "build" ".tmp")
      in
      let built =
        let%bind.Or_error () =
          Llvm.Compile.ir_to_exe
            ~opt_level
            ~runtime_codegen:(Option.is_some runtime_codegen)
            ?rt_archive
            ir
            ~output:tmp
        in
        Or_error.try_with (fun () ->
          Core_unix.chmod tmp ~perm:0o755;
          Core_unix.rename ~src:tmp ~dst:path)
      in
      if Result.is_error built
      then (
        try Core_unix.unlink tmp with
        | Core_unix.Unix_error _ -> ());
      built)
  in
  { path; exceptions; expect_points = Array.of_list expect_points }
;;
