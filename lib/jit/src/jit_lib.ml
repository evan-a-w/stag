open! Import

let file_name = "stag_jit_runner.so"

let find ?(executable = Sys_unix.executable_name) () =
  match Sys.getenv "STAG_JIT_LIB" with
  | Some path when not (String.is_empty path) -> Ok path
  | _ ->
    let bin_dir = Filename.dirname (Filename_unix.realpath executable) in
    let candidates =
      [ Filename.of_parts
          [ bin_dir; ".."; ".."; "lib"; "jit"; "runner"; file_name ]
      ; Filename.of_parts [ bin_dir; ".."; "lib"; "stag"; file_name ]
      ]
    in
    (match List.find candidates ~f:Sys_unix.file_exists_exn with
     | Some path -> Ok (Filename_unix.realpath path)
     | None ->
       Or_error.error_s
         [%message
           "can't find the run-time code generation library (set STAG_JIT_LIB)"
             (candidates : string list)])
;;
