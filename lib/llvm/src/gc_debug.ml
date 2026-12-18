open! Import

let env_var = Stag_runtime.Abi.gc_debug_env_var
let enabled () = Option.is_some (Sys.getenv env_var)

(* As a signed [i8]. *)
let junk_byte = Stag_runtime.Abi.gc_debug_junk_byte - 256
