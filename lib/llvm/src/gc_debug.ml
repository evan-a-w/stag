open! Import

let env_var = Stag_runtime.Abi.gc_debug_env_var
let enabled () = Option.is_some (Sys.getenv env_var)

(* As a signed [i8]: two's complement. *)
let junk_byte =
  let byte = Stag_runtime.Abi.gc_debug_junk_byte in
  if byte >= 0x80 then byte - 0x100 else byte
;;
