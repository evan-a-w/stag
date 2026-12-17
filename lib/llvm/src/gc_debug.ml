open! Import

let env_var = "STAG_GC_DEBUG"
let enabled () = Option.is_some (Sys.getenv env_var)
let junk_byte = -0x5b
