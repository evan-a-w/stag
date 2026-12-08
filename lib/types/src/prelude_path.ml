open! Import

let root = "prelude"
let prefix = root ^ "."
let canonical path = prefix ^ path
let relative name = String.chop_prefix name ~prefix
let prim_module = "Prim"
let prim_prefix = prim_module ^ "."

let short_name name =
  Option.value_map (String.rsplit2 name ~on:'.') ~default:name ~f:snd
;;
