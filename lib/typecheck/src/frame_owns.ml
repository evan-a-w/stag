open! Import

type t = Mode.Var.t Typed.Ident.Table.t

let create () = Typed.Ident.Table.create ()
let of_capture t capture ~fresh = Hashtbl.find_or_add t capture ~default:fresh
let find t capture = Hashtbl.find t capture
