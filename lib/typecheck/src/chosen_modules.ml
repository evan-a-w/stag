open! Import

type t =
  { paths : Module_path.t Queue.t
  ; locals : Typed.Ident.Hash_set.t
  }

let create () =
  { paths = Queue.create (); locals = Typed.Ident.Hash_set.create () }
;;

let add t = Queue.enqueue t.paths
let add_local t = Hash_set.add t.locals
let refers_to t = Hash_set.mem t.locals
let to_list t = Queue.to_list t.paths
