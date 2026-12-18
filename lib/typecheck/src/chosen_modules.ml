open! Import

type t = Module_path.t Queue.t

let create () = Queue.create ()
let add = Queue.enqueue
let to_list = Queue.to_list
