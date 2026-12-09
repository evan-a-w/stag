open! Import

type t = (unit -> unit) Queue.t

let create () = Queue.create ()
let add t ~settle = Queue.enqueue t settle

let rec settle t =
  match Queue.dequeue t with
  | None -> ()
  | Some settle_one ->
    settle_one ();
    settle t
;;
