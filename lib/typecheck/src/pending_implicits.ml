open! Import

module Item = struct
  type t =
    { min_unbound_rank : unit -> Type.Rank.t option
    ; targets : unit -> Type.ty list
    ; settle : escaping_ids:Int.Hash_set.t option -> unit
    }
end

type t =
  { items : Item.t Queue.t
  ; checks : (unit -> unit) Queue.t
  ; mutable forward : t option
  }

let create () =
  { items = Queue.create (); checks = Queue.create (); forward = None }
;;

let rec target t =
  match t.forward with
  | Some outer -> target outer
  | None -> t
;;

let add t item = Queue.enqueue (target t).items item
let add_check t check = Queue.enqueue (target t).checks check
let dequeue t = Queue.dequeue t.items

let run_checks t =
  while not (Queue.is_empty t.checks) do
    (Queue.dequeue_exn t.checks) ()
  done
;;

let rec forward t ~outer =
  if not (phys_equal t outer)
  then (
    Queue.iter t.items ~f:(add outer);
    Queue.clear t.items;
    Queue.iter t.checks ~f:(add_check outer);
    Queue.clear t.checks;
    match outer.forward with
    | Some outer -> forward t ~outer
    | None -> t.forward <- Some outer)
;;
