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
  ; mutable forward : t option
  }

let create () = { items = Queue.create (); forward = None }

let rec add t item =
  match t.forward with
  | Some outer -> add outer item
  | None -> Queue.enqueue t.items item
;;

let dequeue t = Queue.dequeue t.items

let rec forward t ~outer =
  if not (phys_equal t outer)
  then (
    Queue.iter t.items ~f:(add outer);
    Queue.clear t.items;
    match outer.forward with
    | Some outer -> forward t ~outer
    | None -> t.forward <- Some outer)
;;
