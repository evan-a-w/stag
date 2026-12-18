open! Import

module Item = struct
  type t =
    { defer_to_rank : unit -> Type.Rank.t option
    ; targets : unit -> Type.ty list
    ; settle : escaping_tys:Type.ty list option -> unit
    }
end

type t =
  { items : Item.t Queue.t
  ; checks : (unit -> unit) Queue.t
  ; mutable after : (unit -> unit) Queue.t option
  ; mutable forward : t option
  }

let create () =
  { items = Queue.create ()
  ; checks = Queue.create ()
  ; after = Some (Queue.create ())
  ; forward = None
  }
;;

let rec target t =
  match t.forward with
  | Some outer -> target outer
  | None -> t
;;

let add t item = Queue.enqueue (target t).items item
let add_check t check = Queue.enqueue (target t).checks check
let is_pending t = Option.is_some (target t).after

let after t f =
  match (target t).after with
  | None -> f ()
  | Some queue -> Queue.enqueue queue f
;;

let dequeue t = Queue.dequeue t.items

let run_checks t =
  while not (Queue.is_empty t.checks) do
    (Queue.dequeue_exn t.checks) ()
  done;
  Option.iter t.after ~f:(fun queue ->
    t.after <- None;
    Queue.iter queue ~f:(fun resume -> resume ()))
;;

let forward t ~outer =
  let outer = target outer in
  if Option.is_none t.forward && not (phys_equal t outer)
  then (
    Queue.iter t.items ~f:(Queue.enqueue outer.items);
    Queue.clear t.items;
    Queue.iter t.checks ~f:(Queue.enqueue outer.checks);
    Queue.clear t.checks;
    t.forward <- Some outer;
    Option.iter t.after ~f:(Queue.iter ~f:(after outer));
    t.after <- None)
;;

let depend_on t ~outer = forward (target t) ~outer
