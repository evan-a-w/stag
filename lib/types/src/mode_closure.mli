open! Import

(** What the constraints of some mode variables imply of them: each axis's
    bounds, and how far raising one node raises the others. *)
type t

(** Of [nodes], with each node of [floors] raised to its point, as reading back
    a [with] clause assumes (a result's [portable]), and each node of [ceilings]
    bounded above by its point (an unprinted [curry] that reads back as
    [regional]). Fails if one can't be. *)
val create
  :  Mode.Var.Node.t list
  -> floors:(Mode_node.t * int) list
  -> ?ceilings:(Mode.Var.Node.t * int) list
  -> unit
  -> t

val lower : t -> Mode_node.t -> int

(** The greatest point raising the node to succeeds at. *)
val upper : t -> Mode_node.t -> int

(** The points a node may be raised to: above its lower bound, up to its upper. *)
val domain : t -> Mode_node.t -> int list

(** [raise t x p y]: [y]'s least point when [x] is at least [p]. *)
val raise : t -> Mode_node.t -> int -> Mode_node.t -> int

(** The nodes raising [x] raises above their lower bounds. *)
val reached : t -> Mode_node.t -> Mode_node.t list

(** The nodes raising [x] to [p] raises, with their points (others stay at their
    lower bounds). *)
val raised_alist : t -> Mode_node.t -> int -> (Mode_node.t * int) list

(** The nodes' least points when each of [seeds] is raised to its point (which
    may be beyond its bounds): [None] if they can't all be. *)
val raise_many : t -> (Mode_node.t * int) list -> (Mode_node.t -> int) option
