open! Import

(** What a [with] clause reads back as, and its reduction to the least set of
    its constraints that still implies exactly what [Mode_closure] has. *)

(** [lo <= morphism(hi)]: raising [lo] raises [hi] by the morphism's left
    adjoint. *)
module Edge : sig
  type t =
    { lo : Mode_node.t
    ; morphism : Mode.Morphism.t
    ; hi : Mode_node.t
    }
end

(** A printed constraint: edges (a relation, or a pair related on every axis),
    or a bound. *)
module Item : sig
  type t =
    | Edges of Edge.t list
    | Lower of Mode_node.t * int
    | Upper of Mode_node.t * int
    | Meets of (Mode_node.t list * Mode_node.t) list
    (** [meet(args) <= c] on each axis given. *)
end

(** The reduced items, together with the lower and upper bounds they imply on
    each node (with [base_lower] and [implicit]). *)
module Reduced : sig
  type 'a t =
    { items : 'a list
    ; lower : Mode_node.t -> int
    ; upper : Mode_node.t -> int
    }
end

(** Drops each of [items], in order, while the rest imply it, as read back with
    [implicit] (constraints reading back always adds) and nodes at least
    [base_lower] (what they read back at least as). Edges are to be before
    bounds: dropping an edge keeps what the bounds imply.

    With [polarity], reduces up to polar submoding equivalence rather than exact
    equivalence: only upper bounds of [Contravariant]/[Invariant] nodes, lower
    bounds of [Covariant]/[Invariant] nodes, and raises from
    [Contravariant]/[Invariant] nodes to [Covariant]/[Invariant] nodes are
    preserved. Without [polarity], every observed node is treated as
    [Invariant].

    Then checks that the rest imply what [closure] requires of [nodes], raising
    if not: every item must hold of [closure], and those it has to imply be
    among them.

    Items may also relate [hidden] nodes, which read back unbounded and only
    pass raises on: what [closure] has of them isn't checked. *)
val reduce
  :  Mode_closure.t
  -> nodes:Mode_node.t list
  -> hidden:Mode_node.t list
  -> base_lower:(Mode_node.t -> int)
  -> implicit:Edge.t list
  -> ?polarity:(Mode_node.t -> Variance.t)
  -> 'a list
  -> item:('a -> Item.t)
  -> 'a Reduced.t
