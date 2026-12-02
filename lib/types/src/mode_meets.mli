open! Import

(** [meet(args) <= result], on one axis: for each point [p], the [args] all at
    least [p] make [result] at least [p]. *)
module Meet : sig
  type t =
    { args : Mode_node.t list
    ; result : Mode_node.t
    }
  [@@deriving compare, sexp_of]

  include Comparable.S_plain with type t := t
end

(** The meets over the [counted] nodes alone that, with what [closure] has of
    single raises between them, imply exactly what [meets] (over nodes of
    [closure]) do of them: the nodes of [closure] not [counted] eliminated.
    Every constraint over the counted nodes is a Horn clause, some of their
    points raised raising another or failing; those of more than one premise
    come from meets, and are found by resolving through them. [None] if they
    aren't each implied by meets over counted nodes, or there are too many: more
    than [256] clauses for one node and point, or one of more than [32]
    premises. *)
val eliminate
  :  Mode_closure.t
  -> counted:Mode_node.t list
  -> Meet.t list
  -> Meet.t list option
