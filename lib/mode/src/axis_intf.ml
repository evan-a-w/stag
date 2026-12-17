open! Import

(** An axis is a chain: a total order with a bottom and a top. *)
module type Chain = sig
  type t [@@deriving sexp, compare, equal, enumerate]

  val min : t
  val max : t
  val le : t -> t -> bool
  val join : t -> t -> t
  val meet : t -> t -> t

  (** The position in the chain, from [0] for [min]. *)
  val index : t -> int

  val of_index_exn : int -> t

  (** As written in a mode: [nonportable], [read_only]. *)
  val to_string : t -> string
end

module type Axis = sig
  module type Chain = Chain

  module Stage : sig
    type t =
      | Const
      | Portable
      | Nonportable

    include Chain with type t := t
  end

  module Provenance : sig
    type t =
      | Static
      | Gc
      | External

    include Chain with type t := t
  end

  module Locality : sig
    type t =
      | Global
      | Regional
      | Local

    include Chain with type t := t
  end

  (** Whether what is reached through a value may be written. *)
  module Access : sig
    type t =
      | Writable
      | Read_only

    include Chain with type t := t
  end

  (** Whether a value may be consumed (freed, or handed out by a coroutine)
      where it is seen: a coroutine's body only [borrowed] what its frame holds,
      which freeing the frame frees. *)
  module Ownership : sig
    type t =
      | Owned
      | Borrowed

    include Chain with type t := t
  end

  type 'a t =
    | Stage : Stage.t t
    | Provenance : Provenance.t t
    | Locality : Locality.t t
    | Access : Access.t t
    | Ownership : Ownership.t t

  val chain : 'a t -> (module Chain with type t = 'a)

  (** The chain's [to_string]. *)
  val point_to_string : 'a t -> 'a -> string

  module Any : sig
    type 'a axis := 'a t
    type t = T : 'a axis -> t

    val sexp_of_t : t -> Sexp.t
    val all : t list
    val index : t -> int
    val equal : t -> t -> bool
    val size : t -> int

    (** A point of the axis by its index. *)
    val sexp_of_point : t -> int -> Sexp.t
  end
end
