open! Import

(** What a run of code ([Stag.Code.run]) owns: the functions and globals its
    lowering makes, and the persistent entries it adds. Its handle (a Stag heap
    block) is held by every closure and partial application of its functions,
    every frame running one, and the run itself while it runs, so once the
    handle is swept nothing can reach what it owns, which is then freed. *)

module Id : sig
  type t [@@deriving compare, equal, hash, sexp_of]

  include Hashable.S_plain with type t := t
end

type t [@@deriving sexp_of]

(** Its handle's [on_free] enqueues it on [freed]. *)
val create : freed:t Queue.t -> t

val id : t -> Id.t
val equal : t -> t -> bool

(** Null until [set_handle]. *)
val handle : t -> Memory.Addr.t

val set_handle : t -> Memory.Addr.t -> unit

(** The persistent entries the run added or shares, which it holds. *)
val persistent : t -> Typed.Ident.t list

val add_persistent : t -> Typed.Ident.t -> unit
val handle_kind : t Handle_kind.t
