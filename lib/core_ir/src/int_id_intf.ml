open! Import

module type S = sig
  type t [@@deriving compare, equal, hash, sexp_of]

  include Comparable.S_plain with type t := t
  include Hashable.S_plain with type t := t

  val of_int : int -> t
  val to_int : t -> int
end

module type Int_id = sig
  module type S = S

  module Make () : S
end
