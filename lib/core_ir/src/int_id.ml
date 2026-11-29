open! Import
include Int_id_intf

module Make () : S = struct
  module T = struct
    type t = int [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Comparable.Make_plain (T)
  include Hashable.Make_plain (T)

  let of_int n = n
  let to_int n = n
end
