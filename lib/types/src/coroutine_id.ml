open! Import

module T = struct
  type t =
    { id : int
    ; loc : Loc.t [@compare.ignore] [@equal.ignore] [@hash.ignore]
    }
  [@@deriving compare, equal, hash]

  let sexp_of_t { id; loc = _ } = Sexp.Atom (sprintf "#co%d" id)
end

include T
include Comparable.Make_plain (T)
include Hashable.Make_plain (T)
