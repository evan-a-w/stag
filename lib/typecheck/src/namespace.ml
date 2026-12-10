open! Import

type t =
  | Value
  | Type
  | Constructor
  | Field
  | Module_type
[@@deriving sexp_of, compare, equal, hash]

module Name = struct
  module T = struct
    type nonrec t = t * string [@@deriving sexp_of, compare, equal, hash]
  end

  include T
  include Comparable.Make_plain (T)
end
