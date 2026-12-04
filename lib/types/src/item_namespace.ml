open! Import

type t =
  | Value
  | Type
  | Exception
  | Module
  | Module_type
[@@deriving sexp, compare, equal, hash, enumerate]

let to_string = function
  | Value -> "value"
  | Type -> "type"
  | Exception -> "exception"
  | Module -> "module"
  | Module_type -> "module type"
;;

module Name = struct
  module T = struct
    type nonrec t = t * string [@@deriving sexp, compare, equal, hash]
  end

  include T
  include Comparable.Make (T)
end
