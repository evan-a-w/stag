open! Import

module T = struct
  type t =
    | Module of string
    | Module_type of string
  [@@deriving sexp_of, compare, hash]
end

include T
include Hashable.Make_plain (T)
include Comparable.Make_plain (T)

let enclosing name =
  let names = String.split name ~on:'.' in
  List.init
    (List.length names - 1)
    ~f:(fun length ->
      Module (String.concat ~sep:"." (List.take names (length + 1))))
;;

let name = function
  | Module name | Module_type name -> name
;;

let with_enclosing t = enclosing (name t) @ [ t ]
