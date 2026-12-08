open! Import

module T = struct
  type t =
    | Local of string
    | Toplevel of Canonical_name.t
  [@@deriving compare, equal, hash]

  let to_string = function
    | Local name -> name
    | Toplevel name -> Canonical_name.to_string name
  ;;

  let sexp_of_t t = Sexp.Atom (to_string t)
end

include T
include Comparable.Make_plain (T)
include Hashable.Make_plain (T)

let to_label = to_string

let of_label label =
  if String.mem label '.'
  then Toplevel (Canonical_name.of_string label)
  else Local label
;;

let is_toplevel label =
  match of_label label with
  | Toplevel _ -> true
  | Local _ -> false
;;
