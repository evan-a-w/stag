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

let local_exn = function
  | Local name -> name
  | Toplevel name ->
    raise_s
      [%message "Value_name.local_exn: a toplevel" (name : Canonical_name.t)]
;;
