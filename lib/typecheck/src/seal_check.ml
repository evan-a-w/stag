open! Import

module T = struct
  type t =
    | Module of Module_path.t
    | Module_type of Canonical_name.t
  [@@deriving sexp_of, compare, hash]
end

include T
include Hashable.Make_plain (T)
include Comparable.Make_plain (T)

let submodule path name = Module (Module_path.child path (Name name))

let modules_along (path : Module_path.t) =
  List.init (List.length path.segments) ~f:(fun length ->
    Module { path with segments = List.take path.segments (length + 1) })
;;

let enclosing name = modules_along (Canonical_name.of_string name).module_

let with_enclosing t =
  match t with
  | Module path -> modules_along path
  | Module_type name -> modules_along name.module_ @ [ t ]
;;

let name = function
  | Module path -> Module_path.to_string path
  | Module_type name -> Canonical_name.to_string name
;;
