open! Import

module T = struct
  type t =
    { module_ : Module_path.t
    ; name : string
    }
  [@@deriving compare, equal, hash]

  let to_string { module_; name } =
    match module_ with
    | { root = Program; segments = [] } -> name
    | _ -> Module_path.to_string module_ ^ "." ^ name
  ;;

  let sexp_of_t t = Sexp.Atom (to_string t)
end

include T
include Hashable.Make_plain (T)

let create module_ name = { module_; name }
let path { module_; name } = Module_path.child module_ (Name name)

let of_path (path : Module_path.t) =
  match Module_path.split_last path with
  | Some (module_, Name name) -> Some { module_; name }
  | Some (_, (Apply _ | Struct_arg _ | Sig_stub _)) | None -> None
;;

let of_string string =
  match of_path (Module_path.of_string string) with
  | Some t -> t
  | None -> raise_s [%message "Canonical_name.of_string" string]
;;

let to_string_hum ?shadowed ?root_modules ?kind t =
  Module_path.to_string_hum ?shadowed ?root_modules ?kind (path t)
;;

let string_hum ?shadowed ?root_modules ?kind string =
  Module_path.to_string_hum
    ?shadowed
    ?root_modules
    ?kind
    (Module_path.of_string string)
;;

let public t =
  match t.module_ with
  | { root = Prelude; segments = Name prim :: segments }
    when String.equal prim Prelude_path.prim_module ->
    { t with module_ = { root = Prelude; segments } }
  | _ -> t
;;

let within t ~module_ = Module_path.is_prefix t.module_ ~prefix:module_

let as_written string =
  Module_path.to_string (Module_path.as_written (Module_path.of_string string))
;;
