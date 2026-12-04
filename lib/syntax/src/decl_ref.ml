open! Import

module Kind = struct
  type t =
    | Type
    | Constructor
    | Field
    | Value

  let to_string = function
    | Type -> "type"
    | Constructor -> "constructor"
    | Field -> "field"
    | Value -> "value"
  ;;
end

type t =
  { kind : Kind.t
  ; name : Decl_name.t
  }

let sexp_of_t { kind; name } =
  Sexp.List
    (Atom (Kind.to_string kind)
     :: Atom (Canonical_name.to_string_hum name.name)
     :: List.map name.views ~f:(fun (view : Decl_name.View.t) ->
       Sexp.Atom (Module_path.to_string view.path)))
;;

let short_name t = t.name.name.name
let root_path t = Canonical_name.root_path t.name.name

let to_string_hum { kind; name } =
  sprintf
    "<%s %s>"
    (Kind.to_string kind)
    (Canonical_name.to_string_hum name.name)
;;
