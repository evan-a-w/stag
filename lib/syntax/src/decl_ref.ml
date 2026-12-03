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
     :: Atom (Prelude_path.to_string_hum name.name)
     :: List.map name.views ~f:(fun (view : Decl_name.View.t) ->
       Sexp.Atom (String.concat ~sep:"." view.path)))
;;

let short_name t = Prelude_path.short_name t.name.name

let root_path t =
  let name = t.name.name in
  let names path = String.split path ~on:'.' in
  match Prelude_path.relative name with
  | Some _ -> `Prelude (names (Prelude_path.root_path name))
  | None when not (String.mem name '.') -> `Prelude [ name ]
  | None -> `Program (names name)
;;

let to_string_hum { kind; name } =
  sprintf "<%s %s>" (Kind.to_string kind) (Prelude_path.to_string_hum name.name)
;;
