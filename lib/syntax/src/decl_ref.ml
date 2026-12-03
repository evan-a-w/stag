open! Import

module Kind = struct
  type t =
    | Type
    | Constructor
    | Field
    | Value
  [@@deriving equal]

  let to_string = function
    | Type -> "type"
    | Constructor -> "constructor"
    | Field -> "field"
    | Value -> "value"
  ;;
end

type t =
  { kind : Kind.t
  ; name : string
  }

let sexp_of_t { kind; name } =
  Sexp.List
    [ Atom (Kind.to_string kind); Atom (Prelude_path.to_string_hum name) ]
;;

let short_name t = Prelude_path.short_name t.name

(* [path]'s names, every functor application's arguments in them rooted. *)
let rec rooted_names path =
  List.map (Dotted.split path) ~f:(fun name ->
    match Dotted.application name with
    | Some (functor_, args) -> Dotted.apply functor_ (List.map args ~f:rooted)
    | None -> name)

and rooted path =
  let path =
    match Prelude_path.relative path with
    | Some _ -> Prelude_path.root_path path
    | None -> Option.value (String.chop_prefix path ~prefix:".") ~default:path
  in
  "." ^ String.concat ~sep:"." (rooted_names path)
;;

let root_path t =
  match Prelude_path.relative t.name with
  | Some _ -> `Prelude (Dotted.split (Prelude_path.root_path t.name))
  | None when not (String.mem t.name '.') -> `Prelude [ t.name ]
  | None -> `Program (rooted_names t.name)
;;

let to_string_hum { kind; name } =
  sprintf "<%s %s>" (Kind.to_string kind) (Prelude_path.to_string_hum name)
;;
