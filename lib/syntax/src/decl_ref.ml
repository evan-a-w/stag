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

(* The path of canonical name [name] from the root scope, without its leading
   [.], every functor application's arguments in it rooted. *)
let rec unrooted name =
  Dotted.map_args (Prelude_path.root_path name) ~f:(fun arg ->
    "." ^ unrooted arg)
;;

let root_path t =
  let names = Dotted.split (unrooted t.name) in
  match Prelude_path.relative t.name with
  | Some _ -> `Prelude names
  | None when not (String.mem t.name '.') -> `Prelude names
  | None -> `Program names
;;

let to_string_hum { kind; name } =
  sprintf "<%s %s>" (Kind.to_string kind) (Prelude_path.to_string_hum name)
;;
