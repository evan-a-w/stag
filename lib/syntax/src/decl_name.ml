open! Import

module View = struct
  type t =
    { path : string list
    ; target : string list
    }
  [@@deriving compare, equal, hash, sexp_of]
end

type t =
  { name : string
  ; views : View.t list
  }
[@@deriving compare, equal, hash]

let join = String.concat ~sep:"."

let sexp_of_t { name; views } =
  match views with
  | [] -> Sexp.Atom name
  | _ :: _ ->
    Sexp.List
      (Atom name
       :: List.map views ~f:(fun (view : View.t) -> Sexp.Atom (join view.path))
      )
;;

let canonical name = { name; views = [] }

let within name ~module_ =
  let names = String.split name ~on:'.' in
  List.length names > List.length module_
  && List.is_prefix names ~prefix:module_ ~equal:String.equal
;;

let add_views name views ~added =
  List.filter added ~f:(fun (view : View.t) ->
    within name ~module_:view.target
    && not (List.mem views view ~equal:View.equal))
  @ views
;;

let through_view { name; views } =
  match views with
  | [] -> None
  | view :: _ ->
    Some
      (view.path
       @ List.drop (String.split name ~on:'.') (List.length view.target))
;;

let to_string_hum { name; views } =
  String.concat
    ~sep:" via "
    (Prelude_path.to_string_hum name
     :: List.map views ~f:(fun (view : View.t) ->
       Prelude_path.to_string_hum (join view.path)))
;;
