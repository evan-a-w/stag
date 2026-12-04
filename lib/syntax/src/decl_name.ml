open! Import

module View = struct
  type t =
    { path : Module_path.t
    ; target : Module_path.t
    }
  [@@deriving compare, equal, hash, sexp_of]
end

type t =
  { name : Canonical_name.t
  ; views : View.t list
  }
[@@deriving compare, equal, hash]

let sexp_of_t { name; views } =
  match views with
  | [] -> Sexp.Atom (Canonical_name.to_string name)
  | _ :: _ ->
    Sexp.List
      (Atom (Canonical_name.to_string name)
       :: List.map views ~f:(fun (view : View.t) ->
         Sexp.Atom (Module_path.to_string view.path)))
;;

let of_canonical name = { name; views = [] }
let canonical name = of_canonical (Canonical_name.of_string name)
let canonical_string t = Canonical_name.to_string t.name
let within name ~module_ = Canonical_name.within name ~module_

let apply_views (module_ : Module_path.t) (views : View.t list) =
  List.fold_right
    views
    ~init:(module_, false)
    ~f:(fun (view : View.t) (cur, changed) ->
      match Module_path.chop_prefix cur ~prefix:view.target with
      | Some rest -> Module_path.append view.path rest, true
      | None -> cur, changed)
;;

let add_views (name : Canonical_name.t) views ~added =
  let cur, _ = apply_views name.module_ views in
  let _, views =
    List.fold_right
      added
      ~init:(cur, views)
      ~f:(fun (view : View.t) (cur, views) ->
        if List.mem views view ~equal:View.equal
        then cur, views
        else (
          match Module_path.chop_prefix cur ~prefix:view.target with
          | Some rest -> Module_path.append view.path rest, view :: views
          | None -> cur, views))
  in
  views
;;

let through_view { name; views } =
  match views with
  | [] -> None
  | _ :: _ ->
    let module_, changed = apply_views name.module_ views in
    Option.some_if changed (Canonical_name.create module_ name.name)
;;

let to_string_hum { name; views } =
  String.concat
    ~sep:" via "
    (Canonical_name.to_string_hum name
     :: List.map views ~f:(fun (view : View.t) ->
       Module_path.to_string_hum view.path))
;;
