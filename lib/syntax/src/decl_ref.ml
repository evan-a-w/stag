open! Import

module Kind = struct
  type t =
    | Type
    | Constructor
    | Field
    | Value
  [@@deriving compare, equal, hash]

  let to_string = function
    | Type -> "type"
    | Constructor -> "constructor"
    | Field -> "field"
    | Value -> "value"
  ;;
end

module T = struct
  type t =
    { kind : Kind.t
    ; name : Decl_name.t
    }
  [@@deriving compare, equal, hash]

  let sexp_of_t { kind; name } =
    Sexp.List
      (Atom (Kind.to_string kind)
       :: Atom (Canonical_name.to_string_hum name.name)
       :: List.map name.views ~f:(fun (view : Decl_name.View.t) ->
         Sexp.Atom (Module_path.to_string view.path)))
  ;;
end

include T
include Hashable.Make_plain (T)

let short_name t = t.name.name.name

(* Its names from the root scope: the prelude's within it, prims by their public
   path. *)
let unrooted (path : Module_path.t) =
  match path.root, path.segments with
  | Prelude, Name "Prim" :: segments | _, segments -> segments
;;

(* As written, its applications' arguments from the root. *)
let rec segment_text : Module_path.segment -> string = function
  | Name name | Sig_stub (name, _) -> name
  | Struct_arg (name, i) -> sprintf "%s#%d" name (i + 1)
  | Apply (functor_, args) ->
    segment_text functor_
    ^ String.concat
        (List.map args ~f:(fun arg ->
           "(."
           ^ String.concat ~sep:"." (List.map (unrooted arg) ~f:segment_text)
           ^ ")"))
;;

let root_path t =
  let path = Canonical_name.path t.name.name in
  let names = List.map (unrooted path) ~f:segment_text in
  match path.root, t.name.name.module_.segments with
  | Prelude, _ | Program, [] -> `Prelude names
  | Program, _ :: _ -> `Program names
;;

let to_string_hum { kind; name } =
  sprintf
    "<%s %s>"
    (Kind.to_string kind)
    (Canonical_name.to_string_hum name.name)
;;
