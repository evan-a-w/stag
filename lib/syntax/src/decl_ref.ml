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
    | Decl of
        { kind : Kind.t
        ; name : Decl_name.t
        }
    | Module of Module_path.t
  [@@deriving compare, equal, hash]

  let sexp_of_t = function
    | Decl { kind; name } ->
      Sexp.List
        (Atom (Kind.to_string kind)
         :: Atom (Canonical_name.to_string_hum name.name)
         :: List.map name.views ~f:(fun (view : Decl_name.View.t) ->
           Sexp.Atom (Module_path.to_string view.path)))
    | Module path ->
      Sexp.List [ Atom "module"; Atom (Module_path.to_string path) ]
  ;;
end

include T
include Hashable.Make_plain (T)

(* Its names from the root scope: the prelude's within it, prims by their public
   path. *)
let unrooted path = (Module_path.public path).segments

(* As written, its applications' arguments from the root. *)
let rec segment_text : Module_path.segment -> string = function
  | Name name -> name
  | Struct_arg (name, i) -> sprintf "%s#%d" name (i + 1)
  | Apply (functor_, args) ->
    segment_text functor_
    ^ String.concat
        (List.map args ~f:(fun arg ->
           "(."
           ^ String.concat ~sep:"." (List.map (unrooted arg) ~f:segment_text)
           ^ ")"))
;;

let short_name = function
  | Decl { name; _ } -> name.name.name
  | Module path ->
    (match List.last path.segments with
     | Some segment -> segment_text segment
     | None -> "")
;;

let path = function
  | Decl { name; _ } -> Canonical_name.path name.name
  | Module path -> path
;;

let root_path_opt t =
  let path = path t in
  if Module_path.mentions_self path
     || Option.is_some (Module_path.max_local_rank path)
  then None
  else (
    let names = List.map (unrooted path) ~f:segment_text in
    (* Builtins are toplevels of the program's root module, no file's. *)
    let builtin =
      match t with
      | Decl { name; _ } -> List.is_empty name.name.module_.segments
      | Module _ -> false
    in
    match path.root, builtin with
    | Prelude, _ | Program, true -> Some (`Prelude names)
    | Program, false -> Some (`Program names)
    | (Self _ | Local _), _ -> None)
;;

let root_path t =
  match root_path_opt t with
  | Some p -> p
  | None ->
    raise_s
      [%message
        "Decl_ref.root_path: local or package path has no global path"
          ~path:(path t : Module_path.t)]
;;

let to_string_hum = function
  | Decl { kind; name } ->
    sprintf
      "<%s %s>"
      (Kind.to_string kind)
      (Canonical_name.to_string_hum name.name)
  | Module path -> sprintf "<%s>" (Module_path.to_string_hum ~kind:`Module path)
;;
