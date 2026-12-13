open! Import

module Path_types = struct
  type path = segment list

  and segment =
    | Name of string
    | Apply of string * decl_path list
    | Struct_arg of string * int

  and decl_path =
    | Path of path
    | Root of path
    | Resolved of Decl_name.t
    | Resolved_module of Module_path.t
  [@@deriving compare, equal, hash]

  let rec path_to_string path =
    String.concat ~sep:"." (List.map path ~f:segment_to_string)

  and segment_to_string = function
    | Name name -> name
    | Struct_arg (name, i) -> sprintf "%s#%d" name (i + 1)
    | Apply (functor_, args) ->
      functor_
      ^ String.concat
          (List.map args ~f:(fun arg -> "(" ^ decl_path_to_string arg ^ ")"))

  and decl_path_to_string = function
    | Path path -> path_to_string path
    | Root path -> "." ^ path_to_string path
    | Resolved name -> sprintf "<%s>" (Decl_name.to_string_hum name)
    | Resolved_module path ->
      sprintf "<%s>" (Module_path.to_string_hum ~kind:`Module path)
  ;;
end

module Path = struct
  module Segment = struct
    type t = Path_types.segment =
      | Name of string
      | Apply of string * Path_types.decl_path list
      | Struct_arg of string * int
    [@@deriving compare, equal, hash]

    let to_string = Path_types.segment_to_string
    let sexp_of_t t = Sexp.Atom (to_string t)

    let name = function
      | Name name | Apply (name, _) | Struct_arg (name, _) -> name
    ;;
  end

  type t = Segment.t list [@@deriving compare, equal, hash]

  let of_segments_exn = function
    | [] -> raise_s [%message "Path.of_segments_exn: empty path"]
    | segments -> segments
  ;;

  let of_list_exn names =
    of_segments_exn (List.map names ~f:(fun name -> Segment.Name name))
  ;;

  let name name = [ Segment.Name name ]
  let to_string = Path_types.path_to_string
  let sexp_of_t t = Sexp.Atom (to_string t)

  let names t =
    List.map t ~f:(function
      | Segment.Name name -> Some name
      | Apply _ | Struct_arg _ -> None)
    |> Option.all
  ;;

  let last t = Segment.name (List.last_exn t)

  let rec written_segments (path : Module_path.t) ~arg =
    List.map path.segments ~f:(written_segment ~arg) |> Option.all

  and written_segment ~arg : Module_path.segment -> Segment.t option = function
    | Name name -> Some (Name name)
    | Struct_arg (name, i) -> Some (Struct_arg (name, i))
    | Apply (Name functor_, args) ->
      Some (Apply (functor_, List.map args ~f:arg))
    | Apply ((Apply _ | Struct_arg _), _) -> None
  ;;
end

type t = Path_types.decl_path =
  | Path of Path.t
  | Root of Path.t
  | Resolved of Decl_name.t
  | Resolved_module of Module_path.t
[@@deriving compare, equal, hash]

let resolved name = Resolved (Decl_name.of_canonical name)

let rec of_module_path (path : Module_path.t) =
  match path.root, Path.written_segments path ~arg:of_module_path with
  | Program, Some (_ :: _ as segments) -> Root segments
  | Program, (Some [] | None) | Prelude, _ | Self _, _ | Local _, _ ->
    Resolved_module path
;;

let of_canonical (name : Canonical_name.t) =
  match
    name.module_.root, Path.written_segments name.module_ ~arg:of_module_path
  with
  | Prelude, Some segments ->
    Path ((Path.Segment.Name Prelude_path.root :: segments) @ [ Name name.name ])
  | Program, Some segments -> Path (segments @ [ Name name.name ])
  | (Self _ | Local _), _ | (Prelude | Program), None ->
    Resolved (Decl_name.of_canonical name)
;;

let of_value_name : Value_name.t -> t = function
  | Toplevel name -> of_canonical name
  | Local name -> Path [ Name name ]
;;

let program_member (path : Module_path.t) name =
  match path.root, Path.written_segments path ~arg:of_module_path with
  | Program, Some segments ->
    Some (Root (segments @ [ Path.Segment.Name name ]))
  | Program, None | Prelude, _ | Self _, _ | Local _, _ -> None
;;

let to_string = Path_types.decl_path_to_string
let sexp_of_t t = Sexp.Atom (to_string t)

let resolved_source ~root_modules name =
  let name = Canonical_name.public name in
  let rec named (path : Module_path.t) =
    (match path with
     | { root = Prelude; segments = first :: _ } ->
       let first = Module_path.Segment.name first in
       not
         (Set.mem root_modules first
          || String.equal first Prelude_path.intrinsic_module)
     | { root = Prelude | Program; segments = _ } -> true
     | { root = Self _ | Local _; segments = _ } -> false)
    && List.for_all path.segments ~f:named_segment
  and named_segment : Module_path.segment -> bool = function
    | Name _ -> true
    | Apply (functor_, args) ->
      named_segment functor_
      && List.for_all args ~f:(fun arg -> named (Module_path.public arg))
    | Struct_arg _ -> false
  in
  let rec source segments =
    String.concat ~sep:"." (List.map segments ~f:segment_source)
  and segment_source : Module_path.segment -> string = function
    | Apply (functor_, args) ->
      segment_source functor_
      ^ String.concat
          (List.map args ~f:(fun arg ->
             "(." ^ source (Module_path.public arg).segments ^ ")"))
    | (Name _ | Struct_arg _) as segment ->
      Module_path.Segment.to_string segment
  in
  if named name.module_
  then "." ^ source (Canonical_name.path name).segments
  else sprintf "<%s>" (Canonical_name.to_string name)
;;
