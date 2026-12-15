open! Import
open Syntax

module Generated = struct
  type t =
    { name : Name.t option
    ; items : Module_type.Item.t list
    ; loc : Loc.t
    }
  [@@deriving sexp_of]
end

module Part = struct
  type t =
    | Item of Module_type.Item.t
    | Generated of Generated.t
  [@@deriving sexp_of]
end

type t = Part.t list [@@deriving sexp_of]

let items t =
  List.concat_map t ~f:(function
    | Part.Item item -> [ item ]
    | Generated { items; _ } -> items)
;;

let generated t =
  List.filter_map t ~f:(function
    | Part.Item _ -> None
    | Generated generated -> Some generated)
;;

let module_type t ~file =
  let loc = Loc.start_of_file (Loc.File.of_string file) in
  Located.create ~loc (Module_type.Sig (items t))
;;

let rec declared_name (item : Module_type.Item.t) =
  match item.txt with
  | Val { name; _ } -> Some (Item_namespace.Value, name.txt)
  | Type decl -> Some (Type, decl.name.txt)
  | Exception (name, _) -> Some (Exception, name.txt)
  | Module (name, _) | Module_alias (name, _) | Implicit_module { name; _ } ->
    Some (Module, name.txt)
  | Module_type (name, _) -> Some (Module_type, name.txt)
  | Include _
  | Default_modality _
  | Include_splice _
  | Include_apply _
  | Default_apply _
  | Apply_rest _ -> None
  | Apply (_, inner) -> declared_name inner
;;

let print_generated ~name ~lines =
  let head =
    match name with
    | None -> "[%%generated"
    | Some name -> "[%%generated " ^ name
  in
  match lines with
  | [] -> head ^ "]"
  | lines ->
    String.concat
      ~sep:"\n"
      ((head
        :: List.map lines ~f:(fun line ->
          if String.is_empty line then line else "  " ^ line))
       @ [ "]" ])
;;
