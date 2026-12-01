open! Import

type t =
  { path : string
  ; contents : string
  }
[@@deriving sexp_of]

let extension = ".stag"
let interface_extension = ".stagi"
let is_interface path = String.is_suffix path ~suffix:interface_extension

let module_name path =
  let basename = Filename.basename path in
  let extension =
    if is_interface path then interface_extension else extension
  in
  match String.chop_suffix basename ~suffix:extension with
  | None -> Error (sprintf "%s does not end in %s" basename extension)
  | Some name ->
    let is_ident_char c =
      Char.is_alphanum c || Char.equal c '_' || Char.equal c '\''
    in
    if String.is_empty name
       || (not (Char.is_alpha name.[0]))
       || not (String.for_all name ~f:is_ident_char)
    then
      Error
        (sprintf
           "%s is not a valid module file name: it should be a letter followed \
            by letters, digits, _ and ', then %s"
           basename
           extension)
    else Ok (String.capitalize name)
;;

module Error = struct
  type t =
    | Parse of Parser.Error.t
    | Invalid_file_name of
        { path : string
        ; message : string
        }
    | No_implementation of string
  [@@deriving sexp_of]

  let loc = function
    | Parse error -> Parser.Error.loc error
    | Invalid_file_name { path; message = _ } | No_implementation path ->
      Loc.start_of_file (Loc.File.of_string path)
  ;;
end

let module_ path name toplevels =
  let loc = Loc.start_of_file (Loc.File.of_string path) in
  Located.create
    ~loc
    (Syntax.Toplevel.Module (Located.create ~loc name, toplevels))
;;

let name path =
  module_name path
  |> Result.map_error ~f:(fun message ->
    Error.Invalid_file_name { path; message })
;;

let parse { path; contents } =
  let%bind.Result name = name path in
  let%map.Result toplevels =
    Parser.program ~file:path contents
    |> Result.map_error ~f:(fun e -> Error.Parse e)
  in
  module_ path name toplevels
;;

let parse_recovering { path; contents } =
  match name path with
  | Error error -> None, [ error ]
  | Ok name ->
    let toplevels, errors = Parser.program_recovering ~file:path contents in
    ( Some (module_ path name toplevels)
    , List.map errors ~f:(fun error -> Error.Parse error) )
;;

let parse_interface { path; contents } =
  let%bind.Result (_ : string) = name path in
  Parser.interface ~file:path contents
  |> Result.map_error ~f:(fun e -> Error.Parse e)
;;

(* With a syntax error, the items before it, so that what it hides stays hidden. *)
let parse_interface_recovering { path; contents } =
  let%map.Result (_ : string) = name path in
  let interface, error = Parser.interface_recovering ~file:path contents in
  interface, Option.map error ~f:(fun e -> Error.Parse e)
;;

let sealed (toplevel : Syntax.Toplevel.t) interface ~path : Syntax.Toplevel.t =
  match toplevel.txt with
  | Module (name, toplevels) ->
    { toplevel with
      txt =
        Sealed_module
          (name, Interface.module_type interface ~file:path, toplevels)
    }
  | _ -> toplevel
;;

let without_extension path =
  Option.first_some
    (String.chop_suffix path ~suffix:interface_extension)
    (String.chop_suffix path ~suffix:extension)
  |> Option.value ~default:path
;;

module Parsed = struct
  type nonrec t =
    { modules : Syntax.Toplevel.t option list
    ; orphans : (t * Interface.t) list
    ; errors : Error.t list
    }
end

let parse_all_recovering files =
  let implementations, interfaces =
    List.partition_tf files ~f:(fun file -> not (is_interface file.path))
  in
  let interfaces =
    List.map interfaces ~f:(fun file ->
      without_extension file.path, (file, parse_interface_recovering file))
  in
  let interface_of path =
    List.Assoc.find interfaces (without_extension path) ~equal:String.equal
  in
  let parsed =
    List.map implementations ~f:(fun file ->
      let module_, errors = parse_recovering file in
      match interface_of file.path with
      | None | Some (_, Error _) -> module_, errors
      | Some (interface_file, Ok (interface, _)) ->
        ( Option.map module_ ~f:(fun module_ ->
            sealed module_ interface ~path:interface_file.path)
        , errors ))
  in
  let implemented path =
    List.exists implementations ~f:(fun file ->
      String.equal (without_extension file.path) path)
  in
  { Parsed.modules = List.map parsed ~f:fst
  ; orphans =
      List.filter_map interfaces ~f:(fun (path, (file, interface)) ->
        match interface with
        | Ok (interface, None) when not (implemented path) ->
          Some (file, interface)
        | Ok _ | Error _ -> None)
  ; errors =
      List.concat_map parsed ~f:snd
      @ List.filter_map interfaces ~f:(fun (_, (_, interface)) ->
        match interface with
        | Error error | Ok (_, Some error) -> Some error
        | Ok (_, None) -> None)
  }
;;

let no_implementation (file, (_ : Interface.t)) =
  Error.No_implementation file.path
;;
