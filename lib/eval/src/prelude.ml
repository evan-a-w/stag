open! Import

let path = "<prelude>"
let core_dir = "<core>"

module Sources = struct
  type t =
    { prelude : Source_file.t
    ; core : Source_file.t list
    ; interfaces : Source_file.t list
    }

  let embedded =
    let interfaces, core =
      List.map Stag_core_source.files ~f:(fun (name, contents) ->
        { Source_file.path = Filename.concat core_dir name; contents })
      |> List.partition_tf ~f:(fun (file : Source_file.t) ->
        Source_file.is_interface file.path)
    in
    { prelude =
        (match Stag_prelude_source.files with
         | [ (_, contents) ] -> { path; contents }
         | files ->
           raise_s
             [%message
               "Expected one prelude file"
                 ~files:(List.map files ~f:fst : string list)])
    ; core
    ; interfaces
    }
  ;;

  let files t = (t.prelude :: t.core) @ t.interfaces
end

let parse
  ({ prelude = prelude_file; core = core_files; interfaces } : Sources.t)
  =
  let%bind.Result prelude =
    Parser.program ~file:prelude_file.path prelude_file.contents
    |> Result.map_error ~f:(fun error -> Source_file.Error.Parse error)
  in
  let module_name (file : Source_file.t) =
    Source_file.module_name file.path |> Result.ok
  in
  let%bind.Result interfaces =
    List.map interfaces ~f:(fun file ->
      let%map.Result interface = Source_file.parse_interface file in
      file, interface)
    |> Result.all
  in
  let%bind.Result () =
    match
      List.find interfaces ~f:(fun (interface, _) ->
        not
          (List.exists core_files ~f:(fun file ->
             [%equal: string option] (module_name file) (module_name interface))))
    with
    | Some orphan -> Error (Source_file.no_implementation orphan)
    | None -> Ok ()
  in
  let%map.Result core =
    List.map core_files ~f:(fun file ->
      let%map.Result toplevel = Source_file.parse file in
      match
        List.find interfaces ~f:(fun (interface, _) ->
          [%equal: string option] (module_name file) (module_name interface))
      with
      | Some (interface_file, interface) ->
        Source_file.sealed toplevel interface ~path:interface_file.path
      | None -> toplevel)
    |> Result.all
  in
  let loc =
    Loc.start_of_file
      (Loc.File.of_string
         (match core_files with
          | first :: _ -> first.path
          | [] -> prelude_file.path))
  in
  prelude
  @ [ Located.create
        ~loc
        (Syntax.Toplevel.Module (Located.create ~loc "Core", core))
    ]
;;

let source file =
  List.find_map (Sources.files Sources.embedded) ~f:(fun { path; contents } ->
    Option.some_if (String.equal file path) contents)
;;

let toplevels =
  lazy
    (match parse Sources.embedded with
     | Ok toplevels -> toplevels
     | Error error ->
       raise_s
         [%message "Prelude failed to parse" (error : Source_file.Error.t)])
;;
