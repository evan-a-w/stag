open! Import

module Checked = struct
  type t =
    { groups : Driver.Module_group.t list option
    ; checked : Typecheck.Checked.t option
    ; driver : Driver.t option
    ; diagnostics : Diagnostic.t list
    ; warnings : Diagnostic.t list
    ; hit_interface_stub : bool
    }

  let to_result t =
    match t.driver with
    | Some driver -> Ok driver
    | None -> Error t.diagnostics
  ;;

  let with_interfaces t ~files =
    let implementation_failed =
      List.exists t.diagnostics ~f:(fun (d : Diagnostic.t) ->
        Loc.is_none d.loc
        || not (Source_file.is_interface (Loc.file_name d.loc)))
    in
    let corrections, errors =
      match t.groups, t.checked with
      | Some groups, Some checked when not implementation_failed ->
        let paths = Driver.Module_group.interface_paths groups in
        let interfaces =
          List.filter_map files ~f:(fun (file : Source_file.t) ->
            let%map.Option path = Map.find paths file.path in
            file, path)
        in
        Interface_file.corrections ~files:interfaces checked
      | _, _ -> [], []
    in
    let stale = List.concat_map corrections ~f:(fun c -> c.stale) in
    let within (loc : Loc.t) =
      List.exists stale ~f:(fun (block : Loc.t) ->
        Loc.File.equal loc.file block.file
        && loc.start.#offset >= block.start.#offset
        && loc.stop.#offset <= block.stop.#offset)
    in
    if List.is_empty stale && List.is_empty errors
    then t, corrections
    else (
      let diagnostics =
        Diagnostic.sort
          (List.filter t.diagnostics ~f:(fun (d : Diagnostic.t) ->
             not (within d.loc))
           @ List.map stale ~f:Interface_file.stale_diagnostic
           @ errors)
      in
      { t with driver = None; diagnostics }, corrections)
  ;;

  let of_result ~groups ~errors result =
    let driver, checked, type_errors =
      match result with
      | Ok driver -> Some driver, Driver.checked driver, []
      | Error { Typecheck.Failed.errors; partial } -> None, partial, errors
    in
    let diagnostics =
      Diagnostic.sort
        (errors @ List.map type_errors ~f:Diagnostic.of_typecheck_error)
    in
    { groups
    ; checked = Some checked
    ; driver = Option.filter driver ~f:(fun _ -> List.is_empty diagnostics)
    ; diagnostics
    ; warnings =
        Diagnostic.sort
          (List.map
             checked.warnings
             ~f:(Diagnostic.of_typecheck_error ~warning:true))
    ; hit_interface_stub = List.exists type_errors ~f:Interface_stub.is_error
    }
  ;;
end

let parse_group ?library files =
  let parsed = Source_file.parse_all_recovering files in
  let interface, orphans =
    match library with
    | None -> None, parsed.orphans
    | Some (name : Syntax.Name.t) ->
      (match
         List.partition_tf parsed.orphans ~f:(fun (file, _) ->
           match Source_file.module_name file.path with
           | Ok module_name -> String.equal module_name name.txt
           | Error _ -> false)
       with
       | (file, interface) :: _, orphans ->
         Some (Interface.module_type interface ~file:file.path), orphans
       | [], orphans -> None, orphans)
  in
  ( interface
  , List.map parsed.modules ~f:(fun file ->
      Option.map file ~f:(fun file -> Driver.Module_group.File file))
    |> Option.all
  , List.map
      (parsed.errors @ List.map orphans ~f:Source_file.no_implementation)
      ~f:Diagnostic.of_source_file_error )
;;

let parse_files files =
  let (_ : Syntax.Module_type.t option), groups, errors = parse_group files in
  groups, errors
;;

let parse_library ~(name : Syntax.Name.t) files =
  let interface, members, errors = parse_group ~library:name files in
  ( Option.map members ~f:(fun members ->
      [ Driver.Module_group.Group (name, interface, members) ])
  , errors )
;;

let check_sources
  ?interpreter
  ?compile_time_c_calls
  ?record_references
  ?warnings
  ?output
  ~prelude
  ~limits
  (groups, errors)
  =
  match groups with
  | None ->
    { Checked.groups
    ; checked = None
    ; driver = None
    ; diagnostics = Diagnostic.sort errors
    ; warnings = []
    ; hit_interface_stub = false
    }
  | Some modules ->
    Driver.check_modules
      ?interpreter
      ?compile_time_c_calls
      ?record_references
      ?warnings
      ~limits
      ?output
      ?prelude:(Pipeline_config.Loaded_prelude.toplevels prelude)
      modules
    |> Checked.of_result ~groups ~errors
;;

let check
  ?interpreter
  ?compile_time_c_calls
  ?record_references
  ?output
  ?(load_prelude = Pipeline_config.Loaded_prelude.load ?contents:None)
  ({ prelude; limits; warnings } : Pipeline_config.t)
  sources
  =
  let%map.Result prelude = load_prelude prelude in
  ( prelude
  , check_sources
      ?interpreter
      ?compile_time_c_calls
      ?record_references
      ?output
      ~warnings
      ~prelude
      ~limits
      sources )
;;

let check_prelude ?record_references ?warnings ?output ~limits prelude =
  Driver.check_prelude ?record_references ?warnings ~limits ?output prelude
  |> Checked.of_result
       ~groups:
         (Some
            [ Driver.Module_group.Group
                ( Located.create ~loc:Loc.none Prelude_path.root
                , None
                , List.map prelude ~f:(fun toplevel ->
                    Driver.Module_group.File toplevel) )
            ])
       ~errors:[]
;;
