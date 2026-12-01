open! Import

let files (target : Project.Target.t) = Pipeline.parse_files target.files

let wrapped (library : Project.Target.t) =
  let files, errors = files library in
  ( Option.map files ~f:(fun files ->
      [ Driver.Module_group.Group
          ( Located.create
              ~loc:library.stanza.name.loc
              (Stanza.module_name library.stanza)
          , files )
      ])
  , errors )
;;

let parse_recovering project (target : Project.Target.t) =
  let own =
    match target.stanza.kind with
    | Library -> wrapped target
    | Executable | Test -> files target
  in
  let parsed = List.map (Project.closure project target) ~f:wrapped @ [ own ] in
  ( List.map parsed ~f:fst |> Option.all |> Option.map ~f:List.concat
  , List.concat_map parsed ~f:snd )
;;

let c_calls_libraries project (target : Project.Target.t) =
  let modules (target : Project.Target.t) =
    match target.stanza.kind with
    | Library -> [ Stanza.module_name target.stanza ]
    | Executable | Test ->
      List.filter_map target.files ~f:(fun file ->
        Source_file.module_name file.path |> Result.ok)
  in
  Project.closure project target @ [ target ]
  |> List.concat_map ~f:(fun (target : Project.Target.t) ->
    let library =
      { Compile_time_c_calls.Library.name = target.stanza.name.txt
      ; allowed = target.stanza.compile_time_c_calls
      }
    in
    List.map (modules target) ~f:(fun module_ -> module_, library))
;;

let compile_time_c_calls project target =
  c_calls_libraries project target
  |> String.Map.of_alist_reduce ~f:(fun first _ -> first)
  |> Compile_time_c_calls.of_libraries
;;

let parse project target =
  match parse_recovering project target with
  | Some groups, [] -> Ok groups
  | _, errors -> Error errors
;;

let paths project target =
  List.concat_map
    (Project.closure project target @ [ target ])
    ~f:(fun (target : Project.Target.t) ->
      List.map target.files ~f:(fun source ->
        Project.root project ^/ source.path))
;;

let prelude_choice project target =
  Pipeline_config.Prelude_choice.of_paths (paths project target)
;;

let check ?load_prelude ?record_references ?output ~limits project target =
  Pipeline.check
    ~compile_time_c_calls:(compile_time_c_calls project target)
    ?load_prelude
    ?record_references
    ?output
    { prelude = prelude_choice project target
    ; limits
    ; warnings = Warning.Settings.default
    }
    (parse_recovering project target)
;;

let program_source project (target : Project.Target.t) =
  if not target.stanza.runtime_codegen
  then None
  else
    Some
      (let module Source = Stag_jit.Program_source in
      let files (target : Project.Target.t) =
        List.map target.files ~f:(fun file ->
          Source.Module.File (Source.File.of_source_file file))
      in
      let modules =
        List.map (Project.closure project target) ~f:(fun library ->
          Source.Module.Group (Stanza.module_name library.stanza, files library))
        @
        match target.stanza.kind with
        | Library ->
          [ Source.Module.Group (Stanza.module_name target.stanza, files target)
          ]
        | Executable | Test -> files target
      in
      let%map.Or_error prelude =
        match prelude_choice project target with
        | Embedded -> Ok None
        | Checkout checkout ->
          Stdlib_checkout.sources checkout
          |> Result.map ~f:Option.some
          |> Result.map_error ~f:(fun diagnostic ->
            Error.of_string
              (Diagnostic.to_string_hum ~contents:(Fn.const None) diagnostic))
      in
      Source.of_modules
        ?prelude
        ~compile_time_c_calls:
          (List.map
             (c_calls_libraries project target)
             ~f:(fun (module_, { name; allowed }) ->
               { Source.C_calls_library.module_; library = name; allowed }))
        modules)
;;
