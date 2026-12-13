open! Import

let filter_sig ?sig_name entries =
  match sig_name with
  | None -> entries
  | Some cn -> List.filter entries ~f:(fun e -> Implicit_entry.matches_sig e cn)
;;

let entries_of_compiled_sig ~parent compiled =
  Compiled_sig.implicit_modules compiled
  |> List.map ~f:(Implicit_entry.of_compiled_item ~parent)
;;

let module_implicits ?sig_name fresh (program : Program_env.t) ~viewpoint target
  =
  let target_path = Module_scope.path target in
  Program_env.import_module program target_path;
  let entries =
    match Module_scope.outer_view viewpoint target with
    | Some seal ->
      (match Compiled_sig_elab.seal_compiled ~viewpoint fresh program seal with
       | Some compiled -> entries_of_compiled_sig ~parent:target_path compiled
       | None -> [])
    | None ->
      if Module_scope.is_sealed target
         && not (Module_scope.is_within viewpoint ~outer:target)
      then (
        match Compiled_sig_elab.compile_seal fresh program target with
        | Some { instantiated; _ } ->
          entries_of_compiled_sig ~parent:target_path instantiated
        | None -> [])
      else (
        Program_env.ensure_module_implicits program target;
        Implicit_entry.Store.in_module program.implicit_store target_path)
  in
  filter_sig ?sig_name entries
;;

let lexical_implicits ?sig_name fresh (program : Program_env.t) scope =
  let seen_paths = Module_path.Hash_set.create () in
  let rec walk acc current =
    let path = Module_scope.path current in
    let acc =
      if Hash_set.strict_add seen_paths path |> Hash_set.Ok_or_duplicate.is_ok
      then (
        let entries =
          module_implicits ?sig_name fresh program ~viewpoint:scope current
        in
        if List.is_empty entries then acc else entries :: acc)
      else acc
    in
    match Module_scope.enclosing current with
    | Some enc -> walk acc enc
    | None -> List.rev acc
  in
  walk [] scope
;;

let companion_implicits
  ?sig_name
  fresh
  (program : Program_env.t)
  ~viewpoint
  type_module
  =
  Program_env.import_module program type_module;
  match Module_scope.find_module_at_path viewpoint type_module with
  | Some target -> module_implicits ?sig_name fresh program ~viewpoint target
  | None -> []
;;
