open! Import

let max_specialize_depth = 64

let rec materialize_static_module
  (program : Program_env.t)
  ~viewpoint
  ~loc
  (resolved : Implicit_resolve.Resolved.t)
  : (Module_path.t * Module_scope.t, Typecheck_error.t) Result.t
  =
  match resolved with
  | Static path ->
    Program_env.import_module program path;
    (match Module_scope.find_module_at_path viewpoint path with
     | Some m -> Ok (Module_scope.path m, m)
     | None ->
       Error
         (Typecheck_error.create
            ~loc
            (Unbound_module (Syntax.Decl_path.Resolved_module path))))
  | Apply_implicit { functor_path; args } ->
    Program_env.import_module program functor_path;
    let%bind.Result arg_mods =
      List.map args ~f:(fun arg ->
        let%map.Result _, m =
          materialize_static_module program ~viewpoint ~loc arg
        in
        m)
      |> Result.all
    in
    (match Module_scope.find_module_at_path viewpoint functor_path with
     | None ->
       Error
         (Typecheck_error.create
            ~loc
            (Unbound_module (Syntax.Decl_path.Resolved_module functor_path)))
     | Some functor_scope ->
       let inst =
         Module_scope.instantiate_implicit
           ~within:viewpoint
           ~loc
           functor_scope
           arg_mods
       in
       Ok (Module_scope.path inst, inst))
  | Local { name; _ } ->
    raise_s
      [%message
        "Implicit_specialize.materialize_static_module: unexpected Local module"
          (name : string)]
  | Synthesized synth ->
    Implicit_synth.materialize_static
      program
      ~viewpoint
      ~loc
      ~materialize_sub:(materialize_static_module program ~viewpoint ~loc)
      synth
;;

let find_implicit_entry_for_path
  (program : Program_env.t)
  ~viewpoint
  (path : Module_path.t)
  =
  match Implicit_entry.Store.find program.implicit_store path with
  | Some _ as found -> found
  | None ->
    (match Module_path.split_last path with
     | Some (parent, _) ->
       Option.iter
         (Module_scope.find_module_at_path viewpoint parent)
         ~f:(Program_env.ensure_module_implicits program);
       Implicit_entry.Store.find program.implicit_store path
     | None -> None)
;;

let local_module_of_static
  fresh
  (program : Program_env.t)
  ~viewpoint
  ~rank
  (mod_path : Module_path.t)
  : Local_module.t
  =
  Program_env.import_module program mod_path;
  match Module_scope.find_module_at_path viewpoint mod_path with
  | None -> Local_module.empty ~path:mod_path ()
  | Some mod_scope ->
    (match find_implicit_entry_for_path program ~viewpoint mod_path with
     | Some entry when not (List.is_empty entry.type_params) ->
       Local_module.of_static_with_type_params
         fresh
         program
         ~viewpoint
         ~rank
         entry
         mod_scope
     | _ -> Local_module.of_static_module ~viewpoint mod_scope)
;;

let specialize_toplevel_static
  ?(row_keys = [])
  ?bound_row_scheme
  (program : Program_env.t)
  ~viewpoint
  ~loc
  ~(template : Toplevel_binding.t)
  (resolved_args : Implicit_resolve.Resolved.t list)
  : (Toplevel_binding.t, Typecheck_error.t) Result.t
  =
  let%bind.Result arg_path_and_scopes =
    List.map resolved_args ~f:(fun r ->
      materialize_static_module program ~viewpoint ~loc r)
    |> Result.all
  in
  let arg_paths = List.map arg_path_and_scopes ~f:fst in
  let tl_cn = Typed.Toplevel_ident.name template.ident in
  let key : Program_env.Implicit_spec_key.t =
    { template = tl_cn; args = arg_paths; row_keys }
  in
  match Hashtbl.find program.implicit_specializations key with
  | Some existing -> Ok existing
  | None ->
    if program.specialize_depth >= max_specialize_depth
    then
      Error
        (Typecheck_error.create
           ~loc
           (Implicit_specialize_depth_exceeded
              { name = tl_cn; limit = max_specialize_depth }))
    else (
      let spec_mod =
        if List.is_empty row_keys
        then
          Module_path.child tl_cn.module_ (Apply (Name tl_cn.name, arg_paths))
        else (
          let row_id = Program_env.fresh_synth_id program in
          let seg_name = sprintf "%s$row%d" tl_cn.name row_id in
          if List.is_empty arg_paths
          then Module_path.child tl_cn.module_ (Name seg_name)
          else
            Module_path.child tl_cn.module_ (Apply (Name seg_name, arg_paths)))
      in
      let spec_cn = Canonical_name.create spec_mod tl_cn.name in
      let ident = Program_env.fresh_toplevel_ident program spec_cn in
      let bound_implicits =
        if List.is_empty template.implicit_params
        then None
        else
          Some
            ( template.implicit_params
            , List.map arg_paths ~f:(fun p -> p, viewpoint) )
      in
      let spec_tl =
        Toplevel_binding.create
          ?bound_implicits
          ?bound_row_scheme
          ~whole_annot:template.whole_annot
          ~ident
          ~module_:
            (Module_scope.with_viewer_of ~viewer:viewpoint template.module_)
          ~kind:template.kind
          ~annot:template.annot
          ~mode:template.mode
          ~declared:false
          ~loc:template.loc
          ~name_loc:template.name_loc
          ~expr:template.expr
          ~export:None
          ~generated:template.generated
          ()
      in
      Program_env.add_implicit_specialization program key spec_tl;
      Ok spec_tl)
;;

let rec replay_functor_body_implicit
  ~viewpoint
  ~find_local
  (v : Program_env.Functor_body_implicit_val.resolved)
  : Implicit_resolve.Resolved.t option
  =
  match v with
  | Static path ->
    Some
      (Implicit_resolve.Resolved.Static
         (Module_scope.resubstitute_path viewpoint path))
  | Apply_implicit { functor_path; args } ->
    let%map.Option args =
      List.map args ~f:(replay_functor_body_implicit ~viewpoint ~find_local)
      |> Option.all
    in
    Implicit_resolve.Resolved.Apply_implicit
      { functor_path = Module_scope.resubstitute_path viewpoint functor_path
      ; args
      }
  | Local_name name ->
    let%bind.Option (l : Implicit_resolve.Local_implicit.t) = find_local name in
    (match l.source with
     | Param { lm; _ } | Local_struct { lm; _ } ->
       Some
         (Implicit_resolve.Resolved.Local { name = l.name; lm; sig_ = l.sig_ })
     | Static_alias { path; _ } -> Some (Implicit_resolve.Resolved.Static path))
;;
