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
    (match
       Module_scope.find_module_at_path
         (Module_scope.resolver_of viewpoint path)
         path
     with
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
       Program_env.demand_emission_dep program ~viewpoint (Instance inst);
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
      ~specialize:(fun program ~viewpoint ~loc ~template args ->
        specialize_toplevel_static program ~viewpoint ~loc ~template args)
      synth

and local_module_of_static
  fresh
  (program : Program_env.t)
  ~viewpoint
  ~rank
  (mod_path : Module_path.t)
  : Local_module.t
  =
  Program_env.import_module program mod_path;
  let viewpoint = Module_scope.resolver_of viewpoint mod_path in
  match Module_scope.find_module_at_path viewpoint mod_path with
  | None -> Local_module.empty ~path:mod_path ()
  | Some mod_scope ->
    (match Implicit_env.find_entry fresh program ~viewpoint mod_path with
     | Some entry when not (List.is_empty entry.type_params) ->
       Local_module.of_static_with_type_params
         fresh
         program
         ~viewpoint
         ~rank
         entry
         mod_scope
     | _ -> Local_module.of_static_module ~viewpoint mod_scope)

and specialize_toplevel_static
  ?(row_keys = [])
  ?bound_row_scheme
  (program : Program_env.t)
  ~viewpoint
  ~loc
  ~(template : Toplevel_binding.t)
  (resolved_args : Implicit_resolve.Resolved.t list)
  : (Toplevel_binding.t, Typecheck_error.t) Result.t
  =
  (* A specialisation replays its generic check's choices, which a failed check
     may not have made: one of a failed toplevel is not made, as the call of it
     fails with it. *)
  let%bind.Result () =
    match template.state with
    | Done { component; _ } ->
      (match Component.failed component with
       | Some reported -> Error (Typecheck_error.already_reported reported)
       | None -> Ok ())
    | Unchecked | In_progress _ -> Ok ()
  in
  let%bind.Result arg_path_and_scopes =
    List.map resolved_args ~f:(fun r ->
      materialize_static_module program ~viewpoint ~loc r)
    |> Result.all
  in
  let arg_paths = List.map arg_path_and_scopes ~f:fst in
  let%bind.Result bound_row_scheme, row_args, row_scopes =
    match bound_row_scheme with
    | None -> Ok (None, [], [])
    | Some (scheme : _ Row_argument.t) ->
      let%map.Result fields_and_scopes =
        List.map scheme.fields ~f:(fun field ->
          let%map.Result path, scope =
            materialize_static_module program ~viewpoint ~loc field.value
          in
          { field with value = path }, scope)
        |> Result.all
      in
      let fields, scopes = List.unzip fields_and_scopes in
      let row_args =
        Row_argument.canonical_fields fields
        |> List.map ~f:(fun f -> f.slot_index, f.label, f.signature, f.value)
      in
      Some { scheme with fields }, row_args, scopes
  in
  let tl_cn = Typed.Toplevel_ident.name template.ident in
  let key : Program_env.Implicit_spec_key.t =
    { template = tl_cn; args = arg_paths; row_keys; row_args }
  in
  let use (tl : Toplevel_binding.t) =
    Program_env.demand_emission_dep
      program
      ~viewpoint
      (Specialization (Typed.Toplevel_ident.name tl.ident));
    Ok tl
  in
  match Hashtbl.find program.implicit_specializations key with
  | Some existing -> use existing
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
            , List.map arg_paths ~f:(fun p ->
                p, Module_scope.resolver_of viewpoint p) )
      in
      let spec_tl =
        Toplevel_binding.create
          ?bound_implicits
          ?bound_row_scheme
          ~specialises:tl_cn
          ~whole_annot:template.whole_annot
          ~of_module_code:template.of_module_code
          ~ident
          ~module_:
            (Module_scope.with_viewer_of ~viewer:viewpoint template.module_
             |> Module_scope.with_argument_view
                  { seen_from = viewpoint
                  ; args =
                      arg_paths @ List.map row_args ~f:(fun (_, _, _, p) -> p)
                  })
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
      List.iter
        (List.map arg_path_and_scopes ~f:snd @ row_scopes)
        ~f:(fun arg_scope ->
          Option.iter
            (Module_scope.enclosing_implicit_instance arg_scope)
            ~f:(fun inst ->
              Program_env.add_emission_dep
                program
                ~owner:spec_cn
                (Instance inst)));
      use spec_tl)
;;

(* Enumerate syntax once, independently of bidirectional checking, retries and
   settlement order. Physical identity is local to this index only. *)
let index_tree ~parent visit root =
  let sites = Loc.Table.create () in
  let next = ref 0 in
  let visitor =
    Traverse.Visitor.default ~into_expansions:true ~enter:(fun () _ -> ())
  in
  let visitor =
    { visitor with
      expr =
        (fun self () child expr ->
          (* Index the rebuilt tree: even shared syntax has one node per
             occurrence in the tree that will actually be checked. *)
          let expr = visitor.expr self () child expr in
          Hashtbl.add_multi sites ~key:expr.loc ~data:(expr, !next :: parent);
          Int.incr next;
          expr)
    }
  in
  let root = visit visitor root in
  ( root
  , fun (expr : Syntax.Expr.t) ->
      let%bind.Option nodes = Hashtbl.find sites expr.loc in
      List.Assoc.find nodes expr ~equal:phys_equal )
;;

let index_sites ?(parent = []) root =
  index_tree ~parent (fun visitor -> Traverse.Root.expr visitor ()) root
;;

let index_module_sites ~parent body =
  index_tree
    ~parent
    (fun visitor items -> List.map items ~f:(Traverse.Root.toplevel visitor ()))
    body
;;

let replay_functor_body_implicit
  ?(specialized = false)
  (ctx : Implicit_resolve.Context.t)
  (ob : Implicit_resolve.Obligation.t)
  evidence
  =
  match evidence with
  | None ->
    Error
      (Typecheck_error.create
         ~loc:ob.loc
         (Implicit_arg_mismatch
            { param = ob.param_name
            ; arg = "functor body implicit"
            ; reason = "missing or inconsistent replay evidence"
            }))
  | Some proof when specialized ->
    Implicit_resolve.replay_specialized ctx ob proof
  | Some proof ->
    (match Implicit_resolve.replay ctx ob proof with
     | Some r -> Ok r
     | None ->
       Error
         (Typecheck_error.create
            ~loc:ob.loc
            (Implicit_arg_mismatch
               { param = ob.param_name
               ; arg = "functor body implicit"
               ; reason =
                   "recorded resolution does not match the instance obligation"
               })))
;;

let at_site (scope : Scope.t) ~loc ~slot ~search ~replay =
  match scope.functor_body_sites, scope.implicit_choices with
  | None, _ -> Result.map (search ()) ~f:fst
  | Some _, Some { template; replay = replaying } ->
    let key =
      Option.map scope.functor_body_site ~f:(fun site ->
        { Program_env.Implicit_body_key.template; loc; site; slot })
    in
    if replaying
    then (
      match
        Option.bind key ~f:(Program_env.find_implicit_body_choice scope.program)
      with
      | Some (Ok decision) -> replay ~specialized:true (Some decision)
      | Some (Error reported) ->
        Error (Typecheck_error.already_reported reported)
      | None ->
        (* The generic check made every choice its specialisations make. *)
        Error
          (Typecheck_error.create
             ~loc
             (Internal_error
                (Error.create_s
                   [%message
                     "a specialisation's implicit argument its generic check \
                      did not choose"
                       (template : Canonical_name.t)
                       (key : Program_env.Implicit_body_key.t option)]))))
    else (
      match key with
      | None -> Result.map (search ()) ~f:fst
      | Some key ->
        let result =
          Result.map_error (search ()) ~f:(fun err -> Scope.report scope err)
        in
        Program_env.record_implicit_body_choice
          scope.program
          key
          (Result.map result ~f:snd);
        Result.map_error
          (Result.map result ~f:fst)
          ~f:Typecheck_error.already_reported)
  | Some _, None ->
    let key =
      Option.map scope.functor_body_site ~f:(fun site ->
        { Program_env.Functor_body_implicit_key.body_module =
            Module_scope.body_relative_module scope.module_
        ; binding_name = scope.functor_body_binding
        ; loc
        ; site
        ; slot
        })
    in
    if Module_scope.in_instance scope.module_
    then (
      let decision =
        Option.bind
          key
          ~f:(Program_env.find_functor_body_implicit scope.program)
      in
      if scope.in_functor_specialization
      then (
        match decision with
        | Some d -> replay ~specialized:true (Some d)
        | None -> Result.map (search ()) ~f:fst)
      else replay ~specialized:false decision)
    else (
      let%map.Result value, decision = search () in
      Option.iter key ~f:(fun key ->
        Program_env.record_functor_body_implicit scope.program key decision);
      value)
;;

let resolve_at_site ?entry scope ~slot ~loc ctx ob =
  at_site
    scope
    ~slot
    ~loc
    ~search:(fun () ->
      let%map.Result value, proof =
        match entry with
        | None -> Implicit_resolve.resolve_with_evidence ctx ob
        | Some entry ->
          Implicit_resolve.resolve_explicit_implicit_entry ctx ~entry ob
      in
      List.iter scope.chosen_into ~f:(fun chosen ->
        Frame_members.add_chosen chosen value);
      value, Implicit_evidence.Decision.Selected proof)
    ~replay:(fun ~specialized decision ->
      let proof =
        match decision with
        | Some (Selected proof) -> Some proof
        | Some (Introduce _) | None -> None
      in
      replay_functor_body_implicit ~specialized ctx ob proof)
;;

module Frame_members_at = struct
  type t =
    | Unrecorded
    | Replayed of Frame_members.t
    | Decided_at of Program_env.Body_site.t
end

let frame_members_at (scope : Scope.t) ~loc : Frame_members_at.t =
  match scope.functor_body_sites, scope.functor_body_site with
  | None, _ | Some _, None -> Unrecorded
  | Some _, Some _ when List.is_empty scope.instance_params -> Unrecorded
  | Some _, Some site ->
    let key, replaying =
      match scope.implicit_choices with
      | Some { template; replay } ->
        ( Program_env.Body_site.Template
            { template; loc; site; slot = Frame_members }
        , replay )
      | None ->
        ( Functor_body
            { body_module = Module_scope.body_relative_module scope.module_
            ; binding_name = scope.functor_body_binding
            ; loc
            ; site
            ; slot = Frame_members
            }
        , Module_scope.in_instance scope.module_ )
    in
    if not replaying
    then Decided_at key
    else (
      match Program_env.find_frame_members scope.program key with
      | Some members -> Replayed members
      | None -> Unrecorded)
;;

let should_introduce scope ctx (ob : Implicit_resolve.Obligation.t) ~sig_name =
  let probe () =
    at_site
      scope
      ~slot:Conditional_binding
      ~loc:ob.loc
      ~search:(fun () ->
        match Implicit_resolve.resolve_with_evidence ctx ob with
        | Ok (_, proof) -> Ok (false, Implicit_evidence.Decision.Selected proof)
        | Error { kind = No_implicit_found _; _ } ->
          Ok (true, Introduce sig_name)
        | Error err -> Error err)
      ~replay:(fun ~specialized decision ->
        match decision with
        | Some (Introduce cn)
          when Canonical_name.equal
                 (Canonical_name.create
                    (Module_scope.resubstitute_path scope.module_ cn.module_)
                    cn.name)
                 sig_name -> Ok true
        | _ ->
          let proof =
            match decision with
            | Some (Selected proof) -> Some proof
            | _ -> None
          in
          Result.map
            (replay_functor_body_implicit ~specialized ctx ob proof)
            ~f:(fun _ -> false))
  in
  match Unify.atomically (fun () -> Error (probe ())) with
  | Ok _ -> assert false
  | Error result -> result
;;
