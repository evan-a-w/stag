open! Import

(* Reports the errors of the signature [mty] of [name], declared in [module_]. *)
let check_signature
  ?(is_module = false)
  fresh
  (program : Program_env.t)
  module_
  ~(name : Syntax.Name.t)
  (mty : Syntax.Module_type.t)
  =
  let self_path =
    Module_path.child (Module_scope.path module_) (Name name.txt)
  in
  let (_ : Program_env.Compiled_seal.t), module_types =
    Program_env.collecting_module_types program ~f:(fun () ->
      Compiled_sig_elab.compile_seal_mty
        ~is_module
        ~report:(fun error ->
          Program_env.report program (Module_scope.within module_ error))
        fresh
        program
        ~scope:module_
        ~path:self_path
        mty)
  in
  Program_env.record_seal_module_types program self_path module_types
;;

(* Declares the types and toplevels of declarations as they are added. *)
let declare
  ?(seal = fun _ ~match_:_ ~check -> check ())
  ?(alias = fun _ ~check:_ -> ())
  ?(defer_module_types = false)
  fresh
  (program : Program_env.t)
  ~in_prelude
  module_
  (toplevel : Syntax.Toplevel.t)
  ~generated_by
  =
  let toplevel, attrs = Syntax.Toplevel.unattributed toplevel in
  (* An instance the program made of a prelude functor is of the prelude too. *)
  let in_prelude =
    in_prelude
    || Module_path.Root.equal (Module_scope.path module_).root Prelude
  in
  let generated =
    Option.map generated_by ~f:(fun splice -> Generated.create splice toplevel)
  in
  let wrap_error error =
    Module_scope.within
      module_
      (match generated with
       | None -> error
       | Some generated -> Generated.wrap_error generated error)
  in
  let sealed (name : Syntax.Name.t) mty =
    seal
      (Seal_check.submodule (Module_scope.path module_) name.txt)
      ~match_:(Some (module_, name.txt))
      ~check:(fun () ->
        check_signature ~is_module:true fresh program module_ ~name mty)
  in
  let export_attrs =
    List.filter_map attrs ~f:(fun (attr : Syntax.Attribute.t) ->
      if String.equal attr.name.txt "export"
      then Option.map attr.payload ~f:(fun payload -> attr.name.loc, payload)
      else None)
  in
  let export =
    match export_attrs, toplevel.txt with
    | [], _ -> None
    | (attr_loc, sym) :: _, _
      when Module_scope.in_functor_body module_
           || Module_scope.in_instance module_ ->
      if not (Module_scope.in_instance module_)
      then
        ignore
          (Program_env.report
             program
             (wrap_error
                (Typecheck_error.create
                   ~loc:attr_loc
                   (Invalid_export
                      { symbol = sym.txt
                      ; reason = "cannot export a binding from inside a functor"
                      })))
           : Error_sink.Reported.t);
      None
    | (_, sym) :: rest, (Let (_, _ :: _, _, _) | Let_nonrec (_, _ :: _, _, _))
      ->
      List.iter rest ~f:(fun (attr_loc, extra) ->
        ignore
          (Program_env.report
             program
             (wrap_error
                (Typecheck_error.create
                   ~loc:attr_loc
                   (Invalid_export
                      { symbol = extra.txt
                      ; reason =
                          "a binding can have at most one [@@export] attribute"
                      })))
           : Error_sink.Reported.t));
      (match Hashtbl.find program.exports sym.txt with
       | Some first_loc ->
         ignore
           (Program_env.report
              program
              (wrap_error
                 (Typecheck_error.create
                    ~loc:sym.loc
                    (Duplicate_export { symbol = sym.txt; first_loc })))
            : Error_sink.Reported.t);
         None
       | None ->
         (match Hashtbl.find program.externals sym.txt with
          | Some other_loc ->
            ignore
              (Program_env.report
                 program
                 (wrap_error
                    (Typecheck_error.create
                       ~loc:sym.loc
                       (Export_external_collision
                          { symbol = sym.txt; other_loc })))
               : Error_sink.Reported.t);
            None
          | None ->
            Hashtbl.set program.exports ~key:sym.txt ~data:sym.loc;
            Some sym))
    | (attr_loc, sym) :: _, _ ->
      ignore
        (Program_env.report
           program
           (wrap_error
              (Typecheck_error.create
                 ~loc:attr_loc
                 (Invalid_export
                    { symbol = sym.txt
                    ; reason =
                        "only toplevel function bindings (`let f x = ...`) can \
                         be exported"
                    })))
         : Error_sink.Reported.t);
      None
  in
  let add_toplevel
    ?(nonrec_ = false)
    ?(export = None)
    (kind : Toplevel_binding.Kind.t)
    (name : Syntax.Name.t)
    annot
    expr
    =
    let scope =
      if nonrec_ then Module_scope.without module_ Value name.txt else module_
    in
    let name = Module_scope.canonical_name module_ name.txt in
    let decl_loc = toplevel.loc in
    let toplevel =
      lazy
        (let ident = Program_env.fresh_toplevel_ident program name in
         if in_prelude then Typed.Toplevel_ident.mark_prelude_toplevel ident;
         (match kind with
          | Mut ->
            Hash_set.add
              program.mutable_idents
              (Typed.Toplevel_ident.to_ident ident)
          | Value | Function _ | External _ -> ());
         Toplevel_binding.create
           ~ident
           ~module_:scope
           ~kind
           ~annot:annot.Syntax.Annot.ty
           ~mode:annot.mode
           ~declared:false
           ~loc:decl_loc
           ~expr
           ~export
           ~generated)
    in
    if not in_prelude then ignore (force toplevel : Toplevel_binding.t);
    Hashtbl.add_exn program.toplevels ~key:name ~data:toplevel
  in
  match toplevel.txt, generated_by with
  | Type decl, Some splice when Module_scope.Splice.defines_type splice ->
    Type_env.set_definition
      program.type_env
      (Module_scope.canonical_name module_ decl.name.txt)
      decl.kind
      ~loc:(Module_scope.Splice.loc splice)
      ~wrap_error:(fun error ->
        match generated with
        | None -> error
        | Some generated -> Generated.wrap_error generated error)
  | Type decl, _ ->
    Type_env.declare
      program.type_env
      module_
      decl
      ~lazily:in_prelude
      ~wrap_error
  | Exception (name, args), _ ->
    Type_env.declare_exception
      program.type_env
      module_
      name
      args
      ~malformed:false
      ~wrap_error
  | Malformed_exception (name, args), _ ->
    Type_env.declare_exception
      program.type_env
      module_
      name
      args
      ~malformed:true
      ~wrap_error
  | Let (name, args, annot, expr), _ | Let_nonrec (name, args, annot, expr), _
    ->
    let kind : Toplevel_binding.Kind.t =
      match Nonempty_list.of_list args with
      | None -> Value
      | Some args -> Function args
    in
    let nonrec_ =
      match toplevel.txt with
      | Let_nonrec _ -> true
      | _ -> false
    in
    add_toplevel ~nonrec_ ~export kind name annot expr
  | Let_mut (name, annot, expr), _ -> add_toplevel Mut name annot expr
  | Module_alias (name, mty, _), _ ->
    let check = Seal_check.submodule (Module_scope.path module_) name.txt in
    alias check ~check:(fun () ->
      match Module_scope.resolve_alias module_ name.txt with
      | Error error ->
        ignore (Program_env.report program error : Error_sink.Reported.t)
      | Ok _ -> ());
    Option.iter mty ~f:(fun mty -> sealed name mty)
  | Sealed_module (name, mty, _), _ ->
    if not (Module_scope.is_param module_ name.txt) then sealed name mty
  | Module_apply { name; mty = Some mty; _ }, _ -> sealed name mty
  | Functor { name; params; result; body = _ }, _ ->
    let functor_path =
      Module_path.child (Module_scope.path module_) (Name name.txt)
    in
    seal
      (Seal_check.submodule (Module_scope.path module_) name.txt)
      ~match_:(Option.some_if (Option.is_some result) (module_, name.txt))
      ~check:(fun () ->
        let (), used =
          Program_env.collecting_module_types program ~f:(fun () ->
            Compiled_sig_elab.compile_functor_seals
              ~report:(fun error ->
                Program_env.report program (Module_scope.within module_ error))
              fresh
              program
              ~scope:module_
              ~functor_path
              ~params
              ~result)
        in
        Program_env.record_seal_module_types program functor_path used;
        List.iter params ~f:(fun (param, _) ->
          Program_env.record_seal_module_types
            program
            (Module_path.child functor_path (Name param.txt))
            used))
  | Module_type (name, mty), _ ->
    if defer_module_types
    then (
      let canon_name =
        Canonical_name.create (Module_scope.path module_) name.txt
      in
      seal (Seal_check.Module_type canon_name) ~match_:None ~check:(fun () ->
        ignore
          (Compiled_sig_elab.compile_named
             fresh
             program
             ~name:canon_name
             ~scope:(Module_scope.module_type_scope module_ name.txt)
             mty
           : Compiled_sig.t)))
  | External { name; ty; symbol }, _ ->
    (match Hashtbl.find program.exports symbol.txt with
     | Some other_loc ->
       ignore
         (Program_env.report
            program
            (wrap_error
               (Typecheck_error.create
                  ~loc:symbol.loc
                  (Export_external_collision { symbol = symbol.txt; other_loc })))
          : Error_sink.Reported.t)
     | None -> ());
    if not (Hashtbl.mem program.externals symbol.txt)
    then Hashtbl.set program.externals ~key:symbol.txt ~data:symbol.loc;
    let at_compile_time =
      Compile_time_c_calls.policy
        program.compile_time_c_calls
        ~external_:(Module_scope.canonical_name module_ name.txt)
    in
    add_toplevel
      (External { ty; symbol; at_compile_time })
      name
      Syntax.Annot.none
      (Located.create ~loc:toplevel.loc (Syntax.Expr.Lit Unit))
  | ( ( Module _ | Module_splice _
      | Module_apply { mty = None; _ }
      | Include _ | Expect_test _ | Bench _ | Attributed _ | Attribute _ )
    , _ ) -> ()
;;
