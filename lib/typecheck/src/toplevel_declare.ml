open! Import

(* Reports the errors of the signature of the sealed module [name] of [module_]. *)
let check_signature
  fresh
  (program : Program_env.t)
  module_
  ~(name : Syntax.Name.t)
  =
  Option.iter
    (Compiled_sig_elab.report_seal_errors
       fresh
       program
       (Module_scope.enter module_ name.txt)
       ~report:(fun error ->
         Program_env.report program (Module_scope.within module_ error)))
    ~f:(fun (seal : Program_env.Compiled_seal.t) ->
      Program_env.record_seal_module_types
        program
        (Module_path.child (Module_scope.path module_) (Name name.txt))
        seal.module_types)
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
  let sealed (name : Syntax.Name.t) =
    seal
      (Seal_check.submodule (Module_scope.path module_) name.txt)
      ~match_:(Some (module_, name.txt))
      ~check:(fun () -> check_signature fresh program module_ ~name)
  in
  List.iter attrs ~f:(fun (attr : Syntax.Attribute.t) ->
    match attr.name.txt, toplevel.txt with
    | "implicit.fallback", Implicit_module _ -> ()
    | "implicit.fallback", _ ->
      ignore
        (Program_env.report
           program
           (wrap_error
              (Typecheck_error.create
                 ~loc:attr.name.loc
                 (Invalid_constraint
                    "`[@@implicit.fallback]` requires an implicit module")))
         : Error_sink.Reported.t)
    | _ -> ());
  let js_attrs =
    List.filter_map attrs ~f:(fun (attr : Syntax.Attribute.t) ->
      if String.equal attr.name.txt "js" then Some attr.name.loc else None)
  in
  let is_js =
    match js_attrs, toplevel.txt with
    | [], _ -> false
    | _ :: _, External _ -> true
    | attr_loc :: _, _ ->
      ignore
        (Program_env.report
           program
           (wrap_error
              (Typecheck_error.create ~loc:attr_loc Invalid_js_attribute))
         : Error_sink.Reported.t);
      false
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
    | ( (_, sym) :: rest
      , (Let (_, _, _ :: _, _, _) | Let_nonrec (_, _, _ :: _, _, _)) ) ->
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
    ?(implicit_params = [])
    ?(whole_annot = false)
    ?(export = None)
    (kind : Toplevel_binding.Kind.t)
    (name : Syntax.Name.t)
    annot
    expr
    =
    let scope =
      if nonrec_ then Module_scope.without module_ Value name.txt else module_
    in
    let name_loc = name.loc in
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
           ~implicit_params
           ~declared_value:true
           ~whole_annot
           ~ident
           ~module_:scope
           ~kind
           ~annot:annot.Syntax.Annot.ty
           ~mode:annot.mode
           ~declared:false
           ~loc:decl_loc
           ~name_loc
           ~expr
           ~export
           ~generated
           ())
    in
    if not in_prelude then ignore (force toplevel : Toplevel_binding.t);
    Program_env.add_module_value program (Module_scope.path module_) toplevel;
    Hashtbl.add_exn program.toplevels ~key:name ~data:toplevel
  in
  (match toplevel.txt, generated_by with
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
   | Let (name, implicit_params, args, annot, expr), _
   | Let_nonrec (name, implicit_params, args, annot, expr), _ ->
     let implicit_params, args, expr, whole_annot =
       match implicit_params, args, expr.txt with
       | [], [], Fun ((_ :: _ as iparams), fargs, body) ->
         iparams, fargs, body, true
       | _ -> implicit_params, args, expr, false
     in
     let export =
       match export, implicit_params with
       | Some sym, _ :: _ ->
         ignore
           (Program_env.report
              program
              (wrap_error
                 (Typecheck_error.create
                    ~loc:sym.loc
                    (Invalid_export
                       { symbol = sym.txt
                       ; reason =
                           "functions with implicit module parameters cannot \
                            be exported"
                       })))
            : Error_sink.Reported.t);
         None
       | _ -> export
     in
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
     add_toplevel
       ~nonrec_
       ~implicit_params
       ~whole_annot
       ~export
       kind
       name
       annot
       expr
   | Let_mut (name, annot, expr), _ -> add_toplevel Mut name annot expr
   | External { name; ty; symbol }, _ ->
     let abi : Toplevel_binding.External.Abi.t =
       if is_js
       then Js
       else (
         (match Hashtbl.find program.exports symbol.txt with
          | Some other_loc ->
            ignore
              (Program_env.report
                 program
                 (wrap_error
                    (Typecheck_error.create
                       ~loc:symbol.loc
                       (Export_external_collision
                          { symbol = symbol.txt; other_loc })))
               : Error_sink.Reported.t)
          | None -> ());
         if not (Hashtbl.mem program.externals symbol.txt)
         then Hashtbl.set program.externals ~key:symbol.txt ~data:symbol.loc;
         let at_compile_time =
           Compile_time_c_calls.policy
             program.compile_time_c_calls
             ~external_:(Module_scope.canonical_name module_ name.txt)
         in
         C { at_compile_time })
     in
     add_toplevel
       (External { ty; symbol; abi })
       name
       Syntax.Annot.none
       (Located.create ~loc:toplevel.loc (Syntax.Expr.Lit Unit))
   | Implicit_module { name; type_params = _ :: _; _ }, _ ->
     let sub = Module_scope.enter module_ name.txt in
     ignore
       (Compiled_sig_elab.ensure_implicit_type_params program sub
        : Type_env.Implicit_param.t list)
   | ( ( Module _
       | Module_splice _
       | Module_alias _
       | Sealed_module _
       | Module_apply _
       | Implicit_module { type_params = []; _ }
       | Functor _
       | Module_type _
       | Include _
       | Expect_test _
       | Bench _
       | Attributed _
       | Attribute _
       | Apply _
       | Include_apply _
       | Default_apply _
       | Apply_rest _ )
     , _ ) -> ());
  fun () ->
    match toplevel.txt with
    | Module_alias (name, mty, _) ->
      let check = Seal_check.submodule (Module_scope.path module_) name.txt in
      alias check ~check:(fun () ->
        match Module_scope.resolve_alias module_ name.txt with
        | Error error ->
          ignore (Program_env.report program error : Error_sink.Reported.t)
        | Ok _ -> ());
      if Option.is_some mty then sealed name
    | Sealed_module (name, _, _) ->
      if not (Module_scope.is_param module_ name.txt) then sealed name
    | Module_apply { name; mty = Some _; _ } -> sealed name
    | Functor { name; params; result; body = _ } ->
      let functor_path =
        Module_path.child (Module_scope.path module_) (Name name.txt)
      in
      seal
        (Seal_check.submodule (Module_scope.path module_) name.txt)
        ~match_:(Option.some_if (Option.is_some result) (module_, name.txt))
        ~check:(fun () ->
          let functor_ = Module_scope.enter module_ name.txt in
          let report error =
            Program_env.report program (Module_scope.within module_ error)
          in
          let seals =
            List.filter_map
              (List.map params ~f:(fun (param, _) ->
                 Module_scope.enter functor_ param.txt)
               @ [ functor_ ])
              ~f:(Compiled_sig_elab.report_seal_errors fresh program ~report)
          in
          let used =
            List.concat_map
              seals
              ~f:(fun (seal : Program_env.Compiled_seal.t) -> seal.module_types)
            |> List.stable_dedup ~compare:Canonical_name.compare
          in
          Program_env.record_seal_module_types program functor_path used;
          List.iter params ~f:(fun (param, _) ->
            Program_env.record_seal_module_types
              program
              (Module_path.child functor_path (Name param.txt))
              used))
    | Module_type (name, mty) ->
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
               ~name_loc:name.loc
               ~scope:(Module_scope.module_type_scope module_ name.txt)
               mty
             : Compiled_sig.t)))
    | Implicit_module { name; type_params = _; implicit_params; mty; rhs } ->
      (match rhs with
       | Implicit_alias _ ->
         let check =
           Seal_check.submodule (Module_scope.path module_) name.txt
         in
         alias check ~check:(fun () ->
           match Module_scope.resolve_alias module_ name.txt with
           | Error error ->
             ignore (Program_env.report program error : Error_sink.Reported.t)
           | Ok _ -> ())
       | Implicit_struct _ | Implicit_apply _ -> ());
      if not (List.is_empty implicit_params)
      then (
        let im_path =
          Module_path.child (Module_scope.path module_) (Name name.txt)
        in
        seal
          (Seal_check.submodule (Module_scope.path module_) name.txt)
          ~match_:(Option.some_if (Option.is_some mty) (module_, name.txt))
          ~check:(fun () ->
            let sub = Module_scope.enter module_ name.txt in
            let report error =
              Program_env.report program (Module_scope.within module_ error)
            in
            let seals =
              List.filter_map
                (List.map implicit_params ~f:(fun (param, _) ->
                   Module_scope.enter sub param.txt)
                 @ if Option.is_some mty then [ sub ] else [])
                ~f:(Compiled_sig_elab.report_seal_errors fresh program ~report)
            in
            let used =
              List.concat_map
                seals
                ~f:(fun (seal : Program_env.Compiled_seal.t) ->
                  seal.module_types)
              |> List.stable_dedup ~compare:Canonical_name.compare
            in
            Program_env.record_seal_module_types program im_path used;
            List.iter implicit_params ~f:(fun (param, _) ->
              Program_env.record_seal_module_types
                program
                (Module_path.child im_path (Name param.txt))
                used)))
      else if Option.is_some mty
      then sealed name
    | Type _
    | Exception _
    | Malformed_exception _
    | Let _
    | Let_nonrec _
    | Let_mut _
    | External _
    | Module _
    | Module_splice _
    | Module_apply { mty = None; _ }
    | Include _
    | Expect_test _
    | Bench _
    | Attributed _
    | Attribute _
    | Apply _
    | Include_apply _
    | Default_apply _
    | Apply_rest _ -> ()
;;
