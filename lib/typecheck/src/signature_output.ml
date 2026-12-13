open! Import

let value_mode ~(mode : Binding.t) ~(held : Binding.t option) =
  let seen =
    Mode.Var.lower
      (Option.value_map
         held
         ~default:(mode :> Mode.Var.t)
         ~f:(fun held -> (held :> Mode.Var.t)))
  in
  (Mode.Var.lower (mode :> Mode.Var.t)).stage, seen.provenance, seen.access
;;

let compiled_module_type_item ~name (compiled : Compiled_sig.t)
  : Signature.Item.t
  =
  Module_type { name; body = Compiled_sig.to_signature_module_type compiled }
;;

(* Renders a compiled signature (already instantiated) into [Signature.Item.t]
   items for printing a functor item inside a sealed signature. *)
let rec compiled_items_direct fresh ~path (compiled : Compiled_sig.t)
  : Signature.Item.t list
  =
  match compiled with
  | Functor _ -> []
  | Sig { items; _ } ->
    List.filter_map items ~f:(fun item : Signature.Item.t option ->
      match item with
      | Val
          { name
          ; mut_
          ; scheme
          ; stage
          ; provenance
          ; access
          ; loc = _
          ; name_loc = _
          ; mode_loc = _
          } -> Some (Value { name; mut_; scheme; stage; provenance; access })
      | Type { decl; reflected = _; loc = _; name_loc = _ } -> Some (Type decl)
      | Exception { ctor; loc = _; name_loc = _ } -> Some (Exception ctor)
      | Module { name; sig_ = Sig _ as sub; loc = _; name_loc = _ } ->
        let sub_path = Module_path.child path (Name name) in
        Some
          (Module
             { name
             ; implementation = None
             ; items = compiled_items_direct fresh ~path:sub_path sub
             })
      | Module
          { name
          ; sig_ = Functor { params; result; witness = _ }
          ; loc = _
          ; name_loc = _
          } ->
        Some
          (compiled_functor_item
             fresh
             ~name
             ~functor_path:(Module_path.child path (Name name))
             ~params
             ~result)
      | Module_alias { name; target; views = _; loc = _; name_loc = _ } ->
        Some (Module_alias { name; target })
      | Module_type { name; sig_; loc = _; name_loc = _ } ->
        Some (compiled_module_type_item ~name sig_)
      | Implicit_module
          { name; type_params; implicit_params; sig_; loc = _; name_loc = _ } ->
        Some
          (Implicit_module
             { name
             ; type_params = List.map type_params ~f:snd
             ; implicit_params =
                 List.map
                   implicit_params
                   ~f:(fun { name; self; sig_; loc = _ } ->
                     ( name
                     , Module_path.self self []
                     , Compiled_sig.to_implicit_module_type sig_ ))
             ; body = Compiled_sig.to_implicit_module_type sig_
             }))

and compiled_functor_item fresh ~name ~functor_path ~params ~result
  : Signature.Item.t
  =
  let rev_subs = ref [] in
  let rendered_params =
    List.map params ~f:(fun (p : Compiled_sig.Param.t) ->
      let p_path = Module_path.child functor_path (Name p.name) in
      let p_sig =
        List.fold (List.rev !rev_subs) ~init:p.sig_ ~f:(fun acc (sid, path) ->
          Compiled_sig.substitute_root fresh ~self:sid ~target:path acc)
      in
      let p_sig = Compiled_sig.instantiate_top fresh ~target:p_path p_sig in
      rev_subs := (p.self, p_path) :: !rev_subs;
      p.name, compiled_items_direct fresh ~path:p_path p_sig)
  in
  let res_sig =
    List.fold (List.rev !rev_subs) ~init:result ~f:(fun acc (sid, path) ->
      Compiled_sig.substitute_root fresh ~self:sid ~target:path acc)
  in
  let res_sig =
    Compiled_sig.instantiate_top fresh ~target:functor_path res_sig
  in
  Functor
    { name
    ; implementation = Some functor_path
    ; params = rendered_params
    ; items = compiled_items_direct fresh ~path:functor_path res_sig
    }
;;

let rec sealed_signature
  ?exceptions_in
  ?(functors = true)
  t
  (program_env : Program_env.t)
  outside
  sealed
  (compiled : Compiled_sig.t)
  =
  match compiled with
  | Compiled_sig.Functor _ -> []
  | Compiled_sig.Sig { items; _ } ->
    List.filter_map items ~f:(fun item : Signature.Item.t option ->
      match item with
      | Val
          { name
          ; mut_
          ; scheme
          ; stage
          ; provenance
          ; access
          ; loc = _
          ; name_loc = _
          ; mode_loc = _
          } -> Some (Value { name; mut_; scheme; stage; provenance; access })
      | Type { decl; reflected = _; loc = _; name_loc = _ } ->
        if not (Module_scope.has_member sealed Type decl.name)
        then None
        else (
          let canonical_name =
            Canonical_name.create (Module_scope.path sealed) decl.name
          in
          match decl.kind with
          | Abstract | Abstract_unsized -> Some (Type decl)
          | _
            when Module_scope.Type_visibility.is_abstract
                   (Module_scope.type_visibility outside canonical_name) ->
            Some
              (Type
                 { decl with kind = Alias (TCon (canonical_name, decl.params)) })
          | _ -> Some (Type decl))
      | Exception { ctor; loc = _; name_loc = _ } ->
        let canonical =
          Module_scope.canonical_name
            (Option.value exceptions_in ~default:sealed)
            ctor.name
        in
        if Type_env.has_exception program_env.type_env canonical
        then Some (Exception ctor)
        else None
      | Module { name; sig_ = Sig _ as sub_sig; loc = _; name_loc = _ }
        when Module_scope.has_submodule sealed name ->
        let target, implementation, exceptions_in =
          match Module_scope.resolve_alias sealed name with
          | Ok (Some target) when Module_scope.is_view sealed name ->
            Module_scope.enter sealed name, None, Some target
          | Ok (Some target) -> target, Some (Module_scope.path target), None
          | Ok None | Error _ -> Module_scope.enter sealed name, None, None
        in
        Some
          (Module
             { name
             ; implementation
             ; items =
                 sealed_signature
                   ?exceptions_in
                   ~functors
                   t
                   program_env
                   outside
                   target
                   sub_sig
             })
      | Module_alias { name; target; views = _; loc = _; name_loc = _ } ->
        Some (Module_alias { name; target })
      | Module_type { name; sig_; loc = _; name_loc = _ } ->
        Some (compiled_module_type_item ~name sig_)
      | Implicit_module
          { name; type_params; implicit_params; sig_; loc = _; name_loc = _ } ->
        Some
          (Implicit_module
             { name
             ; type_params = List.map type_params ~f:snd
             ; implicit_params =
                 List.map
                   implicit_params
                   ~f:(fun { name; self; sig_; loc = _ } ->
                     ( name
                     , Module_path.self self []
                     , Compiled_sig.to_implicit_module_type sig_ ))
             ; body = Compiled_sig.to_implicit_module_type sig_
             })
      | Module { sig_ = Functor _; _ } when not functors -> None
      | Module
          { name
          ; sig_ = Functor { params; result; witness = _ }
          ; loc = _
          ; name_loc = _
          }
        when Option.is_some (Module_scope.functor_params sealed (Name name)) ->
        let functor_path =
          Module_path.child (Module_scope.path sealed) (Name name)
        in
        Some (compiled_functor_item t ~name ~functor_path ~params ~result)
      | Module _ -> None)

and signature t (program_env : Program_env.t) module_ ~complete =
  let canonical_name = Module_scope.canonical_name module_ in
  let missing what sexp =
    if complete
    then raise_s [%message "typecheck: not checked" what (sexp : Sexp.t)]
    else None
  in
  List.filter_map
    (Module_scope.declarations module_)
    ~f:(fun (toplevel : Syntax.Toplevel.t) : Signature.Item.t option ->
      match (fst (Syntax.Toplevel.unattributed toplevel)).txt with
      | Expect_test _ | Bench _ | Include _ | Attributed _ | Attribute _ -> None
      | Implicit_module { name; _ } ->
        let sub_path =
          Module_path.child (Module_scope.path module_) (Name name.txt)
        in
        Option.map
          (Implicit_entry.Store.find program_env.implicit_store sub_path)
          ~f:Implicit_entry.to_signature_item
      | Module_type (name, mty) ->
        let canon_name = canonical_name name.txt in
        let compiled =
          match
            Program_env.find_compiled_module_type program_env canon_name
          with
          | Some cached -> cached
          | None ->
            let mty_scope = Module_scope.module_type_scope module_ name.txt in
            Compiled_sig_elab.elaborate_sealed
              t
              program_env
              ~sealed:mty_scope
              ~viewpoint:module_
              ~name:name.txt
              mty
        in
        Some (compiled_module_type_item ~name:name.txt compiled)
      | Functor { name = { txt = name; loc = _ }; _ } ->
        Some
          (functor_signature
             t
             program_env
             module_
             (Module_path.Segment.Name name)
             ~complete)
      | Module_apply { name = { txt = name; loc = _ }; mty = None; _ }
      | Module_alias ({ txt = name; loc = _ }, None, _) ->
        let expand_module instance =
          if Module_scope.is_cut instance
          then None
          else (
            let items =
              match
                ( Option.bind
                    (Module_scope.outer_view module_ instance)
                    ~f:(fun seal ->
                      Option.map
                        (Compiled_sig_elab.seal_compiled t program_env seal)
                        ~f:(fun compiled -> seal.module_, compiled))
                , Compiled_sig_elab.compile_seal t program_env instance )
              with
              | Some (seal_mod, compiled), _ ->
                sealed_signature t program_env module_ seal_mod compiled
              | None, Some { instantiated; _ } ->
                sealed_signature t program_env module_ instance instantiated
              | None, None -> signature t program_env instance ~complete
            in
            Some
              (Signature.Item.Module
                 { name
                 ; implementation = Some (Module_scope.path instance)
                 ; items
                 }))
        in
        (match Module_scope.resolve_alias module_ name with
         | Ok (Some target)
           when (not (Module_path.is_source_path (Module_scope.path target)))
                || Module_scope.is_instance_param target ->
           (* No source path names a generative instance or an instance
              parameter: shown by its items. *)
           expand_module target
         | Ok (Some target) ->
           Some (Module_alias { name; target = Module_scope.path target })
         | Ok None | Error _ -> None)
      | Module_apply { name = { txt = name; loc = _ }; mty = Some _; _ }
      | Module_alias ({ txt = name; loc = _ }, Some _, _) ->
        let sealed = Module_scope.enter module_ name in
        let exceptions_in =
          match Module_scope.resolve_alias module_ name with
          | Ok target -> target
          | Error _ -> None
        in
        Option.map
          (Compiled_sig_elab.compile_seal t program_env sealed)
          ~f:(fun { instantiated; _ } ->
            Signature.Item.Module
              { name
              ; implementation = None
              ; items =
                  sealed_signature
                    ?exceptions_in
                    t
                    program_env
                    module_
                    sealed
                    instantiated
              })
      | Let ({ txt = name; loc = _ }, _, _, _, _)
      | Let_nonrec ({ txt = name; loc = _ }, _, _, _, _)
      | Let_mut ({ txt = name; loc = _ }, _, _)
      | External { name = { txt = name; loc = _ }; _ } ->
        let toplevel = Program_env.toplevel program_env (canonical_name name) in
        (match toplevel.state with
         | Done { entry = { scheme; mode; held; _ }; _ } ->
           let stage, provenance, access = value_mode ~mode ~held in
           Some
             (Value
                { name
                ; mut_ =
                    (match toplevel.kind with
                     | Mut -> true
                     | Value | Function _ | External _ -> false)
                ; scheme
                ; stage
                ; provenance
                ; access
                })
         | Unchecked | In_progress _ ->
           missing "toplevel" [%sexp (toplevel : Toplevel_binding.t)])
      | Type decl ->
        (match
           Type_env.check program_env.type_env (canonical_name decl.name.txt)
         with
         | Ok decl -> Some (Type decl)
         (* [Malformed], whose syntax error is the parser's. *)
         | Error error when Typecheck_error.is_already_reported error -> None
         | Error error -> missing "type" [%sexp (error : Typecheck_error.t)])
      | Exception ({ txt = name; loc = _ }, _)
      | Malformed_exception ({ txt = name; loc = _ }, _) ->
        (match
           Type_env.check_exception program_env.type_env (canonical_name name)
         with
         | Ok { args; _ } ->
           Some
             (Exception
                { name
                ; args
                ; modalities = List.map args ~f:(fun _ -> Member_modality.Id)
                })
         | Error error when Typecheck_error.is_already_reported error -> None
         | Error error ->
           missing "exception" [%sexp (error : Typecheck_error.t)])
      | Sealed_module ({ txt = name; loc = _ }, _, _) ->
        let sealed = Module_scope.enter module_ name in
        Some
          (Module
             { name
             ; implementation = None
             ; items =
                 (match Compiled_sig_elab.compile_seal t program_env sealed with
                  | None -> signature t program_env sealed ~complete
                  | Some { instantiated; _ } ->
                    sealed_signature t program_env module_ sealed instantiated)
             })
      | Module ({ txt = name; loc = _ }, _)
      | Module_splice ({ txt = name; loc = _ }, _, _) ->
        Some
          (Module
             { name
             ; implementation = None
             ; items =
                 signature
                   t
                   program_env
                   (Module_scope.enter module_ name)
                   ~complete
             }))

and functor_signature ?viewer t program_env module_ segment ~complete
  : Signature.Item.t
  =
  let name = Module_path.Segment.name segment in
  let functor_ = Module_scope.enter_segment ?viewer module_ segment in
  let param_names =
    Option.value
      (Module_scope.functor_params ?viewer module_ segment)
      ~default:[]
  in
  let params =
    List.map param_names ~f:(fun param ->
      let sealed = Module_scope.enter functor_ param in
      Module_scope.ensure_declared_populated sealed;
      ( param
      , match Compiled_sig_elab.compile_seal t program_env sealed with
        | Some { instantiated; _ } ->
          sealed_signature t program_env functor_ sealed instantiated
        | None -> [] ))
  in
  let outside = Option.value viewer ~default:module_ in
  let items =
    match Compiled_sig_elab.compile_seal t program_env functor_ with
    | Some { instantiated; _ } ->
      sealed_signature t program_env outside functor_ instantiated
    | None ->
      List.filter (signature t program_env functor_ ~complete) ~f:(function
        | Signature.Item.Module { name; _ } ->
          not (List.mem param_names name ~equal:String.equal)
        | _ -> true)
  in
  Functor { name; implementation = None; params; items }
;;
