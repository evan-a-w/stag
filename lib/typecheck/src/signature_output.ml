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

(* [decl], the declaration of a type the signature item [sig_decl] declares
   manifest, with the member types [sig_decl] writes, as [outside] sees them,
   rather than the module's. *)
let sig_viewed_decl
  (program_env : Program_env.t)
  ~sealed
  ~outside
  (sig_decl : Syntax.Type_decl.t)
  (decl : Signature.Type_decl.t)
  =
  let env = program_env.type_env in
  let rec bare (ty : Syntax.Type_expr.t) =
    match ty.txt with
    | Mut ty | Immut ty | Write_mode (ty, _) | Modality (ty, _) -> bare ty
    | _ -> ty
  in
  (* Of a [decl] that is not as [sig_decl] writes it. *)
  let mismatch = Error_sink.Reported.assume Seal_match in
  let kind : (Signature.Type_decl.Kind.t, _) Result.t =
    match List.zip sig_decl.params decl.params with
    | Unequal_lengths -> Error (Typecheck_error.already_reported mismatch)
    | Ok params ->
      let params =
        List.map params ~f:(fun (param, arg) ->
          Syntax.Type_decl.Param.name param.txt, arg)
        |> String.Map.of_alist_reduce ~f:(fun first _ -> first)
      in
      let elaborate ty =
        Type_env.elaborate_viewed_declared
          ~params
          env
          sealed
          (bare ty)
          ~viewpoint:outside
      in
      (match sig_decl.kind, decl.kind with
       | Alias body, Alias _ ->
         Result.map (elaborate body) ~f:(fun body ->
           Signature.Type_decl.Kind.Alias body)
       | Variant written, Variant constructors
         when List.length written = List.length constructors ->
         List.map2_exn written constructors ~f:(fun (_, tys) constructor ->
           let%map.Result args = List.map tys ~f:elaborate |> Result.all in
           { constructor with Signature.Constructor.args })
         |> Result.all
         |> Result.map ~f:(fun constructors ->
           Signature.Type_decl.Kind.Variant constructors)
       | Record written, Record fields
         when List.length written = List.length fields ->
         List.map2_exn written fields ~f:(fun (_, ty) field ->
           let%map.Result ty = elaborate ty in
           { field with Signature.Field.ty })
         |> Result.all
         |> Result.map ~f:(fun fields -> Signature.Type_decl.Kind.Record fields)
       | _ -> Error (Typecheck_error.already_reported mismatch))
  in
  Result.map kind ~f:(fun kind -> { decl with kind })
;;

(* A signature shown of a sealed module leaves out what
   [check_seen_through_seal] reports. *)
let seal_checked (_ : Syntax.Module_type.Item.t) =
  Typecheck_error.explained_by Seal_check
;;

let rec sealed_signature
  ?exceptions_in
  ~(report : Syntax.Module_type.Item.t -> Typecheck_error.t -> unit)
  ?(functors = true)
  t
  (program_env : Program_env.t)
  outside
  sealed
  ~items
  =
  let declared type_name =
    List.exists (Module_scope.declarations sealed) ~f:(fun toplevel ->
      match (fst (Syntax.Toplevel.unattributed toplevel)).txt with
      | Type decl -> String.equal decl.name.txt type_name
      | _ -> false)
  in
  List.filter_map
    items
    ~f:(fun (item : Syntax.Module_type.Item.t) : Signature.Item.t option ->
      match item.txt with
      | Val { name; mut_; ty } ->
        let sig_val = Sig_val.create ~mut_ ty in
        (match
           Type_env.elaborate_viewed
             program_env.type_env
             sealed
             (Type_env.Annotation_vars.create
                ~signature:true
                program_env.type_env
                ~rank:1)
             sig_val.ty
             ~viewpoint:outside
         with
         | Ok (scheme, _) ->
           Scheme.generalize t ~rank:0 [ scheme ];
           Some
             (Value
                { name = name.txt
                ; mut_ = sig_val.mut_
                ; scheme
                ; stage = Sig_val.stage sig_val
                ; provenance = Sig_val.provenance sig_val
                ; access = Sig_val.access sig_val
                })
         | Error error ->
           report item error;
           None)
      | Type sig_decl when not (declared sig_decl.name.txt) -> None
      | Type sig_decl ->
        (match
           Type_env.check
             program_env.type_env
             (Module_scope.canonical_name sealed sig_decl.name.txt)
         with
         | Ok decl ->
           let canonical_name =
             Canonical_name.create (Module_scope.path sealed) sig_decl.name.txt
           in
           (match sig_decl.kind with
            | Abstract -> Some (Type { decl with kind = Abstract })
            | _
              when Module_scope.Type_visibility.equal
                     (Module_scope.type_visibility outside canonical_name)
                     Abstract ->
              Some
                (Type
                   { decl with
                     kind = Alias (TCon (canonical_name, decl.params))
                   })
            | _ ->
              (match
                 sig_viewed_decl program_env ~sealed ~outside sig_decl decl
               with
               | Ok decl -> Some (Type decl)
               | Error error ->
                 report item error;
                 Some (Type { decl with kind = Abstract })))
         | Error _ -> None)
      | Exception (name, tys) ->
        let canonical =
          Module_scope.canonical_name
            (Option.value exceptions_in ~default:sealed)
            name.txt
        in
        (match
           if Type_env.has_exception program_env.type_env canonical
           then
             List.map tys ~f:(fun ty ->
               Type_env.elaborate_viewed_declared
                 program_env.type_env
                 sealed
                 ty
                 ~viewpoint:outside)
             |> Result.all
           else
             Error
               (Typecheck_error.already_reported
                  (Error_sink.Reported.assume Seal_match))
         with
         | Ok args ->
           Some
             (Exception
                { name = name.txt
                ; args
                ; modalities = List.map args ~f:(fun _ -> Member_modality.Id)
                })
         | Error error ->
           report item error;
           None)
      | Module (name, { txt = Sig items; _ })
        when List.exists (Module_scope.declarations sealed) ~f:(fun toplevel ->
               match (fst (Syntax.Toplevel.unattributed toplevel)).txt with
               | Module (name', _)
               | Sealed_module (name', _, _)
               | Module_alias (name', _, _)
               | Module_splice (name', _, _)
               | Module_apply { name = name'; _ } ->
                 String.equal name'.txt name.txt
               | _ -> false) ->
        let target, implementation, exceptions_in =
          match Module_scope.resolve_alias sealed name.txt with
          | Ok (Some target) when Module_scope.is_view sealed name.txt ->
            Module_scope.enter sealed name.txt, None, Some target
          | Ok (Some target) -> target, Some (Module_scope.path target), None
          | Ok None | Error _ -> Module_scope.enter sealed name.txt, None, None
        in
        Some
          (Module
             { name = name.txt
             ; implementation
             ; items =
                 sealed_signature
                   ?exceptions_in
                   ~report
                   ~functors
                   t
                   program_env
                   outside
                   target
                   ~items
             })
      | Module_alias (name, { txt = Resolved_module target; _ }) ->
        Some (Module_alias { name = name.txt; target })
      | Module_alias (name, { txt = Resolved target; _ }) ->
        Some
          (Module_alias
             { name = name.txt; target = Canonical_name.path target.name })
      | Module_type (name, mty) ->
        let compiled =
          Compiled_sig_elab.elaborate_sealed
            t
            program_env
            ~sealed
            ~viewpoint:outside
            ~name:name.txt
            mty
        in
        Some (compiled_module_type_item ~name:name.txt compiled)
      | Module (_, { txt = Functor _; _ }) when not functors -> None
      | Module (name, ({ txt = Functor _; _ } as mty))
        when Option.is_some (Module_scope.functor_params sealed (Name name.txt))
        ->
        Some
          (match
             Module_scope.declared_functor
               ~viewer:outside
               sealed
               name.txt
               mty
               ~self:(Module_scope.path sealed)
           with
           | Some (holder, stub, result) ->
             functor_signature
               ~viewer:outside
               ~declared:(name.txt, result)
               t
               program_env
               holder
               stub
               ~complete:true
           | None ->
             functor_signature
               t
               program_env
               sealed
               (Name name.txt)
               ~complete:true)
      | Module _ | Module_alias _ | Include _ -> None)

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
        Some (functor_signature t program_env module_ (Name name) ~complete)
      | Module_apply { name = { txt = name; loc = _ }; mty = None; _ }
      | Module_alias ({ txt = name; loc = _ }, None, _) ->
        let expand_module instance =
          if Module_scope.is_cut instance
          then None
          else (
            let items =
              match
                ( Module_scope.outer_view module_ instance
                , Module_scope.sealed_items instance )
              with
              | Some seal, _ ->
                sealed_signature
                  ~report:seal_checked
                  t
                  program_env
                  module_
                  seal.module_
                  ~items:seal.items
              | None, Some items ->
                sealed_signature
                  ~report:seal_checked
                  t
                  program_env
                  module_
                  instance
                  ~items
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
        Option.map (Module_scope.sealed_items sealed) ~f:(fun items ->
          Signature.Item.Module
            { name
            ; implementation = None
            ; items =
                sealed_signature
                  ?exceptions_in
                  ~report:seal_checked
                  t
                  program_env
                  module_
                  sealed
                  ~items
            })
      | Let ({ txt = name; loc = _ }, _, _, _)
      | Let_nonrec ({ txt = name; loc = _ }, _, _, _)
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
                 (match Module_scope.sealed_items sealed with
                  | None -> signature t program_env sealed ~complete
                  | Some items ->
                    sealed_signature
                      ~report:seal_checked
                      t
                      program_env
                      module_
                      sealed
                      ~items)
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

(* [declared]: the name of the functor of a signature [name] is the stub of, and
   its result's items. *)
and functor_signature ?viewer ?declared t program_env module_ segment ~complete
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
      ( param
      , match Module_scope.sealed_items sealed with
        | Some items ->
          sealed_signature
            ~report:seal_checked
            t
            program_env
            functor_
            sealed
            ~items
        | None -> [] ))
  in
  let outside = Option.value viewer ~default:module_ in
  let items =
    match
      Option.first_some
        (Option.map declared ~f:snd)
        (Module_scope.sealed_items functor_)
    with
    | Some items ->
      sealed_signature
        ~report:seal_checked
        t
        program_env
        outside
        functor_
        ~items
    | None ->
      List.filter (signature t program_env functor_ ~complete) ~f:(function
        | Signature.Item.Module { name; _ } ->
          not (List.mem param_names name ~equal:String.equal)
        | _ -> true)
  in
  match declared with
  | None -> Functor { name; implementation = None; params; items }
  | Some (shown_as, _) ->
    Functor
      { name = shown_as
      ; implementation = Some (Module_scope.path functor_)
      ; params
      ; items
      }
;;
