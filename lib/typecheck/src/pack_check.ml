open! Import

module Callbacks = struct
  type t =
    { expr_type :
        ?expected:Type.ty
        -> Fresh.t
        -> Scope.t
        -> at:Mode_rules.Expected.t
        -> expr:Source.Expr.t
        -> Typed.Expr.t
    ; check_expr :
        Fresh.t
        -> Scope.t
        -> at:Mode_rules.Expected.t
        -> expr:Source.Expr.t
        -> ty:Type.ty
        -> Typed.Expr.t
    ; let_type_k :
        Fresh.t
        -> Scope.t
        -> at:Mode_rules.Expected.t
        -> loc:Loc.t
        -> nonrec_:bool
        -> binder:Source.Binder.t
        -> args:(Source.Binder.t * Syntax.Annot.t) list
        -> annot:Syntax.Type_expr.t option
        -> mode_annot:Syntax.Mode_expr.t option
        -> body:Source.Expr.t
        -> k:(Env.Entry.t option -> Typed.Expr.t)
        -> Typed.Expr.t
    ; let_mut_type_k :
        Fresh.t
        -> Scope.t
        -> at:Mode_rules.Expected.t
        -> loc:Loc.t
        -> binder:Source.Binder.t
        -> annot:Syntax.Type_expr.t option
        -> held_annot:Syntax.Mode_expr.t option
        -> body:Source.Expr.t
        -> k:(Env.Entry.t option -> Typed.Expr.t)
        -> Typed.Expr.t
    ; seen_toplevel_entry :
        Fresh.t
        -> Scope.t
        -> Toplevel_binding.t
        -> seals:Module_scope.Seal.t list
        -> loc:Loc.t
        -> (Env.Entry.t, Typecheck_error.t) Result.t
    ; toplevel_entry :
        Fresh.t
        -> Scope.t
        -> Toplevel_binding.t
        -> loc:Loc.t
        -> (Env.Entry.t, Typecheck_error.t) Result.t
    }
end

let expr_node ?(made = Typed.Expr.Made.none) ~loc desc ty : Typed.Expr.t =
  { desc; ty; loc; made }
;;

let expr_fail ?(children = []) scope ~loc error =
  ignore (Scope.report scope error : Error_sink.Reported.t);
  expr_node ~loc (Error children) Type.error
;;

let discarded (cb : Callbacks.t) t scope expr =
  cb.expr_type t scope ~at:(Mode_rules.Expected.fresh (Scope.modes scope)) ~expr
;;

let find_local_value (scope : Scope.t) (path : Syntax.Decl_path.t)
  : (Local_module.Value_binding.t, Typecheck_error.t) Result.t option
  =
  match path with
  | Path segments ->
    (match Syntax.Path.names segments with
     | Some (first :: (_ :: _ as rest)) ->
       Option.map (Scope.find_local_module scope first) ~f:(fun lm ->
         match Local_module.find_value scope.program lm rest with
         | Some binding -> Ok binding
         | None ->
           Error (Typecheck_error.create ~loc:Loc.none (Not_in_scope path)))
     | _ -> None)
  | Root _ | Resolved _ | Resolved_module _ -> None
;;

let resolve_entry_var_ref (scope : Scope.t) ~name ~loc (entry : Env.Entry.t)
  : ( Env.Entry.t * Typed.Var_ref.t * ((unit -> unit) -> unit) option
      , Typecheck_error.t )
      Result.t
  =
  match Resolution.of_entry scope ~name:(Local name) (Some entry) with
  | Local entry ->
    Ok
      ( entry
      , Typed.Var_ref.Bound entry.binder
      , Uses.embedding scope entry ~name ~loc )
  | Embedded entry ->
    Ok
      ( entry
      , Typed.Var_ref.Persistent entry.binder
      , Uses.embedding scope entry ~name ~loc )
  | By_symbol entry ->
    let vr =
      match entry.binder with
      | Toplevel ident -> Typed.Var_ref.By_symbol ident
      | Local _ -> Typed.Var_ref.Bound entry.binder
    in
    Ok (entry, vr, None)
  | Unusable kind -> Error (Typecheck_error.create ~loc kind)
  | Free { unusable = Some _; _ } ->
    Error
      (Typecheck_error.create
         ~loc
         (Not_embeddable { name; why = Unknown; spliced = false }))
  | Free { unusable = None; _ } ->
    Error
      (Typecheck_error.create
         ~loc
         (Not_in_scope (Syntax.Decl_path.Path [ Name name ])))
;;

let local_value_expr
  (cb : Callbacks.t)
  t
  (scope : Scope.t)
  ~at
  ~loc
  ~name
  (binding : Local_module.Value_binding.t)
  : (Typed.Expr.t, Typecheck_error.t) Result.t
  =
  let node = expr_node ~loc in
  let modes = Scope.modes scope in
  let with_sealed_modality ~ty sealed_modality f =
    match (sealed_modality : Local_module.Sealed_modality.t option) with
    | None -> f at
    | Some { stage; provenance; access } ->
      Mode_rules.Package.seal_val_use
        modes
        at
        ~ty
        ~stage
        ~provenance
        ~access
        ~name
        ~loc
        f
  in
  match binding with
  | Local { entry; mut_ = _; sealed_modality } ->
    let ty = Uses.instantiate_entry t scope entry ~loc in
    with_sealed_modality ~ty sealed_modality (fun at ->
      let%map.Result ty, var_ref =
        Uses.resolution_type
          t
          scope
          ~at
          ~name
          ~loc
          (Resolution.of_entry scope ~name:(Local name) (Some entry))
      in
      node (Var (var_ref, [])) ty)
  | Toplevel { toplevel; seals; sealed_ty; mut_ = _; sealed_modality } ->
    let%bind.Result entry =
      cb.seen_toplevel_entry t scope toplevel ~seals ~loc
    in
    let entry =
      match sealed_ty with
      | Some scheme -> { entry with scheme }
      | None -> entry
    in
    let ty = Uses.instantiate_entry t scope entry ~loc in
    with_sealed_modality ~ty sealed_modality (fun at ->
      let%map.Result ty, var_ref =
        Uses.resolution_type
          t
          scope
          ~at
          ~name
          ~loc
          (Resolution.of_entry
             scope
             ~name:(Toplevel (Typed.Toplevel_ident.name toplevel.ident))
             (Some entry))
      in
      node (Var (var_ref, [])) ty)
  | Package_slot ps ->
    let%map.Result pkg_entry, pkg_var_ref, embedding =
      resolve_entry_var_ref scope ~name ~loc ps.pkg_entry
    in
    let pkg_expr = node (Var (pkg_var_ref, [])) pkg_entry.scheme in
    if ps.slot_is_mut
    then (
      Mode_rules.Package.get_mut
        ?embedding
        modes
        at
        ~pkg_entry
        ~locks:scope.locks
        ~ty:ps.ty
        ~stage:ps.stage
        ~provenance:ps.provenance
        ~access:ps.access
        ~name
        ~loc;
      node
        (Package_get_mut
           { pkg = pkg_expr
           ; index = ps.index
           ; slot_kinds = ps.pkg_slots
           ; content_ty = ps.ty
           })
        ps.ty)
    else (
      Mode_rules.Package.get
        ?embedding
        modes
        at
        ~pkg_entry
        ~locks:scope.locks
        ~ty:ps.ty
        ~stage:ps.stage
        ~provenance:ps.provenance
        ~access:ps.access
        ~name
        ~loc;
      node
        (Package_get
           { pkg = pkg_expr; index = ps.index; slot_kinds = ps.pkg_slots })
        ps.ty)
;;

let dynamic_exn_construct
  (cb : Callbacks.t)
  t
  (scope : Scope.t)
  ~at
  ~loc
  (binding : Local_module.Exn_binding.t)
  (args : Source.Expr.t list)
  : Typed.Expr.t
  =
  let modes = Scope.modes scope in
  let node = expr_node ~loc in
  let infer es = List.map es ~f:(discarded cb t scope) in
  let fail err ~children = expr_fail scope ~loc ~children err in
  let use_exn_entry entry ~name =
    match resolve_entry_var_ref scope ~name ~loc entry with
    | Error err -> Error err
    | Ok (entry, var_ref, embedding) ->
      let (), _ =
        Mode_rules.evaluate
          modes
          at
          ~loc
          ~why:(sprintf "exception %s is constructed" name)
          (fun sub_at ->
             Mode_rules.use
               ?embedding
               modes
               sub_at
               entry
               ~locks:scope.locks
               ~by_symbol:false
               ~toplevel:false
               ~name
               ~loc)
      in
      Ok (entry, var_ref)
  in
  let source_res, ctor =
    match binding with
    | Local { tag_entry; ctor } ->
      ( use_exn_entry tag_entry ~name:ctor.name
        |> Result.map ~f:(fun (_, vr) -> Typed.Expr.Exn_source.Local vr)
      , ctor )
    | Package_slot { pkg_entry; pkg_slots; index; ctor } ->
      ( use_exn_entry pkg_entry ~name:ctor.name
        |> Result.map ~f:(fun (pkg_entry, pkg_vr) ->
          let pkg_expr = node (Var (pkg_vr, [])) pkg_entry.scheme in
          Typed.Expr.Exn_source.Package_slot
            { pkg = pkg_expr; index; slot_kinds = pkg_slots })
      , ctor )
    | Static _ -> assert false
  in
  match source_res with
  | Error err -> fail err ~children:(infer args)
  | Ok source ->
    let arity = List.length ctor.args in
    let arg_exprs =
      match arity, args with
      | 1, _ :: _ :: _ -> [ Source.Expr.tuple args ]
      | _ -> args
    in
    if List.length arg_exprs <> arity
    then
      fail
        (Typecheck_error.create
           ~loc
           (Constructor_arity_mismatch
              { constructor =
                  Canonical_name.create (Module_path.program []) ctor.name
              ; expected = arity
              ; got = List.length arg_exprs
              }))
        ~children:(infer args)
    else (
      let parts = Mode_rules.Parts.create modes at in
      let typed_args =
        List.mapi
          (List.zip_exn arg_exprs (List.zip_exn ctor.args ctor.modalities))
          ~f:(fun arg_idx (expr, (ty, modality)) ->
            Mode_rules.Parts.part
              parts
              (Arg
                 ( Canonical_name.create (Module_path.program []) ctor.name
                 , arg_idx ))
              (Type_env.modality modality ~of_:Type.exn)
              ~ty
              (fun at -> cb.check_expr t scope ~at ~expr ~ty))
      in
      Mode_rules.Parts.finish parts;
      node
        (Dynamic_exn_construct
           { source; modalities = ctor.modalities; args = typed_args })
        Type.exn)
;;

let local_assign
  (cb : Callbacks.t)
  t
  (scope : Scope.t)
  ~at
  ~loc
  ~name
  (binding : Local_module.Value_binding.t)
  ~value
  : Typed.Expr.t
  =
  let modes = Scope.modes scope in
  let node = expr_node ~loc in
  let fail ?children error = expr_fail ?children scope ~loc error in
  let disc = discarded cb t scope in
  match binding with
  | Local { entry; mut_; sealed_modality } ->
    Mode_rules.runs modes at Nonportable ~loc ~why:"it assigns a variable";
    if not mut_
    then
      fail
        ~children:[ disc value ]
        (Typecheck_error.create ~loc (Assign_to_immutable name))
    else (
      match entry.held with
      | None ->
        fail
          ~children:[ disc value ]
          (Typecheck_error.create ~loc (Assign_to_immutable name))
      | Some entry_held ->
        let held =
          match sealed_modality with
          | Some { stage; provenance; access } ->
            Some
              (Binding.of_mode
                 (Mode_rules.annotated_sig
                    modes
                    ~stage
                    ~provenance
                    ~access
                    ~loc))
          | None -> Some entry_held
        in
        let ty = Uses.instantiate_entry t scope entry ~loc in
        let value =
          Mode_rules.assign
            modes
            at
            ~held
            ~crossed:(Env.Entry.crossed entry ~locks:scope.locks)
            ~ty
            ~name
            ~loc
            (fun at -> cb.check_expr t scope ~at ~expr:value ~ty)
        in
        node (Assign (Bound entry.binder, [], value)) Type.unit)
  | Package_slot ps ->
    if not ps.mut_
    then
      fail
        ~children:[ disc value ]
        (Typecheck_error.create ~loc (Assign_to_immutable name))
    else (
      match resolve_entry_var_ref scope ~name ~loc ps.pkg_entry with
      | Error err -> fail ~children:[ disc value ] err
      | Ok (pkg_entry, pkg_var_ref, embedding) ->
        let pkg_expr = node (Var (pkg_var_ref, [])) pkg_entry.scheme in
        let value =
          Mode_rules.Package.set_mut
            ?embedding
            modes
            at
            ~pkg_entry
            ~locks:scope.locks
            ~ty:ps.ty
            ~stage:ps.stage
            ~provenance:ps.provenance
            ~access:ps.access
            ~name
            ~loc
            (fun at -> cb.check_expr t scope ~at ~expr:value ~ty:ps.ty)
        in
        let set_node =
          node
            (Package_set_mut
               { pkg = pkg_expr
               ; index = ps.index
               ; slot_kinds = ps.pkg_slots
               ; content_ty = ps.ty
               ; value
               })
            Type.unit
        in
        if not scope.check_modes
        then set_node
        else (
          match
            Package_sig.require_sized_result t scope.program.type_env ps.ty
          with
          | Ok () -> set_node
          | Error error ->
            ignore
              (Scope.report scope (Typecheck_error.unification_error ~loc error)
               : Error_sink.Reported.t);
            node (Error [ set_node ]) Type.error))
  | Toplevel { toplevel; seals = _; sealed_ty; mut_; sealed_modality } ->
    Mode_rules.runs modes at Nonportable ~loc ~why:"it assigns a variable";
    if (not mut_) || not (Toplevel_binding.is_mut toplevel)
    then
      fail
        ~children:[ disc value ]
        (Typecheck_error.create ~loc (Assign_to_immutable name))
    else (
      match cb.toplevel_entry t scope toplevel ~loc with
      | Error err -> fail ~children:[ disc value ] err
      | Ok entry ->
        let held =
          match sealed_modality with
          | Some { stage; provenance; access } ->
            Some
              (Binding.of_mode
                 (Mode_rules.annotated_sig
                    modes
                    ~stage
                    ~provenance
                    ~access
                    ~loc))
          | None -> entry.held
        in
        let ty =
          Option.value_map
            sealed_ty
            ~default:(Uses.instantiate_entry t scope entry ~loc)
            ~f:(Scope.instantiate ~at:loc t scope)
        in
        let value =
          Mode_rules.assign modes at ~held ~crossed:[] ~ty ~name ~loc (fun at ->
            cb.check_expr t scope ~at ~expr:value ~ty)
        in
        node (Assign (Bound (Toplevel toplevel.ident), [], value)) Type.unit)
;;

let local_address
  t
  (scope : Scope.t)
  ~at
  ~loc
  ~root_loc
  ~name
  ~fields
  (binding : Local_module.Value_binding.t)
  ~address
  ~not_addressable
  : Typed.Expr.t
  =
  match binding with
  | Toplevel _ -> not_addressable "a toplevel's address can't be taken"
  | Package_slot ps ->
    if Uses.crosses_stage_lock scope ps.pkg_entry
    then not_addressable "the variable is bound at another stage"
    else (
      match resolve_entry_var_ref scope ~name ~loc:root_loc ps.pkg_entry with
      | Error err -> expr_fail scope ~loc err
      | Ok (pkg_entry, pkg_var_ref, embedding) ->
        let pkg_expr =
          expr_node ~loc:root_loc (Var (pkg_var_ref, [])) pkg_entry.scheme
        in
        let held =
          Mode_arg.Fixed { stage = ps.stage; provenance = ps.provenance }
        in
        let ptr_ty = Type.ptr ~held ps.ty in
        let addr_node =
          let desc =
            if ps.mut_
            then
              Typed.Expr.Desc.Package_addr_mut
                { pkg = pkg_expr
                ; index = ps.index
                ; slot_kinds = ps.pkg_slots
                ; content_ty = ps.ty
                }
            else
              Typed.Expr.Desc.Package_addr
                { pkg = pkg_expr
                ; index = ps.index
                ; slot_kinds = ps.pkg_slots
                ; content_ty = ps.ty
                }
          in
          expr_node ~loc:(if fields then root_loc else loc) desc ptr_ty
        in
        if ps.mut_
        then
          Mode_rules.Package.addr_mut
            ?embedding
            (Scope.modes scope)
            at
            ~pkg_entry
            ~locks:scope.locks
            ~ptr_ty
            ~access:ps.access
            ~name
            ~loc
        else
          Mode_rules.Package.addr
            ?embedding
            (Scope.modes scope)
            at
            ~pkg_entry
            ~locks:scope.locks
            ~slot_is_mut:ps.slot_is_mut
            ~content_ty:ps.ty
            ~ptr_ty
            ~name
            ~loc;
        if not fields
        then addr_node
        else (
          let addr_expr =
            address
              (expr_node ~loc:root_loc (Deref addr_node) ps.ty)
              ~held:(Some held)
          in
          if not scope.check_modes
          then addr_expr
          else (
            match addr_expr.desc with
            | Error _ -> addr_expr
            | _ ->
              (match
                 Package_sig.require_sized_result t scope.program.type_env ps.ty
               with
               | Ok () -> addr_expr
               | Error error ->
                 ignore
                   (Scope.report
                      scope
                      (Typecheck_error.unification_error ~loc error)
                    : Error_sink.Reported.t);
                 expr_node ~loc (Error [ addr_expr ]) Type.error))))
  | Local { entry; mut_; sealed_modality } ->
    let sealed_held =
      Option.map sealed_modality ~f:(fun { stage; provenance; access = _ } ->
        { Mode_arg.Const.stage; provenance })
    in
    let access =
      if mut_
      then Option.map sealed_modality ~f:(fun sm -> sm.access)
      else Some Mode.Access.Read_only
    in
    Uses.address_local_entry
      ?sealed_held
      ?access
      t
      scope
      ~at
      ~loc
      ~root_loc
      ~name
      entry
      ~address
      ~not_addressable
;;

let elaborate_package_sig (scope : Scope.t) (mty : Syntax.Module_type.t) ~loc
  : (Type.package_sig, Typecheck_error.t) Result.t
  =
  let pkg_ty_expr = Located.create ~loc (Syntax.Type_expr.Package mty) in
  match Scope.elaborate_resolved scope pkg_ty_expr with
  | Error err -> Error err
  | Ok (ty, _) ->
    (match Type.canonical_ty ty with
     | TPackage psig -> Ok psig
     | _ -> Error (Typecheck_error.create ~loc Package_type_unknown))
;;

let elaborate_local_mty t (scope : Scope.t) (mty : Syntax.Module_type.t)
  : Compiled_sig.t
  =
  Compiled_sig_elab.elaborate
    ~viewpoint:scope.module_
    ~report:(Scope.report scope)
    ~local_lookup:(Scope.local_lookup scope)
    t
    scope.program
    scope.module_
    mty
;;

let make_match_callbacks
  ?(on_error = fun () -> ())
  ?reported_at_argument
  (cb : Callbacks.t)
  t
  (scope : Scope.t)
  ~(at : Mode_rules.Expected.t)
  ~(pkg_mode : Mode.Var.t option)
  : Local_module.Match_callbacks.t
  =
  let modes = Scope.modes scope in
  let sig_cb : Sig_match.Callbacks.t =
    { toplevel_scope =
        (fun t program viewpoint ->
          Code_scope.toplevel_scope
            t
            program
            viewpoint
            ~level:0
            ~in_expect_test:false)
    ; checking_code = Code_scope.checking_code
    ; seen_toplevel_entry = cb.seen_toplevel_entry
    }
  in
  let report (err : Typecheck_error.t) =
    on_error ();
    let err =
      match reported_at_argument with
      | Some (loc, param) ->
        Typecheck_error.create
          ~loc
          (In_implicit_argument
             { error = err.kind; param; declared_at = err.loc })
      | None -> err
    in
    ignore (Scope.report scope err : Error_sink.Reported.t)
  in
  let check_val_type
    ~name
    binding
    ~expected_ty
    ~mut_
    ~stage
    ~provenance
    ~access
    ~loc
    =
    let is_mut =
      match (binding : Local_module.Value_binding.t) with
      | Local { mut_; entry; _ } -> mut_ && Option.is_some entry.held
      | Package_slot ps -> ps.mut_
      | Toplevel { toplevel; mut_; _ } ->
        mut_ && Toplevel_binding.is_mut toplevel
    in
    if mut_ && not is_mut
    then
      report
        (Typecheck_error.create
           ~loc
           (Signature_not_mutable { name; defined_at = loc }))
    else if mut_
    then (
      let got_ty, held_opt =
        match (binding : Local_module.Value_binding.t) with
        | Local { entry; sealed_modality; _ } ->
          let ty = Uses.instantiate_entry t scope entry ~loc in
          let held =
            match sealed_modality with
            | Some { stage; provenance; access } ->
              Some
                (Mode_rules.annotated_sig modes ~stage ~provenance ~access ~loc)
            | None -> Option.map entry.held ~f:(fun h -> (h :> Mode.Var.t))
          in
          ty, held
        | Package_slot ps ->
          let held =
            Mode_rules.annotated_sig
              modes
              ~stage:ps.stage
              ~provenance:ps.provenance
              ~access:ps.access
              ~loc
          in
          ps.ty, Some held
        | Toplevel { toplevel; seals; sealed_ty; sealed_modality; _ } ->
          (match cb.seen_toplevel_entry t scope toplevel ~seals ~loc with
           | Error err ->
             report err;
             Type.error, None
           | Ok entry ->
             let ty =
               Option.value_map
                 sealed_ty
                 ~default:(Uses.instantiate_entry t scope entry ~loc)
                 ~f:(Scope.instantiate ~at:loc t scope)
             in
             let held =
               match sealed_modality with
               | Some { stage; provenance; access } ->
                 Some
                   (Mode_rules.annotated_sig
                      modes
                      ~stage
                      ~provenance
                      ~access
                      ~loc)
               | None -> Option.map entry.held ~f:(fun h -> (h :> Mode.Var.t))
             in
             ty, held)
      in
      ignore (Scope.unifies t scope ~ty1:got_ty ~ty2:expected_ty ~loc : bool);
      Option.iter held_opt ~f:(fun held ->
        Mode_rules.Package.check_mut_modality
          modes
          ~held
          ~ty:expected_ty
          ~stage
          ~provenance
          ~access
          ~name
          ~loc))
    else
      Mode_rules.Package.check_val_modality
        modes
        ~ty:expected_ty
        ~stage
        ~provenance
        ~access
        ~name
        ~loc
        (fun val_at ->
           match local_value_expr cb t scope ~at:val_at ~loc ~name binding with
           | Error err -> report err
           | Ok expr ->
             ignore
               (Scope.subtypes t scope ~lower:expr.ty ~upper:expected_ty ~loc
                : bool))
  in
  let pack_val ~name binding ~expected_ty ~stage ~provenance ~access ~loc =
    let pkg_mode =
      Option.value_exn pkg_mode ~message:"pack_val called without pkg_mode"
    in
    let unsized_mut_snapshot =
      let is_mut_binding =
        match (binding : Local_module.Value_binding.t) with
        | Package_slot ps -> ps.slot_is_mut
        | Toplevel { toplevel; mut_; _ } ->
          mut_ || Toplevel_binding.is_mut toplevel
        | Local { entry; mut_; _ } -> mut_ || Option.is_some entry.held
      in
      if not is_mut_binding
      then false
      else (
        match
          Package_sig.require_sized_result t scope.program.type_env expected_ty
        with
        | Ok () -> false
        | Error error ->
          report (Typecheck_error.unification_error ~loc error);
          true)
    in
    Mode_rules.Package.pack_val
      modes
      at
      ~pkg_mode
      ~ty:expected_ty
      ~stage
      ~provenance
      ~access
      ~name
      ~loc
      (fun slot_at ->
         match local_value_expr cb t scope ~at:slot_at ~loc ~name binding with
         | Error err ->
           report err;
           expr_node ~loc (Error []) Type.error
         | Ok expr ->
           if unsized_mut_snapshot
           then expr_node ~loc (Error [ expr ]) Type.error
           else if Scope.subtypes t scope ~lower:expr.ty ~upper:expected_ty ~loc
           then expr
           else expr_node ~loc (Error [ expr ]) Type.error)
  in
  let pack_mut ~name binding ~expected_ty ~stage ~provenance ~access ~loc =
    let pkg_mode =
      Option.value_exn pkg_mode ~message:"pack_mut called without pkg_mode"
    in
    match (binding : Local_module.Value_binding.t) with
    | Local { entry; mut_; sealed_modality } ->
      (match mut_, entry.held, entry.binder with
       | true, Some entry_held, Local ident ->
         if Uses.crosses_stage_lock scope entry
         then (
           report
             (Typecheck_error.create
                ~loc
                (Mutable_used_outside_its_code
                   { name; var_level = entry.level; used_at = scope.level }));
           Typed.Expr.Mut_target.Local ident)
         else (
           let got_ty = Uses.instantiate_entry t scope entry ~loc in
           ignore
             (Scope.unifies t scope ~ty1:got_ty ~ty2:expected_ty ~loc : bool);
           let held =
             match sealed_modality with
             | Some { stage; provenance; access } ->
               Mode_rules.annotated_sig modes ~stage ~provenance ~access ~loc
             | None -> (entry_held :> Mode.Var.t)
           in
           Mode_rules.Package.pack_local_mut
             modes
             at
             ~pkg_mode
             ~entry
             ~held
             ~locks:scope.locks
             ~ty:expected_ty
             ~stage
             ~provenance
             ~access
             ~name
             ~loc;
           Typed.Expr.Mut_target.Local ident)
       | _ ->
         report
           (Typecheck_error.create
              ~loc
              (Signature_not_mutable { name; defined_at = loc }));
         Typed.Expr.Mut_target.Local
           (Typed.Ident.fresh scope.program.stamps name))
    | Toplevel { toplevel; seals; sealed_ty; mut_; sealed_modality } ->
      if (not mut_) || not (Toplevel_binding.is_mut toplevel)
      then (
        report
          (Typecheck_error.create
             ~loc
             (Signature_not_mutable { name; defined_at = loc }));
        Typed.Expr.Mut_target.Toplevel toplevel.ident)
      else (
        (match cb.seen_toplevel_entry t scope toplevel ~seals ~loc with
         | Error err -> report err
         | Ok entry ->
           let got_ty =
             Option.value_map
               sealed_ty
               ~default:(Uses.instantiate_entry t scope entry ~loc)
               ~f:(Scope.instantiate ~at:loc t scope)
           in
           ignore
             (Scope.unifies t scope ~ty1:got_ty ~ty2:expected_ty ~loc : bool);
           let (), _ =
             Mode_rules.evaluate
               modes
               at
               ~loc
               ~why:(sprintf "mutable %s is packed into a module package" name)
               (fun tl_at ->
                  Mode_rules.use
                    modes
                    tl_at
                    entry
                    ~locks:scope.locks
                    ~by_symbol:false
                    ~toplevel:true
                    ~name
                    ~loc)
           in
           let held_opt =
             match sealed_modality with
             | Some { stage; provenance; access } ->
               Some
                 (Mode_rules.annotated_sig
                    modes
                    ~stage
                    ~provenance
                    ~access
                    ~loc)
             | None -> Option.map entry.held ~f:(fun h -> (h :> Mode.Var.t))
           in
           (match held_opt with
            | Some held ->
              Mode_rules.Package.pack_mut
                modes
                ~pkg_mode
                ~held
                ~ty:expected_ty
                ~stage
                ~provenance
                ~access
                ~name
                ~loc
            | None ->
              Mode_rules.Package.pack_mut_pkg_mode modes ~pkg_mode ~name ~loc));
        Typed.Expr.Mut_target.Toplevel toplevel.ident)
    | Package_slot ps ->
      if not ps.mut_
      then (
        report
          (Typecheck_error.create
             ~loc
             (Signature_not_mutable { name; defined_at = loc }));
        Typed.Expr.Mut_target.Local
          (Typed.Ident.fresh scope.program.stamps name))
      else if Uses.crosses_stage_lock scope ps.pkg_entry
      then (
        report
          (Typecheck_error.create
             ~loc
             (Mutable_used_outside_its_code
                { name; var_level = ps.pkg_entry.level; used_at = scope.level }));
        Typed.Expr.Mut_target.Local
          (Typed.Ident.fresh scope.program.stamps name))
      else (
        match resolve_entry_var_ref scope ~name ~loc ps.pkg_entry with
        | Error err ->
          report err;
          Typed.Expr.Mut_target.Local
            (Typed.Ident.fresh scope.program.stamps name)
        | Ok (pkg_entry, pkg_var_ref, embedding) ->
          let pkg_expr =
            expr_node ~loc (Var (pkg_var_ref, [])) pkg_entry.scheme
          in
          ignore (Scope.unifies t scope ~ty1:ps.ty ~ty2:expected_ty ~loc : bool);
          let (), pkg_use_mode =
            Mode_rules.evaluate
              modes
              at
              ~loc
              ~why:(sprintf "mutable %s is packed into a module package" name)
              (fun pkg_at ->
                 Mode_rules.use
                   ?embedding
                   modes
                   pkg_at
                   pkg_entry
                   ~locks:scope.locks
                   ~by_symbol:false
                   ~toplevel:false
                   ~name
                   ~loc)
          in
          let held =
            Mode_rules.annotated_sig
              modes
              ~stage:ps.stage
              ~provenance:ps.provenance
              ~access:ps.access
              ~loc
          in
          Mode_rules.Package.pack_mut
            ~cell_mode:pkg_use_mode
            modes
            ~pkg_mode
            ~held
            ~ty:expected_ty
            ~stage
            ~provenance
            ~access
            ~name
            ~loc;
          Typed.Expr.Mut_target.Package_slot
            { pkg = pkg_expr
            ; index = ps.index
            ; slot_kinds = ps.pkg_slots
            ; content_ty = ps.ty
            })
  in
  let pack_exn (binding : Local_module.Exn_binding.t) ~loc =
    match binding with
    | Static (cn, _) -> Typed.Expr.Exn_source.Static cn
    | Local { tag_entry; ctor } ->
      (match resolve_entry_var_ref scope ~name:ctor.name ~loc tag_entry with
       | Error err ->
         report err;
         Typed.Expr.Exn_source.Static
           (Canonical_name.create (Module_path.program []) ctor.name)
       | Ok (tag_entry, tag_var_ref, embedding) ->
         let (), _ =
           Mode_rules.evaluate
             modes
             at
             ~loc
             ~why:
               (sprintf
                  "exception %s is packed into a module package"
                  ctor.name)
             (fun tag_at ->
                Mode_rules.use
                  ?embedding
                  modes
                  tag_at
                  tag_entry
                  ~locks:scope.locks
                  ~by_symbol:false
                  ~toplevel:false
                  ~name:ctor.name
                  ~loc)
         in
         Typed.Expr.Exn_source.Local tag_var_ref)
    | Package_slot ps ->
      (match
         resolve_entry_var_ref scope ~name:ps.ctor.name ~loc ps.pkg_entry
       with
       | Error err ->
         report err;
         Typed.Expr.Exn_source.Static
           (Canonical_name.create (Module_path.program []) ps.ctor.name)
       | Ok (pkg_entry, pkg_var_ref, embedding) ->
         let pkg_expr =
           expr_node ~loc (Var (pkg_var_ref, [])) pkg_entry.scheme
         in
         let (), _ =
           Mode_rules.evaluate
             modes
             at
             ~loc
             ~why:
               (sprintf
                  "exception %s is packed into a module package"
                  ps.ctor.name)
             (fun pkg_at ->
                Mode_rules.use
                  ?embedding
                  modes
                  pkg_at
                  pkg_entry
                  ~locks:scope.locks
                  ~by_symbol:false
                  ~toplevel:false
                  ~name:ps.ctor.name
                  ~loc)
         in
         Typed.Expr.Exn_source.Package_slot
           { pkg = pkg_expr; index = ps.index; slot_kinds = ps.pkg_slots })
  in
  { Local_module.Match_callbacks.match_static =
      (fun static_mod compiled ~loc ->
        Sig_match.match_sig
          ~report:(fun _ err -> report err)
          ~loc
          sig_cb
          t
          scope.program
          ~viewpoint:scope.module_
          ~path:None
          static_mod
          compiled)
  ; match_implicits =
      Sig_match.match_implicits
        ~report:(fun _ err -> report err)
        sig_cb
        t
        scope.program
        ~viewpoint:scope.module_
  ; equivalent_module_types =
      (fun a b ->
        Sig_match.equivalent_module_types
          t
          scope.program
          ~viewpoint:scope.module_
          ~rank:scope.rank
          a
          b)
  ; check_val_type
  ; pack_val
  ; pack_mut
  ; pack_exn
  ; report
  }
;;

let module_application (me : Syntax.Module_expr.t) =
  let rec collect (me : Syntax.Module_expr.t) acc =
    match me.txt with
    | Apply (f, arg) -> collect f (arg :: acc)
    | Path path -> Some (path.txt, acc)
    | Struct _ | Unpack _ | Constrained _ -> None
  in
  collect me []
;;

let rec local_path scope (path : Syntax.Decl_path.t) =
  let has_local_argument =
    List.exists ~f:(function
      | Syntax.Path.Segment.Apply (_, args) ->
        List.exists args ~f:(local_path scope)
      | Name _ | Struct_arg _ -> false)
  in
  match path with
  | Path (first :: _ as segments) ->
    Option.is_some
      (Scope.find_local_module scope (Syntax.Path.Segment.name first))
    || has_local_argument segments
  | Root segments -> has_local_argument segments
  | Path [] | Resolved _ | Resolved_module _ -> false
;;

let projected_application ~loc (path : Syntax.Decl_path.t) =
  let expr txt : Syntax.Module_expr.t = { txt; loc } in
  let of_path txt = expr (Path { txt; loc }) in
  let split segments make =
    let rec loop prefix = function
      | Syntax.Path.Segment.Apply (fn, args) :: rest ->
        let base =
          of_path (make (List.rev (Syntax.Path.Segment.Name fn :: prefix)))
        in
        let applied =
          List.fold args ~init:base ~f:(fun fn arg ->
            expr (Apply (fn, of_path arg)))
        in
        Some (applied, rest)
      | segment :: rest -> loop (segment :: prefix) rest
      | [] -> None
    in
    loop [] segments
  in
  match path with
  | Path segments -> split segments (fun p -> Syntax.Decl_path.Path p)
  | Root segments -> split segments (fun p -> Syntax.Decl_path.Root p)
  | Resolved _ | Resolved_module _ -> None
;;

let rec uses_local_module scope (me : Syntax.Module_expr.t) =
  match me.txt with
  | Path path -> local_path scope path.txt
  | Apply (fn, arg) -> uses_local_module scope fn || uses_local_module scope arg
  | Constrained (inner, _) -> uses_local_module scope inner
  | Struct _ | Unpack _ -> false
;;

let rec module_expr_to_decl_path (me : Syntax.Module_expr.t)
  : Syntax.Decl_path.t option
  =
  match module_application me with
  | None -> None
  | Some (base, []) -> Some base
  | Some (base, args) ->
    let arg_paths = List.map args ~f:module_expr_to_decl_path |> Option.all in
    let apply_last segs arg_paths =
      match List.rev segs with
      | Syntax.Path.Segment.Name fname :: rev_prefix ->
        Some
          (List.rev
             (Syntax.Path.Segment.Apply (fname, arg_paths) :: rev_prefix))
      | Syntax.Path.Segment.Apply (fname, existing) :: rev_prefix ->
        Some
          (List.rev
             (Syntax.Path.Segment.Apply (fname, existing @ arg_paths)
              :: rev_prefix))
      | Struct_arg _ :: _ | [] -> None
    in
    (match base, arg_paths with
     | Path segs, Some arg_paths ->
       Option.map (apply_last segs arg_paths) ~f:(fun segs ->
         Syntax.Decl_path.Path segs)
     | Root segs, Some arg_paths ->
       Option.map (apply_last segs arg_paths) ~f:(fun segs ->
         Syntax.Decl_path.Root segs)
     | _ -> None)
;;

let rec struct_items_have_fresh_types (items : Syntax.Toplevel.t list) : bool =
  List.exists items ~f:(fun item ->
    let item, _ = Syntax.Toplevel.unattributed item in
    match item.txt with
    | Type { kind = Alias _; _ }
    | Let _
    | Let_nonrec _
    | Let_mut _
    | External _
    | Attribute _
    | Module_type _
    | Module_alias (_, None, _) -> false
    | Module (_, sub_items) -> struct_items_have_fresh_types sub_items
    | Type
        { kind =
            ( Variant _
            | Record _
            | Abstract
            | Abstract_unsized
            | Splice _
            | Malformed _ )
        ; _
        }
    | Exception _ | Malformed_exception _ | Sealed_module _
    | Module_alias (_, Some _, _)
    | Module_apply _
    | Implicit_module _
    | Functor _
    | Module_splice _
    | Include _
    | Expect_test _
    | Bench _
    | Apply _
    | Include_apply _
    | Default_apply _
    | Apply_rest _ -> true
    | Attributed _ -> assert false)
;;

let rec compiled_sig_has_fresh_types (sig_ : Compiled_sig.t) : bool =
  match sig_ with
  | Functor { params; result; _ } ->
    List.exists params ~f:(fun (p : Compiled_sig.Param.t) ->
      compiled_sig_has_fresh_types p.sig_)
    || compiled_sig_has_fresh_types result
  | Sig { items; _ } ->
    List.exists items ~f:(function
      | Compiled_sig.Item.Type { decl = { kind = Alias _; _ }; _ } -> false
      | Type
          { decl =
              { kind = Abstract | Abstract_unsized | Variant _ | Record _; _ }
          ; _
          } -> true
      | Module { sig_; _ } -> compiled_sig_has_fresh_types sig_
      | Implicit_module { implicit_params; sig_; _ } ->
        List.exists implicit_params ~f:(fun (p : Compiled_sig.Param.t) ->
          compiled_sig_has_fresh_types p.sig_)
        || compiled_sig_has_fresh_types sig_
      | Val _ | Exception _ | Module_type _ | Module_alias _ -> false)
;;

let enter_fresh_scope (scope : Scope.t) : Scope.t =
  { scope with
    rank = scope.rank + 1
  ; pending_splices = Pending_splices.create ()
  ; pending_implicits = Pending_implicits.create ()
  }
;;

let rec check_local_struct_items
  (cb : Callbacks.t)
  t
  (scope : Scope.t)
  ~(at : Mode_rules.Expected.t)
  ~(struct_path : Module_path.t)
  ~(lm : Local_module.t)
  (items : Syntax.Toplevel.t list)
  ~(k : Scope.t -> Local_module.t -> Typed.Expr.t)
  : Typed.Expr.t
  =
  (* A struct's items are not part of an enclosing coroutine's control flow. *)
  let scope_with_struct lm =
    { scope with local_struct = Some lm; yield_target = Outside }
  in
  match items with
  | [] -> k scope lm
  | item :: rest ->
    let item, _attrs = Syntax.Toplevel.unattributed item in
    let item_loc = item.loc in
    (match item.txt with
     | Attribute _ ->
       check_local_struct_items cb t scope ~at ~struct_path ~lm rest ~k
     | Type decl ->
       let cn = Canonical_name.create struct_path decl.name.txt in
       let lm_for_check =
         if decl.nonrec_
         then lm
         else { lm with types = Map.set lm.types ~key:decl.name.txt ~data:cn }
       in
       let checked_res =
         Type_env.declare_local_syntax_type
           ~local_lookup:(Scope.local_lookup (scope_with_struct lm_for_check))
           ~report:(Scope.report scope)
           scope.program.type_env
           scope.module_
           cn
           decl
       in
       let lm =
         match checked_res with
         | Error _ ->
           { lm with types = Map.set lm.types ~key:decl.name.txt ~data:cn }
         | Ok checked ->
           let constructors =
             match checked.kind with
             | Variant ctors ->
               List.foldi ctors ~init:lm.constructors ~f:(fun idx m c ->
                 Map.set
                   m
                   ~key:c.name
                   ~data:(Canonical_name.create struct_path c.name, idx))
             | Abstract | Abstract_unsized | Alias _ | Record _ ->
               lm.constructors
           in
           let fields =
             match checked.kind with
             | Record fs ->
               List.foldi fs ~init:lm.fields ~f:(fun idx m f ->
                 Map.set
                   m
                   ~key:f.name
                   ~data:(Canonical_name.create struct_path f.name, idx))
             | Abstract | Abstract_unsized | Alias _ | Variant _ -> lm.fields
           in
           { lm with
             types = Map.set lm.types ~key:decl.name.txt ~data:cn
           ; constructors
           ; fields
           }
       in
       check_local_struct_items cb t scope ~at ~struct_path ~lm rest ~k
     | Exception (ename, arg_tys) ->
       let cn = Canonical_name.create struct_path ename.txt in
       let local_lookup = Scope.local_lookup (scope_with_struct lm) in
       let args_res =
         List.map arg_tys ~f:(fun (arg : Syntax.Type_expr.t) ->
           let%bind.Result ty, modality =
             match arg.txt with
             | Modality (inner, mode) ->
               let%bind.Result modality =
                 Type_decl_check.member_modality ~params:[] mode
               in
               let%map.Result ty =
                 Type_env.elaborate_viewed_declared
                   ~local_lookup
                   scope.program.type_env
                   scope.module_
                   inner
                   ~viewpoint:scope.module_
               in
               ty, modality
             | _ ->
               let%map.Result ty =
                 Type_env.elaborate_viewed_declared
                   ~local_lookup
                   scope.program.type_env
                   scope.module_
                   arg
                   ~viewpoint:scope.module_
               in
               ty, Member_modality.Id
           in
           match
             Type_env.with_viewpoint
               scope.program.type_env
               scope.module_
               (fun () ->
                  Package_sig.require_sized_result t scope.program.type_env ty)
           with
           | Ok () -> Ok (ty, modality)
           | Error err ->
             Error (Typecheck_error.unification_error ~loc:arg.loc err))
         |> Result.all
       in
       let args, modalities =
         match args_res with
         | Ok pairs -> List.unzip pairs
         | Error err ->
           ignore (Scope.report scope err : Error_sink.Reported.t);
           ( List.map arg_tys ~f:(fun _ -> Type.error)
           , List.map arg_tys ~f:(fun _ -> Member_modality.Id) )
       in
       let ctor : Signature.Constructor.t =
         { name = ename.txt; args; modalities }
       in
       let modes = Scope.modes scope in
       let fresh_exn_expr, tag_mode =
         Mode_rules.evaluate
           modes
           at
           ~loc:item_loc
           ~why:(sprintf "local exception %s is declared" ename.txt)
           (fun _ ->
              expr_node ~loc:item_loc (Fresh_exn { name = cn }) Type.exn_tag)
       in
       let tag_ident =
         Program_env.bind
           scope.program
           (Source.Binder.Name
              (Located.create ~loc:ename.loc (ename.txt ^ "_exn")))
           Type.exn_tag
           ~level:scope.level
       in
       let tag_entry =
         Scope.entry
           scope
           ~ident:tag_ident
           ~scheme:Type.exn_tag
           ~mode:(Binding.of_mode tag_mode)
       in
       let lm =
         { lm with
           exceptions =
             Map.set
               lm.exceptions
               ~key:ename.txt
               ~data:(Local { tag_entry; ctor })
         }
       in
       let in_ =
         check_local_struct_items cb t scope ~at ~struct_path ~lm rest ~k
       in
       expr_node
         ~loc:item_loc
         (Let
            { ident = tag_ident
            ; args = []
            ; annots = []
            ; result_annot = None
            ; mode = None
            ; generalized = false
            ; yielding = false
            ; body = fresh_exn_expr
            ; in_
            })
         in_.ty
     | Let (vname, implicit_params, args, annot, rhs) ->
       if not (List.is_empty implicit_params)
       then (
         ignore
           (Scope.report
              scope
              (Typecheck_error.create
                 ~loc:item_loc
                 (Local_module_unsupported "Implicit function declarations"))
            : Error_sink.Reported.t);
         check_local_struct_items cb t scope ~at ~struct_path ~lm rest ~k)
       else
         cb.let_type_k
           t
           (scope_with_struct lm)
           ~at
           ~loc:item_loc
           ~nonrec_:false
           ~binder:(Source.Binder.Name vname)
           ~args:(List.map args ~f:Source.Expr.binding)
           ~annot:annot.ty
           ~mode_annot:annot.mode
           ~body:(Source.Expr.Syntax rhs)
           ~k:(fun entry_opt ->
             let lm =
               match entry_opt with
               | Some entry ->
                 { lm with
                   values =
                     Map.set
                       lm.values
                       ~key:vname.txt
                       ~data:
                         (Local { entry; mut_ = false; sealed_modality = None })
                 }
               | None -> lm
             in
             check_local_struct_items cb t scope ~at ~struct_path ~lm rest ~k)
     | Let_nonrec (vname, implicit_params, args, annot, rhs) ->
       if not (List.is_empty implicit_params)
       then (
         ignore
           (Scope.report
              scope
              (Typecheck_error.create
                 ~loc:item_loc
                 (Local_module_unsupported "Implicit function declarations"))
            : Error_sink.Reported.t);
         check_local_struct_items cb t scope ~at ~struct_path ~lm rest ~k)
       else
         cb.let_type_k
           t
           (scope_with_struct lm)
           ~at
           ~loc:item_loc
           ~nonrec_:true
           ~binder:(Source.Binder.Name vname)
           ~args:(List.map args ~f:Source.Expr.binding)
           ~annot:annot.ty
           ~mode_annot:annot.mode
           ~body:(Source.Expr.Syntax rhs)
           ~k:(fun entry_opt ->
             let lm =
               match entry_opt with
               | Some entry ->
                 { lm with
                   values =
                     Map.set
                       lm.values
                       ~key:vname.txt
                       ~data:
                         (Local { entry; mut_ = false; sealed_modality = None })
                 }
               | None -> lm
             in
             check_local_struct_items cb t scope ~at ~struct_path ~lm rest ~k)
     | Let_mut (vname, annot, rhs) ->
       cb.let_mut_type_k
         t
         (scope_with_struct lm)
         ~at
         ~loc:item_loc
         ~binder:(Source.Binder.Name vname)
         ~annot:annot.ty
         ~held_annot:annot.mode
         ~body:(Source.Expr.Syntax rhs)
         ~k:(fun entry_opt ->
           let lm =
             match entry_opt with
             | Some entry ->
               { lm with
                 values =
                   Map.set
                     lm.values
                     ~key:vname.txt
                     ~data:
                       (Local { entry; mut_ = true; sealed_modality = None })
               }
             | None -> lm
           in
           check_local_struct_items cb t scope ~at ~struct_path ~lm rest ~k)
     | Module (mname, sub_items) ->
       let sub_path = Module_path.child struct_path (Name mname.txt) in
       let sub_init = Local_module.empty ~path:sub_path () in
       check_local_struct_items
         cb
         t
         { (scope_with_struct lm) with locals = Env.snapshot scope.locals }
         ~at
         ~struct_path:sub_path
         ~lm:sub_init
         sub_items
         ~k:(fun _sub_scope sub_lm ->
           let scope = Scope.add_local_module scope mname.txt sub_lm in
           let lm =
             { lm with
               submodules = Map.set lm.submodules ~key:mname.txt ~data:sub_lm
             }
           in
           check_local_struct_items cb t scope ~at ~struct_path ~lm rest ~k)
     | Sealed_module (mname, sub_mty, Struct sub_items) ->
       let sub_path = Module_path.child struct_path (Name mname.txt) in
       let sub_init = Local_module.empty ~path:sub_path () in
       check_local_struct_items
         cb
         t
         { (scope_with_struct lm) with locals = Env.snapshot scope.locals }
         ~at
         ~struct_path:sub_path
         ~lm:sub_init
         sub_items
         ~k:(fun sub_scope sub_lm ->
           let compiled = elaborate_local_mty t sub_scope sub_mty in
           let sealed_id = Fresh.id t in
           let match_cb =
             make_match_callbacks cb t sub_scope ~at ~pkg_mode:None
           in
           let sealed_sub =
             Local_module.seal
               ~find_outer_local:(Scope.find_local_module_by_path sub_scope)
               t
               scope.program
               ~viewpoint:scope.module_
               ~rank:scope.rank
               ~loc:item_loc
               ~local_id:sealed_id
               ~name:mname.txt
               match_cb
               ~source:sub_lm
               compiled
           in
           let scope = Scope.add_local_module scope mname.txt sealed_sub in
           let lm =
             { lm with
               submodules =
                 Map.set lm.submodules ~key:mname.txt ~data:sealed_sub
             }
           in
           check_local_struct_items cb t scope ~at ~struct_path ~lm rest ~k)
     | Module_alias (mname, mty_opt, target_path) ->
       let target_me =
         Located.create
           ~loc:target_path.loc
           (Syntax.Module_expr.Path target_path)
       in
       with_mod_expr
         ~bump_rank:false
         cb
         t
         (scope_with_struct lm)
         ~at
         ~name:mname.txt
         ~mty:mty_opt
         ~mod_expr:target_me
         ~k:(fun _sub_scope sub_lm ~created_fresh_types:_ ->
           let scope = Scope.add_local_module scope mname.txt sub_lm in
           let lm =
             { lm with
               submodules = Map.set lm.submodules ~key:mname.txt ~data:sub_lm
             }
           in
           check_local_struct_items cb t scope ~at ~struct_path ~lm rest ~k)
     | Module_type (mtname, mt_syntax) ->
       let compiled = elaborate_local_mty t (scope_with_struct lm) mt_syntax in
       let lm =
         { lm with
           module_types = Map.set lm.module_types ~key:mtname.txt ~data:compiled
         }
       in
       check_local_struct_items cb t scope ~at ~struct_path ~lm rest ~k
     | External _
     | Functor _
     | Module_apply _
     | Implicit_module _
     | Module_splice _
     | Include _
     | Apply _
     | Include_apply _
     | Default_apply _
     | Apply_rest _
     | Sealed_module (_, _, Interface_stub)
     | Malformed_exception _ | Expect_test _ | Bench _ ->
       ignore
         (Scope.report
            scope
            (Typecheck_error.create
               ~loc:item_loc
               (Local_module_unsupported "This declaration"))
          : Error_sink.Reported.t);
       check_local_struct_items cb t scope ~at ~struct_path ~lm rest ~k
     | Attributed _ -> assert false)

and with_mod_expr
  ?(bump_rank = true)
  (cb : Callbacks.t)
  t
  (scope : Scope.t)
  ~(at : Mode_rules.Expected.t)
  ~(name : string)
  ~(mty : Syntax.Module_type.t option)
  ~(mod_expr : Syntax.Module_expr.t)
  ~(k : Scope.t -> Local_module.t -> created_fresh_types:bool -> Typed.Expr.t)
  : Typed.Expr.t
  =
  let loc = mod_expr.loc in
  let maybe_seal cur_scope lm ~created_fresh_types ~seal_mty =
    match seal_mty with
    | None -> k cur_scope lm ~created_fresh_types
    | Some seal_mty ->
      let compiled = elaborate_local_mty t cur_scope seal_mty in
      let seal_fresh = compiled_sig_has_fresh_types compiled in
      let next_fresh = created_fresh_types || seal_fresh in
      let sealed_scope =
        if bump_rank && next_fresh && not created_fresh_types
        then enter_fresh_scope cur_scope
        else cur_scope
      in
      let inner_rank = sealed_scope.rank in
      let local_id = Fresh.id t in
      let match_cb =
        make_match_callbacks cb t sealed_scope ~at ~pkg_mode:None
      in
      let sealed_lm =
        Local_module.seal
          ~find_outer_local:(Scope.find_local_module_by_path sealed_scope)
          t
          scope.program
          ~viewpoint:scope.module_
          ~rank:inner_rank
          ~loc:seal_mty.loc
          ~local_id
          ~name
          match_cb
          ~source:lm
          compiled
      in
      k sealed_scope sealed_lm ~created_fresh_types:next_fresh
  in
  match mod_expr.txt with
  | Constrained (inner_me, inner_mty) ->
    (match mty with
     | None ->
       with_mod_expr
         ~bump_rank
         cb
         t
         scope
         ~at
         ~name
         ~mty:(Some inner_mty)
         ~mod_expr:inner_me
         ~k
     | Some outer_mty ->
       with_mod_expr
         ~bump_rank
         cb
         t
         scope
         ~at
         ~name
         ~mty:(Some inner_mty)
         ~mod_expr:inner_me
         ~k:(fun cur_scope lm ~created_fresh_types ->
           maybe_seal
             cur_scope
             lm
             ~created_fresh_types
             ~seal_mty:(Some outer_mty)))
  | Unpack (e, unpack_mty_opt) ->
    let modes = Scope.modes scope in
    let e_typed, pkg_mode, psig_opt, seal_mty =
      match unpack_mty_opt, mty with
      | Some um, outer ->
        let expected_psig, seal_mty =
          match elaborate_package_sig scope um ~loc:um.loc with
          | Ok psig -> Some psig, outer
          | Error err ->
            ignore (Scope.report scope err : Error_sink.Reported.t);
            None, None
        in
        let e_typed, pkg_mode =
          Mode_rules.evaluate
            modes
            at
            ~loc
            ~why:"the module package is unpacked"
            (fun e_at ->
               match expected_psig with
               | Some psig ->
                 cb.check_expr
                   t
                   scope
                   ~at:e_at
                   ~expr:(Source.Expr.Syntax e)
                   ~ty:(Type.TPackage psig)
               | None ->
                 cb.expr_type t scope ~at:e_at ~expr:(Source.Expr.Syntax e))
        in
        e_typed, pkg_mode, expected_psig, seal_mty
      | None, outer ->
        let e_typed, pkg_mode =
          Mode_rules.evaluate
            modes
            at
            ~loc
            ~why:"the module package is unpacked"
            (fun e_at ->
               cb.expr_type t scope ~at:e_at ~expr:(Source.Expr.Syntax e))
        in
        let psig_opt, seal_mty =
          match Type.canonical_ty e_typed.ty with
          | TPackage psig -> Some psig, outer
          | ty when Type.is_error ty -> None, None
          | TVar _ ->
            (match outer with
             | Some om ->
               (match elaborate_package_sig scope om ~loc:om.loc with
                | Ok psig ->
                  ignore
                    (Scope.subtypes
                       t
                       scope
                       ~lower:e_typed.ty
                       ~upper:(Type.TPackage psig)
                       ~loc:e.loc
                     : bool);
                  Some psig, None
                | Error err ->
                  ignore (Scope.report scope err : Error_sink.Reported.t);
                  None, None)
             | None ->
               ignore
                 (Scope.report
                    scope
                    (Typecheck_error.create ~loc:e.loc Unpack_type_unknown)
                  : Error_sink.Reported.t);
               None, None)
          | _ ->
            ignore
              (Scope.report
                 scope
                 (Typecheck_error.create
                    ~loc:e.loc
                    (Not_a_package { got = Type.to_string_hum e_typed.ty }))
               : Error_sink.Reported.t);
            None, None
        in
        e_typed, pkg_mode, psig_opt, seal_mty
    in
    let inner_scope = if bump_rank then enter_fresh_scope scope else scope in
    let inner_rank = inner_scope.rank in
    let pkg_ident =
      Program_env.bind
        scope.program
        (Source.Binder.Name (Located.create ~loc (name ^ "_pkg")))
        e_typed.ty
        ~level:scope.level
    in
    let pkg_entry =
      Scope.entry
        scope
        ~ident:pkg_ident
        ~scheme:e_typed.ty
        ~mode:(Binding.of_mode pkg_mode)
    in
    let local_id = Fresh.id t in
    let lm =
      match psig_opt with
      | Some psig ->
        Local_module.of_package_sig
          ~find_outer_local:(Scope.find_local_module_by_path inner_scope)
          t
          scope.program.type_env
          ~enclosing:scope.module_
          ~local_id
          ~name
          ~rank:inner_rank
          ~pkg_entry
          psig
      | None ->
        Local_module.empty
          ~path:(Module_path.local ~id:local_id ~name ~rank:inner_rank [])
          ~local_id
          ()
    in
    let in_ = maybe_seal inner_scope lm ~created_fresh_types:true ~seal_mty in
    expr_node
      ~loc
      (Let
         { ident = pkg_ident
         ; args = []
         ; annots = []
         ; result_annot = None
         ; mode = None
         ; generalized = false
         ; yielding = false
         ; body = e_typed
         ; in_
         })
      in_.ty
  | Path path ->
    (match
       if local_path scope path.txt
       then projected_application ~loc path.txt
       else None
     with
     | Some (applied, rest) ->
       with_mod_expr
         cb
         t
         scope
         ~at
         ~name
         ~mty:None
         ~mod_expr:applied
         ~k:(fun inner lm ~created_fresh_types ->
           let projected =
             match Syntax.Path.names rest with
             | Some names -> Local_module.find_submodule lm names
             | None -> None
           in
           match projected with
           | Some sub -> maybe_seal inner sub ~created_fresh_types ~seal_mty:mty
           | None ->
             ignore
               (Scope.report
                  inner
                  (Typecheck_error.create ~loc (Unbound_module path.txt))
                : Error_sink.Reported.t);
             k
               inner
               (Local_module.empty ~path:(Module_path.program []) ())
               ~created_fresh_types)
     | None ->
       let found =
         match path.txt with
         | Path segments ->
           (match Syntax.Path.names segments with
            | Some (first :: rest) ->
              (match Scope.find_local_module scope first with
               | Some lm ->
                 (match Local_module.find_submodule lm rest with
                  | Some sub -> Ok sub
                  | None ->
                    Error
                      (Typecheck_error.create
                         ~loc:path.loc
                         (Unbound_module path.txt)))
               | None ->
                 Module_scope.find_module_ordered
                   scope.module_
                   path.txt
                   ~loc:path.loc
                 |> Result.map ~f:(fun (m, _views) ->
                   Local_module.of_static_module ~viewpoint:scope.module_ m))
            | Some [] | None ->
              Module_scope.find_module_ordered
                scope.module_
                path.txt
                ~loc:path.loc
              |> Result.map ~f:(fun (m, _views) ->
                Local_module.of_static_module ~viewpoint:scope.module_ m))
         | Root _ | Resolved _ | Resolved_module _ ->
           Module_scope.find_module_ordered scope.module_ path.txt ~loc:path.loc
           |> Result.map ~f:(fun (m, _views) ->
             Local_module.of_static_module ~viewpoint:scope.module_ m)
       in
       let lm =
         match found with
         | Ok lm -> lm
         | Error err ->
           ignore (Scope.report scope err : Error_sink.Reported.t);
           Local_module.empty ~path:(Module_path.program []) ()
       in
       maybe_seal scope lm ~created_fresh_types:false ~seal_mty:mty)
  | Apply _ ->
    (match module_application mod_expr with
     | Some (base, _) when local_path scope base ->
       ignore
         (Scope.report
            scope
            (Typecheck_error.create
               ~loc
               (Not_a_functor (Syntax.Decl_path.to_string base)))
          : Error_sink.Reported.t);
       k
         scope
         (Local_module.empty ~path:(Module_path.program []) ())
         ~created_fresh_types:false
     | Some (base, args) when List.exists args ~f:(uses_local_module scope) ->
       let error err =
         ignore (Scope.report scope err : Error_sink.Reported.t);
         k
           scope
           (Local_module.empty ~path:(Module_path.program []) ())
           ~created_fresh_types:false
       in
       (match
          Module_scope.find_module_ordered
            ~functor_ok:true
            scope.module_
            base
            ~loc
        with
        | Error err -> error err
        | Ok (fn, _)
          when Set.mem scope.expanding_functors (Module_scope.path fn) ->
          error
            (Typecheck_error.create
               ~loc
               (Local_module_unsupported "Recursive functor application"))
        | Ok (fn, views) ->
          (match Module_scope.local_functor_body fn with
           | None ->
             error
               (Typecheck_error.create
                  ~loc
                  (Local_module_unsupported
                     "Functor application without an available body"))
           | Some _ when not (List.is_empty views) ->
             error
               (Typecheck_error.create
                  ~loc
                  (Local_module_unsupported
                     "Functor application through a sealed view"))
           | Some (module_, params, result, items) ->
             (match List.zip params args with
              | Unequal_lengths ->
                error
                  (Typecheck_error.create
                     ~loc
                     (Functor_arity
                        { functor_ = Syntax.Decl_path.to_string base
                        ; expected = List.length params
                        ; got = List.length args
                        }))
              | Ok pairs ->
                let items, functor_body_sites =
                  match scope.functor_body_site with
                  | None -> items, None
                  | Some parent ->
                    let items, index =
                      Implicit_specialize.index_module_sites ~parent items
                    in
                    items, Some index
                in
                let lexical =
                  { scope with
                    module_
                  ; locals = Env.create ()
                  ; local_modules = String.Map.empty
                  ; local_implicits = []
                  ; local_implicit_funs = String.Map.empty
                  ; local_struct = None
                  ; expanding_functors =
                      Set.add scope.expanding_functors (Module_scope.path fn)
                  ; implicit_instance = None
                  ; functor_body_site = None
                  ; functor_body_sites
                  ; annotation_vars =
                      Type_env.Annotation_vars.create
                        scope.program.type_env
                        ~module_
                        ~rank:scope.rank
                  }
                in
                let rec bind (inner : Scope.t) = function
                  | [] ->
                    with_mod_expr
                      ~bump_rank
                      cb
                      t
                      inner
                      ~at
                      ~name
                      ~mty:result
                      ~mod_expr:{ mod_expr with txt = Struct items }
                      ~k:(fun after lm ~created_fresh_types ->
                        let caller =
                          { scope with
                            rank = after.rank
                          ; pending_splices = after.pending_splices
                          ; pending_implicits = after.pending_implicits
                          }
                        in
                        maybe_seal caller lm ~created_fresh_types ~seal_mty:mty)
                  | (((param : Syntax.Name.t), sig_), arg) :: rest ->
                    with_mod_expr
                      cb
                      t
                      scope
                      ~at
                      ~name:param.txt
                      ~mty:None
                      ~mod_expr:arg
                      ~k:(fun _ source ~created_fresh_types:_ ->
                        let compiled = elaborate_local_mty t inner sig_ in
                        let argument =
                          Local_module.seal
                            ~strengthen:true
                            ~find_outer_local:
                              (Scope.find_local_module_by_path inner)
                            t
                            scope.program
                            ~viewpoint:scope.module_
                            ~rank:inner.rank
                            ~loc:arg.loc
                            ~local_id:(Fresh.id t)
                            ~name:param.txt
                            (make_match_callbacks cb t inner ~at ~pkg_mode:None)
                            ~source
                            compiled
                        in
                        bind
                          (Scope.add_local_module inner param.txt argument)
                          rest)
                in
                bind lexical pairs)))
     | _ ->
       let lm =
         match module_expr_to_decl_path mod_expr with
         | Some decl_path ->
           (match
              Module_scope.find_module_ordered scope.module_ decl_path ~loc
            with
            | Ok (m, _views) ->
              Local_module.of_static_module ~viewpoint:scope.module_ m
            | Error err ->
              ignore (Scope.report scope err : Error_sink.Reported.t);
              Local_module.empty ~path:(Module_path.program []) ())
         | None ->
           ignore
             (Scope.report
                scope
                (Typecheck_error.create
                   ~loc
                   (Local_module_unsupported
                      "Functor application with a non-path module expression"))
              : Error_sink.Reported.t);
           Local_module.empty ~path:(Module_path.program []) ()
       in
       maybe_seal scope lm ~created_fresh_types:false ~seal_mty:mty)
  | Struct items ->
    let struct_fresh = struct_items_have_fresh_types items in
    let inner_scope =
      let base =
        if bump_rank && struct_fresh then enter_fresh_scope scope else scope
      in
      { base with locals = Env.snapshot scope.locals }
    in
    let inner_rank = inner_scope.rank in
    let local_id = Fresh.id t in
    let struct_path =
      Module_path.local ~id:local_id ~name ~rank:inner_rank []
    in
    let init_lm = Local_module.empty ~path:struct_path ~local_id () in
    check_local_struct_items
      cb
      t
      inner_scope
      ~at
      ~struct_path
      ~lm:init_lm
      items
      ~k:(fun after_scope lm ->
        maybe_seal
          { after_scope with locals = scope.locals }
          lm
          ~created_fresh_types:struct_fresh
          ~seal_mty:mty)
;;

let pack_syntax_type
  ?expected
  (cb : Callbacks.t)
  t
  (scope : Scope.t)
  ~(at : Mode_rules.Expected.t)
  ~loc
  (mod_expr : Syntax.Module_expr.t)
  (mty_opt : Syntax.Module_type.t option)
  : Typed.Expr.t
  =
  let modes = Scope.modes scope in
  let node = expr_node ~loc in
  let target_psig_res =
    match mty_opt with
    | Some mty -> elaborate_package_sig scope mty ~loc:mty.loc
    | None ->
      (match Option.map expected ~f:Type.canonical_ty with
       | Some (TPackage psig) -> Ok psig
       | Some ty when Type.is_error ty ->
         Error
           (Typecheck_error.already_reported
              (Error_sink.Reported.assume Error_type))
       | Some _ | None ->
         Error (Typecheck_error.create ~loc Package_type_unknown))
  in
  match target_psig_res with
  | Error err -> expr_fail scope ~loc err
  | Ok target_psig ->
    let pkg_expr, alloc_id =
      Mode_rules.Alloc.package modes at ~loc (fun pkg_mode ->
        let res, _ =
          Mode_rules.evaluate
            modes
            at
            ~loc
            ~why:"the module expression is evaluated to pack a module"
            (fun mod_at ->
               with_mod_expr
                 cb
                 t
                 scope
                 ~at:mod_at
                 ~name:"_pack"
                 ~mty:None
                 ~mod_expr
                 ~k:(fun cur_scope lm ~created_fresh_types ->
                   let match_cb =
                     make_match_callbacks
                       cb
                       t
                       cur_scope
                       ~at:mod_at
                       ~pkg_mode:(Some pkg_mode)
                   in
                   let slots, slot_kinds =
                     Local_module.match_and_pack
                       t
                       scope.program
                       ~viewpoint:scope.module_
                       ~rank:cur_scope.rank
                       ~loc
                       match_cb
                       ~source:lm
                       target_psig
                   in
                   let pkg_ty = Type.TPackage target_psig in
                   if created_fresh_types
                   then
                     Scope.settle_pending
                       ~bubble_to:scope
                       ~escaping_tys:[ pkg_ty ]
                       cur_scope;
                   node (Pack { slots; slot_kinds }) pkg_ty))
        in
        res)
    in
    (* Attach [alloc_id] to the innermost [Pack] node (which may be wrapped in
       [Let]/[Let_mut] bindings from [struct ... end] or [Unpack]). *)
    let rec attach_made (e : Typed.Expr.t) : Typed.Expr.t =
      match e.desc with
      | Pack _ -> { e with made = { e.made with made = alloc_id } }
      | Let l -> { e with desc = Let { l with in_ = attach_made l.in_ } }
      | Let_mut l ->
        { e with desc = Let_mut { l with in_ = attach_made l.in_ } }
      | _ -> e
    in
    attach_made pkg_expr
;;

let check_local_struct
  (cb : Callbacks.t)
  t
  (scope : Scope.t)
  ~(at : Mode_rules.Expected.t)
  ~name
  (items : Syntax.Toplevel.t list)
  ~k
  : Typed.Expr.t
  =
  let local_id = Fresh.id t in
  let struct_path = Module_path.local ~id:local_id ~name ~rank:scope.rank [] in
  let init_lm = Local_module.empty ~path:struct_path ~local_id () in
  let struct_scope = { scope with locals = Env.snapshot scope.locals } in
  check_local_struct_items
    cb
    t
    struct_scope
    ~at
    ~struct_path
    ~lm:init_lm
    items
    ~k:(fun after_scope lm ->
      k
        { after_scope with
          locals = scope.locals
        ; local_struct = scope.local_struct
        }
        lm)
;;

let check_local_matches_sig
  (cb : Callbacks.t)
  t
  (scope : Scope.t)
  ~loc
  ~name
  ~(source : Local_module.t)
  (compiled : Compiled_sig.t)
  : bool
  =
  let failed = ref false in
  let match_cb =
    make_match_callbacks
      ~on_error:(fun () -> failed := true)
      ~reported_at_argument:(loc, name)
      cb
      t
      scope
      ~at:(Mode_rules.Expected.fresh (Scope.modes scope))
      ~pkg_mode:None
  in
  let local_id = Fresh.id t in
  ignore
    (Local_module.seal
       ~find_outer_local:(Scope.find_local_module_by_path scope)
       t
       scope.program
       ~viewpoint:scope.module_
       ~rank:scope.rank
       ~loc
       ~local_id
       ~name
       match_cb
       ~source
       compiled
     : Local_module.t);
  not !failed
;;

let rec unwrap_mod_expr (me : Syntax.Module_expr.t) mty =
  match me.txt with
  | Constrained (inner, inner_mty) ->
    let outer = Option.first_some mty (Some inner_mty) in
    unwrap_mod_expr inner outer
  | _ -> me, mty
;;

let let_module_type
  (cb : Callbacks.t)
  ~fallback
  t
  (scope : Scope.t)
  ~(at : Mode_rules.Expected.t)
  ~loc
  ~implicit_
  ~(name : Syntax.Name.t)
  ~(mty : Syntax.Module_type.t option)
  ~(mod_expr : Syntax.Module_expr.t)
  ~check_body
  : Typed.Expr.t
  =
  let effective_me, effective_mty = unwrap_mod_expr mod_expr mty in
  let is_unpack =
    match effective_me.txt with
    | Unpack _ -> true
    | Path { txt = Path segments; _ } ->
      (match Syntax.Path.names segments with
       | Some (first :: rest) ->
         (match
            Option.bind (Scope.find_local_module scope first) ~f:(fun lm ->
              Local_module.find_submodule lm rest)
          with
          | Some lm -> Local_module.is_unpacked_package lm
          | None -> false)
       | _ -> false)
    | _ -> false
  in
  let missing_struct_sig =
    implicit_
    &&
    match effective_me.txt, effective_mty with
    | Struct _, None -> true
    | _ -> false
  in
  if implicit_ && is_unpack
  then (
    ignore
      (Scope.report
         scope
         (Typecheck_error.create
            ~loc
            (Implicit_local_unpacked_package name.txt))
       : Error_sink.Reported.t);
    check_body scope ~at:(Mode_rules.Expected.whole at))
  else if missing_struct_sig
  then (
    ignore
      (Scope.report
         scope
         (Typecheck_error.create ~loc (Implicit_module_missing_sig name.txt))
       : Error_sink.Reported.t);
    check_body scope ~at:(Mode_rules.Expected.whole at))
  else (
    let explicit_compiled_sig =
      if implicit_
      then
        Option.bind effective_mty ~f:(fun mty_syn ->
          let first_error = ref None in
          let compiled =
            Compiled_sig_elab.elaborate
              ~viewpoint:scope.module_
              ~report:(fun err ->
                if Option.is_none !first_error then first_error := Some err;
                Error_sink.Reported.assume Signature_check)
              ~local_lookup:(Scope.local_lookup scope)
              t
              scope.program
              scope.module_
              mty_syn
          in
          match !first_error with
          | Some _ -> None
          | None ->
            (match compiled with
             | Functor _ ->
               ignore
                 (Scope.report
                    scope
                    (Typecheck_error.create
                       ~loc:mty_syn.loc
                       Implicit_functor_sig)
                  : Error_sink.Reported.t);
               None
             | Sig _ -> Some compiled))
      else None
    in
    (* Probe in the enclosing scope, before allocating any module slots. A probe
       must not commit unifications or recover from ambiguity. *)
    let skip =
      match fallback, explicit_compiled_sig with
      | true, Some (Sig { self; _ } as sig_) ->
        (match Set.to_list (Compiled_sig.direct_sigs sig_) with
         | [ sig_name ] ->
           let ctx : Implicit_resolve.Context.t =
             { fresh = t
             ; program = scope.program
             ; viewpoint = scope.module_
             ; local_implicits = scope.local_implicits
             ; find_local_module_by_path = Scope.find_local_module_by_path scope
             ; rank = scope.rank
             ; fallback = Implicit_resolve.Fallback.none
             }
           in
           let ob : Implicit_resolve.Obligation.t =
             { param_name = name.txt
             ; sig_name = Some sig_name
             ; named_sigs = Compiled_sig.named_sigs sig_
             ; targets = Implicit_resolve.sig_target_types ~mod_path:self sig_
             ; loc
             }
           in
           (match
              Implicit_specialize.should_introduce scope ctx ob ~sig_name
            with
            | Ok introduce -> not introduce
            | Error err ->
              ignore (Scope.report scope err : Error_sink.Reported.t);
              true)
         | _ ->
           ignore
             (Scope.report
                scope
                (Typecheck_error.create
                   ~loc
                   (Invalid_constraint
                      "implicit fallback requires one named signature"))
              : Error_sink.Reported.t);
           false)
      | _ -> false
    in
    if skip
    then check_body scope ~at:(Mode_rules.Expected.whole at)
    else (
      let orig_static_scope =
        if implicit_ && not (uses_local_module scope effective_me)
        then (
          match effective_me.txt with
          | Path path ->
            Module_scope.find_module_ordered
              ~functor_ok:true
              scope.module_
              path.txt
              ~loc:path.loc
            |> Result.ok
            |> Option.map ~f:fst
          | Apply _ ->
            Option.bind (module_expr_to_decl_path effective_me) ~f:(fun dp ->
              Module_scope.find_module_ordered scope.module_ dp ~loc
              |> Result.ok
              |> Option.map ~f:fst)
          | Struct _ | Unpack _ | Constrained _ -> None)
        else None
      in
      with_mod_expr
        cb
        t
        scope
        ~at
        ~name:name.txt
        ~mty
        ~mod_expr
        ~k:(fun inner_scope lm ~created_fresh_types ->
          let lm =
            match
              ( scope.implicit_choices
              , scope.functor_body_site
              , effective_me.txt
              , explicit_compiled_sig )
            with
            | Some choices, Some site, Struct _, Some (Sig { items; _ } as sig_)
              when implicit_
                   && List.for_all items ~f:(function
                     | Compiled_sig.Item.Type
                         { decl = { kind = Alias _; params = []; _ }; _ } ->
                       true
                     | Val v -> not v.mut_
                     | _ -> false) ->
              (* A package binds the signature's self path, so only its external
                 dependencies distinguish checks of this declaration. *)
              let evidence_site =
                let%bind.Option signature =
                  Package_sig.of_compiled_sig t scope.program.type_env ~loc sig_
                  |> Result.ok
                in
                let signature = Type_key.Moded.of_ty (TPackage signature) in
                Option.some_if
                  (Type_key.Moded.is_closed signature)
                  { Local_module.Evidence_site.template = choices.template
                  ; site
                  ; signature
                  }
              in
              { lm with evidence_site }
            | _ -> lm
          in
          let body_scope =
            Scope.add_local_module
              { inner_scope with local_struct = scope.local_struct }
              name.txt
              lm
          in
          let body_scope =
            if not implicit_
            then body_scope
            else if Local_module.is_unpacked_package lm
            then (
              ignore
                (Scope.report
                   scope
                   (Typecheck_error.create
                      ~loc
                      (Implicit_local_unpacked_package name.txt))
                 : Error_sink.Reported.t);
              body_scope)
            else (
              let implicit_info =
                match explicit_compiled_sig with
                | Some csig ->
                  let named_sigs = Compiled_sig.named_sigs csig in
                  if (not (Compiled_sig.is_dropped csig))
                     && Option.is_none (Compiled_sig.witness csig)
                     && Set.is_empty named_sigs
                  then (
                    ignore
                      (Scope.report
                         scope
                         (Typecheck_error.create
                            ~loc
                            (Implicit_module_no_named_sig { name = name.txt }))
                       : Error_sink.Reported.t);
                    None)
                  else (
                    let has_abstract_types =
                      match csig with
                      | Functor _ -> false
                      | Sig { items; _ } ->
                        List.exists items ~f:(function
                          | Compiled_sig.Item.Type
                              { decl = { kind = Abstract | Abstract_unsized; _ }
                              ; _
                              } -> true
                          | _ -> false)
                    in
                    let source : Implicit_resolve.Local_implicit.source =
                      match orig_static_scope with
                      | Some static_mod when not has_abstract_types ->
                        Static_alias
                          { name = name.txt
                          ; path = Module_scope.path static_mod
                          }
                      | _ -> Local_struct { name = name.txt; lm }
                    in
                    let sig_ =
                      Compiled_sig.instantiate_top t ~target:lm.path csig
                    in
                    Some
                      { Implicit_resolve.Local_implicit.name = name.txt
                      ; source
                      ; sig_
                      ; named_sigs
                      ; direct_sigs = Compiled_sig.direct_sigs csig
                      ; type_params = []
                      ; implicit_params = []
                      ; loc
                      })
                | None when Option.is_some effective_mty -> None
                | None ->
                  (* Alias/apply with no explicit [: S]: inherit target's
                     compiled signature. *)
                  (match orig_static_scope with
                   | Some target ->
                     let target_path = Module_scope.path target in
                     (match
                        Implicit_env.alias_target
                          t
                          scope.program
                          ~viewpoint:scope.module_
                          target
                      with
                      | Some (sig_, type_params, implicit_params)
                        when not (Set.is_empty (Compiled_sig.named_sigs sig_))
                        ->
                        Some
                          { Implicit_resolve.Local_implicit.name = name.txt
                          ; source =
                              Static_alias
                                { name = name.txt; path = target_path }
                          ; sig_
                          ; named_sigs = Compiled_sig.named_sigs sig_
                          ; direct_sigs = Compiled_sig.direct_sigs sig_
                          ; type_params
                          ; implicit_params
                          ; loc
                          }
                      | _ ->
                        ignore
                          (Scope.report
                             scope
                             (Typecheck_error.create
                                ~loc
                                (Implicit_module_no_named_sig
                                   { name = name.txt }))
                           : Error_sink.Reported.t);
                        None)
                   | None ->
                     (* Target was a local module: inherit from local_implicits
                        if it was registered there. *)
                     let inherited_local =
                       match effective_me.txt with
                       | Path { txt = Path [ Name n ]; _ } ->
                         Scope.find_local_implicit_by_name scope n
                       | _ -> None
                     in
                     (match inherited_local with
                      | Some existing ->
                        Some { existing with name = name.txt; loc }
                      | None ->
                        ignore
                          (Scope.report
                             scope
                             (Typecheck_error.create
                                ~loc
                                (Implicit_module_no_named_sig
                                   { name = name.txt }))
                           : Error_sink.Reported.t);
                        None))
              in
              match implicit_info with
              | Some entry -> Scope.push_local_implicits body_scope [ entry ]
              | None -> body_scope)
          in
          let (body_typed : Typed.Expr.t) =
            check_body body_scope ~at:(Mode_rules.Expected.whole at)
          in
          if created_fresh_types
          then (
            Scope.settle_pending
              ~bubble_to:scope
              ~escaping_tys:[ body_typed.ty ]
              body_scope;
            match Unify.check_no_escape ~rank:scope.rank body_typed.ty with
            | Ok () ->
              Unify.lower_ty ~rank:scope.rank body_typed.ty;
              body_typed
            | Error err ->
              ignore
                (Scope.report
                   scope
                   (Typecheck_error.unification_error ~loc:body_typed.loc err)
                 : Error_sink.Reported.t);
              expr_node ~loc (Error [ body_typed ]) Type.error)
          else body_typed)))
;;
