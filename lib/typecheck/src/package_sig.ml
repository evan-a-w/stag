open! Import

let has_generic_mode_var (ty : Type.ty) =
  let found = ref false in
  let iter : unit Type.Iter.t =
    { ty = (fun ~guarded:_ _ -> Ok ())
    ; row = (fun ~guarded:_ _ -> Ok ())
    ; presence = (fun ~guarded:_ _ -> Ok ())
    ; mode =
        (fun var ->
          if Mode.Var.is_generic var
          then (
            found := true;
            Error ())
          else Ok ())
    }
  in
  ignore (Type.iter_ty iter ty : (unit, unit) Result.t);
  !found
;;

let collect_mode_vars (ty : Type.ty) =
  let vars = Int.Table.create () in
  let iter : Nothing.t Type.Iter.t =
    { ty = (fun ~guarded:_ _ -> Ok ())
    ; row = (fun ~guarded:_ _ -> Ok ())
    ; presence = (fun ~guarded:_ _ -> Ok ())
    ; mode =
        (fun var ->
          Hashtbl.set vars ~key:(Mode.Var.id var) ~data:var;
          Ok ())
    }
  in
  (match Type.iter_ty iter ty with
   | Ok () -> ()
   | Error _ -> .);
  vars
;;

let pin_val_modes fresh type_env ~(val_ : Compiled_sig.Val.t)
  : (Type.ty, Typecheck_error.t) Result.t
  =
  if Type.has_generic_variable val_.scheme
  then
    Error
      (Typecheck_error.create
         ~loc:val_.loc
         (Package_polymorphic_value { name = val_.name }))
  else if not (has_generic_mode_var val_.scheme)
  then Ok val_.scheme
  else (
    let outer_mode_ids =
      let tbl = collect_mode_vars val_.scheme in
      Hashtbl.fold tbl ~init:Int.Set.empty ~f:(fun ~key ~data acc ->
        if Mode.Var.is_generic data then acc else Set.add acc key)
    in
    let inst_ty = Scheme.instantiate ~at:val_.loc fresh ~rank:0 val_.scheme in
    let inst_vars =
      collect_mode_vars inst_ty
      |> Hashtbl.data
      |> List.filter ~f:(fun var ->
        not (Set.mem outer_mode_ids (Mode.Var.id var)))
    in
    let variances =
      Type.side_variances
        ~con:(fun name -> Type_env.variances type_env name)
        inst_ty
    in
    let reason =
      Mode.Reason.create
        ~loc:val_.loc
        "first-class module package value must have a unique concrete mode"
    in
    let dummy_error =
      Mode.Error.Unequal
        { axis = Stage; first = Const; second = Nonportable; because = reason }
    in
    let pinned =
      match
        List.fold_result inst_vars ~init:([], []) ~f:(fun (fixed, bivar) var ->
          let variance =
            if val_.mut_
            then Variance.Invariant
            else
              Hashtbl.find variances (Mode.Var.id var)
              |> Option.value ~default:Variance.Invariant
          in
          match variance with
          | Contravariant -> Ok ((var, Mode.Var.upper var) :: fixed, bivar)
          | Covariant -> Ok ((var, Mode.Var.lower var) :: fixed, bivar)
          | Bivariant -> Ok (fixed, var :: bivar)
          | Invariant ->
            let lo = Mode.Var.lower var in
            let hi = Mode.Var.upper var in
            if Mode.Const.equal lo hi
            then Ok ((var, lo) :: fixed, bivar)
            else Error dummy_error)
      with
      | Error _ -> None
      | Ok (fixed_targets, bivariant_vars) ->
        Mode.Var.assuming
          (fun () ->
            let%bind.Result () =
              List.fold_result
                fixed_targets
                ~init:()
                ~f:(fun () (var, target) ->
                  let%bind.Result () =
                    Mode.Var.at_least_const var target reason
                  in
                  Mode.Var.at_most_const var target reason)
            in
            List.fold_result bivariant_vars ~init:() ~f:(fun () var ->
              let target = Mode.Var.lower var in
              let%bind.Result () = Mode.Var.at_least_const var target reason in
              Mode.Var.at_most_const var target reason))
          ~read:(fun () ->
            let all_fixed =
              List.for_all inst_vars ~f:(fun var ->
                Mode.Const.equal (Mode.Var.lower var) (Mode.Var.upper var))
            in
            if not all_fixed
            then None
            else
              Some
                (List.fold inst_vars ~init:Int.Map.empty ~f:(fun acc var ->
                   Map.set acc ~key:(Mode.Var.id var) ~data:(Mode.Var.lower var))))
        |> Option.join
    in
    match pinned with
    | None ->
      Error
        (Typecheck_error.create
           ~loc:val_.loc
           (Package_mode_polymorphic_value { name = val_.name }))
    | Some fixed_map ->
      Ok
        (Type.fix_modes
           inst_ty
           ~fix:(fun var -> Map.find fixed_map (Mode.Var.id var))
           ~id:(fun () -> Fresh.id fresh)))
;;

let rec collect_package_types (psig : Type.package_sig) ~abstract ~decls =
  List.fold psig.items ~init:(abstract, decls) ~f:(fun (abstract, decls) item ->
    match item with
    | Type.PType { name; params; kind } ->
      let cn = Canonical_name.create psig.self name in
      let decls = Map.set decls ~key:cn ~data:(params, kind) in
      let abstract =
        match kind with
        | PAbstract -> Set.add abstract cn
        | PAlias _ | PVariant _ | PRecord _ -> abstract
      in
      abstract, decls
    | PModule { name = _; sig_ } -> collect_package_types sig_ ~abstract ~decls
    | PVal _ | PException _ | PModule_alias _ | PModule_type _ ->
      abstract, decls)
;;

let ty_sized_core
  fresh
  type_env
  ~treat_abstract_unsized
  ~var_is_sized
  ~row_var_is_sized
  ~abstract_types
  ~local_decls
  start_ty
  =
  let rec ty_sized
    ~abstract_types
    ~local_decls
    ~seen_links
    ~seen_nodes
    ~seen_cons
    (ty : Type.ty)
    : bool
    =
    match ty with
    | TVar { id; state = Link target; _ } ->
      if Hash_set.mem seen_links id
      then true
      else (
        Hash_set.add seen_links id;
        ty_sized
          ~abstract_types
          ~local_decls
          ~seen_links
          ~seen_nodes
          ~seen_cons
          target)
    | TVar ({ state = Unbound _ | Generic; _ } as var) -> var_is_sized var
    | TCode { inner; context; mode = _ } ->
      ty_sized
        ~abstract_types
        ~local_decls
        ~seen_links
        ~seen_nodes
        ~seen_cons
        inner
      && row_sized
           ~abstract_types
           ~local_decls
           ~seen_links
           ~seen_nodes
           ~seen_cons
           context
    | TPackage _ | TImplicit _ | TFrame _ -> true
    | TCoroutine { arg; yield; ret; frame; modes = _ } ->
      List.for_all
        [ arg; yield; ret; frame ]
        ~f:
          (ty_sized
             ~abstract_types
             ~local_decls
             ~seen_links
             ~seen_nodes
             ~seen_cons)
    | TArrow (arg, res, _) ->
      ty_sized
        ~abstract_types
        ~local_decls
        ~seen_links
        ~seen_nodes
        ~seen_cons
        arg
      && ty_sized
           ~abstract_types
           ~local_decls
           ~seen_links
           ~seen_nodes
           ~seen_cons
           res
    | TTuple tys ->
      List.for_all
        tys
        ~f:
          (ty_sized
             ~abstract_types
             ~local_decls
             ~seen_links
             ~seen_nodes
             ~seen_cons)
    | TRecord { id; row } | TVariant { id; row } ->
      if Hash_set.mem seen_nodes id
      then true
      else (
        Hash_set.add seen_nodes id;
        row_sized
          ~abstract_types
          ~local_decls
          ~seen_links
          ~seen_nodes
          ~seen_cons
          row)
    | TCon (name, args) ->
      if Type.is_always_sized_con name
      then true
      else if Set.mem abstract_types name
      then false
      else if Canonical_name.equal name Type.array_name
      then
        List.for_all
          args
          ~f:
            (arg_sized
               ~abstract_types
               ~local_decls
               ~seen_links
               ~seen_nodes
               ~seen_cons)
      else (
        match Map.find local_decls name with
        | Some (params, kind) ->
          if Set.mem seen_cons name
          then
            List.for_all
              args
              ~f:
                (arg_sized
                   ~abstract_types
                   ~local_decls
                   ~seen_links
                   ~seen_nodes
                   ~seen_cons)
          else (
            let seen_cons = Set.add seen_cons name in
            let subst t =
              if List.length params = List.length args
                 && not (List.is_empty params)
              then Compiled_sig.substitute_params fresh ~params ~args t
              else t
            in
            match (kind : Type.package_type_kind) with
            | PAbstract -> false
            | PAlias body ->
              ty_sized
                ~abstract_types
                ~local_decls
                ~seen_links
                ~seen_nodes
                ~seen_cons
                (subst body)
            | PVariant ctors ->
              List.for_all ctors ~f:(fun (_, cargs, _) ->
                List.for_all cargs ~f:(fun a ->
                  ty_sized
                    ~abstract_types
                    ~local_decls
                    ~seen_links
                    ~seen_nodes
                    ~seen_cons
                    (subst a)))
            | PRecord fields ->
              List.for_all fields ~f:(fun (_, fty, _) ->
                ty_sized
                  ~abstract_types
                  ~local_decls
                  ~seen_links
                  ~seen_nodes
                  ~seen_cons
                  (subst fty)))
        | None ->
          (match Builtin_type.find name with
           | Some _ ->
             List.for_all
               args
               ~f:
                 (arg_sized
                    ~abstract_types
                    ~local_decls
                    ~seen_links
                    ~seen_nodes
                    ~seen_cons)
           | None ->
             if Set.mem seen_cons name
             then
               List.for_all
                 args
                 ~f:
                   (arg_sized
                      ~abstract_types
                      ~local_decls
                      ~seen_links
                      ~seen_nodes
                      ~seen_cons)
             else if (not (Type_env.has_unsized_types type_env))
                     && (not (Module_path.mentions_self name.module_))
                     && Option.is_none (Module_path.max_local_rank name.module_)
                     && List.for_all
                          args
                          ~f:
                            (arg_sized
                               ~abstract_types
                               ~local_decls
                               ~seen_links
                               ~seen_nodes
                               ~seen_cons)
             then true
             else if treat_abstract_unsized name
             then false
             else (
               let seen_cons = Set.add seen_cons name in
               match Type_env.check_decl_if_safe type_env name with
               | None ->
                 List.for_all
                   args
                   ~f:
                     (arg_sized
                        ~abstract_types
                        ~local_decls
                        ~seen_links
                        ~seen_nodes
                        ~seen_cons)
               | Some { params; kind; _ } ->
                 let subst t =
                   if List.length params = List.length args
                      && not (List.is_empty params)
                   then Compiled_sig.substitute_params fresh ~params ~args t
                   else t
                 in
                 (match kind with
                  | Abstract_unsized -> false
                  | Abstract ->
                    if treat_abstract_unsized name
                    then false
                    else
                      List.for_all
                        args
                        ~f:
                          (arg_sized
                             ~abstract_types
                             ~local_decls
                             ~seen_links
                             ~seen_nodes
                             ~seen_cons)
                  | Alias body ->
                    ty_sized
                      ~abstract_types
                      ~local_decls
                      ~seen_links
                      ~seen_nodes
                      ~seen_cons
                      (subst body)
                  | Variant ctors ->
                    List.for_all ctors ~f:(fun (c : Signature.Constructor.t) ->
                      List.for_all c.args ~f:(fun a ->
                        ty_sized
                          ~abstract_types
                          ~local_decls
                          ~seen_links
                          ~seen_nodes
                          ~seen_cons
                          (subst a)))
                  | Record fields ->
                    List.for_all fields ~f:(fun (f : Signature.Field.t) ->
                      ty_sized
                        ~abstract_types
                        ~local_decls
                        ~seen_links
                        ~seen_nodes
                        ~seen_cons
                        (subst f.ty))))))
  and arg_sized ~abstract_types ~local_decls ~seen_links ~seen_nodes ~seen_cons
    : Type.arg -> bool
    = function
    | ATy t ->
      ty_sized ~abstract_types ~local_decls ~seen_links ~seen_nodes ~seen_cons t
    | ARow r ->
      row_sized
        ~abstract_types
        ~local_decls
        ~seen_links
        ~seen_nodes
        ~seen_cons
        r
    | AMode _ -> true
  and row_sized
    ~abstract_types
    ~local_decls
    ~seen_links
    ~seen_nodes
    ~seen_cons
    (row : Type.row)
    : bool
    =
    match row with
    | REmpty -> true
    | RVar { id; state = Link next; _ } ->
      if Hash_set.mem seen_links id
      then true
      else (
        Hash_set.add seen_links id;
        row_sized
          ~abstract_types
          ~local_decls
          ~seen_links
          ~seen_nodes
          ~seen_cons
          next)
    | RVar ({ state = Unbound _ | Generic; _ } as var) -> row_var_is_sized var
    | RExtend (_, pres, _, _, ty, rest) ->
      (match Type.canonical_presence pres with
       | Absent -> true
       | Present | PVar _ ->
         ty_sized
           ~abstract_types
           ~local_decls
           ~seen_links
           ~seen_nodes
           ~seen_cons
           ty)
      && row_sized
           ~abstract_types
           ~local_decls
           ~seen_links
           ~seen_nodes
           ~seen_cons
           rest
  in
  ty_sized
    ~abstract_types
    ~local_decls
    ~seen_links:(Int.Hash_set.create ())
    ~seen_nodes:(Int.Hash_set.create ())
    ~seen_cons:Canonical_name.Set.empty
    start_ty
;;

let is_sized_in_scope fresh type_env ty =
  ty_sized_core
    fresh
    type_env
    ~treat_abstract_unsized:(Type_env.is_unsized_abstract type_env)
    ~var_is_sized:Type.Var.is_sized_ty
    ~row_var_is_sized:Type.Var.is_sized_row
    ~abstract_types:Canonical_name.Set.empty
    ~local_decls:Canonical_name.Map.empty
    ty
;;

let is_type_decl_sized
  fresh
  type_env
  ?(name : Canonical_name.t option)
  (decl : Signature.Type_decl.t)
  =
  let treat_abstract_unsized = Type_env.is_unsized_abstract type_env in
  if Option.exists name ~f:treat_abstract_unsized
  then false
  else (
    let param_ty_ids, param_row_ids =
      List.fold
        decl.params
        ~init:(Int.Set.empty, Int.Set.empty)
        ~f:(fun (ty_ids, row_ids) arg ->
          match arg with
          | Type.ATy pty ->
            (match Type.canonical_ty pty with
             | TVar v -> Set.add ty_ids v.id, row_ids
             | _ -> ty_ids, row_ids)
          | ARow prow ->
            (match Type.canonical_row prow with
             | RVar v -> ty_ids, Set.add row_ids v.id
             | _ -> ty_ids, row_ids)
          | AMode _ -> ty_ids, row_ids)
    in
    let check_ty ty =
      ty_sized_core
        fresh
        type_env
        ~treat_abstract_unsized
        ~var_is_sized:(fun v ->
          Set.mem param_ty_ids v.id || Type.Var.is_sized_ty v)
        ~row_var_is_sized:(fun v ->
          Set.mem param_row_ids v.id || Type.Var.is_sized_row v)
        ~abstract_types:Canonical_name.Set.empty
        ~local_decls:Canonical_name.Map.empty
        ty
    in
    match decl.kind with
    | Abstract_unsized -> false
    | Abstract -> true
    | Alias body -> check_ty body
    | Variant ctors ->
      List.for_all ctors ~f:(fun (c : Signature.Constructor.t) ->
        List.for_all c.args ~f:check_ty)
    | Record fields ->
      List.for_all fields ~f:(fun (f : Signature.Field.t) -> check_ty f.ty))
;;

let current_sized_ctx : (Fresh.t * Type_env.t) option ref = ref None

let with_sized_ctx fresh type_env ~f =
  let prev = !current_sized_ctx in
  current_sized_ctx := Some (fresh, type_env);
  Exn.protect ~f ~finally:(fun () -> current_sized_ctx := prev)
;;

let same_type_arg (a : Type.arg) (b : Type.arg) =
  match a, b with
  | ATy t1, ATy t2 -> Type.same_ty t1 t2
  | ARow r1, ARow r2 -> Type.same_row r1 r2
  | AMode _, AMode _ -> true
  | (ATy _ | ARow _ | AMode _), _ -> false
;;

let rec ty_watcher () =
  Watcher.create
    Type.Var.sized_ty_key
    ()
    ~bind:(fun () target ->
      match !current_sized_ctx with
      | Some (fresh, type_env) -> require_sized_result fresh type_env target
      | None ->
        (match Type.canonical_ty target with
         | TVar ({ state = Unbound _ | Generic; _ } as var) ->
           attach_sized_ty var;
           Ok ()
         | _ -> Ok ()))
    ~instantiate:(fun () ~at:_ -> Some ())
    ~generalize:(fun () -> Ok ())

and row_watcher () =
  Watcher.create
    Type.Var.sized_row_key
    ()
    ~bind:(fun () target ->
      match !current_sized_ctx with
      | Some (fresh, type_env) -> require_row_sized_result fresh type_env target
      | None ->
        (match Type.canonical_row target with
         | RVar ({ state = Unbound _ | Generic; _ } as var) ->
           attach_sized_row var;
           Ok ()
         | _ -> Ok ()))
    ~instantiate:(fun () ~at:_ -> Some ())
    ~generalize:(fun () -> Ok ())

and attach_sized_ty (var : (Type.ty, Nothing.t) Type.Var.t) =
  if not (Type.Var.is_sized_ty var)
  then Type.Var.set_watchers var (ty_watcher () :: var.watchers)

and attach_sized_row (var : (Type.row, Type.bound) Type.Var.t) =
  if not (Type.Var.is_sized_row var)
  then Type.Var.set_watchers var (row_watcher () :: var.watchers)

and require_sized_core
  fresh
  type_env
  ~abstract_types
  ~local_decls
  ~seen_links
  ~seen_nodes
  ~seen_cons
  (ty : Type.ty)
  : (unit, Unification_error.t) Result.t
  =
  match ty with
  | TVar { id; state = Link target; _ } ->
    if Hash_set.mem seen_links id
    then Ok ()
    else (
      Hash_set.add seen_links id;
      require_sized_core
        fresh
        type_env
        ~abstract_types
        ~local_decls
        ~seen_links
        ~seen_nodes
        ~seen_cons
        target)
  | TVar ({ state = Unbound _ | Generic; _ } as var) ->
    attach_sized_ty var;
    Ok ()
  | TCode { inner; context; mode = _ } ->
    let%bind.Result () =
      require_sized_core
        fresh
        type_env
        ~abstract_types
        ~local_decls
        ~seen_links
        ~seen_nodes
        ~seen_cons
        inner
    in
    require_row_sized_core
      fresh
      type_env
      ~abstract_types
      ~local_decls
      ~seen_links
      ~seen_nodes
      ~seen_cons
      context
  | TPackage _ | TImplicit _ | TFrame _ -> Ok ()
  | TCoroutine { arg; yield; ret; frame; modes = _ } ->
    List.fold_result [ arg; yield; ret; frame ] ~init:() ~f:(fun () elem ->
      require_sized_core
        fresh
        type_env
        ~abstract_types
        ~local_decls
        ~seen_links
        ~seen_nodes
        ~seen_cons
        elem)
  | TArrow (arg, res, _) ->
    let%bind.Result () =
      require_sized_core
        fresh
        type_env
        ~abstract_types
        ~local_decls
        ~seen_links
        ~seen_nodes
        ~seen_cons
        arg
    in
    require_sized_core
      fresh
      type_env
      ~abstract_types
      ~local_decls
      ~seen_links
      ~seen_nodes
      ~seen_cons
      res
  | TTuple tys ->
    List.fold_result tys ~init:() ~f:(fun () elem ->
      require_sized_core
        fresh
        type_env
        ~abstract_types
        ~local_decls
        ~seen_links
        ~seen_nodes
        ~seen_cons
        elem)
  | TRecord { id; row } | TVariant { id; row } ->
    if Hash_set.mem seen_nodes id
    then Ok ()
    else (
      Hash_set.add seen_nodes id;
      require_row_sized_core
        fresh
        type_env
        ~abstract_types
        ~local_decls
        ~seen_links
        ~seen_nodes
        ~seen_cons
        row)
  | TCon (name, args) ->
    let check_args () =
      List.fold_result args ~init:() ~f:(fun () arg ->
        require_arg_sized_core
          fresh
          type_env
          ~abstract_types
          ~local_decls
          ~seen_links
          ~seen_nodes
          ~seen_cons
          arg)
    in
    let check_decl_kind ~seen_cons params (kind : Signature.Type_decl.Kind.t) =
      let subst t =
        if List.length params = List.length args && not (List.is_empty params)
        then Compiled_sig.substitute_params fresh ~params ~args t
        else t
      in
      match kind with
      | Abstract_unsized -> Error (Unification_error.Unsized_type ty)
      | Abstract ->
        if Type_env.is_unsized_abstract type_env name
        then Error (Unification_error.Unsized_type ty)
        else check_args ()
      | Alias body ->
        require_sized_core
          fresh
          type_env
          ~abstract_types
          ~local_decls
          ~seen_links
          ~seen_nodes
          ~seen_cons
          (subst body)
      | Variant ctors ->
        List.fold_result
          ctors
          ~init:()
          ~f:(fun () (c : Signature.Constructor.t) ->
            List.fold_result c.args ~init:() ~f:(fun () a ->
              require_sized_core
                fresh
                type_env
                ~abstract_types
                ~local_decls
                ~seen_links
                ~seen_nodes
                ~seen_cons
                (subst a)))
      | Record fields ->
        List.fold_result fields ~init:() ~f:(fun () (f : Signature.Field.t) ->
          require_sized_core
            fresh
            type_env
            ~abstract_types
            ~local_decls
            ~seen_links
            ~seen_nodes
            ~seen_cons
            (subst f.ty))
    in
    if Type.is_always_sized_con name
    then Ok ()
    else if Set.mem abstract_types name
    then Error (Unification_error.Unsized_type ty)
    else if Canonical_name.equal name Type.array_name
    then check_args ()
    else (
      match Map.find local_decls name with
      | Some (params, kind) ->
        (match Map.find seen_cons name with
         | Some prev_args when List.equal same_type_arg prev_args args -> Ok ()
         | Some _ -> check_args ()
         | None ->
           let seen_cons = Map.set seen_cons ~key:name ~data:args in
           check_decl_kind
             ~seen_cons
             params
             (Signature.Type_decl.Kind.of_package_kind kind))
      | None ->
        if Type_env.is_unsized_abstract type_env name
        then Error (Unification_error.Unsized_type ty)
        else (
          match Builtin_type.find name with
          | Some _ -> check_args ()
          | None ->
            (match Map.find seen_cons name with
             | Some prev_args when List.equal same_type_arg prev_args args ->
               Ok ()
             | Some _ -> check_args ()
             | None ->
               let is_top =
                 (not (Type_env.has_unsized_types type_env))
                 && (not (Module_path.mentions_self name.module_))
                 && Option.is_none (Module_path.max_local_rank name.module_)
               in
               if is_top
               then
                 if List.is_empty args
                 then Ok ()
                 else (
                   match Type_env.sized_params type_env name with
                   | None -> check_args ()
                   | Some needed ->
                     List.foldi args ~init:(Ok ()) ~f:(fun i acc arg ->
                       let%bind.Result () = acc in
                       if Set.mem needed i
                       then
                         require_arg_sized_core
                           fresh
                           type_env
                           ~abstract_types
                           ~local_decls
                           ~seen_links
                           ~seen_nodes
                           ~seen_cons
                           arg
                       else Ok ()))
               else (
                 let seen_cons = Map.set seen_cons ~key:name ~data:args in
                 match Type_env.check_decl_if_safe type_env name with
                 | None -> check_args ()
                 | Some { params; kind; _ } ->
                   check_decl_kind ~seen_cons params kind))))

and require_arg_sized_core
  fresh
  type_env
  ~abstract_types
  ~local_decls
  ~seen_links
  ~seen_nodes
  ~seen_cons
  : Type.arg -> (unit, Unification_error.t) Result.t
  = function
  | ATy t ->
    require_sized_core
      fresh
      type_env
      ~abstract_types
      ~local_decls
      ~seen_links
      ~seen_nodes
      ~seen_cons
      t
  | ARow r ->
    require_row_sized_core
      fresh
      type_env
      ~abstract_types
      ~local_decls
      ~seen_links
      ~seen_nodes
      ~seen_cons
      r
  | AMode _ -> Ok ()

and require_row_sized_core
  fresh
  type_env
  ~abstract_types
  ~local_decls
  ~seen_links
  ~seen_nodes
  ~seen_cons
  (row : Type.row)
  : (unit, Unification_error.t) Result.t
  =
  match row with
  | REmpty -> Ok ()
  | RVar { id; state = Link next; _ } ->
    if Hash_set.mem seen_links id
    then Ok ()
    else (
      Hash_set.add seen_links id;
      require_row_sized_core
        fresh
        type_env
        ~abstract_types
        ~local_decls
        ~seen_links
        ~seen_nodes
        ~seen_cons
        next)
  | RVar ({ state = Unbound _ | Generic; _ } as var) ->
    attach_sized_row var;
    Ok ()
  | RExtend (_, pres, _, _, ty, rest) ->
    let%bind.Result () =
      match Type.canonical_presence pres with
      | Absent -> Ok ()
      | Present | PVar _ ->
        require_sized_core
          fresh
          type_env
          ~abstract_types
          ~local_decls
          ~seen_links
          ~seen_nodes
          ~seen_cons
          ty
    in
    require_row_sized_core
      fresh
      type_env
      ~abstract_types
      ~local_decls
      ~seen_links
      ~seen_nodes
      ~seen_cons
      rest

and require_sized_result fresh type_env ty =
  match ty with
  | TVar ({ state = Unbound _ | Generic; _ } as var) ->
    attach_sized_ty var;
    Ok ()
  | TCon (name, _) when Type.is_always_sized_con name -> Ok ()
  | TCon (name, [])
    when (not (Type_env.has_unsized_types type_env))
         && (not (Type_env.is_unsized_abstract type_env name))
         && (not (Module_path.mentions_self name.module_))
         && Option.is_none (Module_path.max_local_rank name.module_) -> Ok ()
  | _ ->
    require_sized_core
      fresh
      type_env
      ~abstract_types:Canonical_name.Set.empty
      ~local_decls:Canonical_name.Map.empty
      ~seen_links:(Int.Hash_set.create ())
      ~seen_nodes:(Int.Hash_set.create ())
      ~seen_cons:Canonical_name.Map.empty
      ty

and require_row_sized_result fresh type_env row =
  require_row_sized_core
    fresh
    type_env
    ~abstract_types:Canonical_name.Set.empty
    ~local_decls:Canonical_name.Map.empty
    ~seen_links:(Int.Hash_set.create ())
    ~seen_nodes:(Int.Hash_set.create ())
    ~seen_cons:Canonical_name.Map.empty
    row
;;

let validate_and_mark_unsized fresh type_env (psig : Type.package_sig) ~loc
  : (Type.package_sig, Typecheck_error.t) Result.t
  =
  let abstract_types, local_decls =
    collect_package_types
      psig
      ~abstract:Canonical_name.Set.empty
      ~decls:Canonical_name.Map.empty
  in
  let treat_abstract_unsized = Type_env.is_unsized_abstract type_env in
  let is_sized ~abstract_types ~local_decls ty =
    ty_sized_core
      fresh
      type_env
      ~treat_abstract_unsized
      ~var_is_sized:Type.Var.is_sized_ty
      ~row_var_is_sized:Type.Var.is_sized_row
      ~abstract_types
      ~local_decls
      ty
  in
  let unsized_error ~cur_self ~kind ~name ~item_loc ty =
    let printer =
      Type.Printer.create
        ~unsized:true
        ~type_name:(fun cn ->
          match Module_path.chop_prefix cn.module_ ~prefix:cur_self with
          | Some [] -> cn.name
          | Some segs ->
            String.concat
              ~sep:"."
              (List.map segs ~f:Module_path.Segment.to_string @ [ cn.name ])
          | None -> Canonical_name.to_string_hum cn)
        ()
    in
    let ty_str = Type.Printer.ty printer ty in
    Error
      (Typecheck_error.create
         ~loc:item_loc
         (Package_unsized_value
            { kind; name; ty = ty_str ^ Type.Printer.where printer }))
  in
  (* Checks that every [TArrow (arg, res, _)] reachable inside [ty] (including
     through aliases and inside [box]/[ptr]/records/variants/tuples) has sized
     parameter and return types, and that any nested [TPackage] does not claim
     [unsized = false] on a slot (or [PException] payload) that became unsized
     under this outer package's abstract types. *)
  let check_inner_sizedness
    ~abstract_types
    ~local_decls
    ~cur_self
    ~kind
    ~name
    ~item_loc
    root_ty
    =
    let seen_links = Int.Hash_set.create () in
    let seen_nodes = Int.Hash_set.create () in
    let rec walk_ty ~abstract_types ~local_decls ~seen_cons (ty : Type.ty) =
      match ty with
      | TVar { id; state = Link target; _ } ->
        if Hash_set.mem seen_links id
        then Ok ()
        else (
          Hash_set.add seen_links id;
          walk_ty ~abstract_types ~local_decls ~seen_cons target)
      | TVar { state = Unbound _ | Generic; _ } -> Ok ()
      | TArrow (arg, res, _) ->
        let%bind.Result () =
          if is_sized ~abstract_types ~local_decls arg
          then Ok ()
          else unsized_error ~cur_self ~kind ~name ~item_loc root_ty
        in
        let%bind.Result () =
          if is_sized ~abstract_types ~local_decls res
          then Ok ()
          else unsized_error ~cur_self ~kind ~name ~item_loc root_ty
        in
        let%bind.Result () =
          walk_ty ~abstract_types ~local_decls ~seen_cons arg
        in
        walk_ty ~abstract_types ~local_decls ~seen_cons res
      | TTuple tys ->
        List.fold_result tys ~init:() ~f:(fun () t ->
          walk_ty ~abstract_types ~local_decls ~seen_cons t)
      (* Its frame may be unsized: so is the coroutine, which is the frame. *)
      | TCoroutine { arg; yield; ret; frame; modes = _ } ->
        let%bind.Result () =
          List.fold_result [ arg; yield; ret ] ~init:() ~f:(fun () ty ->
            if is_sized ~abstract_types ~local_decls ty
            then Ok ()
            else unsized_error ~cur_self ~kind ~name ~item_loc root_ty)
        in
        List.fold_result [ arg; yield; ret; frame ] ~init:() ~f:(fun () ty ->
          walk_ty ~abstract_types ~local_decls ~seen_cons ty)
      | TFrame { id = _; args } ->
        List.fold_result args ~init:() ~f:(fun () ty ->
          walk_ty ~abstract_types ~local_decls ~seen_cons ty)
      | TCode { inner; context; mode = _ } ->
        let%bind.Result () =
          walk_ty ~abstract_types ~local_decls ~seen_cons inner
        in
        walk_row ~abstract_types ~local_decls ~seen_cons context
      | TRecord { id; row } | TVariant { id; row } ->
        if Hash_set.mem seen_nodes id
        then Ok ()
        else (
          Hash_set.add seen_nodes id;
          walk_row ~abstract_types ~local_decls ~seen_cons row)
      | TPackage inner_psig ->
        walk_package_sig ~abstract_types ~local_decls ~seen_cons inner_psig
      | TImplicit { body; _ } ->
        walk_ty ~abstract_types ~local_decls ~seen_cons body
      | TCon (cn, args) ->
        let%bind.Result () =
          List.fold_result args ~init:() ~f:(fun () -> function
            | Type.ATy t -> walk_ty ~abstract_types ~local_decls ~seen_cons t
            | ARow r -> walk_row ~abstract_types ~local_decls ~seen_cons r
            | AMode _ -> Ok ())
        in
        let arg_sizedness =
          List.map args ~f:(function
            | Type.ATy t -> is_sized ~abstract_types ~local_decls t
            | ARow r ->
              is_sized
                ~abstract_types
                ~local_decls
                (TRecord { id = -1; row = r })
            | AMode _ -> true)
        in
        let prev_entries = Map.find seen_cons cn |> Option.value ~default:[] in
        if List.exists prev_entries ~f:(fun (prev_args, prev_sized) ->
             List.equal same_type_arg prev_args args
             || List.equal Bool.equal prev_sized arg_sizedness)
        then Ok ()
        else (
          let seen_cons =
            Map.set
              seen_cons
              ~key:cn
              ~data:((args, arg_sizedness) :: prev_entries)
          in
          match Map.find local_decls cn with
          | Some (params, pkind) ->
            let subst t =
              if List.length params = List.length args
                 && not (List.is_empty params)
              then Compiled_sig.substitute_params fresh ~params ~args t
              else t
            in
            (match pkind with
             | PAbstract -> Ok ()
             | PAlias body ->
               walk_ty ~abstract_types ~local_decls ~seen_cons (subst body)
             | PVariant ctors ->
               List.fold_result ctors ~init:() ~f:(fun () (_, cargs, _) ->
                 List.fold_result cargs ~init:() ~f:(fun () a ->
                   walk_ty ~abstract_types ~local_decls ~seen_cons (subst a)))
             | PRecord fields ->
               List.fold_result fields ~init:() ~f:(fun () (_, fty, _) ->
                 walk_ty ~abstract_types ~local_decls ~seen_cons (subst fty)))
          | None ->
            (match Type_env.check_decl_if_safe type_env cn with
             | Some { params; kind = decl_kind; _ } ->
               let subst t =
                 if List.length params = List.length args
                    && not (List.is_empty params)
                 then Compiled_sig.substitute_params fresh ~params ~args t
                 else t
               in
               (match decl_kind with
                | Abstract | Abstract_unsized -> Ok ()
                | Alias body ->
                  walk_ty ~abstract_types ~local_decls ~seen_cons (subst body)
                | Variant ctors ->
                  List.fold_result
                    ctors
                    ~init:()
                    ~f:(fun () (c : Signature.Constructor.t) ->
                      List.fold_result c.args ~init:() ~f:(fun () a ->
                        walk_ty
                          ~abstract_types
                          ~local_decls
                          ~seen_cons
                          (subst a)))
                | Record fields ->
                  List.fold_result
                    fields
                    ~init:()
                    ~f:(fun () (f : Signature.Field.t) ->
                      walk_ty
                        ~abstract_types
                        ~local_decls
                        ~seen_cons
                        (subst f.ty)))
             | None -> Ok ()))
    and walk_package_sig
      ~abstract_types
      ~local_decls
      ~seen_cons
      (inner_psig : Type.package_sig)
      =
      let abstract_types, local_decls =
        collect_package_types
          inner_psig
          ~abstract:abstract_types
          ~decls:local_decls
      in
      List.fold_result inner_psig.items ~init:() ~f:(fun () item ->
        match item with
        | Type.PVal { name = vname; ty; unsized; _ } ->
          let%bind.Result () =
            if unsized || is_sized ~abstract_types ~local_decls ty
            then Ok ()
            else unsized_error ~cur_self ~kind:"value" ~name:vname ~item_loc ty
          in
          walk_ty ~abstract_types ~local_decls ~seen_cons ty
        | PException { name = ename; args; _ } ->
          List.fold_result args ~init:() ~f:(fun () arg ->
            let%bind.Result () =
              if is_sized ~abstract_types ~local_decls arg
              then Ok ()
              else
                unsized_error
                  ~cur_self
                  ~kind:"exception"
                  ~name:ename
                  ~item_loc
                  arg
            in
            walk_ty ~abstract_types ~local_decls ~seen_cons arg)
        | PModule { name = _; sig_ = sub }
        | PModule_type { name = _; sig_ = sub } ->
          walk_package_sig ~abstract_types ~local_decls ~seen_cons sub
        | PType _ | PModule_alias _ -> Ok ())
    and walk_row ~abstract_types ~local_decls ~seen_cons (row : Type.row) =
      match row with
      | REmpty | RVar { state = Unbound _ | Generic; _ } -> Ok ()
      | RVar { id; state = Link next; _ } ->
        if Hash_set.mem seen_links id
        then Ok ()
        else (
          Hash_set.add seen_links id;
          walk_row ~abstract_types ~local_decls ~seen_cons next)
      | RExtend (_, pres, _, _, ty, rest) ->
        let%bind.Result () =
          match Type.canonical_presence pres with
          | Absent -> Ok ()
          | Present | PVar _ ->
            walk_ty ~abstract_types ~local_decls ~seen_cons ty
        in
        walk_row ~abstract_types ~local_decls ~seen_cons rest
    in
    walk_ty
      ~abstract_types
      ~local_decls
      ~seen_cons:Canonical_name.Map.empty
      root_ty
  in
  let rec check_sig ~abstract_types ~local_decls (psig : Type.package_sig)
    : (Type.package_sig, Typecheck_error.t) Result.t
    =
    let%map.Result items =
      List.fold_result psig.items ~init:[] ~f:(fun acc item ->
        let%map.Result item' =
          match item with
          | Type.PVal ({ name; ty; _ } as v) ->
            let%bind.Result () =
              let seals = ref false in
              ignore
                (Type.rewrite_frames
                   ty
                   ~id:(fun () -> Fresh.id fresh)
                   ~needs_rewrite:(fun id ->
                     (match id with
                      | Sealed { value; ability = Copy | Free; _ } ->
                        if Module_path.is_prefix value.module_ ~prefix:psig.self
                        then seals := true
                      | Sealed { ability = Opaque; _ } -> ()
                      | Literal _ -> ());
                     false)
                   ~rewrite_frame:(fun _ _ -> assert false)
                 : Type.ty);
              if !seals
              then
                Error
                  (Typecheck_error.create ~loc (Package_sealed_frame { name }))
              else Ok ()
            in
            let%map.Result () =
              check_inner_sizedness
                ~abstract_types
                ~local_decls
                ~cur_self:psig.self
                ~kind:"value"
                ~name
                ~item_loc:loc
                ty
            in
            let unsized = not (is_sized ~abstract_types ~local_decls ty) in
            Type.PVal { v with unsized }
          | PException { name; args; _ } ->
            let%map.Result () =
              List.fold_result args ~init:() ~f:(fun () arg ->
                let%bind.Result () =
                  if is_sized ~abstract_types ~local_decls arg
                  then Ok ()
                  else
                    unsized_error
                      ~cur_self:psig.self
                      ~kind:"exception"
                      ~name
                      ~item_loc:loc
                      arg
                in
                check_inner_sizedness
                  ~abstract_types
                  ~local_decls
                  ~cur_self:psig.self
                  ~kind:"exception"
                  ~name
                  ~item_loc:loc
                  arg)
            in
            item
          | PModule { name; sig_ } ->
            let%map.Result sig_ = check_sig ~abstract_types ~local_decls sig_ in
            Type.PModule { name; sig_ }
          | PModule_type { name; sig_ } ->
            let abstract_types, local_decls =
              collect_package_types
                sig_
                ~abstract:abstract_types
                ~decls:local_decls
            in
            let%map.Result sig_ = check_sig ~abstract_types ~local_decls sig_ in
            Type.PModule_type { name; sig_ }
          | (PType _ | PModule_alias _) as item -> Ok item
        in
        item' :: acc)
      |> Result.map ~f:List.rev
    in
    { psig with items }
  in
  check_sig ~abstract_types ~local_decls psig
;;

let rec convert_sig ?name fresh type_env ~loc (compiled : Compiled_sig.t)
  : (Type.package_sig, Typecheck_error.t) Result.t
  =
  match compiled with
  | Functor { witness = Some w; _ } ->
    Error (Typecheck_error.already_reported w)
  | Functor _ -> Error (Typecheck_error.create ~loc Package_functor_sig)
  | Sig { witness = Some w; _ } -> Error (Typecheck_error.already_reported w)
  | Sig
      { self
      ; items
      ; named_sigs = _
      ; direct_sigs = _
      ; sig_origin = _
      ; dropped = _
      ; witness = None
      } ->
    let%map.Result items =
      List.fold_result items ~init:[] ~f:(fun acc item ->
        let%map.Result converted = convert_item fresh type_env ~loc item in
        converted :: acc)
      |> Result.map ~f:List.rev
    in
    { Type.self; items; name }

and convert_item
  ?(evidence = false)
  fresh
  type_env
  ~loc
  (item : Compiled_sig.Item.t)
  : (Type.package_item, Typecheck_error.t) Result.t
  =
  match item with
  | Type { decl = { name; params; kind }; _ } ->
    let kind = Signature.Type_decl.Kind.to_package_kind kind in
    Ok (Type.PType { name; params; kind })
  | Val val_ ->
    (match Type.canonical_ty val_.scheme with
     | TImplicit _ ->
       Error
         (Typecheck_error.create
            ~loc:val_.loc
            (Package_implicit_value { name = val_.name }))
     | _ ->
       let%map.Result ty =
         if evidence && Type.has_generic_variable val_.scheme
         then Ok val_.scheme
         else pin_val_modes fresh type_env ~val_
       in
       Type.PVal
         { name = val_.name
         ; mut_ = val_.mut_
         ; unsized = false
         ; ty
         ; stage = val_.stage
         ; provenance = val_.provenance
         ; access = val_.access
         })
  | Exception { ctor = { name; args; modalities }; _ } ->
    Ok (Type.PException { name; args; modalities })
  | Module { name; sig_; loc = item_loc; _ } ->
    let%map.Result sig_ = convert_sig fresh type_env ~loc:item_loc sig_ in
    Type.PModule { name; sig_ }
  | Module_alias { name; target; _ } -> Ok (Type.PModule_alias { name; target })
  | Module_type { name; sig_; loc = item_loc; _ } ->
    let%map.Result sig_ = convert_sig fresh type_env ~loc:item_loc sig_ in
    Type.PModule_type { name; sig_ }
  | Implicit_module { name; loc = item_loc; _ } ->
    Error
      (Typecheck_error.create ~loc:item_loc (Package_implicit_module { name }))
;;

let evidence_key fresh type_env ~viewpoint ~loc ~self items =
  let%bind.Option items =
    List.map items ~f:(function
      | ( Compiled_sig.Item.Type { decl = { kind = Alias _; params = []; _ }; _ }
        | Val { mut_ = false; _ } ) as item ->
        convert_item ~evidence:true fresh type_env ~loc item |> Result.ok
      | _ -> None)
    |> Option.all
  in
  let ty = Type.TPackage { self; items; name = None } in
  let ty = Type_env.expand_aliases_for_viewpoint fresh type_env ~viewpoint ty in
  let key ?fix () = Type_key.Moded.of_ty ~expand_abbreviations:true ?fix ty in
  let bound f =
    key ~fix:(fun var -> Option.some_if (Mode.Var.is_generic var) (f var)) ()
  in
  let lower = bound Mode.Var.lower in
  let upper = bound Mode.Var.upper in
  Option.some_if
    (Type_key.Moded.is_closed lower && Type_key.Moded.is_closed upper)
    (key (), lower, upper)
;;

let of_compiled_sig ?name fresh type_env ~loc compiled =
  let%bind.Result psig = convert_sig ?name fresh type_env ~loc compiled in
  validate_and_mark_unsized fresh type_env psig ~loc
;;

let rec to_compiled_sig ?(loc = Loc.none) (psig : Type.package_sig)
  : Compiled_sig.t
  =
  let items =
    List.map psig.items ~f:(function
      | Type.PType { name; params; kind } ->
        let kind = Signature.Type_decl.Kind.of_package_kind kind in
        Compiled_sig.Item.Type
          { decl = { name; params; kind }
          ; reflected = None
          ; loc
          ; name_loc = loc
          }
      | PVal { name; mut_; unsized = _; ty; stage; provenance; access } ->
        Compiled_sig.Item.Val
          { name
          ; mut_
          ; scheme = ty
          ; stage
          ; provenance
          ; access
          ; loc
          ; name_loc = loc
          ; mode_loc = loc
          }
      | PException { name; args; modalities } ->
        Compiled_sig.Item.Exception
          { ctor = { name; args; modalities }; loc; name_loc = loc }
      | PModule { name; sig_ } ->
        Compiled_sig.Item.Module
          { name; sig_ = to_compiled_sig ~loc sig_; loc; name_loc = loc }
      | PModule_alias { name; target } ->
        Compiled_sig.Item.Module_alias
          { name; target; views = []; loc; name_loc = loc }
      | PModule_type { name; sig_ } ->
        Compiled_sig.Item.Module_type
          { name; sig_ = to_compiled_sig ~loc sig_; loc; name_loc = loc })
  in
  let named_sigs, sig_origin =
    match psig.name with
    | Some cn ->
      ( Canonical_name.Set.singleton cn
      , Some (Compiled_sig.Sig_origin.Named { name = cn; with_types = [] }) )
    | None -> Canonical_name.Set.empty, None
  in
  Compiled_sig.Sig
    { self = psig.self
    ; items
    ; named_sigs
    ; direct_sigs = named_sigs
    ; sig_origin
    ; dropped = Intact
    ; witness = None
    }
;;
