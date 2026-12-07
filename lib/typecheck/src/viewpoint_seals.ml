open! Import

let enclosing_seals (root : Module_scope.t) (path : Module_path.t)
  : Module_path.t list
  =
  match path.root with
  | Prelude -> []
  | Program ->
    let rec walk rev_prefix acc = function
      | [] -> List.rev acc
      | seg :: rest ->
        let rev_prefix = seg :: rev_prefix in
        let prefix = Module_path.program (List.rev rev_prefix) in
        let acc =
          match Module_scope.at_path root prefix with
          | Some m when Option.is_some (Module_scope.sealed_items m) ->
            prefix :: acc
          | Some _ | None -> acc
        in
        walk rev_prefix acc rest
    in
    walk [] [] path.segments
;;

let normalize_for_viewpoint
  type_env
  ~(viewpoint : Module_scope.t)
  (ty : Type.ty)
  =
  let visited_rec = Int.Table.create () in
  let rec go_ty ~expanding (ty : Type.ty) : Type.ty =
    match Type.canonical_ty ty with
    | TVar _ as t -> t
    | TCon (name, args) ->
      let args' = List.map args ~f:(go_arg ~expanding) in
      let can_expand =
        Option.is_none (Builtin_type.find_kind name)
        && (not (Set.mem expanding name))
        && Module_scope.Type_visibility.equal
             (Module_scope.type_visibility
                viewpoint
                (Canonical_name.of_string name))
             Transparent
      in
      if not can_expand
      then Type.TCon (name, args')
      else (
        let expanded = Type_env.con type_env ~viewpoint name args' in
        match expanded with
        | TCon (name', _) when String.equal name' name -> expanded
        | _ -> go_ty ~expanding:(Set.add expanding name) expanded)
    | TArrow (a, r, m) -> TArrow (go_ty ~expanding a, go_ty ~expanding r, m)
    | TTuple ts -> TTuple (List.map ts ~f:(go_ty ~expanding))
    | TCode { inner; context; mode } ->
      TCode
        { inner = go_ty ~expanding inner
        ; context = go_row ~expanding context
        ; mode
        }
    | TRecord { id; row } ->
      (match Hashtbl.find visited_rec id with
       | Some existing -> existing
       | None ->
         let res = Type.TRecord { id; row } in
         Hashtbl.set visited_rec ~key:id ~data:res;
         let row' = go_row ~expanding row in
         if phys_equal row' row then res else Type.TRecord { id; row = row' })
    | TVariant { id; row } ->
      (match Hashtbl.find visited_rec id with
       | Some existing -> existing
       | None ->
         let res = Type.TVariant { id; row } in
         Hashtbl.set visited_rec ~key:id ~data:res;
         let row' = go_row ~expanding row in
         if phys_equal row' row then res else Type.TVariant { id; row = row' })
  and go_arg ~expanding = function
    | Type.ATy t -> Type.ATy (go_ty ~expanding t)
    | ARow r -> ARow (go_row ~expanding r)
    | AMode _ as m -> m
  and go_row ~expanding row =
    match Type.canonical_row row with
    | (REmpty | RVar _) as r -> r
    | RExtend (l, p, s, a, t, rest) ->
      RExtend (l, p, s, a, go_ty ~expanding t, go_row ~expanding rest)
  in
  go_ty ~expanding:String.Set.empty ty
;;

let normalize_sealed_ty type_env (root : Module_scope.t) ~caller_vp ty =
  let caller_mod =
    Option.bind caller_vp ~f:(Module_scope.at_path root)
    |> Option.value ~default:root
  in
  normalize_for_viewpoint type_env ~viewpoint:caller_mod ty
;;

let opens_type fresh type_env (root : Module_scope.t) ~code_vp ~caller_vp ty =
  match Module_scope.at_path root code_vp with
  | None -> false
  | Some code_mod ->
    let caller_mod =
      Option.bind caller_vp ~f:(Module_scope.at_path root)
      |> Option.value ~default:root
    in
    let normalized =
      normalize_for_viewpoint type_env ~viewpoint:caller_mod ty
    in
    let opened_at_caller =
      Type_env.open_type_for_viewpoint
        fresh
        type_env
        ~viewpoint:caller_mod
        normalized
    in
    let opened_at_code =
      Type_env.open_type_for_viewpoint
        fresh
        type_env
        ~viewpoint:code_mod
        opened_at_caller
    in
    not (phys_equal opened_at_code opened_at_caller)
;;

let is_view_module (root : Module_scope.t) (path : Module_path.t) =
  match path.root, Module_path.split_last path with
  | Program, Some (parent, Name seg) ->
    (match Module_scope.at_path root parent with
     | Some pm -> Module_scope.is_view pm seg
     | None -> false)
  | _ -> false
;;

let type_has_sealed_view
  type_env
  (root : Module_scope.t)
  ~caller_vp
  (ty : Type.ty)
  =
  let caller_mod =
    Option.bind caller_vp ~f:(Module_scope.at_path root)
    |> Option.value ~default:root
  in
  let ty = normalize_for_viewpoint type_env ~viewpoint:caller_mod ty in
  let visited = Int.Hash_set.create () in
  let rec go_ty (ty : Type.ty) =
    match Type.canonical_ty ty with
    | TVar _ -> false
    | TCon (name, args) ->
      let head_sealed =
        if Option.is_some (Builtin_type.find_kind name)
        then false
        else (
          let cname = Canonical_name.of_string name in
          match cname.module_.root with
          | Prelude -> false
          | Program ->
            (match Module_scope.type_visibility caller_mod cname with
             | Abstract | Hidden -> true
             | Transparent ->
               is_view_module root cname.module_
               && Option.is_none
                    (Module_scope.unview_for_viewpoint caller_mod cname)))
      in
      head_sealed || List.exists args ~f:go_arg
    | TArrow (a, r, _) -> go_ty a || go_ty r
    | TTuple ts -> List.exists ts ~f:go_ty
    | TCode { inner; context; mode = _ } -> go_ty inner || go_row context
    | TRecord { id; row } | TVariant { id; row } ->
      if Hash_set.mem visited id
      then false
      else (
        Hash_set.add visited id;
        go_row row)
  and go_arg = function
    | Type.ATy ty -> go_ty ty
    | ARow row -> go_row row
    | AMode _ -> false
  and go_row row =
    match Type.canonical_row row with
    | REmpty | RVar _ -> false
    | RExtend (_, _, _, _, ty, rest) -> go_ty ty || go_row rest
  in
  go_ty ty
;;

let create fresh type_env root : Viewpoint_seal.t =
  { enclosing_seals = enclosing_seals root
  ; normalize_sealed_ty = normalize_sealed_ty type_env root
  ; opens_type = opens_type fresh type_env root
  ; type_has_sealed_view = type_has_sealed_view type_env root
  }
;;
