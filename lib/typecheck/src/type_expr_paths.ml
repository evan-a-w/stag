open! Import
open Syntax

let rec map_type_paths_scoped
  ~bound_types
  ~bound_modules
  ~opaque_bindings
  (ty : Type_expr.t)
  ~f
  : Type_expr.t
  =
  let go ty =
    map_type_paths_scoped ~bound_types ~bound_modules ~opaque_bindings ty ~f
  in
  let row row =
    map_row_paths_scoped ~bound_types ~bound_modules ~opaque_bindings row ~f
  in
  let map_path (path : Decl_path.t Located.t) =
    match path.txt with
    | Path _ when opaque_bindings -> path
    | Path [ Name name ] when Set.mem bound_types name -> path
    | Path (Name mod_ :: _) when Set.mem bound_modules mod_ -> path
    | Path _ | Root _ | Resolved _ | Resolved_module _ -> f path
  in
  { ty with
    txt =
      (match ty.txt with
       | (Var _ | Wildcard | Splice _) as desc -> desc
       | Con (path, args) ->
         Con
           ( map_path path
           , List.map args ~f:(fun (arg : Type_expr.arg) : Type_expr.arg ->
               match arg with
               | Ty { txt = Con ({ txt = Path names; _ }, []); _ }
                 when match names with
                      | [ Name name ] ->
                        Option.is_some (Mode_expr.Atom.of_string name)
                      | _ -> false ->
                 (* A mode argument, read as one by the parameter's kind. *)
                 arg
               | Ty ty -> Ty (go ty)
               | Row r -> Row (row r)
               | Mode _ -> arg) )
       | Arrow (a, b) -> Arrow (go a, go b)
       | Curried_arrow (a, m, b) -> Curried_arrow (go a, m, go b)
       | Implicit_arrow (name, mty, b) ->
         let mty =
           map_mty_paths_scoped
             ~bound_types
             ~bound_modules
             ~opaque_bindings
             mty
             ~f
         in
         let b =
           map_type_paths_scoped
             ~bound_types
             ~bound_modules:(Set.add bound_modules name.txt)
             ~opaque_bindings
             b
             ~f
         in
         Implicit_arrow (name, mty, b)
       | Tuple tys -> Tuple (List.map tys ~f:go)
       | Code { inner; context } ->
         Code { inner = go inner; context = row context }
       | Record r -> Record (row r)
       | Variant r -> Variant (row r)
       | Mut ty -> Mut (go ty)
       | Immut ty -> Immut (go ty)
       | Maybe_mut (p, ty) -> Maybe_mut (p, go ty)
       | Maybe_present (p, ty) -> Maybe_present (p, go ty)
       | Moded (ty, m) -> Moded (go ty, m)
       | Write_mode (ty, m) -> Write_mode (go ty, m)
       | Constrained (ty, c) -> Constrained (go ty, c)
       | Bounded (ty, bounds) ->
         Bounded
           ( go ty
           , List.map
               bounds
               ~f:
                 (map_bound_paths_scoped
                    ~bound_types
                    ~bound_modules
                    ~opaque_bindings
                    ~f) )
       | Recursive (ty, var) -> Recursive (go ty, var)
       | Modality (ty, m) -> Modality (go ty, m)
       | Package mty ->
         Package
           (map_mty_paths_scoped
              ~bound_types
              ~bound_modules
              ~opaque_bindings
              mty
              ~f)
       | Coroutine { arg; yield; ret; frame } ->
         Coroutine
           { arg = go arg
           ; yield = go yield
           ; ret = go ret
           ; frame =
               Option.map frame ~f:(function
                 | Type_expr.Frame.Wildcard ability ->
                   Type_expr.Frame.Wildcard ability
                 | Type ty -> Type (go ty))
           }
       | Unboxed_arrow { arg; ret; frame } ->
         Unboxed_arrow
           { arg = go arg
           ; ret = go ret
           ; frame =
               Option.map frame ~f:(function
                 | Type_expr.Frame.Wildcard ability ->
                   Type_expr.Frame.Wildcard ability
                 | Type ty -> Type (go ty))
           })
  }

and map_mty_paths_scoped
  ~bound_types
  ~bound_modules
  ~opaque_bindings
  (mty : Module_type.t)
  ~f
  : Module_type.t
  =
  let rec go_kind ~bound_types ~bound_modules ~opaque_bindings
    : Type_decl.Kind.t -> Type_decl.Kind.t
    =
    let go_ty t =
      map_type_paths_scoped ~bound_types ~bound_modules ~opaque_bindings t ~f
    in
    function
    | Variant ctors ->
      Variant (List.map ctors ~f:(fun (n, ts) -> n, List.map ts ~f:go_ty))
    | Record fields -> Record (List.map fields ~f:(fun (n, t) -> n, go_ty t))
    | Alias t -> Alias (go_ty t)
    | (Abstract | Abstract_unsized | Splice _) as k -> k
    | Malformed k ->
      Malformed (go_kind ~bound_types ~bound_modules ~opaque_bindings k)
  in
  let go_decl ~bound_types ~bound_modules ~opaque_bindings (d : Type_decl.t)
    : Type_decl.t
    =
    { d with
      kind = go_kind ~bound_types ~bound_modules ~opaque_bindings d.kind
    }
  in
  let rec collect_included_bindings (bt, bm, opaque) (m : Module_type.t) =
    match m.txt with
    | Sig items ->
      List.fold
        items
        ~init:(bt, bm, opaque)
        ~f:(fun (bt, bm, opaque) (item : Module_type.Item.t) ->
          match item.txt with
          | Type d -> Set.add bt d.name.txt, bm, opaque
          | Module (n, _)
          | Module_alias (n, _)
          | Implicit_module { name = n; _ } -> bt, Set.add bm n.txt, opaque
          | Include inner -> collect_included_bindings (bt, bm, opaque) inner
          | Include_splice _
          | Apply _
          | Include_apply _
          | Default_apply _
          | Apply_rest _ -> bt, bm, true
          | Val _ | Exception _ | Module_type _ -> bt, bm, opaque)
    | With (inner, _) -> collect_included_bindings (bt, bm, opaque) inner
    | Path _ | Functor _ -> bt, bm, opaque
  in
  { mty with
    txt =
      (match mty.txt with
       | Path _ as desc -> desc
       | Sig items ->
         let _, _, _, rev_items =
           List.fold
             items
             ~init:(bound_types, bound_modules, opaque_bindings, [])
             ~f:(fun (bt, bm, opaque, acc) (item : Module_type.Item.t) ->
               let go_ty t =
                 map_type_paths_scoped
                   ~bound_types:bt
                   ~bound_modules:bm
                   ~opaque_bindings:opaque
                   t
                   ~f
               in
               let go_mty m =
                 map_mty_paths_scoped
                   ~bound_types:bt
                   ~bound_modules:bm
                   ~opaque_bindings:opaque
                   m
                   ~f
               in
               let txt, bt, bm, opaque =
                 match item.txt with
                 | Module_type.Item.Type d ->
                   let bt_body =
                     if d.nonrec_ then bt else Set.add bt d.name.txt
                   in
                   let d =
                     go_decl
                       ~bound_types:bt_body
                       ~bound_modules:bm
                       ~opaque_bindings:opaque
                       d
                   in
                   Module_type.Item.Type d, Set.add bt d.name.txt, bm, opaque
                 | Val { name; mut_; ty } ->
                   ( Module_type.Item.Val { name; mut_; ty = go_ty ty }
                   , bt
                   , bm
                   , opaque )
                 | Exception (n, ts) ->
                   Exception (n, List.map ts ~f:go_ty), bt, bm, opaque
                 | Module (n, m) ->
                   Module (n, go_mty m), bt, Set.add bm n.txt, opaque
                 | Module_alias (n, _) as d -> d, bt, Set.add bm n.txt, opaque
                 | Implicit_module
                     { name = n; type_params; implicit_params; mty; fallback }
                   ->
                   let bm_inner, rev_ips =
                     List.fold
                       implicit_params
                       ~init:(bm, [])
                       ~f:(fun (bm_cur, acc) (p, p_mty) ->
                         let p_mty =
                           map_mty_paths_scoped
                             ~bound_types:bt
                             ~bound_modules:bm_cur
                             ~opaque_bindings:opaque
                             p_mty
                             ~f
                         in
                         Set.add bm_cur p.txt, (p, p_mty) :: acc)
                   in
                   let mty =
                     map_mty_paths_scoped
                       ~bound_types:bt
                       ~bound_modules:bm_inner
                       ~opaque_bindings:opaque
                       mty
                       ~f
                   in
                   ( Implicit_module
                       { name = n
                       ; type_params
                       ; implicit_params = List.rev rev_ips
                       ; mty
                       ; fallback
                       }
                   , bt
                   , Set.add bm n.txt
                   , opaque )
                 | Module_type (n, m) ->
                   Module_type (n, go_mty m), bt, bm, opaque
                 | Include m ->
                   let m = go_mty m in
                   let bt, bm, opaque =
                     collect_included_bindings (bt, bm, opaque) m
                   in
                   Include m, bt, bm, opaque
                 | Include_splice _ as d -> d, bt, bm, true
                 | (Apply _ | Include_apply _ | Default_apply _ | Apply_rest _)
                   as d -> d, bt, bm, true
               in
               bt, bm, opaque, { item with txt } :: acc)
         in
         Sig (List.rev rev_items)
       | With (inner, With_type (mods, decl)) ->
         With
           ( map_mty_paths_scoped
               ~bound_types
               ~bound_modules
               ~opaque_bindings
               inner
               ~f
           , With_type
               (mods, go_decl ~bound_types ~bound_modules ~opaque_bindings decl)
           )
       | With (inner, (With_module _ as c)) ->
         With
           ( map_mty_paths_scoped
               ~bound_types
               ~bound_modules
               ~opaque_bindings
               inner
               ~f
           , c )
       | Functor ((name, param), res) ->
         let param =
           map_mty_paths_scoped
             ~bound_types
             ~bound_modules
             ~opaque_bindings
             param
             ~f
         in
         let res =
           map_mty_paths_scoped
             ~bound_types
             ~bound_modules:(Set.add bound_modules name.txt)
             ~opaque_bindings
             res
             ~f
         in
         Functor ((name, param), res))
  }

and map_bound_paths_scoped
  ~bound_types
  ~bound_modules
  ~opaque_bindings
  (bound : Type_expr.Bound.t)
  ~f
  : Type_expr.Bound.t
  =
  let go_ty t =
    map_type_paths_scoped ~bound_types ~bound_modules ~opaque_bindings t ~f
  in
  let go_row r =
    map_row_paths_scoped ~bound_types ~bound_modules ~opaque_bindings r ~f
  in
  { bound with
    txt =
      (match bound.txt with
       | Row_bound { lower; upper; except; locks } ->
         Row_bound { lower = go_row lower; upper = go_row upper; except; locks }
       | Presence_bound _ as desc -> desc
       | Equal { guard; left; right } ->
         Equal { guard; left = go_ty left; right = go_ty right }
       | Assign { guard; name; ty; inner; outer; locks } ->
         Assign { guard; name; ty = go_ty ty; inner; outer; locks })
  }

and map_row_paths_scoped
  ~bound_types
  ~bound_modules
  ~opaque_bindings
  (row : Type_expr.row)
  ~f
  : Type_expr.row
  =
  { row with
    txt =
      (match row.txt with
       | (Empty | Var _) as desc -> desc
       | Extend (name, ty, rest) ->
         Extend
           ( name
           , map_type_paths_scoped
               ~bound_types
               ~bound_modules
               ~opaque_bindings
               ty
               ~f
           , map_row_paths_scoped
               ~bound_types
               ~bound_modules
               ~opaque_bindings
               rest
               ~f )
       | Absent (name, rest) ->
         Absent
           ( name
           , map_row_paths_scoped
               ~bound_types
               ~bound_modules
               ~opaque_bindings
               rest
               ~f ))
  }
;;

let map_type_paths (ty : Type_expr.t) ~f : Type_expr.t =
  map_type_paths_scoped
    ~bound_types:String.Set.empty
    ~bound_modules:String.Set.empty
    ~opaque_bindings:false
    ty
    ~f
;;
