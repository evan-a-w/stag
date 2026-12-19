open! Import

module Int_pair = struct
  module T = struct
    type t = int * int [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

module Handlers = struct
  type t =
    { ty_var : (Type.ty, Nothing.t) Type.Var.t -> Type.ty option -> unit
    ; row_var : (Type.row, Type.bound) Type.Var.t -> Type.row option -> unit
    ; presence_var :
        (Type.presence, Type.presence_bound) Type.Var.t -> Type.presence -> unit
    ; arrow_modes : Arrow_modes.t -> Arrow_modes.t option -> unit
    ; code_mode : Arrow_modes.Side.t -> Arrow_modes.Side.t option -> unit
    ; entry_modes : Entry_modes.t -> Entry_modes.t option -> unit
    ; mode_arg : Mode_arg.t -> Mode_arg.t option -> unit
    ; enter_shared : int -> unit
    ; exit_shared : int -> unit
    ; backref_shared : int -> unit
    }

  let noop =
    { ty_var = (fun _ _ -> ())
    ; row_var = (fun _ _ -> ())
    ; presence_var = (fun _ _ -> ())
    ; arrow_modes = (fun _ _ -> ())
    ; code_mode = (fun _ _ -> ())
    ; entry_modes = (fun _ _ -> ())
    ; mode_arg = (fun _ _ -> ())
    ; enter_shared = (fun _ -> ())
    ; exit_shared = (fun _ -> ())
    ; backref_shared = (fun _ -> ())
    }
  ;;
end

module Bound = struct
  type t =
    { ty : Int.Set.t
    ; row : Int.Set.t
    ; pres : Int.Set.t
    ; mode : Int.Set.t
    }

  let empty =
    { ty = Int.Set.empty
    ; row = Int.Set.empty
    ; pres = Int.Set.empty
    ; mode = Int.Set.empty
    }
  ;;

  let add_params t (params : Type.arg list) =
    List.fold params ~init:t ~f:(fun acc -> function
      | Type.ATy ty ->
        (match Type.canonical_ty ty with
         | TVar { id; _ } -> { acc with ty = Set.add acc.ty id }
         | _ -> acc)
      | ARow row ->
        (match Type.canonical_row row with
         | RVar { id; _ } -> { acc with row = Set.add acc.row id }
         | _ -> acc)
      | AMode m ->
        (match m with
         | Mode_arg.Var v ->
           { acc with mode = Set.add acc.mode (Mode.Var.id v) }
         | Mode_arg.Fixed _ -> acc))
  ;;
end

let rec same_path ~self_map (p1 : Module_path.t) (p2 : Module_path.t) =
  let same_root =
    match p1.root, p2.root with
    | Self id1, Self id2 ->
      (match Map.find self_map id1 with
       | Some mapped -> Int.equal mapped id2
       | None -> Int.equal id1 id2)
    | r1, r2 -> Module_path.Root.equal r1 r2
  in
  same_root
  &&
  let rec same_segs s1 s2 =
    match s1, s2 with
    | [], [] -> true
    | seg1 :: r1, seg2 :: r2 -> same_seg seg1 seg2 && same_segs r1 r2
    | _, _ -> false
  and same_seg (seg1 : Module_path.Segment.t) (seg2 : Module_path.Segment.t) =
    match seg1, seg2 with
    | Name a, Name b -> String.equal a b
    | Struct_arg (a, i), Struct_arg (b, j) -> String.equal a b && Int.equal i j
    | Apply (f1, args1), Apply (f2, args2) ->
      same_seg f1 f2
      &&
        (match List.for_all2 args1 args2 ~f:(same_path ~self_map) with
        | Ok b -> b
        | Unequal_lengths -> false)
    | (Name _ | Struct_arg _ | Apply _), _ -> false
  in
  same_segs p1.segments p2.segments
;;

let same_canonical_name ~self_map (a : Canonical_name.t) (b : Canonical_name.t) =
  if Map.is_empty self_map
  then Canonical_name.equal a b
  else String.equal a.name b.name && same_path ~self_map a.module_ b.module_
;;

let max_alias_depth = 128

let seen_int_pair table_ref pair =
  let table =
    match !table_ref with
    | Some table -> table
    | None ->
      let table = Int_pair.Hash_set.create () in
      table_ref := Some table;
      table
  in
  not (Hash_set.strict_add table pair |> Hash_set.Ok_or_duplicate.is_ok)
;;

let seen_ty_pair table_ref id other =
  let table =
    match !table_ref with
    | Some table -> table
    | None ->
      let table = Int.Table.create () in
      table_ref := Some table;
      table
  in
  let bucket = Hashtbl.find_multi table id in
  let matches prev =
    phys_equal prev other
    ||
    match prev, other with
    | Type.TCon _, Type.TCon _ -> Type.same_ty prev other
    | _ -> false
  in
  if List.exists bucket ~f:matches
  then true
  else (
    Hashtbl.add_multi table ~key:id ~data:other;
    false)
;;

let seen_row_pair table_ref id other =
  let table =
    match !table_ref with
    | Some table -> table
    | None ->
      let table = Int.Table.create () in
      table_ref := Some table;
      table
  in
  let bucket = Hashtbl.find_multi table id in
  if List.exists bucket ~f:(phys_equal other)
  then true
  else (
    Hashtbl.add_multi table ~key:id ~data:other;
    false)
;;

let seen_extend_row_pair table_ref label s_row i_row =
  let table =
    match !table_ref with
    | Some table -> table
    | None ->
      let table = String.Table.create () in
      table_ref := Some table;
      table
  in
  let bucket = Hashtbl.find_multi table label in
  if List.exists bucket ~f:(fun (s', i') ->
       phys_equal s' s_row && phys_equal i' i_row)
  then true
  else (
    Hashtbl.add_multi table ~key:label ~data:(s_row, i_row);
    false)
;;

let mem_expanded table_ref name s i =
  match !table_ref with
  | None -> false
  | Some table ->
    List.exists (Hashtbl.find_multi table name) ~f:(fun (s', i') ->
      Type.same_ty s' s && Type.same_ty i' i)
;;

let add_expanded table_ref name s i =
  let table =
    match !table_ref with
    | Some table -> table
    | None ->
      let table = Canonical_name.Table.create () in
      table_ref := Some table;
      table
  in
  Hashtbl.add_multi table ~key:name ~data:(s, i)
;;

let walk_roots
  ~expand
  ~preserve_tail
  (handlers : Handlers.t)
  (roots : (Type.arg * Type.arg option) list)
  =
  (* Single-sided walks ([other = None]) track visited [Link]s, record / variant
     nodes, and [RExtend] cells globally rather than per path so DAG-shared
     links and cycles terminate in linear time. Each tracked node is assigned a
     sequential ordinal on first visit and bracketed by [enter_shared] /
     [exit_shared]; revisits invoke [backref_shared] with that ordinal without
     re-traversing. *)
  let seen_single_ty = ref None in
  let seen_single_row = ref None in
  let seen_single_node = ref None in
  let seen_single_extend = ref None in
  let next_shared = ref 0 in
  let alloc_shared () =
    let id = !next_shared in
    incr next_shared;
    id
  in
  let visit_single_int table_ref key ~f =
    let table =
      match !table_ref with
      | Some table -> table
      | None ->
        let table = Int.Table.create () in
        table_ref := Some table;
        table
    in
    match Hashtbl.find table key with
    | Some ordinal -> handlers.backref_shared ordinal
    | None ->
      let ordinal = alloc_shared () in
      Hashtbl.set table ~key ~data:ordinal;
      handlers.enter_shared ordinal;
      f ();
      handlers.exit_shared ordinal
  in
  let visit_single_extend table_ref label row ~f =
    let table =
      match !table_ref with
      | Some table -> table
      | None ->
        let table = String.Table.create () in
        table_ref := Some table;
        table
    in
    match
      List.find (Hashtbl.find_multi table label) ~f:(fun (prev, _) ->
        phys_equal prev row)
    with
    | Some (_, ordinal) -> handlers.backref_shared ordinal
    | None ->
      let ordinal = alloc_shared () in
      Hashtbl.add_multi table ~key:label ~data:(row, ordinal);
      handlers.enter_shared ordinal;
      f ();
      handlers.exit_shared ordinal
  in
  let seen_s_ty = ref None in
  let seen_i_ty = ref None in
  let seen_s_row = ref None in
  let seen_i_row = ref None in
  let seen_extend_rows = ref None in
  let seen_node_pairs = ref None in
  let seen_expanded_s = ref None in
  let seen_expanded_i = ref None in
  let empty = Canonical_name.Set.empty in
  let rec walk_ty
    ~fuel
    ~self_map
    ~bound
    ~expanding_s
    ~expanding_i
    (s : Type.ty)
    other
    =
    match s with
    | TVar { id; state = Link target; _ } ->
      (match other with
       | None ->
         visit_single_int seen_single_ty id ~f:(fun () ->
           walk_ty ~fuel ~self_map ~bound ~expanding_s ~expanding_i target None)
       | Some i ->
         if not (seen_ty_pair seen_s_ty id i)
         then
           walk_ty
             ~fuel
             ~self_map
             ~bound
             ~expanding_s
             ~expanding_i
             target
             (Some i))
    | TVar var ->
      if not (Set.mem bound.Bound.ty var.id) then handlers.ty_var var other
    | _ ->
      (match other with
       | Some (TVar { id = iid; state = Link target; _ }) ->
         if not (seen_ty_pair seen_i_ty iid s)
         then
           walk_ty
             ~fuel
             ~self_map
             ~bound
             ~expanding_s
             ~expanding_i
             s
             (Some target)
       | _ ->
         walk_ty_struct ~fuel ~self_map ~bound ~expanding_s ~expanding_i s other)
  and expand_s sn sargs s i ~fuel ~self_map ~bound ~expanding_s ~expanding_i =
    if fuel > 0 && not (Set.mem expanding_s sn)
    then
      if mem_expanded seen_expanded_s sn s i
      then `Already_seen
      else (
        match expand sn sargs with
        | Some expanded ->
          add_expanded seen_expanded_s sn s i;
          walk_ty
            ~fuel:(fuel - 1)
            ~self_map
            ~bound
            ~expanding_s:(Set.add expanding_s sn)
            ~expanding_i
            expanded
            (Some i);
          `Expanded
        | None -> `Not_alias)
    else `Not_alias
  and expand_i in_ iargs s i ~fuel ~self_map ~bound ~expanding_s ~expanding_i =
    if fuel > 0
       && (not (Set.mem expanding_i in_))
       && not (mem_expanded seen_expanded_i in_ s i)
    then (
      match expand in_ iargs with
      | Some expanded' ->
        add_expanded seen_expanded_i in_ s i;
        walk_ty
          ~fuel:(fuel - 1)
          ~self_map
          ~bound
          ~expanding_s
          ~expanding_i:(Set.add expanding_i in_)
          s
          (Some expanded')
      | None -> ())
  and walk_ty_struct ~fuel ~self_map ~bound ~expanding_s ~expanding_i s other =
    match s, other with
    | ( ( TArrow _
        | TTuple _
        | TCode _
        | TRecord _
        | TVariant _
        | TPackage _
        | TCoroutine _
        | TFrame _ )
      , Some (TCon (in_, iargs) as i) ) ->
      expand_i in_ iargs s i ~fuel ~self_map ~bound ~expanding_s ~expanding_i
    | TArrow (sa, sr, sm), None ->
      handlers.arrow_modes sm None;
      walk_ty
        ~fuel
        ~self_map
        ~bound
        ~expanding_s:empty
        ~expanding_i:empty
        sa
        None;
      walk_ty
        ~fuel
        ~self_map
        ~bound
        ~expanding_s:empty
        ~expanding_i:empty
        sr
        None
    | TArrow (sa, sr, sm), Some (TArrow (ia, ir, im)) ->
      handlers.arrow_modes sm (Some im);
      walk_ty
        ~fuel
        ~self_map
        ~bound
        ~expanding_s:empty
        ~expanding_i:empty
        sa
        (Some ia);
      walk_ty
        ~fuel
        ~self_map
        ~bound
        ~expanding_s:empty
        ~expanding_i:empty
        sr
        (Some ir)
    | TTuple ss, None ->
      List.iter ss ~f:(fun sa ->
        walk_ty
          ~fuel
          ~self_map
          ~bound
          ~expanding_s:empty
          ~expanding_i:empty
          sa
          None)
    | TTuple ss, Some (TTuple is) when List.length ss = List.length is ->
      List.iter2_exn ss is ~f:(fun sa ia ->
        walk_ty
          ~fuel
          ~self_map
          ~bound
          ~expanding_s:empty
          ~expanding_i:empty
          sa
          (Some ia))
    | TCon (_, sargs), None ->
      List.iter sargs ~f:(fun sa -> walk_arg ~fuel ~self_map ~bound sa None)
    | TCon (sn, sargs), Some (TCon (in_, iargs))
      when same_canonical_name ~self_map sn in_
           && List.length sargs = List.length iargs ->
      List.iter2_exn sargs iargs ~f:(fun sa ia ->
        walk_arg ~fuel ~self_map ~bound sa (Some ia))
    | TCon (sn, sargs), Some i ->
      (match
         expand_s sn sargs s i ~fuel ~self_map ~bound ~expanding_s ~expanding_i
       with
       | `Already_seen | `Expanded -> ()
       | `Not_alias ->
         (match i with
          | TCon (in_, iargs) ->
            expand_i
              in_
              iargs
              s
              i
              ~fuel
              ~self_map
              ~bound
              ~expanding_s
              ~expanding_i
          | _ -> ()))
    | TCoroutine { arg; yield; ret; frame; modes = _ }, None ->
      List.iter [ arg; yield; ret; frame ] ~f:(fun s ->
        walk_ty
          ~fuel
          ~self_map
          ~bound
          ~expanding_s:empty
          ~expanding_i:empty
          s
          None)
    | TCoroutine { arg; yield; ret; frame; modes = _ }, Some (TCoroutine i) ->
      List.iter2_exn
        [ arg; yield; ret; frame ]
        [ i.arg; i.yield; i.ret; i.frame ]
        ~f:(fun s i ->
          walk_ty
            ~fuel
            ~self_map
            ~bound
            ~expanding_s:empty
            ~expanding_i:empty
            s
            (Some i))
    | TFrame { args; id = _ }, None ->
      List.iter args ~f:(fun s ->
        walk_ty
          ~fuel
          ~self_map
          ~bound
          ~expanding_s:empty
          ~expanding_i:empty
          s
          None)
    | ( TFrame { id = sid; args = sargs }
      , Some (TFrame { id = iid; args = iargs }) )
      when Frame_id.equal sid iid && List.length sargs = List.length iargs ->
      List.iter2_exn sargs iargs ~f:(fun s i ->
        walk_ty
          ~fuel
          ~self_map
          ~bound
          ~expanding_s:empty
          ~expanding_i:empty
          s
          (Some i))
    | TCode { inner = si; context = sc; mode = sm }, None ->
      handlers.code_mode sm None;
      walk_ty
        ~fuel
        ~self_map
        ~bound
        ~expanding_s:empty
        ~expanding_i:empty
        si
        None;
      walk_row ~fuel ~self_map ~bound sc None
    | ( TCode { inner = si; context = sc; mode = sm }
      , Some (TCode { inner = ii; context = ic; mode = im }) ) ->
      handlers.code_mode sm (Some im);
      walk_ty
        ~fuel
        ~self_map
        ~bound
        ~expanding_s:empty
        ~expanding_i:empty
        si
        (Some ii);
      walk_row ~fuel ~self_map ~bound sc (Some ic)
    | (TRecord { id; row = sr } | TVariant { id; row = sr }), None ->
      visit_single_int seen_single_node id ~f:(fun () ->
        walk_row_single ~self_map ~bound sr)
    | TRecord { id = id1; row = sr }, Some (TRecord { id = id2; row = ir })
    | TVariant { id = id1; row = sr }, Some (TVariant { id = id2; row = ir }) ->
      if not (seen_int_pair seen_node_pairs (id1, id2))
      then walk_row ~fuel ~self_map ~bound sr (Some ir)
    | TPackage ps, None -> walk_package_sig ~fuel ~self_map ~bound ps None
    | TPackage ps, Some (TPackage pi) ->
      walk_package_sig ~fuel ~self_map ~bound ps (Some pi)
    | TImplicit { param = ps; body = bs }, None ->
      List.iter ps.with_types ~f:(fun w ->
        walk_ty
          ~fuel
          ~self_map
          ~bound
          ~expanding_s:empty
          ~expanding_i:empty
          w.rhs
          None);
      walk_ty
        ~fuel
        ~self_map
        ~bound
        ~expanding_s:empty
        ~expanding_i:empty
        bs
        None
    | ( TImplicit { param = ps; body = bs }
      , Some (TImplicit { param = pi; body = bi }) ) ->
      let self_map' = Map.set self_map ~key:ps.self ~data:pi.self in
      if List.length ps.with_types = List.length pi.with_types
      then
        List.iter2_exn ps.with_types pi.with_types ~f:(fun ws wi ->
          walk_ty
            ~fuel
            ~self_map
            ~bound
            ~expanding_s:empty
            ~expanding_i:empty
            ws.rhs
            (Some wi.rhs));
      walk_ty
        ~fuel
        ~self_map:self_map'
        ~bound
        ~expanding_s:empty
        ~expanding_i:empty
        bs
        (Some bi)
    | _ -> ()
  and walk_package_sig
    ~fuel
    ~self_map
    ~bound
    (ps : Type.package_sig)
    (other : Type.package_sig option)
    =
    let walk_t ~self_map ~bound s o =
      walk_ty ~fuel ~self_map ~bound ~expanding_s:empty ~expanding_i:empty s o
    in
    match other with
    | None ->
      List.iter ps.items ~f:(fun item ->
        walk_package_item ~fuel ~self_map ~bound item None)
    | Some pi ->
      let self_map =
        match Module_path.self_id ps.self, Module_path.self_id pi.self with
        | Some sid, Some iid -> Map.set self_map ~key:sid ~data:iid
        | _ -> self_map
      in
      if List.length ps.items = List.length pi.items
      then
        List.iter2_exn ps.items pi.items ~f:(fun s_item i_item ->
          walk_package_item ~fuel ~self_map ~bound s_item (Some i_item))
      else ignore (walk_t : self_map:_ -> bound:_ -> _ -> _ -> unit)
  and walk_package_item
    ~fuel
    ~self_map
    ~bound
    (s_item : Type.package_item)
    (i_item : Type.package_item option)
    =
    let walk_t ~bound s o =
      walk_ty ~fuel ~self_map ~bound ~expanding_s:empty ~expanding_i:empty s o
    in
    match s_item, i_item with
    | PType { params; kind; _ }, None ->
      let bound = Bound.add_params bound params in
      (match kind with
       | PAbstract -> ()
       | PAlias ty -> walk_t ~bound ty None
       | PVariant ctors ->
         List.iter ctors ~f:(fun (_, args, _) ->
           List.iter args ~f:(fun a -> walk_t ~bound a None))
       | PRecord fields ->
         List.iter fields ~f:(fun (_, ty, _) -> walk_t ~bound ty None))
    | PType { params; kind = sk; _ }, Some (PType { kind = ik; _ }) ->
      let bound = Bound.add_params bound params in
      (match sk, ik with
       | PAbstract, PAbstract -> ()
       | PAlias st, PAlias it -> walk_t ~bound st (Some it)
       | PVariant sctors, PVariant ictors
         when List.length sctors = List.length ictors ->
         List.iter2_exn sctors ictors ~f:(fun (_, sargs, _) (_, iargs, _) ->
           if List.length sargs = List.length iargs
           then
             List.iter2_exn sargs iargs ~f:(fun sa ia ->
               walk_t ~bound sa (Some ia)))
       | PRecord sfields, PRecord ifields
         when List.length sfields = List.length ifields ->
         List.iter2_exn sfields ifields ~f:(fun (_, st, _) (_, it, _) ->
           walk_t ~bound st (Some it))
       | _ -> ())
    | PVal { ty; _ }, None -> walk_t ~bound ty None
    | PVal { ty = st; _ }, Some (PVal { ty = it; _ }) ->
      walk_t ~bound st (Some it)
    | PException { args; _ }, None ->
      List.iter args ~f:(fun a -> walk_t ~bound a None)
    | PException { args = sargs; _ }, Some (PException { args = iargs; _ })
      when List.length sargs = List.length iargs ->
      List.iter2_exn sargs iargs ~f:(fun sa ia -> walk_t ~bound sa (Some ia))
    | PModule { sig_; _ }, None ->
      walk_package_sig ~fuel ~self_map ~bound sig_ None
    | PModule { sig_ = ss; _ }, Some (PModule { sig_ = is_; _ }) ->
      walk_package_sig ~fuel ~self_map ~bound ss (Some is_)
    | PModule_type { sig_; _ }, None ->
      walk_package_sig ~fuel ~self_map ~bound sig_ None
    | PModule_type { sig_ = ss; _ }, Some (PModule_type { sig_ = is_; _ }) ->
      walk_package_sig ~fuel ~self_map ~bound ss (Some is_)
    | PModule_alias _, (None | Some (PModule_alias _)) -> ()
    | _, Some _ -> ()
  and walk_arg ~fuel ~self_map ~bound (arg : Type.arg) (arg' : Type.arg option) =
    match arg, arg' with
    | ATy ty, Some (ATy ty') ->
      walk_ty
        ~fuel
        ~self_map
        ~bound
        ~expanding_s:empty
        ~expanding_i:empty
        ty
        (Some ty')
    | ATy ty, None ->
      walk_ty
        ~fuel
        ~self_map
        ~bound
        ~expanding_s:empty
        ~expanding_i:empty
        ty
        None
    | ARow row, Some (ARow row') ->
      walk_row ~fuel ~self_map ~bound row (Some row')
    | ARow row, None -> walk_row ~fuel ~self_map ~bound row None
    | AMode mode, Some (AMode mode') ->
      let is_bound =
        match mode with
        | Mode_arg.Var v -> Set.mem bound.Bound.mode (Mode.Var.id v)
        | Mode_arg.Fixed _ -> false
      in
      if not is_bound then handlers.mode_arg mode (Some mode')
    | AMode mode, None ->
      let is_bound =
        match mode with
        | Mode_arg.Var v -> Set.mem bound.Bound.mode (Mode.Var.id v)
        | Mode_arg.Fixed _ -> false
      in
      if not is_bound then handlers.mode_arg mode None
    | (ATy _ | ARow _ | AMode _), Some _ -> ()
  and walk_row
    ~fuel
    ~self_map
    ~bound
    (s_row : Type.row)
    (other : Type.row option)
    =
    match other with
    | None -> walk_row_single ~self_map ~bound s_row
    | Some i_row -> walk_row_pair ~fuel ~self_map ~bound s_row i_row
  and walk_row_single ~self_map ~bound (row : Type.row) =
    match row with
    | REmpty -> ()
    | RVar { id; state = Link target; _ } ->
      visit_single_int seen_single_row id ~f:(fun () ->
        walk_row_single ~self_map ~bound target)
    | RVar var ->
      if not (Set.mem bound.Bound.row var.id) then handlers.row_var var None
    | RExtend (label, _pres, _assigned, modes, ty, rest) as row ->
      visit_single_extend seen_single_extend label row ~f:(fun () ->
        Option.iter modes ~f:(fun m -> handlers.entry_modes m None);
        walk_ty
          ~fuel:max_alias_depth
          ~self_map
          ~bound
          ~expanding_s:empty
          ~expanding_i:empty
          ty
          None;
        walk_row_single ~self_map ~bound rest)
  and walk_row_pair ~fuel ~self_map ~bound (s_row : Type.row) (i_row : Type.row)
    =
    match s_row with
    | RVar { id; state = Link target; _ } ->
      if not (seen_row_pair seen_s_row id i_row)
      then walk_row_pair ~fuel ~self_map ~bound target i_row
    | _ ->
      (match i_row with
       | RVar { id; state = Link target; _ } ->
         if not (seen_row_pair seen_i_row id s_row)
         then walk_row_pair ~fuel ~self_map ~bound s_row target
       | _ ->
         let already_seen =
           match s_row with
           | RExtend (label, _, _, _, _, _) ->
             seen_extend_row_pair seen_extend_rows label s_row i_row
           | REmpty | RVar _ -> false
         in
         if not already_seen
         then (
           let rec collect_inst seen spine acc (row : Type.row) =
             match row with
             | REmpty -> acc, Type.REmpty
             | RVar { id; state = Link target; _ } ->
               if Set.mem spine id
               then acc, Type.REmpty
               else collect_inst seen (Set.add spine id) acc target
             | RVar _ as tail ->
               acc, if preserve_tail then tail else Type.REmpty
             | RExtend (label, pres, _assigned, modes, ty, rest) ->
               if Set.mem seen label
               then collect_inst seen spine acc rest
               else (
                 let seen = Set.add seen label in
                 let pres =
                   match Type.canonical_presence pres with
                   | Present -> Type.Present
                   | Absent -> Type.Absent
                   | PVar _ as p -> if preserve_tail then p else Type.Absent
                 in
                 collect_inst
                   seen
                   spine
                   (Map.set acc ~key:label ~data:(pres, modes, ty))
                   rest)
           in
           let inst_entries, tail_row =
             collect_inst String.Set.empty Int.Set.empty String.Map.empty i_row
           in
           let rec walk_scheme consumed spine (row : Type.row) =
             match row with
             | REmpty -> ()
             | RVar { id; state = Link target; _ } ->
               if not (Set.mem spine id)
               then walk_scheme consumed (Set.add spine id) target
             | RVar var ->
               if not (Set.mem bound.Bound.row var.id)
               then (
                 let residual =
                   Map.fold_right
                     inst_entries
                     ~init:tail_row
                     ~f:(fun ~key:label ~data:(pres, modes, ty) acc ->
                       if Set.mem consumed label
                       then acc
                       else
                         Type.RExtend (label, pres, Type.Absent, modes, ty, acc))
                 in
                 handlers.row_var var (Some residual))
             | RExtend (label, s_pres, _assigned, s_modes, s_ty, s_rest) ->
               if Set.mem consumed label
               then walk_scheme consumed spine s_rest
               else (
                 let consumed = Set.add consumed label in
                 (match Map.find inst_entries label with
                  | Some (i_pres, i_modes, i_ty) ->
                    (match Type.canonical_presence s_pres with
                     | PVar var ->
                       if not (Set.mem bound.Bound.pres var.id)
                       then handlers.presence_var var i_pres
                     | Present | Absent -> ());
                    (match i_pres with
                     | Present ->
                       Option.iter s_modes ~f:(fun sm ->
                         handlers.entry_modes sm i_modes);
                       walk_ty
                         ~fuel
                         ~self_map
                         ~bound
                         ~expanding_s:empty
                         ~expanding_i:empty
                         s_ty
                         (Some i_ty)
                     | PVar _ when preserve_tail ->
                       Option.iter s_modes ~f:(fun sm ->
                         handlers.entry_modes sm i_modes);
                       walk_ty
                         ~fuel
                         ~self_map
                         ~bound
                         ~expanding_s:empty
                         ~expanding_i:empty
                         s_ty
                         (Some i_ty)
                     | Absent | PVar _ -> ())
                  | None ->
                    (match Type.canonical_presence s_pres, tail_row with
                     | PVar var, REmpty ->
                       if not (Set.mem bound.Bound.pres var.id)
                       then handlers.presence_var var Type.Absent
                     | _ -> ()));
                 walk_scheme consumed spine s_rest)
           in
           walk_scheme String.Set.empty Int.Set.empty s_row))
  in
  List.iter roots ~f:(fun (root, other) ->
    walk_arg
      ~fuel:max_alias_depth
      ~self_map:Int.Map.empty
      ~bound:Bound.empty
      root
      other)
;;

let walk
  ~expand
  ?(preserve_tail = true)
  (handlers : Handlers.t)
  (root : Type.arg)
  ~(other : Type.arg option)
  =
  walk_roots ~expand ~preserve_tail handlers [ root, other ]
;;

let walk_single_many (handlers : Handlers.t) (args : Type.arg list) =
  walk_roots
    ~expand:(fun _ _ -> None)
    ~preserve_tail:true
    handlers
    (List.map args ~f:(fun arg -> arg, None))
;;

module Matched = struct
  type t =
    { ty_map : Type.ty Int.Map.t
    ; row_map : Type.row Int.Map.t
    ; pres_map : Type.presence Int.Map.t
    }

  let empty =
    { ty_map = Int.Map.empty; row_map = Int.Map.empty; pres_map = Int.Map.empty }
  ;;

  let is_empty t =
    Map.is_empty t.ty_map && Map.is_empty t.row_map && Map.is_empty t.pres_map
  ;;

  (* A variable bound, through others, to itself is kept rather than expanded
     for ever. *)
  let rec apply_ty t ~fresh_id ~resolving ty =
    if is_empty t then ty else Type.map_ty (mapper t ~fresh_id ~resolving) ty

  and apply_row t ~fresh_id ~resolving row =
    if is_empty t then row else Type.map_row (mapper t ~fresh_id ~resolving) row

  and apply_pres t ~resolving pres =
    match Type.canonical_presence pres with
    | (Present | Absent) as p -> p
    | PVar var ->
      (match Map.find t.pres_map var.id with
       | Some bound when not (Set.mem resolving var.id) ->
         apply_pres t ~resolving:(Set.add resolving var.id) bound
       | Some _ | None -> PVar var)

  and mapper t ~fresh_id ~resolving : Type.Mapper.t =
    { keeps =
        (fun var ->
          (not (Map.mem t.ty_map var.id))
          && (not (Map.mem t.row_map var.id))
          && not (Map.mem t.pres_map var.id))
    ; ty =
        (fun var ->
          match Map.find t.ty_map var.id with
          | Some bound when not (Set.mem resolving var.id) ->
            apply_ty t ~fresh_id ~resolving:(Set.add resolving var.id) bound
          | Some _ | None -> TVar var)
    ; row =
        (fun var ->
          match Map.find t.row_map var.id with
          | Some bound when not (Set.mem resolving var.id) ->
            apply_row t ~fresh_id ~resolving:(Set.add resolving var.id) bound
          | Some _ | None -> RVar var)
    ; presence =
        (fun var ->
          match Map.find t.pres_map var.id with
          | Some bound when not (Set.mem resolving var.id) ->
            apply_pres t ~resolving:(Set.add resolving var.id) bound
          | Some _ | None -> PVar var)
    ; mode = Fn.id
    ; id = fresh_id
    }
  ;;

  let apply t ~fresh_id ty = apply_ty t ~fresh_id ~resolving:Int.Set.empty ty
end

(* With [unbound], the unbound variables of [scheme] are matched too. *)
let match_matching
  ~unbound
  ~expand
  ~preserve_tail
  ~(init : Matched.t)
  ~scheme
  ~instance
  =
  let matches (state : _ Type.var_state) =
    match state with
    | Generic -> true
    | Unbound _ -> unbound
    | Link _ -> false
  in
  let ty_map = ref init.ty_map in
  let row_map = ref init.row_map in
  let pres_map = ref init.pres_map in
  walk
    ~expand
    ~preserve_tail
    { Handlers.noop with
      ty_var =
        (fun var other ->
          match other with
          | Some i when matches var.state ->
            ty_map := Map.set !ty_map ~key:var.id ~data:(Type.canonical_ty i)
          | _ -> ())
    ; row_var =
        (fun var residual ->
          match residual with
          | Some r when matches var.state ->
            row_map := Map.set !row_map ~key:var.id ~data:r
          | _ -> ())
    ; presence_var =
        (fun var i_pres ->
          if matches var.state
          then pres_map := Map.set !pres_map ~key:var.id ~data:i_pres)
    }
    (Type.ATy scheme)
    ~other:(Some (Type.ATy instance));
  { Matched.ty_map = !ty_map; row_map = !row_map; pres_map = !pres_map }
;;

let match_vars = match_matching ~unbound:false
let match_all_vars = match_matching ~unbound:true
