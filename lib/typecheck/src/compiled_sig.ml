open! Import

module Val = struct
  type t =
    { name : string
    ; mut_ : bool
    ; scheme : Type.ty
    ; stage : Mode.Stage.t
    ; provenance : Mode.Provenance.t
    ; access : Mode.Access.t
    ; loc : Loc.t
    ; name_loc : Loc.t
    ; mode_loc : Loc.t
    }
  [@@deriving sexp_of]
end

module Type_decl = struct
  type t =
    { decl : Signature.Type_decl.t
    ; reflected : (Reflected_decl.t option[@sexp.opaque])
    ; loc : Loc.t
    ; name_loc : Loc.t
    }
  [@@deriving sexp_of]
end

module Exception = struct
  type t =
    { ctor : Signature.Constructor.t
    ; loc : Loc.t
    ; name_loc : Loc.t
    }
  [@@deriving sexp_of]
end

module Module_alias = struct
  type t =
    { name : string
    ; target : Module_path.t
    ; views : Syntax.Decl_name.View.t list
    ; loc : Loc.t
    ; name_loc : Loc.t
    }
  [@@deriving sexp_of]
end

module Dropped = struct
  type t =
    | Intact
    | Items of Error_sink.Reported.t Namespace.Name.Map.t
    | All of Error_sink.Reported.t
  [@@deriving sexp_of]

  let is_dropped = function
    | Intact -> false
    | Items _ | All _ -> true
  ;;

  let union a b =
    match a, b with
    | (All _ as all), _ | _, (All _ as all) -> all
    | Intact, t | t, Intact -> t
    | Items a, Items b ->
      Items (Map.merge_skewed a b ~combine:(fun ~key:_ first _ -> first))
  ;;

  let witness_of t name =
    match t with
    | Intact -> None
    | All witness -> Some witness
    | Items members -> Map.find members name
  ;;

  let declares t name = Option.is_some (witness_of t name)
end

module Sig_origin = struct
  type t =
    | Named of
        { name : Canonical_name.t
        ; with_types : Type.Implicit_with_type.t list
        }
    | Include_bundle of (Canonical_name.t * Type.Implicit_with_type.t list) list
  [@@deriving sexp_of]
end

type t =
  | Sig of
      { self : Module_path.t
      ; items : item list
      ; named_sigs : Canonical_name.Set.t
      ; direct_sigs : Canonical_name.Set.t
      ; sig_origin : Sig_origin.t option
      ; dropped : Dropped.t
      ; witness : Error_sink.Reported.t option
      }
  | Functor of
      { params : param list
      ; result : t
      ; witness : Error_sink.Reported.t option
      }

and param =
  { name : string
  ; self : int
  ; sig_ : t
  ; loc : Loc.t
  }

and implicit_module =
  { name : string
  ; type_params : (string * Type.arg) list
  ; fallback : bool
  ; implicit_params : param list
  ; sig_ : t
  ; loc : Loc.t
  ; name_loc : Loc.t
  }

and item =
  | Type of Type_decl.t
  | Val of Val.t
  | Exception of Exception.t
  | Module of
      { name : string
      ; sig_ : t
      ; loc : Loc.t
      ; name_loc : Loc.t
      }
  | Module_alias of Module_alias.t
  | Module_type of
      { name : string
      ; sig_ : t
      ; loc : Loc.t
      ; name_loc : Loc.t
      }
  | Implicit_module of implicit_module
[@@deriving sexp_of]

module Param = struct
  type nonrec t = param =
    { name : string
    ; self : int
    ; sig_ : t
    ; loc : Loc.t
    }
  [@@deriving sexp_of]
end

module Implicit_module = struct
  type nonrec t = implicit_module =
    { name : string
    ; type_params : (string * Type.arg) list
    ; fallback : bool
    ; implicit_params : param list
    ; sig_ : t
    ; loc : Loc.t
    ; name_loc : Loc.t
    }
  [@@deriving sexp_of]
end

module Item = struct
  type nonrec t = item =
    | Type of Type_decl.t
    | Val of Val.t
    | Exception of Exception.t
    | Module of
        { name : string
        ; sig_ : t
        ; loc : Loc.t
        ; name_loc : Loc.t
        }
    | Module_alias of Module_alias.t
    | Module_type of
        { name : string
        ; sig_ : t
        ; loc : Loc.t
        ; name_loc : Loc.t
        }
    | Implicit_module of implicit_module
  [@@deriving sexp_of]
end

let witness = function
  | Sig { witness; _ } | Functor { witness; _ } -> witness
;;

let with_witness t witness =
  match t with
  | Sig s -> Sig { s with witness }
  | Functor f -> Functor { f with witness }
;;

let named_sigs = function
  | Sig { named_sigs; _ } -> named_sigs
  | Functor _ -> Canonical_name.Set.empty
;;

let direct_sigs = function
  | Sig { direct_sigs; _ } -> direct_sigs
  | Functor _ -> Canonical_name.Set.empty
;;

let sig_origin = function
  | Sig { sig_origin; _ } -> sig_origin
  | Functor _ -> None
;;

let with_named_sig cn = function
  | Sig s ->
    Sig
      { s with
        named_sigs = Set.add s.named_sigs cn
      ; direct_sigs = Canonical_name.Set.singleton cn
      ; sig_origin = Some (Named { name = cn; with_types = [] })
      }
  | Functor _ as f -> f
;;

let dropped = function
  | Sig { dropped; _ } -> dropped
  | Functor _ -> Dropped.Intact
;;

let is_dropped = function
  | Sig { dropped; _ } -> Dropped.is_dropped dropped
  | Functor _ -> false
;;

let rec has_values = function
  | Functor _ -> false
  | Sig { items; _ } ->
    List.exists items ~f:(function
      | Val _ -> true
      | Module { sig_ = Sig _ as sub; _ } -> has_values sub
      | Implicit_module
          { type_params = []; implicit_params = []; sig_ = Sig _ as sub; _ } ->
        has_values sub
      | Type _
      | Exception _
      | Module _
      | Module_alias _
      | Module_type _
      | Implicit_module _ -> false)
;;

let find_item t ~f =
  match t with
  | Sig { items; _ } -> List.find_map items ~f
  | Functor _ -> None
;;

let find_val t name =
  find_item t ~f:(function
    | Val v when String.equal v.name name -> Some v
    | _ -> None)
;;

let find_type t name =
  find_item t ~f:(function
    | Type td when String.equal td.decl.name name -> Some td
    | _ -> None)
;;

let find_exception t name =
  find_item t ~f:(function
    | Exception e when String.equal e.ctor.name name -> Some e
    | _ -> None)
;;

let find_module t name =
  find_item t ~f:(function
    | Module { name = n; sig_; _ } when String.equal n name -> Some sig_
    | Implicit_module
        { name = n; type_params = []; implicit_params = []; sig_; _ }
      when String.equal n name -> Some sig_
    | _ -> None)
;;

let find_implicit_module t name =
  find_item t ~f:(function
    | Implicit_module im when String.equal im.name name -> Some im
    | _ -> None)
;;

let implicit_modules = function
  | Functor _ -> []
  | Sig { items; _ } ->
    List.filter_map items ~f:(function
      | Implicit_module im -> Some im
      | Type _ | Val _ | Exception _ | Module _ | Module_alias _ | Module_type _
        -> None)
;;

let find_module_type_with_loc t name =
  find_item t ~f:(function
    | Module_type { name = n; sig_; name_loc; _ } when String.equal n name ->
      Some (sig_, name_loc)
    | _ -> None)
;;

let find_module_type t name =
  Option.map (find_module_type_with_loc t name) ~f:fst
;;

let find_module_alias t name =
  find_item t ~f:(function
    | Module_alias a when String.equal a.name name -> Some a
    | _ -> None)
;;

let first_witness a b = Option.first_some a b

let same_arg_kind (a : Type.arg) (b : Type.arg) =
  match a, b with
  | ATy _, ATy _ | ARow _, ARow _ | AMode _, AMode _ -> true
  | (ATy _ | ARow _ | AMode _), _ -> false
;;

let same_param_kinds a b =
  List.length a = List.length b && List.for_all2_exn a b ~f:same_arg_kind
;;

let substitute_params fresh ~params ~args body =
  if List.is_empty params
  then body
  else (
    let ty_map = Int.Table.create () in
    let row_map = Int.Table.create () in
    let mode_var_map = Int.Table.create () in
    let mode_fix_map = Int.Table.create () in
    List.iter2_exn params args ~f:(fun param arg ->
      match param, arg with
      | Type.ATy (TVar v), Type.ATy ty -> Hashtbl.set ty_map ~key:v.id ~data:ty
      | ARow (RVar v), ARow row -> Hashtbl.set row_map ~key:v.id ~data:row
      | AMode (Var pv), AMode (Var av) ->
        Hashtbl.set mode_var_map ~key:(Mode.Var.id pv) ~data:av
      | AMode (Var pv), AMode (Fixed const) ->
        Hashtbl.set
          mode_fix_map
          ~key:(Mode.Var.id pv)
          ~data:(Mode_arg.Const.to_mode const)
      | (ATy _ | ARow _ | AMode _), _ ->
        raise_s
          [%message
            "Compiled_sig.substitute_params: an argument of another kind than \
             its parameter"
              (param : Type.arg)
              (arg : Type.arg)]);
    let body =
      if Hashtbl.is_empty ty_map
         && Hashtbl.is_empty row_map
         && Hashtbl.is_empty mode_var_map
      then body
      else
        Type.map_ty
          { ty =
              (fun v ->
                Hashtbl.find ty_map v.id |> Option.value ~default:(Type.TVar v))
          ; row =
              (fun v ->
                Hashtbl.find row_map v.id |> Option.value ~default:(Type.RVar v))
          ; presence = (fun v -> Type.PVar v)
          ; keeps =
              (fun (type a b) (v : (a, b) Type.Var.t) ->
                not (Hashtbl.mem ty_map v.id || Hashtbl.mem row_map v.id))
          ; id = (fun () -> Fresh.id fresh)
          ; mode =
              (fun mv ->
                Hashtbl.find mode_var_map (Mode.Var.id mv)
                |> Option.value ~default:mv)
          }
          body
    in
    if Hashtbl.is_empty mode_fix_map
    then body
    else
      Type.fix_modes
        body
        ~fix:(fun mv -> Hashtbl.find mode_fix_map (Mode.Var.id mv))
        ~id:(fun () -> Fresh.id fresh))
;;

(* Cycle-safe, bound-aware, Var_layout-preserving type rewriter. Phase 1 scans
   all reachable types, abbreviations, viewpoints, and Generic row/presence
   bounds. If nothing matches, inputs are returned [phys_equal]. Phase 2
   rewrites types while preserving cycles through [Link]s and
   [TRecord]/[TVariant] nodes. When any [Generic] row/presence bound mentions
   the rewritten target, all reachable [Generic] [RVar]/[PVar]s in the scheme
   are cloned consistently (preserving [in_record] and [watchers] so
   [Var_layout] is intact, and never mutating the original signature's vars). *)
module Type_rewriter = struct
  type t =
    { fresh : Fresh.t
    ; path_hits : Module_path.t -> bool
    ; con_hits : Canonical_name.t -> bool
    ; rewrite_path : Module_path.t -> Module_path.t
    ; rewrite_frame_path : Module_path.t -> Module_path.t
    (** Of the values whose frames sealed frames are: [rewrite_path] but for an
        alias's signature ([substitute_paths ~frames_at]). *)
    ; rewrite_con :
        Canonical_name.t
        -> Type.arg list
        -> [ `Unchanged | `Replace of Type.ty ]
    ; unexpand_abbrev : Canonical_name.t -> bool
    }

  let rewrite_args
    ?(drop_changed_abbrev = false)
    ?(on_rewritten_link = fun ~old_id:_ ~new_id:_ -> ())
    t
    (roots : Type.arg list)
    : Type.arg list
    =
    let seen_ty = Int.Hash_set.create () in
    let seen_row = Int.Hash_set.create () in
    let seen_pres = Int.Hash_set.create () in
    let seen_node = Int.Hash_set.create () in
    let any_hit = ref false in
    let bounds_hit = ref false in
    let hit ~in_bound =
      any_hit := true;
      if in_bound then bounds_hit := true
    in
    let rec scan_ty ~in_bound (ty : Type.ty) =
      match ty with
      | TVar { state = Link target; id; abbreviation; _ } ->
        if not (Hash_set.mem seen_ty id)
        then (
          Hash_set.add seen_ty id;
          Option.iter abbreviation ~f:(fun { name; args } ->
            if t.con_hits name || t.path_hits name.module_ then hit ~in_bound;
            List.iter args ~f:(scan_arg ~in_bound));
          scan_ty ~in_bound target)
      | TVar { state = Unbound _ | Generic; _ } -> ()
      | TCon (name, args) ->
        if t.con_hits name || t.path_hits name.module_ then hit ~in_bound;
        List.iter args ~f:(scan_arg ~in_bound)
      | TArrow (a, r, _) ->
        scan_ty ~in_bound a;
        scan_ty ~in_bound r
      | TTuple ts -> List.iter ts ~f:(scan_ty ~in_bound)
      | TCoroutine { arg; yield; ret; frame; modes = _ } ->
        List.iter [ arg; yield; ret; frame ] ~f:(scan_ty ~in_bound)
      | TFrame { id; args } ->
        (match id with
         | Sealed { value; _ } ->
           if t.path_hits value.module_ then hit ~in_bound
         | Literal _ -> ());
        List.iter args ~f:(scan_ty ~in_bound)
      | TCode { inner; context; mode = _ } ->
        scan_ty ~in_bound inner;
        scan_row ~in_bound context
      | TRecord { id; row } | TVariant { id; row } ->
        if not (Hash_set.mem seen_node id)
        then (
          Hash_set.add seen_node id;
          scan_row ~in_bound row)
      | TPackage psig -> scan_package_sig ~in_bound psig
      | TImplicit { param; body } ->
        Option.iter param.sig_name ~f:(fun cn ->
          if t.path_hits cn.module_ then hit ~in_bound);
        Set.iter param.named_sigs ~f:(fun cn ->
          if t.path_hits cn.module_ then hit ~in_bound);
        List.iter param.with_types ~f:(fun w ->
          List.iter w.params ~f:(scan_arg ~in_bound);
          scan_ty ~in_bound w.rhs);
        List.iter param.sig_types ~f:(fun (_, st) ->
          Option.iter st ~f:(scan_ty ~in_bound));
        Option.iter param.inline_sig ~f:(scan_package_sig ~in_bound);
        scan_ty ~in_bound body
    and scan_package_sig ~in_bound (psig : Type.package_sig) =
      if t.path_hits psig.self then hit ~in_bound;
      Option.iter psig.name ~f:(fun n ->
        if t.path_hits n.module_ then hit ~in_bound);
      List.iter psig.items ~f:(function
        | Type.PType { name = _; params; kind } ->
          List.iter params ~f:(scan_arg ~in_bound);
          (match kind with
           | PAbstract -> ()
           | PAlias ty -> scan_ty ~in_bound ty
           | PVariant ctors ->
             List.iter ctors ~f:(fun (_, args, _) ->
               List.iter args ~f:(scan_ty ~in_bound))
           | PRecord fields ->
             List.iter fields ~f:(fun (_, ty, _) -> scan_ty ~in_bound ty))
        | PVal { ty; _ } -> scan_ty ~in_bound ty
        | PException { args; _ } -> List.iter args ~f:(scan_ty ~in_bound)
        | PModule { sig_; _ } | PModule_type { sig_; _ } ->
          scan_package_sig ~in_bound sig_
        | PModule_alias { target; _ } ->
          if t.path_hits target then hit ~in_bound)
    and scan_arg ~in_bound : Type.arg -> unit = function
      | ATy ty -> scan_ty ~in_bound ty
      | ARow row -> scan_row ~in_bound row
      | AMode _ -> ()
    and scan_row ~in_bound (row : Type.row) =
      match row with
      | REmpty -> ()
      | RExtend (_, presence, assigned, _, ty, rest) ->
        scan_pres ~in_bound presence;
        scan_pres ~in_bound assigned;
        scan_ty ~in_bound ty;
        scan_row ~in_bound rest
      | RVar { state = Link target; id; _ } ->
        if not (Hash_set.mem seen_row id)
        then (
          Hash_set.add seen_row id;
          scan_row ~in_bound target)
      | RVar { state = Generic; id; bounds; kept; _ } ->
        if not (Hash_set.mem seen_row id)
        then (
          Hash_set.add seen_row id;
          List.iter bounds ~f:scan_bound;
          List.iter kept ~f:scan_kept)
      | RVar { state = Unbound _; _ } -> ()
    and scan_pres ~in_bound (p : Type.presence) =
      match p with
      | Present | Absent -> ()
      | PVar { state = Link target; id; _ } ->
        if not (Hash_set.mem seen_pres id)
        then (
          Hash_set.add seen_pres id;
          scan_pres ~in_bound target)
      | PVar { state = Generic; id; bounds; kept; _ } ->
        if not (Hash_set.mem seen_pres id)
        then (
          Hash_set.add seen_pres id;
          List.iter bounds ~f:scan_pbound;
          List.iter kept ~f:scan_kept)
      | PVar { state = Unbound _; _ } -> ()
    and scan_bound (b : Type.bound) =
      Option.iter b.viewpoint ~f:(fun vp ->
        if t.path_hits vp then hit ~in_bound:true);
      scan_row ~in_bound:true b.row
    and scan_pbound : Type.presence_bound -> unit = function
      | At_most p | At_least p -> scan_pres ~in_bound:true p
      | If_present (t1, t2) ->
        scan_ty ~in_bound:true t1;
        scan_ty ~in_bound:true t2
      | If_assigned a ->
        Option.iter a.viewpoint ~f:(fun vp ->
          if t.path_hits vp then hit ~in_bound:true);
        scan_ty ~in_bound:true a.ty
    and scan_kept : Type.kept -> unit = function
      | Row_bound { bound; _ } -> scan_bound bound
      | If_present_kept { ty1; ty2; _ } ->
        scan_ty ~in_bound:true ty1;
        scan_ty ~in_bound:true ty2
      | If_assigned_kept { assign; _ } ->
        Option.iter assign.viewpoint ~f:(fun vp ->
          if t.path_hits vp then hit ~in_bound:true);
        scan_ty ~in_bound:true assign.ty
    in
    List.iter roots ~f:(scan_arg ~in_bound:false);
    if not !any_hit
    then roots
    else (
      let clone_bounds = !bounds_hit in
      let ty_links = Int.Table.create () in
      let row_links = Int.Table.create () in
      let pres_links = Int.Table.create () in
      let nodes = Int.Table.create () in
      let gen_rows = Int.Table.create () in
      let gen_pres = Int.Table.create () in
      let pending_gen = Queue.create () in
      let rewrite_cn (cn : Canonical_name.t) =
        let module_' = t.rewrite_path cn.module_ in
        if phys_equal module_' cn.module_
        then cn
        else { cn with module_ = module_' }
      in
      let rewrite_viewpoint = Option.map ~f:t.rewrite_path in
      let rec go_ty (ty : Type.ty) : Type.ty =
        match ty with
        | TVar ({ state = Link target; id; abbreviation; _ } as _var) ->
          (match Hashtbl.find ty_links id with
           | Some res -> res
           | None ->
             (match abbreviation with
              | Some { name; args } when t.unexpand_abbrev name ->
                let knot_var = Type.Var.create (Fresh.id t.fresh) Generic in
                let knot = Type.TVar knot_var in
                Hashtbl.set ty_links ~key:id ~data:knot;
                let res =
                  Type.TCon (rewrite_cn name, List.map args ~f:go_arg)
                in
                Type.Var.set_state knot_var (Link res);
                Hashtbl.set ty_links ~key:id ~data:res;
                res
              | _ ->
                let knot_var = Type.Var.create (Fresh.id t.fresh) Generic in
                let knot = Type.TVar knot_var in
                Hashtbl.set ty_links ~key:id ~data:knot;
                let target' = go_ty target in
                let abbr' =
                  Option.map abbreviation ~f:(fun ({ name; args } as abbr) ->
                    let name' = rewrite_cn name in
                    let args' = List.map args ~f:go_arg in
                    if phys_equal name' name
                       && List.for_all2_exn args args' ~f:phys_equal
                    then abbr
                    else { Type.name = name'; args = args' })
                in
                let abbr_changed =
                  match abbreviation, abbr' with
                  | None, None -> false
                  | Some a, Some b -> not (phys_equal a b)
                  | Some _, None | None, Some _ -> true
                in
                if phys_equal target' target && not abbr_changed
                then (
                  Type.Var.set_state knot_var (Link ty);
                  Hashtbl.set ty_links ~key:id ~data:ty;
                  ty)
                else (
                  Type.Var.set_state knot_var (Link target');
                  let abbr' =
                    if drop_changed_abbrev && not (phys_equal target' target)
                    then None
                    else abbr'
                  in
                  Type.Var.set_abbreviation knot_var abbr';
                  on_rewritten_link ~old_id:id ~new_id:knot_var.id;
                  knot)))
        | TVar { state = Unbound _ | Generic; _ } -> ty
        | TCon (name, args) ->
          let args' = List.map args ~f:go_arg in
          let args_changed =
            List.exists2_exn args args' ~f:(fun a b -> not (phys_equal a b))
          in
          (match t.rewrite_con name args' with
           | `Replace ty' -> ty'
           | `Unchanged ->
             let name' = rewrite_cn name in
             if phys_equal name' name && not args_changed
             then ty
             else TCon (name', args'))
        | TArrow (a, r, m) ->
          let a' = go_ty a in
          let r' = if phys_equal r a then a' else go_ty r in
          if phys_equal a' a && phys_equal r' r then ty else TArrow (a', r', m)
        | TTuple ts ->
          let ts' = List.map ts ~f:go_ty in
          if List.for_all2_exn ts ts' ~f:phys_equal then ty else TTuple ts'
        | TCoroutine _ | TFrame _ ->
          Type.map_coroutine_children
            ty
            ~f:go_ty
            ~frame_id:
              (Frame_id.map_value ~f:(fun (cn : Canonical_name.t) ->
                 let module_' = t.rewrite_frame_path cn.module_ in
                 if phys_equal module_' cn.module_
                 then cn
                 else { cn with module_ = module_' }))
        | TCode { inner; context; mode } ->
          let inner' = go_ty inner in
          let context' = go_row context in
          if phys_equal inner' inner && phys_equal context' context
          then ty
          else TCode { inner = inner'; context = context'; mode }
        | TRecord { id; row } ->
          go_node ty id row ~make:(fun id row -> Type.TRecord { id; row })
        | TVariant { id; row } ->
          go_node ty id row ~make:(fun id row -> Type.TVariant { id; row })
        | TPackage psig ->
          let psig' = go_package_sig psig in
          if phys_equal psig' psig then ty else TPackage psig'
        | TImplicit { param; body } ->
          let sig_name' = Option.map param.sig_name ~f:rewrite_cn in
          let named_sigs' =
            Set.map (module Canonical_name) param.named_sigs ~f:rewrite_cn
          in
          let with_types' =
            List.map param.with_types ~f:(fun w ->
              let params' = List.map w.params ~f:go_arg in
              let rhs' = go_ty w.rhs in
              if List.for_all2_exn w.params params' ~f:phys_equal
                 && phys_equal rhs' w.rhs
              then w
              else { w with params = params'; rhs = rhs' })
          in
          let sig_types' =
            List.map param.sig_types ~f:(fun ((n, st) as entry) ->
              match st with
              | None -> entry
              | Some st ->
                let st' = go_ty st in
                if phys_equal st' st then entry else n, Some st')
          in
          let inline_sig' =
            match param.inline_sig with
            | None -> None
            | Some psig ->
              let psig' = go_package_sig psig in
              if phys_equal psig' psig then param.inline_sig else Some psig'
          in
          let body' = go_ty body in
          if Option.equal Canonical_name.equal sig_name' param.sig_name
             && Canonical_name.Set.equal named_sigs' param.named_sigs
             && List.for_all2_exn param.with_types with_types' ~f:phys_equal
             && List.for_all2_exn param.sig_types sig_types' ~f:phys_equal
             && phys_equal inline_sig' param.inline_sig
             && phys_equal body' body
          then ty
          else
            TImplicit
              { param =
                  { param with
                    sig_name = sig_name'
                  ; named_sigs = named_sigs'
                  ; with_types = with_types'
                  ; sig_types = sig_types'
                  ; inline_sig = inline_sig'
                  }
              ; body = body'
              }
      and go_package_sig (psig : Type.package_sig) : Type.package_sig =
        let self' = t.rewrite_path psig.self in
        let name' = Option.map psig.name ~f:rewrite_cn in
        let items' = List.map psig.items ~f:go_package_item in
        let name_same =
          match psig.name, name' with
          | None, None -> true
          | Some a, Some b -> phys_equal a b
          | Some _, None | None, Some _ -> false
        in
        if phys_equal self' psig.self
           && name_same
           && List.for_all2_exn psig.items items' ~f:phys_equal
        then psig
        else { self = self'; items = items'; name = name' }
      and go_package_item (item : Type.package_item) : Type.package_item =
        match item with
        | PType { name; params; kind } ->
          let params' = List.map params ~f:go_arg in
          let kind' : Type.package_type_kind =
            match kind with
            | PAbstract -> PAbstract
            | PAlias ty ->
              let ty' = go_ty ty in
              if phys_equal ty' ty then kind else PAlias ty'
            | PVariant ctors ->
              let ctors' =
                List.map ctors ~f:(fun ((cname, args, mods) as c) ->
                  let args' = List.map args ~f:go_ty in
                  if List.for_all2_exn args args' ~f:phys_equal
                  then c
                  else cname, args', mods)
              in
              if List.for_all2_exn ctors ctors' ~f:phys_equal
              then kind
              else PVariant ctors'
            | PRecord fields ->
              let fields' =
                List.map fields ~f:(fun ((fname, ty, m) as f) ->
                  let ty' = go_ty ty in
                  if phys_equal ty' ty then f else fname, ty', m)
              in
              if List.for_all2_exn fields fields' ~f:phys_equal
              then kind
              else PRecord fields'
          in
          if List.for_all2_exn params params' ~f:phys_equal
             && phys_equal kind' kind
          then item
          else PType { name; params = params'; kind = kind' }
        | PVal ({ ty; _ } as v) ->
          let ty' = go_ty ty in
          if phys_equal ty' ty then item else PVal { v with ty = ty' }
        | PException ({ args; _ } as e) ->
          let args' = List.map args ~f:go_ty in
          if List.for_all2_exn args args' ~f:phys_equal
          then item
          else PException { e with args = args' }
        | PModule ({ sig_; _ } as m) ->
          let sig_' = go_package_sig sig_ in
          if phys_equal sig_' sig_
          then item
          else PModule { m with sig_ = sig_' }
        | PModule_type ({ sig_; _ } as m) ->
          let sig_' = go_package_sig sig_ in
          if phys_equal sig_' sig_
          then item
          else PModule_type { m with sig_ = sig_' }
        | PModule_alias ({ target; _ } as a) ->
          let target' = t.rewrite_path target in
          if phys_equal target' target
          then item
          else PModule_alias { a with target = target' }
      and go_node orig id row ~make =
        match Hashtbl.find nodes id with
        | Some res -> res
        | None ->
          let knot_var = Type.Var.create (Fresh.id t.fresh) Generic in
          let knot = Type.TVar knot_var in
          Hashtbl.set nodes ~key:id ~data:knot;
          let row' = go_row row in
          let res =
            if phys_equal row' row then orig else make (Fresh.id t.fresh) row'
          in
          Type.Var.set_state knot_var (Link res);
          Hashtbl.set nodes ~key:id ~data:res;
          res
      and go_arg (arg : Type.arg) : Type.arg =
        match arg with
        | ATy ty ->
          let ty' = go_ty ty in
          if phys_equal ty' ty then arg else ATy ty'
        | ARow row ->
          let row' = go_row row in
          if phys_equal row' row then arg else ARow row'
        | AMode _ -> arg
      and go_row (row : Type.row) : Type.row =
        match row with
        | REmpty -> row
        | RExtend (label, presence, assigned, mode, ty, rest) ->
          let presence' = go_pres presence in
          let assigned' = go_pres assigned in
          let ty' = go_ty ty in
          let rest' = go_row rest in
          if phys_equal presence' presence
             && phys_equal assigned' assigned
             && phys_equal ty' ty
             && phys_equal rest' rest
          then row
          else RExtend (label, presence', assigned', mode, ty', rest')
        | RVar { state = Link target; id; _ } ->
          (match Hashtbl.find row_links id with
           | Some res -> res
           | None ->
             let knot_var = Type.Var.create (Fresh.id t.fresh) Generic in
             let knot = Type.RVar knot_var in
             Hashtbl.set row_links ~key:id ~data:knot;
             let target' = go_row target in
             if phys_equal target' target
             then (
               Type.Var.set_state knot_var (Link row);
               Hashtbl.set row_links ~key:id ~data:row;
               row)
             else (
               Type.Var.set_state knot_var (Link target');
               knot))
        | RVar ({ state = Generic; _ } as var) when clone_bounds ->
          RVar (go_gen_row var)
        | RVar { state = Generic | Unbound _; _ } -> row
      and go_gen_row (var : (Type.row, Type.bound) Type.Var.t) =
        match Hashtbl.find gen_rows var.id with
        | Some var' -> var'
        | None ->
          let var' = Type.Var.create (Fresh.id t.fresh) Generic in
          if var.in_record then Type.Var.mark_in_record var';
          Type.Var.set_watchers var' var.watchers;
          Hashtbl.set gen_rows ~key:var.id ~data:var';
          Queue.enqueue pending_gen (fun () ->
            Type.Var.set_bounds var' (List.map var.bounds ~f:go_bound);
            Type.Var.set_in_bounds_of
              var'
              (List.map var.in_bounds_of ~f:go_bounded);
            Type.Var.set_kept var' (List.map var.kept ~f:go_kept));
          var'
      and go_pres (p : Type.presence) : Type.presence =
        match p with
        | Present | Absent -> p
        | PVar { state = Link target; id; _ } ->
          (match Hashtbl.find pres_links id with
           | Some res -> res
           | None ->
             let knot_var = Type.Var.create (Fresh.id t.fresh) Generic in
             let knot = Type.PVar knot_var in
             Hashtbl.set pres_links ~key:id ~data:knot;
             let target' = go_pres target in
             if phys_equal target' target
             then (
               Type.Var.set_state knot_var (Link p);
               Hashtbl.set pres_links ~key:id ~data:p;
               p)
             else (
               Type.Var.set_state knot_var (Link target');
               knot))
        | PVar ({ state = Generic; _ } as var) when clone_bounds ->
          PVar (go_gen_pres var)
        | PVar { state = Generic | Unbound _; _ } -> p
      and go_gen_pres (var : (Type.presence, Type.presence_bound) Type.Var.t) =
        match Hashtbl.find gen_pres var.id with
        | Some var' -> var'
        | None ->
          let var' = Type.Var.create (Fresh.id t.fresh) Generic in
          Type.Var.set_watchers var' var.watchers;
          Hashtbl.set gen_pres ~key:var.id ~data:var';
          Queue.enqueue pending_gen (fun () ->
            Type.Var.set_bounds var' (List.map var.bounds ~f:go_pbound);
            Type.Var.set_in_bounds_of
              var'
              (List.map var.in_bounds_of ~f:go_bounded);
            Type.Var.set_kept var' (List.map var.kept ~f:go_kept));
          var'
      and go_bound (b : Type.bound) : Type.bound =
        { b with row = go_row b.row; viewpoint = rewrite_viewpoint b.viewpoint }
      and go_pbound : Type.presence_bound -> Type.presence_bound = function
        | At_most p -> At_most (go_pres p)
        | At_least p -> At_least (go_pres p)
        | If_present (t1, t2) -> If_present (go_ty t1, go_ty t2)
        | If_assigned a ->
          If_assigned
            { a with
              ty = go_ty a.ty
            ; viewpoint = rewrite_viewpoint a.viewpoint
            }
      and go_bounded : Type.bounded -> Type.bounded = function
        | Row_var ({ state = Generic; _ } as v) when clone_bounds ->
          Row_var (go_gen_row v)
        | Presence_var ({ state = Generic; _ } as v) when clone_bounds ->
          Presence_var (go_gen_pres v)
        | (Row_var _ | Presence_var _) as b -> b
      and go_kept : Type.kept -> Type.kept = function
        | Row_bound { id; lower; bound } ->
          let lower =
            match lower.state with
            | Generic when clone_bounds -> go_gen_row lower
            | _ -> lower
          in
          Row_bound { id; lower; bound = go_bound bound }
        | If_present_kept { id; presence; ty1; ty2 } ->
          let presence =
            match presence.state with
            | Generic when clone_bounds -> go_gen_pres presence
            | _ -> presence
          in
          If_present_kept { id; presence; ty1 = go_ty ty1; ty2 = go_ty ty2 }
        | If_assigned_kept { id; presence; assign } ->
          let presence =
            match presence.state with
            | Generic when clone_bounds -> go_gen_pres presence
            | _ -> presence
          in
          If_assigned_kept
            { id
            ; presence
            ; assign =
                { assign with
                  ty = go_ty assign.ty
                ; viewpoint = rewrite_viewpoint assign.viewpoint
                }
            }
      in
      let results = List.map roots ~f:go_arg in
      while not (Queue.is_empty pending_gen) do
        (Queue.dequeue_exn pending_gen) ()
      done;
      results)
  ;;

  let rewrite_ty ?drop_changed_abbrev ?on_rewritten_link t ty =
    match rewrite_args ?drop_changed_abbrev ?on_rewritten_link t [ ATy ty ] with
    | [ ATy ty' ] -> ty'
    | _ -> assert false
  ;;

  let rewrite_tys t tys =
    rewrite_args t (List.map tys ~f:(fun ty -> Type.ATy ty))
    |> List.map ~f:(function
      | Type.ATy ty -> ty
      | ARow _ | AMode _ -> assert false)
  ;;

  let rewrite_type_decl t (decl : Signature.Type_decl.t) : Signature.Type_decl.t
    =
    let kind_tys =
      match decl.kind with
      | Abstract | Abstract_unsized -> []
      | Alias body -> [ body ]
      | Variant ctors -> List.concat_map ctors ~f:(fun c -> c.args)
      | Record fields -> List.map fields ~f:(fun f -> f.ty)
    in
    let all = decl.params @ List.map kind_tys ~f:(fun ty -> Type.ATy ty) in
    let all' = rewrite_args t all in
    if phys_equal all all'
    then decl
    else (
      let n_params = List.length decl.params in
      let #(params', rest) = List.split_n all' n_params in
      let rest_tys =
        List.map rest ~f:(function
          | Type.ATy ty -> ty
          | ARow _ | AMode _ -> assert false)
      in
      let kind' : Signature.Type_decl.Kind.t =
        match decl.kind, rest_tys with
        | Abstract, [] -> Abstract
        | Abstract_unsized, [] -> Abstract_unsized
        | Alias _, [ body' ] -> Alias body'
        | Variant ctors, tys ->
          let rec rebuild tys = function
            | [] -> []
            | (c : Signature.Constructor.t) :: cs ->
              let #(args', rest) = List.split_n tys (List.length c.args) in
              { c with args = args' } :: rebuild rest cs
          in
          Variant (rebuild tys ctors)
        | Record fields, tys ->
          Record
            (List.map2_exn fields tys ~f:(fun f ty' ->
               { f with Signature.Field.ty = ty' }))
        | _ -> assert false
      in
      { decl with params = params'; kind = kind' })
  ;;
end

let root_rewriter fresh ~self ~target : Type_rewriter.t =
  { fresh
  ; path_hits = Module_path.mentions_self_id ~self
  ; con_hits = (fun cn -> Module_path.mentions_self_id cn.module_ ~self)
  ; rewrite_path =
      (fun path ->
        if Module_path.mentions_self_id path ~self
        then Module_path.substitute_root path ~self ~target
        else path)
  ; rewrite_frame_path =
      (fun path ->
        if Module_path.mentions_self_id path ~self
        then Module_path.substitute_root path ~self ~target
        else path)
  ; rewrite_con = (fun _ _ -> `Unchanged)
  ; unexpand_abbrev = Fn.const false
  }
;;

let substitute_root_ty fresh ~self ~target ty =
  Type_rewriter.rewrite_ty (root_rewriter fresh ~self ~target) ty
;;

let substitute_paths_ty fresh substitution ty =
  if List.is_empty substitution
  then ty
  else (
    let rewriter : Type_rewriter.t =
      { fresh
      ; path_hits = (fun _ -> true)
      ; con_hits = (fun _ -> true)
      ; rewrite_path = (fun path -> Module_path.substitute path substitution)
      ; rewrite_frame_path =
          (fun path -> Module_path.substitute path substitution)
      ; rewrite_con = (fun _ _ -> `Unchanged)
      ; unexpand_abbrev = Fn.const false
      }
    in
    Type_rewriter.rewrite_ty rewriter ty)
;;

let substitute_paths_type_decl fresh substitution decl =
  if List.is_empty substitution
  then decl
  else (
    let rewriter : Type_rewriter.t =
      { fresh
      ; path_hits = (fun _ -> true)
      ; con_hits = (fun _ -> true)
      ; rewrite_path = (fun path -> Module_path.substitute path substitution)
      ; rewrite_frame_path =
          (fun path -> Module_path.substitute path substitution)
      ; rewrite_con = (fun _ _ -> `Unchanged)
      ; unexpand_abbrev = Fn.const false
      }
    in
    Type_rewriter.rewrite_type_decl rewriter decl)
;;

let rewrite_ty_cons
  ?(drop_changed_abbrev = false)
  ?on_rewritten_link
  fresh
  ~needs_rewrite
  ~rewrite_con
  ty
  =
  let rewriter : Type_rewriter.t =
    { fresh
    ; path_hits = (fun _ -> false)
    ; con_hits = needs_rewrite
    ; rewrite_path = Fn.id
    ; rewrite_frame_path = Fn.id
    ; rewrite_con
    ; unexpand_abbrev = Fn.const false
    }
  in
  Type_rewriter.rewrite_ty ~drop_changed_abbrev ?on_rewritten_link rewriter ty
;;

let unexpand_abbreviations fresh should_unexpand ty =
  let rewriter : Type_rewriter.t =
    { fresh
    ; path_hits = (fun _ -> false)
    ; con_hits = should_unexpand
    ; rewrite_path = Fn.id
    ; rewrite_frame_path = Fn.id
    ; rewrite_con = (fun _ _ -> `Unchanged)
    ; unexpand_abbrev = should_unexpand
    }
  in
  Type_rewriter.rewrite_ty rewriter ty
;;

let substitute_root_view ~self ~target (view : Syntax.Decl_name.View.t)
  : Syntax.Decl_name.View.t
  =
  { path = Module_path.substitute_root view.path ~self ~target
  ; target = Module_path.substitute_root view.target ~self ~target
  }
;;

let substitute_paths_view substitution (view : Syntax.Decl_name.View.t)
  : Syntax.Decl_name.View.t
  =
  { path = Module_path.substitute view.path substitution
  ; target = Module_path.substitute view.target substitution
  }
;;

let substitute_root fresh ~self ~target t =
  let rewriter = root_rewriter fresh ~self ~target in
  let map_reflected reflected =
    Option.map
      reflected
      ~f:
        (Reflected_decl.map_paths
           ~f:(Module_path.substitute_root ~self ~target))
  in
  let rewrite_cn_root (cn : Canonical_name.t) =
    let m' = Module_path.substitute_root cn.module_ ~self ~target in
    if Module_path.equal m' cn.module_
    then cn
    else Canonical_name.create m' cn.name
  in
  let rewrite_with_type (w : Type.Implicit_with_type.t) =
    { w with rhs = Type_rewriter.rewrite_ty rewriter w.rhs }
  in
  let rewrite_origin = function
    | None -> None
    | Some (Sig_origin.Named { name; with_types }) ->
      Some
        (Sig_origin.Named
           { name = rewrite_cn_root name
           ; with_types = List.map with_types ~f:rewrite_with_type
           })
    | Some (Include_bundle includes) ->
      Some
        (Include_bundle
           (List.map includes ~f:(fun (cn, wts) ->
              rewrite_cn_root cn, List.map wts ~f:rewrite_with_type)))
  in
  let rec go_sig = function
    | Sig
        { self = sig_self
        ; items
        ; named_sigs
        ; direct_sigs
        ; sig_origin
        ; dropped
        ; witness
        } ->
      let sig_self' = Module_path.substitute_root sig_self ~self ~target in
      Sig
        { self = sig_self'
        ; items = List.map items ~f:go_item
        ; named_sigs =
            Set.map (module Canonical_name) named_sigs ~f:rewrite_cn_root
        ; direct_sigs =
            Set.map (module Canonical_name) direct_sigs ~f:rewrite_cn_root
        ; sig_origin = rewrite_origin sig_origin
        ; dropped
        ; witness
        }
    | Functor { params; result; witness } ->
      let shadowed, params' =
        List.fold_map params ~init:false ~f:(fun shadowed param ->
          if shadowed
          then true, param
          else (
            let sig_' = go_sig param.sig_ in
            let shadowed' = Int.equal param.self self in
            shadowed', { param with sig_ = sig_' }))
      in
      let result' = if shadowed then result else go_sig result in
      Functor { params = params'; result = result'; witness }
  and go_item = function
    | Type { decl; reflected; loc; name_loc } ->
      Type
        { decl = Type_rewriter.rewrite_type_decl rewriter decl
        ; reflected = map_reflected reflected
        ; loc
        ; name_loc
        }
    | Val v ->
      Val { v with scheme = Type_rewriter.rewrite_ty rewriter v.scheme }
    | Exception ({ ctor; _ } as e) ->
      Exception
        { e with
          ctor =
            { ctor with args = Type_rewriter.rewrite_tys rewriter ctor.args }
        }
    | Module ({ sig_; _ } as m) -> Module { m with sig_ = go_sig sig_ }
    | Module_alias ({ target = alias_target; views; _ } as a) ->
      Module_alias
        { a with
          target = Module_path.substitute_root alias_target ~self ~target
        ; views = List.map views ~f:(substitute_root_view ~self ~target)
        }
    | Module_type ({ sig_; _ } as mt) ->
      (* Nested [Module_type] keeps its own distinct [Self id'] while rewriting
         any free references to the outer [Self self]. *)
      Module_type { mt with sig_ = go_sig sig_ }
    | Implicit_module ({ implicit_params; sig_; _ } as im) ->
      let shadowed, implicit_params' =
        List.fold_map implicit_params ~init:false ~f:(fun shadowed param ->
          if shadowed
          then true, param
          else (
            let sig_' = go_sig param.sig_ in
            let shadowed' = Int.equal param.self self in
            shadowed', { param with sig_ = sig_' }))
      in
      let sig_' = if shadowed then sig_ else go_sig sig_ in
      Implicit_module
        { im with implicit_params = implicit_params'; sig_ = sig_' }
  in
  go_sig t
;;

let substitute_paths ?frame_substitution fresh substitution t =
  let frame_substitution =
    Option.value frame_substitution ~default:substitution
  in
  if List.is_empty substitution
  then t
  else (
    let rewriter : Type_rewriter.t =
      { fresh
      ; path_hits = (fun _ -> true)
      ; con_hits = (fun _ -> true)
      ; rewrite_path = (fun path -> Module_path.substitute path substitution)
      ; rewrite_frame_path =
          (fun path -> Module_path.substitute path frame_substitution)
      ; rewrite_con = (fun _ _ -> `Unchanged)
      ; unexpand_abbrev = Fn.const false
      }
    in
    let map_reflected reflected =
      Option.map
        reflected
        ~f:
          (Reflected_decl.map_paths ~f:(fun p ->
             Module_path.substitute p substitution))
    in
    let rewrite_cn_paths (cn : Canonical_name.t) =
      let m' = Module_path.substitute cn.module_ substitution in
      if Module_path.equal m' cn.module_
      then cn
      else Canonical_name.create m' cn.name
    in
    let rewrite_with_type (w : Type.Implicit_with_type.t) =
      { w with rhs = Type_rewriter.rewrite_ty rewriter w.rhs }
    in
    let rewrite_origin = function
      | None -> None
      | Some (Sig_origin.Named { name; with_types }) ->
        Some
          (Sig_origin.Named
             { name = rewrite_cn_paths name
             ; with_types = List.map with_types ~f:rewrite_with_type
             })
      | Some (Include_bundle includes) ->
        Some
          (Include_bundle
             (List.map includes ~f:(fun (cn, wts) ->
                rewrite_cn_paths cn, List.map wts ~f:rewrite_with_type)))
    in
    let rec go_sig = function
      | Sig
          { self = sig_self
          ; items
          ; named_sigs
          ; direct_sigs
          ; sig_origin
          ; dropped
          ; witness
          } ->
        Sig
          { self = Module_path.substitute sig_self substitution
          ; items = List.map items ~f:go_item
          ; named_sigs =
              Set.map (module Canonical_name) named_sigs ~f:rewrite_cn_paths
          ; direct_sigs =
              Set.map (module Canonical_name) direct_sigs ~f:rewrite_cn_paths
          ; sig_origin = rewrite_origin sig_origin
          ; dropped
          ; witness
          }
      | Functor { params; result; witness } ->
        Functor
          { params =
              List.map params ~f:(fun param ->
                { param with sig_ = go_sig param.sig_ })
          ; result = go_sig result
          ; witness
          }
    and go_item = function
      | Type { decl; reflected; loc; name_loc } ->
        Type
          { decl = Type_rewriter.rewrite_type_decl rewriter decl
          ; reflected = map_reflected reflected
          ; loc
          ; name_loc
          }
      | Val v ->
        Val { v with scheme = Type_rewriter.rewrite_ty rewriter v.scheme }
      | Exception ({ ctor; _ } as e) ->
        Exception
          { e with
            ctor =
              { ctor with args = Type_rewriter.rewrite_tys rewriter ctor.args }
          }
      | Module ({ sig_; _ } as m) -> Module { m with sig_ = go_sig sig_ }
      | Module_alias ({ target = alias_target; views; _ } as a) ->
        Module_alias
          { a with
            target = Module_path.substitute alias_target substitution
          ; views = List.map views ~f:(substitute_paths_view substitution)
          }
      | Module_type ({ sig_; _ } as mt) ->
        Module_type { mt with sig_ = go_sig sig_ }
      | Implicit_module ({ implicit_params; sig_; _ } as im) ->
        Implicit_module
          { im with
            implicit_params =
              List.map implicit_params ~f:(fun p ->
                { p with sig_ = go_sig p.sig_ })
          ; sig_ = go_sig sig_
          }
    in
    go_sig t)
;;

let instantiate_top fresh ~target = function
  | Sig { self = { root = Self id; segments = [] }; _ } as s ->
    substitute_root fresh ~self:id ~target s
  | (Sig _ | Functor _) as s -> s
;;

let apply_result fresh ~(params : Param.t list) ~result ~args ~at =
  if List.length params <> List.length args
  then None
  else (
    let result =
      List.fold2_exn params args ~init:result ~f:(fun acc param arg ->
        substitute_root fresh ~self:param.self ~target:arg acc)
    in
    Some (instantiate_top fresh ~target:at result))
;;

let apply fresh t ~args ~at =
  match t with
  | Functor { params; result; _ } ->
    apply_result fresh ~params ~result ~args ~at
  | Sig _ -> None
;;

let rec descend fresh t (segments : Module_path.segment list) =
  match segments with
  | [] -> Some t
  | segment :: rest ->
    (match t, segment with
     | Sig { items; _ }, Name name ->
       let%bind.Option sub =
         List.find_map items ~f:(function
           | Module { name = n; sig_; _ } when String.equal n name -> Some sig_
           | Implicit_module
               { name = n; type_params = []; implicit_params = []; sig_; _ }
             when String.equal n name -> Some sig_
           | _ -> None)
       in
       descend fresh sub rest
     | Sig { self; items; _ }, Apply (Name base, args) ->
       let%bind.Option params, result =
         List.find_map items ~f:(function
           | Module
               { name = n; sig_ = Functor { params; result; witness = _ }; _ }
             when String.equal n base -> Some (params, result)
           | _ -> None)
       in
       let%bind.Option result =
         apply_result
           fresh
           ~params
           ~result
           ~args
           ~at:(Module_path.child self segment)
       in
       descend fresh result rest
     | Functor { params; result; _ }, Name name ->
       (* Entering a parameter of a functor, or descending into its result. *)
       (match
          List.find_map params ~f:(fun (p : Param.t) ->
            Option.some_if (String.equal p.name name) p.sig_)
        with
        | Some param_sig -> descend fresh param_sig rest
        | None -> descend fresh result segments)
     | _ -> None)
;;

let expand_aliases_in_sig
  fresh
  (expansions : (Canonical_name.t * Type.arg list * Type.ty) list)
  t
  =
  if List.is_empty expansions
  then t
  else (
    let table =
      List.map expansions ~f:(fun (name, params, rhs) -> name, (params, rhs))
      |> Canonical_name.Map.of_alist_reduce ~f:(fun _ last -> last)
    in
    let rewriter : Type_rewriter.t =
      { fresh
      ; path_hits = (fun _ -> false)
      ; con_hits = Map.mem table
      ; rewrite_path = Fn.id
      ; rewrite_frame_path = Fn.id
      ; rewrite_con =
          (fun name args ->
            match Map.find table name with
            | None -> `Unchanged
            | Some (params, rhs) ->
              let expanded = substitute_params fresh ~params ~args rhs in
              `Replace
                (Fresh.abbreviation fresh { name; args } ~target:expanded))
      ; unexpand_abbrev = Fn.const false
      }
    in
    let rewrite_with_type (w : Type.Implicit_with_type.t) =
      { w with rhs = Type_rewriter.rewrite_ty rewriter w.rhs }
    in
    let rewrite_origin = function
      | None -> None
      | Some (Sig_origin.Named { name; with_types }) ->
        Some
          (Sig_origin.Named
             { name; with_types = List.map with_types ~f:rewrite_with_type })
      | Some (Include_bundle includes) ->
        Some
          (Include_bundle
             (List.map includes ~f:(fun (cn, wts) ->
                cn, List.map wts ~f:rewrite_with_type)))
    in
    let rec go_sig = function
      | Sig
          { self; items; named_sigs; direct_sigs; sig_origin; dropped; witness }
        ->
        Sig
          { self
          ; items = List.map items ~f:(go_item ~self)
          ; named_sigs
          ; direct_sigs
          ; sig_origin = rewrite_origin sig_origin
          ; dropped
          ; witness
          }
      | Functor { params; result; witness } ->
        Functor
          { params =
              List.map params ~f:(fun p -> { p with sig_ = go_sig p.sig_ })
          ; result = go_sig result
          ; witness
          }
    and go_item ~self = function
      | Type { decl; reflected; loc; name_loc } as item ->
        let cn = Canonical_name.create self decl.name in
        if Map.mem table cn
        then item
        else
          Type
            { decl = Type_rewriter.rewrite_type_decl rewriter decl
            ; reflected
            ; loc
            ; name_loc
            }
      | Val v ->
        Val { v with scheme = Type_rewriter.rewrite_ty rewriter v.scheme }
      | Exception ({ ctor; _ } as e) ->
        Exception
          { e with
            ctor =
              { ctor with args = Type_rewriter.rewrite_tys rewriter ctor.args }
          }
      | Module ({ sig_; _ } as m) -> Module { m with sig_ = go_sig sig_ }
      | Module_alias _ as item -> item
      | Module_type ({ sig_; _ } as mt) ->
        Module_type { mt with sig_ = go_sig sig_ }
      | Implicit_module ({ implicit_params; sig_; _ } as im) ->
        Implicit_module
          { im with
            implicit_params =
              List.map implicit_params ~f:(fun p ->
                { p with sig_ = go_sig p.sig_ })
          ; sig_ = go_sig sig_
          }
    in
    go_sig t)
;;

module Rhs_size = struct
  type t =
    | Sized
    | Unsized
    | Inferred
end

let apply_with_type
  ?reflected
  ~(rhs_size : Rhs_size.t)
  fresh
  ~module_path
  ~name
  ~params
  ~rhs
  ~loc
  t
  =
  let rec update path = function
    | Functor _ -> Error "A functor type is not a signature"
    | Sig ({ self; items; _ } as s) ->
      (match path with
       | mod_name :: rest ->
         let found = ref None in
         let%bind.Result items =
           List.fold_result items ~init:[] ~f:(fun acc item ->
             match item with
             | Module ({ name = mname; sig_; _ } as m)
               when String.equal mname mod_name ->
               let%map.Result sig_', cn = update rest sig_ in
               found := Some cn;
               Module { m with sig_ = sig_' } :: acc
             | _ -> Ok (item :: acc))
         in
         (match !found with
          | None -> Error (sprintf "The signature has no module %s" mod_name)
          | Some cn -> Ok (Sig { s with items = List.rev items }, cn))
       | [] ->
         let found = ref None in
         let%bind.Result items =
           List.fold_result items ~init:[] ~f:(fun acc item ->
             match item with
             | Type { decl; reflected = _; loc = _; name_loc }
               when String.equal decl.name name ->
               (match decl.kind, rhs_size with
                | Abstract, Unsized ->
                  Error
                    (sprintf
                       "The type %s is sized in the signature, so it can't be \
                        constrained to an unsized type"
                       name)
                | (Abstract | Abstract_unsized), _
                  when same_param_kinds decl.params params ->
                  let cn = Canonical_name.create self name in
                  found
                  := Some
                       ( cn
                       , match decl.kind with
                         | Abstract -> `Sized
                         | _ -> `Unsized );
                  let decl' =
                    { Signature.Type_decl.name; params; kind = Alias rhs }
                  in
                  Ok (Type { decl = decl'; reflected; loc; name_loc } :: acc)
                | (Abstract | Abstract_unsized), _
                  when List.length decl.params = List.length params ->
                  Error
                    (sprintf
                       "The parameters of type %s have different kinds in the \
                        signature"
                       name)
                | (Abstract | Abstract_unsized), _ ->
                  Error
                    (sprintf
                       "The type %s has %d parameters in the signature, not %d"
                       name
                       (List.length decl.params)
                       (List.length params))
                | (Alias _ | Variant _ | Record _), _ ->
                  Error
                    (sprintf
                       "The type %s can't be constrained: the signature \
                        already defines it"
                       name))
             | _ -> Ok (item :: acc))
         in
         (match !found with
          | None -> Error (sprintf "The signature has no type %s" name)
          | Some found -> Ok (Sig { s with items = List.rev items }, found)))
  in
  let%map.Result updated, (cn, target_size) = update module_path t in
  let updated =
    let wt : Type.Implicit_with_type.t = { module_path; name; params; rhs } in
    match updated with
    | Sig ({ sig_origin = Some (Named { name = sname; with_types }); _ } as s)
      ->
      Sig
        { s with
          sig_origin =
            Some (Named { name = sname; with_types = with_types @ [ wt ] })
        }
    | Sig _ | Functor _ -> updated
  in
  expand_aliases_in_sig fresh [ cn, params, rhs ] updated, cn, target_size
;;

let apply_with_module
  fresh
  ~name
  ~loc
  ~has_submodule
  ~resolve_type
  ~check_manifest
  ~report
  t
  =
  let expansions = Queue.create () in
  let updated_decls = Queue.create () in
  let rec strengthen ~prefix = function
    | Functor _ as f -> f
    | Sig ({ self; items; _ } as s) ->
      let items =
        List.filter_map items ~f:(function
          | Type { decl; reflected = _; loc = dloc; name_loc } as item ->
            (match decl.kind with
             | Abstract | Abstract_unsized ->
               (match resolve_type ~prefix ~decl with
                | `Found rhs ->
                  let decl' = { decl with kind = Alias rhs } in
                  let cn = Canonical_name.create self decl.name in
                  Queue.enqueue expansions (cn, decl.params, rhs);
                  Queue.enqueue updated_decls (cn, decl');
                  Some (Type { decl = decl'; reflected = None; loc; name_loc })
                | `Missing ->
                  report
                    (Typecheck_error.create
                       ~loc
                       (Signature_missing { kind = "type"; name = decl.name }));
                  None
                | `Mismatch defined_at ->
                  report
                    (Typecheck_error.create
                       ~loc
                       (Signature_type_mismatch { name = decl.name; defined_at }));
                  None)
             | Alias _ | Variant _ | Record _ ->
               check_manifest ~prefix ~decl ~loc:dloc;
               Some item)
          | Module ({ name = sub; sig_ = Sig _ as sub_sig; _ } as m) ->
            let sub_prefix = prefix @ [ sub ] in
            if not (has_submodule ~prefix:sub_prefix)
            then (
              report
                (Typecheck_error.create
                   ~loc
                   (Signature_missing { kind = "module"; name = sub }));
              None)
            else
              Some
                (Module { m with sig_ = strengthen ~prefix:sub_prefix sub_sig })
          | ( Val _
            | Exception _
            | Module _
            | Module_alias _
            | Module_type _
            | Implicit_module _ ) as item -> Some item)
      in
      Sig { s with items }
  in
  let updated =
    match t with
    | Functor _ ->
      report
        (Typecheck_error.create
           ~loc
           (Invalid_constraint "A functor type is not a signature"));
      t
    | Sig ({ items; _ } as s) ->
      let found = ref false in
      let items =
        List.map items ~f:(function
          | Module ({ name = mname; sig_ = Sig _ as sub_sig; _ } as m)
            when String.equal mname name ->
            found := true;
            Module { m with sig_ = strengthen ~prefix:[] sub_sig }
          | item -> item)
      in
      if not !found
      then (
        report
          (Typecheck_error.create
             ~loc
             (Invalid_constraint (sprintf "The signature has no module %s" name)));
        t)
      else
        expand_aliases_in_sig
          fresh
          (Queue.to_list expansions)
          (Sig { s with items })
  in
  updated, Queue.to_list updated_decls
;;

let strengthen fresh ~target ~submodule_target ~resolve_type t =
  let expansions = Queue.create () in
  let rec go ~prefix ~target_path = function
    | Functor _ as f -> f
    | Sig ({ self; items; _ } as s) ->
      let items =
        List.map items ~f:(function
          | Type
              ({ decl = { kind = Abstract | Abstract_unsized; _ } as decl; _ }
               as td) ->
            let target_cn = Canonical_name.create target_path decl.name in
            let rhs = resolve_type target_cn decl.params in
            let decl' = { decl with kind = Alias rhs } in
            let cn = Canonical_name.create self decl.name in
            Queue.enqueue expansions (cn, decl.params, rhs);
            Type { td with decl = decl'; reflected = None }
          | Module ({ name = sub; sig_ = Sig _ as sub_sig; _ } as m) ->
            let sub_prefix = prefix @ [ sub ] in
            (match submodule_target ~prefix:sub_prefix with
             | Some sub_target ->
               Module
                 { m with
                   sig_ = go ~prefix:sub_prefix ~target_path:sub_target sub_sig
                 }
             | None -> Module m)
          | ( Type _
            | Val _
            | Exception _
            | Module _
            | Module_alias _
            | Module_type _
            | Implicit_module _ ) as item -> item)
      in
      Sig { s with items }
  in
  let updated = go ~prefix:[] ~target_path:target t in
  expand_aliases_in_sig fresh (Queue.to_list expansions) updated
;;

let rec map_types f = function
  | Sig ({ items; sig_origin; _ } as s) ->
    let map_wt (w : Type.Implicit_with_type.t) = { w with rhs = f w.rhs } in
    let sig_origin =
      match sig_origin with
      | None -> None
      | Some (Sig_origin.Named { name; with_types }) ->
        Some
          (Sig_origin.Named { name; with_types = List.map with_types ~f:map_wt })
      | Some (Include_bundle includes) ->
        Some
          (Include_bundle
             (List.map includes ~f:(fun (cn, wts) -> cn, List.map wts ~f:map_wt)))
    in
    Sig { s with items = List.map items ~f:(map_item_types f); sig_origin }
  | Functor ({ params; result; _ } as fn) ->
    Functor
      { fn with
        params =
          List.map params ~f:(fun p -> { p with sig_ = map_types f p.sig_ })
      ; result = map_types f result
      }

and map_item_types f = function
  | Type ({ decl; _ } as td) ->
    let kind : Signature.Type_decl.Kind.t =
      match decl.kind with
      | Abstract -> Abstract
      | Abstract_unsized -> Abstract_unsized
      | Alias ty -> Alias (f ty)
      | Variant ctors ->
        Variant
          (List.map ctors ~f:(fun c -> { c with args = List.map c.args ~f }))
      | Record fields ->
        Record (List.map fields ~f:(fun fld -> { fld with ty = f fld.ty }))
    in
    Type { td with decl = { decl with kind } }
  | Val v -> Val { v with scheme = f v.scheme }
  | Exception ({ ctor; _ } as e) ->
    Exception { e with ctor = { ctor with args = List.map ctor.args ~f } }
  | Module ({ sig_; _ } as m) -> Module { m with sig_ = map_types f sig_ }
  | Module_type ({ sig_; _ } as mt) ->
    Module_type { mt with sig_ = map_types f sig_ }
  | Implicit_module ({ implicit_params; sig_; _ } as im) ->
    Implicit_module
      { im with
        implicit_params =
          List.map implicit_params ~f:(fun p ->
            { p with sig_ = map_types f p.sig_ })
      ; sig_ = map_types f sig_
      }
  | Module_alias _ as item -> item
;;

let instantiate_top_at fresh ~target ~frames_at = function
  | Sig { self = { root = Self id; segments = [] }; _ } as s ->
    let frames_at_self path =
      Module_path.substitute_root path ~self:id ~target:frames_at
    in
    let is_self (path : Module_path.t) =
      match path.root with
      | Self self -> self = id
      | _ -> false
    in
    map_types
      (fun ty ->
        Type.rewrite_frames
          ty
          ~id:(fun () -> Fresh.id fresh)
          ~needs_rewrite:(function
            | Sealed { value; _ } -> is_self value.module_
            | Literal _ -> false)
          ~rewrite_frame:(fun frame args ->
            TFrame
              { id =
                  Frame_id.map_value frame ~f:(fun value ->
                    Canonical_name.create
                      (frames_at_self value.module_)
                      value.name)
              ; args
              }))
      s
    |> instantiate_top fresh ~target
  | (Sig _ | Functor _) as s -> s
;;

let rec to_signature_module_type : t -> Signature.Module_type.t = function
  | Sig
      { self
      ; items
      ; named_sigs = _
      ; direct_sigs = _
      ; sig_origin = _
      ; dropped = _
      ; witness = _
      } -> Sig { self; items = List.map items ~f:item_to_signature }
  | Functor { params; result; witness = _ } ->
    Functor
      { params =
          List.map params ~f:(fun { name; self; sig_; loc = _ } ->
            name, Module_path.self self [], to_signature_module_type sig_)
      ; result = to_signature_module_type result
      }

and to_implicit_module_type (t : t) : Signature.Implicit_module_type.t =
  match t with
  | Sig { sig_origin = Some (Named { name; with_types }); _ } ->
    Named { name; with_types }
  | Sig { sig_origin = Some (Include_bundle includes); _ } ->
    Include_bundle includes
  | Sig _ | Functor _ -> Anonymous (to_signature_module_type t)

and item_to_signature : Item.t -> Signature.Item.t = function
  | Type { decl; reflected = _; loc = _; name_loc = _ } -> Type decl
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
      } -> Value { name; mut_; scheme; stage; provenance; access }
  | Exception { ctor; loc = _; name_loc = _ } -> Exception ctor
  | Module
      { name
      ; sig_ =
          Sig
            { self
            ; items
            ; named_sigs = _
            ; direct_sigs = _
            ; sig_origin = _
            ; dropped = _
            ; witness = _
            }
      ; loc = _
      ; name_loc = _
      } ->
    Module
      { name
      ; implementation = Some self
      ; items = List.map items ~f:item_to_signature
      }
  | Module
      { name
      ; sig_ = Functor { params; result; witness = _ }
      ; loc = _
      ; name_loc = _
      } ->
    Module_functor
      { name
      ; params =
          List.map params ~f:(fun { name; self; sig_; loc = _ } ->
            name, Module_path.self self [], to_signature_module_type sig_)
      ; result = to_signature_module_type result
      }
  | Module_alias { name; target; views = _; loc = _; name_loc = _ } ->
    Module_alias { name; target }
  | Module_type { name; sig_; loc = _; name_loc = _ } ->
    Module_type { name; body = to_signature_module_type sig_ }
  | Implicit_module
      { name
      ; type_params
      ; implicit_params
      ; sig_
      ; fallback
      ; loc = _
      ; name_loc = _
      } ->
    Implicit_module
      { name
      ; fallback
      ; type_params = List.map type_params ~f:snd
      ; implicit_params =
          List.map implicit_params ~f:(fun { name; self; sig_; loc = _ } ->
            name, Module_path.self self [], to_implicit_module_type sig_)
      ; body = to_implicit_module_type sig_
      }
;;
