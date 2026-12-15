open! Import

let same_decl_ref (a : Decl_ref.t) (b : Decl_ref.t) ~same_name =
  match a, b with
  | Decl a', Decl b' ->
    Decl_ref.Kind.equal a'.kind b'.kind
    && same_name (Decl_ref.path a) (Decl_ref.path b)
  | Module _, Module _ -> same_name (Decl_ref.path a) (Decl_ref.path b)
  | Decl _, Module _ | Module _, Decl _ -> false
;;

module Ty_shape = struct
  type presence =
    | Present
    | Absent
    | PVar of int
  [@@deriving equal]

  type t =
    | TVar of int
    | Builtin of Builtin_type.Kind.t * arg list
    | Named of arg list
    | Self_con of Module_path.t * string * arg list
    | TArrow of t * t
    | TTuple of t list
    | TCode of t * row
    | TCoroutine of t * t * t * t
    | TFrame of Frame_id.t * t list
    | TRecord of row
    | TVariant of row
    | TPackage of package_sig
    | Rec of int
    | Link_rec of int
    | Mu of int * t

  and package_sig =
    { self : int option
    ; items : package_item list
    }

  and package_item =
    | PType of
        { name : string
        ; params : arg list
        ; kind : package_type_kind
        }
    | PVal of
        { name : string
        ; mut_ : bool
        ; unsized : bool
        ; ty : t
        ; stage : Mode.Stage.t
        ; provenance : Mode.Provenance.t
        ; access : Mode.Access.t
        }
    | PException of
        { name : string
        ; args : t list
        ; modalities : Member_modality.t list
        }
    | PModule of
        { name : string
        ; sig_ : package_sig
        }
    | PModule_alias of
        { name : string
        ; target : Module_path.t option
        }
    | PModule_type of
        { name : string
        ; sig_ : package_sig
        }

  and package_type_kind =
    | PAbstract
    | PAlias of t
    | PVariant of (string * t list * Member_modality.t list) list
    | PRecord of (string * t * Member_modality.t) list

  and arg =
    | ATy of t
    | ARow of row
    | AMode

  and row =
    | REmpty
    | RVar of int
    | RExtend of string * presence * presence * t * row
    | Row_rec of int
    | Row_mu of int * row
  [@@deriving equal]

  let of_ty (ty : Type.ty) ~record_name =
    let ty_vars = Int.Table.create () in
    let row_vars = Int.Table.create () in
    let pres_vars = Int.Table.create () in
    let self_ids = Int.Table.create () in
    let rec_ids = Int.Table.create () in
    let active_ty_links = Int.Table.create () in
    let active_row_links = Int.Table.create () in
    let next_link_mu = ref 0 in
    let alloc_link_mu () =
      let n = !next_link_mu in
      incr next_link_mu;
      n
    in
    let index tbl id =
      Hashtbl.find_or_add tbl id ~default:(fun () -> Hashtbl.length tbl)
    in
    let rec normalize_self_path (path : Module_path.t) : Module_path.t =
      let root =
        match path.root with
        | Self id ->
          (match Hashtbl.find self_ids id with
           | Some idx -> Module_path.Root.Self idx
           | None -> Self id)
        | (Prelude | Program | Local _) as r -> r
      in
      let rec norm_seg : Module_path.Segment.t -> Module_path.Segment.t
        = function
        | (Name _ | Struct_arg _) as s -> s
        | Apply (s, args) ->
          Apply (norm_seg s, List.map args ~f:normalize_self_path)
      in
      { Module_path.root; segments = List.map path.segments ~f:norm_seg }
    in
    let rec go_ty (ty : Type.ty) =
      match ty with
      | TVar { id; state = Link target; _ } ->
        (match Hashtbl.find active_ty_links id with
         | Some idx_ref ->
           let idx =
             match !idx_ref with
             | Some idx -> idx
             | None ->
               let idx = alloc_link_mu () in
               idx_ref := Some idx;
               idx
           in
           Link_rec idx
         | None ->
           let idx_ref = ref None in
           Hashtbl.set active_ty_links ~key:id ~data:idx_ref;
           let body = go_ty target in
           Hashtbl.remove active_ty_links id;
           (match !idx_ref with
            | None -> body
            | Some idx -> Mu (idx, body)))
      | TVar { id; _ } -> TVar (index ty_vars id)
      | TCon (name, args) ->
        let args = List.map args ~f:go_arg in
        (match Builtin_type.find_kind name with
         | Some kind -> Builtin (kind, args)
         | None ->
           if Module_path.mentions_self name.module_
           then Self_con (normalize_self_path name.module_, name.name, args)
           else (
             record_name name;
             Named args))
      | TArrow (a, r, _) -> TArrow (go_ty a, go_ty r)
      | TTuple ts -> TTuple (List.map ts ~f:go_ty)
      | TCode { inner; context; mode = _ } -> TCode (go_ty inner, go_row context)
      | TCoroutine { arg; yield; ret; frame; modes = _ } ->
        TCoroutine (go_ty arg, go_ty yield, go_ty ret, go_ty frame)
      | TFrame { id; args } -> TFrame (id, List.map args ~f:go_ty)
      | TRecord { id; row } ->
        (match Hashtbl.find rec_ids id with
         | Some idx -> Rec idx
         | None ->
           let idx = Hashtbl.length rec_ids in
           Hashtbl.set rec_ids ~key:id ~data:idx;
           TRecord (go_row row))
      | TVariant { id; row } ->
        (match Hashtbl.find rec_ids id with
         | Some idx -> Rec idx
         | None ->
           let idx = Hashtbl.length rec_ids in
           Hashtbl.set rec_ids ~key:id ~data:idx;
           TVariant (go_row row))
      | TPackage psig -> TPackage (go_package_sig psig)
      | TImplicit { param; body } ->
        Option.iter param.sig_name ~f:record_name;
        Set.iter param.named_sigs ~f:record_name;
        List.iter param.with_types ~f:(fun w -> ignore (go_ty w.rhs : t));
        List.iter param.sig_types ~f:(fun (_, st) ->
          Option.iter st ~f:(fun st -> ignore (go_ty st : t)));
        Option.iter param.inline_sig ~f:(fun psig ->
          ignore (go_package_sig psig : package_sig));
        go_ty body
    and go_package_sig ({ self; items; name = _ } : Type.package_sig) =
      let self =
        Option.map (Module_path.self_id self) ~f:(fun id -> index self_ids id)
      in
      let items = List.map items ~f:go_package_item in
      { self; items }
    and go_package_item : Type.package_item -> package_item = function
      | PType { name; params; kind } ->
        let params = List.map params ~f:go_arg in
        let kind =
          match kind with
          | PAbstract -> PAbstract
          | PAlias ty -> PAlias (go_ty ty)
          | PVariant ctors ->
            PVariant
              (List.map ctors ~f:(fun (c, args, mods) ->
                 c, List.map args ~f:go_ty, mods))
          | PRecord fields ->
            PRecord (List.map fields ~f:(fun (f, ty, m) -> f, go_ty ty, m))
        in
        PType { name; params; kind }
      | PVal { name; mut_; unsized; ty; stage; provenance; access } ->
        PVal { name; mut_; unsized; ty = go_ty ty; stage; provenance; access }
      | PException { name; args; modalities } ->
        PException { name; args = List.map args ~f:go_ty; modalities }
      | PModule { name; sig_ } -> PModule { name; sig_ = go_package_sig sig_ }
      | PModule_alias { name; target } ->
        if Module_path.mentions_self target
        then PModule_alias { name; target = Some (normalize_self_path target) }
        else (
          record_name (Canonical_name.create target "");
          PModule_alias { name; target = None })
      | PModule_type { name; sig_ } ->
        PModule_type { name; sig_ = go_package_sig sig_ }
    and go_arg = function
      | Type.ATy t -> ATy (go_ty t)
      | ARow r -> ARow (go_row r)
      | AMode _ -> AMode
    and go_pres p =
      match Type.canonical_presence p with
      | Present -> Present
      | Absent -> Absent
      | PVar { id; _ } -> PVar (index pres_vars id)
    and go_row row =
      match row with
      | REmpty -> REmpty
      | RVar { id; state = Link target; _ } ->
        (match Hashtbl.find active_row_links id with
         | Some idx_ref ->
           let idx =
             match !idx_ref with
             | Some idx -> idx
             | None ->
               let idx = alloc_link_mu () in
               idx_ref := Some idx;
               idx
           in
           Row_rec idx
         | None ->
           let idx_ref = ref None in
           Hashtbl.set active_row_links ~key:id ~data:idx_ref;
           let body = go_row target in
           Hashtbl.remove active_row_links id;
           (match !idx_ref with
            | None -> body
            | Some idx -> Row_mu (idx, body)))
      | RVar { id; _ } -> RVar (index row_vars id)
      | RExtend (l, p, s, _, t, rest) ->
        RExtend (l, go_pres p, go_pres s, go_ty t, go_row rest)
    in
    go_ty ty
  ;;
end

let blanking_visitor ~record_name ~record_sealed_ty =
  let record_type name = record_name (Canonical_name.path name) in
  let default_visitor =
    Traverse.Visitor.default ~enter:(fun () _ -> ()) ~into_expansions:true
  in
  { default_visitor with
    expr =
      (fun v () child (expr : Syntax.Expr.t) ->
        let expr = default_visitor.expr v () child expr in
        match expr.txt with
        | In_viewpoint { viewpoint; sealed_ty; expr = inner } ->
          record_name viewpoint;
          record_sealed_ty
            (Option.map sealed_ty ~f:(Ty_shape.of_ty ~record_name:record_type));
          { expr with
            txt =
              In_viewpoint
                { viewpoint = Stag_types.Module_path.program []
                ; sealed_ty = None
                ; expr = inner
                }
          }
        | _ -> expr)
  ; decl_path =
      (fun () _ (path : Syntax.Decl_path.t Located.t) ->
        match path.txt with
        | Resolved decl ->
          record_type decl.Syntax.Decl_name.name;
          { path with
            txt = Resolved_module (Stag_types.Module_path.program [])
          }
        | Path _ | Root _ | Resolved_module _ -> path)
  }
;;

(* [x] with its resolved names blanked, its sealed types, and its names, in
   order. *)
let blanked traverse x =
  let names = Queue.create () in
  let sealed_tys = Queue.create () in
  let visitor =
    blanking_visitor
      ~record_name:(Queue.enqueue names)
      ~record_sealed_ty:(Queue.enqueue sealed_tys)
  in
  let x = traverse visitor () x in
  x, Queue.to_list sealed_tys, Queue.to_list names
;;

let same_type_expr a b ~same_name =
  let a, a_tys, a_names = blanked Traverse.type_expr a in
  let b, b_tys, b_names = blanked Traverse.type_expr b in
  Syntax.Type_expr.equal a b
  && List.equal (Option.equal Ty_shape.equal) a_tys b_tys
  &&
  match List.for_all2 a_names b_names ~f:same_name with
  | Ok same -> same
  | Unequal_lengths -> false
;;

let same_sealed_expr
  (a : Syntax.Sealed_expr.t)
  (b : Syntax.Sealed_expr.t)
  ~same_name
  =
  same_name a.viewpoint b.viewpoint
  &&
  let a_ty_names = Queue.create () in
  let b_ty_names = Queue.create () in
  let a_ty =
    Option.map
      a.sealed_ty
      ~f:
        (Ty_shape.of_ty ~record_name:(fun name ->
           Queue.enqueue a_ty_names (Canonical_name.path name)))
  in
  let b_ty =
    Option.map
      b.sealed_ty
      ~f:
        (Ty_shape.of_ty ~record_name:(fun name ->
           Queue.enqueue b_ty_names (Canonical_name.path name)))
  in
  let names_match xs ys =
    match List.for_all2 xs ys ~f:same_name with
    | Ok same -> same
    | Unequal_lengths -> false
  in
  Option.equal Ty_shape.equal a_ty b_ty
  && names_match (Queue.to_list a_ty_names) (Queue.to_list b_ty_names)
  &&
  let a_expr, a_tys, a_names = blanked Traverse.Root.expr a.expr in
  let b_expr, b_tys, b_names = blanked Traverse.Root.expr b.expr in
  Syntax.Expr.equal a_expr b_expr
  && List.equal (Option.equal Ty_shape.equal) a_tys b_tys
  && names_match a_names b_names
;;
