open! Import

(* [ty] with its resolved names blanked, and the names in order. *)
let blanked ty =
  let names = Queue.create () in
  let visitor =
    { (Traverse.Visitor.default ~enter:(fun () _ -> ()) ~into_expansions:true) with
      decl_path =
        (fun () _ (path : Syntax.Decl_path.t Located.t) ->
          match path.txt with
          | Resolved decl ->
            Queue.enqueue names (Canonical_name.path decl.Syntax.Decl_name.name);
            { path with
              txt = Resolved_module (Stag_types.Module_path.program [])
            }
          | Path _ | Root _ | Resolved_module _ -> path)
    }
  in
  let ty = Traverse.type_expr visitor () ty in
  ty, Queue.to_list names
;;

let same_type_expr a b ~same_name =
  let a, a_names = blanked a in
  let b, b_names = blanked b in
  Syntax.Type_expr.equal a b
  &&
  match List.for_all2 a_names b_names ~f:same_name with
  | Ok same -> same
  | Unequal_lengths -> false
;;

let same_decl_ref (a : Decl_ref.t) (b : Decl_ref.t) ~same_name =
  Decl_ref.Kind.equal a.kind b.kind
  && same_name
       (Canonical_name.path a.name.name)
       (Canonical_name.path b.name.name)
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
    | TArrow of t * t
    | TTuple of t list
    | TCode of t * row
    | TRecord of row
    | TVariant of row
    | Rec of int

  and arg =
    | ATy of t
    | ARow of row
    | AMode

  and row =
    | REmpty
    | RVar of int
    | RExtend of Value_name.t * presence * presence * t * row
  [@@deriving equal]

  let of_ty (ty : Type.ty) ~record_name =
    let ty_vars = Int.Table.create () in
    let row_vars = Int.Table.create () in
    let pres_vars = Int.Table.create () in
    let rec_ids = Int.Table.create () in
    let index tbl id =
      Hashtbl.find_or_add tbl id ~default:(fun () -> Hashtbl.length tbl)
    in
    let rec go_ty (ty : Type.ty) =
      match Type.canonical_ty ty with
      | TVar { id; _ } -> TVar (index ty_vars id)
      | TCon (name, args) ->
        let args = List.map args ~f:go_arg in
        (match Builtin_type.find_kind name with
         | Some kind -> Builtin (kind, args)
         | None ->
           record_name name;
           Named args)
      | TArrow (a, r, _) -> TArrow (go_ty a, go_ty r)
      | TTuple ts -> TTuple (List.map ts ~f:go_ty)
      | TCode { inner; context; mode = _ } -> TCode (go_ty inner, go_row context)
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
      match Type.canonical_row row with
      | REmpty -> REmpty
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

let blanked_expr expr =
  let names = Queue.create () in
  let sealed_tys = Queue.create () in
  let visitor =
    blanking_visitor
      ~record_name:(Queue.enqueue names)
      ~record_sealed_ty:(Queue.enqueue sealed_tys)
  in
  let expr = Traverse.Root.expr visitor () expr in
  expr, Queue.to_list sealed_tys, Queue.to_list names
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
  let a_expr, a_tys, a_names = blanked_expr a.expr in
  let b_expr, b_tys, b_names = blanked_expr b.expr in
  Syntax.Expr.equal a_expr b_expr
  && List.equal (Option.equal Ty_shape.equal) a_tys b_tys
  && names_match a_names b_names
;;
