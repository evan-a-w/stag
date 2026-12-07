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
            Queue.enqueue names (Syntax.Decl_name.canonical_string decl);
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
       (Syntax.Decl_name.canonical_string a.name)
       (Syntax.Decl_name.canonical_string b.name)
;;

let blanked_expr expr =
  let names = Queue.create () in
  let default_visitor =
    Traverse.Visitor.default ~enter:(fun () _ -> ()) ~into_expansions:true
  in
  let visitor =
    { default_visitor with
      expr =
        (fun v () child (expr : Syntax.Expr.t) ->
          let expr = default_visitor.expr v () child expr in
          match expr.txt with
          | In_viewpoint { viewpoint; sealed_ty = _; expr = inner } ->
            Queue.enqueue names (Stag_types.Module_path.to_string viewpoint);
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
            Queue.enqueue names (Syntax.Decl_name.canonical_string decl);
            { path with
              txt = Resolved_module (Stag_types.Module_path.program [])
            }
          | Path _ | Root _ | Resolved_module _ -> path)
    }
  in
  let expr = Traverse.expr visitor () expr in
  expr, Queue.to_list names
;;

let same_sealed_expr
  (a : Syntax.Sealed_expr.t)
  (b : Syntax.Sealed_expr.t)
  ~same_name
  =
  same_name
    (Stag_types.Module_path.to_string a.viewpoint)
    (Stag_types.Module_path.to_string b.viewpoint)
  &&
  let a_expr, a_names = blanked_expr a.expr in
  let b_expr, b_names = blanked_expr b.expr in
  Syntax.Expr.equal a_expr b_expr
  &&
  match List.for_all2 a_names b_names ~f:same_name with
  | Ok same -> same
  | Unequal_lengths -> false
;;
