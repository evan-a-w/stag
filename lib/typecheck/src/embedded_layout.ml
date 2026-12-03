open! Import

(* Whether [hit] holds of a variable of [ty] (unknown ones or a declaration's
   parameters), with whether it is under a representation-dependent type. *)
let rec reaches type_env ~params ~hit (ty : Type.ty) =
  let visited = Hash_set.Poly.create () in
  let rec ty_ ~under (ty : Type.ty) =
    match ty with
    | TVar var ->
      (match var.state with
       | Link ty ->
         (not (Hash_set.mem visited (var.id, under)))
         &&
         (Hash_set.add visited (var.id, under);
          ty_ ~under ty)
       | Unbound _ -> hit var.id ~unbound:true ~under
       | Generic -> hit var.id ~unbound:false ~under)
    | TArrow (a, b, _) -> ty_ ~under:true a || ty_ ~under:true b
    | TTuple tys -> List.exists tys ~f:(ty_ ~under)
    | TCode { inner = _; context = _ } -> false
    | TRecord { row; id = _ } | TVariant { row; id = _ } -> row_ ~under row
    | TCon (name, args) ->
      List.existsi args ~f:(fun index arg ->
        let under = under || param_under type_env ~params name index in
        match arg with
        | ATy ty -> ty_ ~under ty
        | ARow row -> row_ ~under row
        | AMode _ -> false)
  and row_ ~under (row : Type.row) =
    match row with
    | REmpty -> false
    | RExtend (_, _, _, ty, rest) -> ty_ ~under ty || row_ ~under rest
    | RVar var ->
      (match var.state with
       | Link row ->
         (not (Hash_set.mem visited (var.id, under)))
         &&
         (Hash_set.add visited (var.id, under);
          row_ ~under row)
       | Unbound _ -> hit var.id ~unbound:true ~under
       | Generic -> hit var.id ~unbound:false ~under)
  in
  ty_ ~under:false ty

(* Whether the [index]th parameter of the type [name] is under a
   representation-dependent type in its declaration. While being decided (of a
   recursive type), it is taken not to be: only another use can make it so. *)
and param_under type_env ~params name index =
  match Hashtbl.find params (name, index) with
  | Some under -> under
  | None ->
    Hashtbl.set params ~key:(name, index) ~data:false;
    let under =
      String.equal name Type.box_name |> not
      &&
      match Type_env.check type_env name with
      | Error _ -> true
      | Ok { kind = Abstract; _ } -> true
      | Ok { params = decl_params; kind } ->
        let param =
          match List.nth decl_params index with
          | Some (ATy (TVar var)) -> Some var.id
          | Some (ARow (RVar var)) -> Some var.id
          | Some (ATy _ | ARow _ | AMode _) | None -> None
        in
        (match param with
         | None -> false
         | Some param ->
           let hit id ~unbound:(_ : bool) ~under = under && id = param in
           let tys : Type.ty list =
             match kind with
             | Variant constructors ->
               List.concat_map constructors ~f:(fun c -> c.args)
             | Record fields -> List.map fields ~f:(fun f -> f.ty)
             | Alias ty -> [ ty ]
             | Abstract -> []
           in
           List.exists tys ~f:(reaches type_env ~params ~hit))
    in
    Hashtbl.set params ~key:(name, index) ~data:under;
    under
;;

let unknown type_env ty =
  let hit (_ : int) ~unbound ~under = unbound && under in
  reaches type_env ~params:(Hashtbl.Poly.create ()) ~hit ty
;;
