open! Import

module Pending = struct
  type t =
    { plan : Suspension_plan.t
    ; loc : Loc.t
    ; args : Type.ty list
    ; extension : Type.ty
    ; mutable extension_tail : Type.ty
    }

  let create plan ~loc ~args ~extension =
    { plan; loc; args; extension; extension_tail = extension }
  ;;

  let coroutine_id t = Suspension_plan.coroutine_id t.plan
end

let held_tys plan =
  Suspension_plan.captures plan
  @ List.concat_map (Suspension_plan.suspensions plan) ~f:(fun s -> s.live)
  |> List.filter_map ~f:(fun ident ->
    Option.map (Typed.Ident.find_info ident) ~f:(fun info -> info.ty))
;;

let var_ids reached =
  List.filter_map reached ~f:(function
    | Scheme.Reached.Ty var -> Some var.Type.id
    | Row var -> Some var.Type.id
    | Presence _ -> None)
  |> Int.Set.of_list
;;

(* The variables of what the frame holds that are its own: of a rank above
   [rank], and not of its arguments, its extension so far included. *)
let own_vars fresh (pending : Pending.t) ~rank =
  let mentioned =
    var_ids (Scheme.free_vars (pending.extension :: pending.args))
  in
  Scheme.reached_vars ~rank:(rank + 1) (held_tys pending.plan)
  |> List.filter_map ~f:(function
    | Scheme.Reached.Ty var when not (Set.mem mentioned var.Type.id) ->
      Some (Type.TVar var)
    | Row var when not (Set.mem mentioned var.Type.id) ->
      Some (Fresh.record fresh (RVar var))
    | Ty _ | Row _ | Presence _ -> None)
;;

let bind_tail fresh (pending : Pending.t) ty =
  match Unify.unify_ty fresh ~ty1:pending.extension_tail ~ty2:ty with
  | Ok () -> ()
  | Error error ->
    raise_s
      [%message
        "Frame_recursion: a frame's extension is not a variable"
          (error : Unification_error.t)]
;;

(* The tail is left of [rank], so that the [let] does not generalise it: those
   around it may add to it. *)
let extend fresh pending ~rank =
  List.iter pending ~f:(fun (pending : Pending.t) ->
    match own_vars fresh pending ~rank with
    | [] -> Unify.lower_ty ~rank pending.extension_tail
    | vars ->
      let tail = Type.TVar (Fresh.var fresh ~rank) in
      bind_tail fresh pending (TTuple (vars @ [ tail ]));
      pending.extension_tail <- tail)
;;

let close fresh (pending : Pending.t) =
  bind_tail fresh pending (TTuple (own_vars fresh pending ~rank:0))
;;

let is_indirection name =
  Canonical_name.equal name Prelude_name.box
  ||
  match Builtin_type.find_kind name with
  | Some (Ptr | Array | Box | Offset | Raw_ptr) -> true
  | Some _ | None -> false
;;

(* Whether a value of [ty] holds the frame of [id] by value: directly, or within
   what another frame it holds by value holds. [within] are the frames being
   looked into: one held again within itself is infinite too, but is reported at
   its own literal. *)
let holds_frame type_env fresh ~frames ~sealed ~id ty =
  let rec go ~within ~seen (ty : Type.ty) =
    let ty = Type.canonical_ty ty in
    if List.mem seen ty ~equal:phys_equal
    then false
    else (
      let seen = ty :: seen in
      let go = go ~within ~seen in
      match ty with
      | TFrame { id = Literal literal; args } ->
        if Coroutine_id.equal literal id
        then true
        else if List.mem within literal ~equal:Coroutine_id.equal
        then false
        else (
          match Hashtbl.find frames literal with
          | None -> List.exists args ~f:go
          | Some info ->
            (match Coroutine_frame_info.held_at info fresh ~args with
             | Some held ->
               List.exists held ~f:(fun ty ->
                 go_in ~within:(literal :: within) ty)
             | None -> false))
      | TFrame { id = Sealed _; args } ->
        (match Sealed_frames.resolve sealed fresh ty with
         | TFrame { id = Sealed _; _ } -> List.exists args ~f:go
         | resolved -> go resolved)
      | TCoroutine { frame; _ } -> go frame
      | TTuple tys -> List.exists tys ~f:go
      | TCon (name, _) when is_indirection name -> false
      | TCon (name, args) ->
        let by_value =
          match Type_env.sized_params type_env name with
          | Some sized -> fun index -> Set.mem sized index
          | None -> fun _ -> true
        in
        List.existsi args ~f:(fun index (arg : Type.arg) ->
          by_value index
          &&
          match arg with
          | ATy ty -> go ty
          | _ -> false)
      | TRecord { row; _ } | TVariant { row; _ } -> row_holds ~within ~seen row
      | TArrow _ | TCode _ | TVar _ | TPackage _ | TImplicit _ -> false)
  and go_in ~within ty = go ~within ~seen:[] ty
  and row_holds ~within ~seen (row : Type.row) =
    match Type.canonical_row row with
    | RExtend (_, _, _, _, ty, rest) ->
      go ~within ~seen ty || row_holds ~within ~seen rest
    | REmpty | RVar _ -> false
  in
  go_in ~within:[ id ] ty
;;

let check type_env fresh ~frames ~sealed ({ plan; _ } : Pending.t) ~report =
  let id = Suspension_plan.coroutine_id plan in
  let reported = Typed.Ident.Hash_set.create () in
  List.iter (Suspension_plan.suspensions plan) ~f:(fun suspension ->
    List.iter suspension.live ~f:(fun ident ->
      match Typed.Ident.find_info ident with
      | Some info
        when (not (Hash_set.mem reported ident))
             && holds_frame type_env fresh ~frames ~sealed ~id info.ty ->
        Hash_set.add reported ident;
        report
          (Typecheck_error.create
             ~loc:suspension.loc
             (Recursive_frame
                { name = Typed.Ident.to_string ident; ty = info.ty }))
      | Some _ | None -> ()))
;;

let finish type_env fresh ~frames ~sealed pending ~report =
  List.iter pending ~f:(close fresh);
  List.iter pending ~f:(check type_env fresh ~frames ~sealed ~report)
;;
