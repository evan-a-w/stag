open! Import

(* Walks a type at a variance, calling [ty_var], [row_var] and [mode_var] on
   each unbound variable at the variance it occurs at. A coroutine's frame is at
   [frame_slot] in the coroutine. *)
let walker ~con ~frame_slot ~ty_var ~row_var ~mode_var =
  (* A cyclic type reaches the same linked node again, maybe at another
     variance: it is walked again whenever that adds to the variances it has
     been walked at. *)
  let visited = Int.Table.create () in
  let first_visit id variance =
    let before =
      Option.value (Hashtbl.find visited id) ~default:Variance.Bivariant
    in
    let after = Variance.join before variance in
    Hashtbl.set visited ~key:id ~data:after;
    not (Variance.equal before after)
  in
  let rec ty variance (ty' : Type.ty) =
    match ty' with
    | TVar { id; state = Link target; _ } ->
      if first_visit id variance then ty variance target
    | TVar var -> ty_var variance var.id
    | TCon (_, []) -> ()
    | TCon (name, args) ->
      let declared = con name in
      List.iteri args ~f:(fun i arg ->
        let inner =
          match declared with
          | Some declared ->
            Option.value (List.nth declared i) ~default:Variance.Invariant
          | None -> Invariant
        in
        let variance = Variance.compose ~outer:variance inner in
        match (arg : Type.arg) with
        | ATy t -> ty variance t
        | ARow r -> row variance r
        | AMode m ->
          Mode_arg.iter_result m ~f:(fun var -> Ok (mode_var variance var))
          |> Result.ok_exn)
    | TArrow (arg, res, modes) ->
      let contra = Variance.compose ~outer:variance Contravariant in
      ty contra arg;
      ty variance res;
      let side variance (side : Arrow_modes.Side.t) =
        match Arrow_modes.Side.var side with
        | Some var -> mode_var variance var
        | None -> ()
      in
      side contra modes.arg;
      side variance modes.res;
      side contra modes.curry
    | TTuple tys -> List.iter tys ~f:(ty variance)
    | TCoroutine { arg; yield; ret; frame; modes } ->
      let contra = Variance.compose ~outer:variance Contravariant in
      ty contra arg;
      ty variance yield;
      ty variance ret;
      ty (Variance.compose ~outer:variance frame_slot) frame;
      let side variance (side : Arrow_modes.Side.t) =
        Option.iter (Arrow_modes.Side.var side) ~f:(mode_var variance)
      in
      side contra modes.arg;
      side variance modes.yield;
      side variance modes.ret
    | TFrame { id = _; args } ->
      List.iter args ~f:(ty (Variance.compose ~outer:variance Invariant))
    | TCode { inner; context; mode } ->
      ty variance inner;
      Option.iter (Arrow_modes.Side.var mode) ~f:(mode_var variance);
      row (Variance.compose ~outer:variance Invariant) context
    | TRecord { id; row = r } | TVariant { id; row = r } ->
      let variance = Variance.compose ~outer:variance Invariant in
      if first_visit id variance then row variance r
    | TPackage pkg -> package_sig variance pkg
    | TImplicit { param; body } ->
      let inv = Variance.compose ~outer:variance Invariant in
      List.iter param.with_types ~f:(fun w -> ty inv w.rhs);
      List.iter param.sig_types ~f:(fun (_, st) -> Option.iter st ~f:(ty inv));
      Option.iter param.inline_sig ~f:(package_sig inv);
      ty variance body
  and package_sig variance (pkg : Type.package_sig) =
    let inv = Variance.compose ~outer:variance Invariant in
    List.iter pkg.items ~f:(function
      | PType { kind = PAbstract; _ } -> ()
      | PType { kind = PAlias t; _ } -> ty inv t
      | PType { kind = PVariant ctors; _ } ->
        List.iter ctors ~f:(fun (_, args, _) -> List.iter args ~f:(ty inv))
      | PType { kind = PRecord fields; _ } ->
        List.iter fields ~f:(fun (_, t, _) -> ty inv t)
      | PVal { mut_ = false; ty = t; _ } -> ty variance t
      | PVal { mut_ = true; ty = t; _ } -> ty inv t
      | PException { args; _ } -> List.iter args ~f:(ty inv)
      | PModule { sig_; _ } -> package_sig variance sig_
      | PModule_type { sig_; _ } -> package_sig inv sig_
      | PModule_alias _ -> ())
  and row variance (row' : Type.row) =
    match row' with
    | REmpty -> ()
    | RExtend (_, _, _, mode, t, rest) ->
      Option.iter mode ~f:(fun ({ read; write } : Entry_modes.t) ->
        Option.iter (Arrow_modes.Side.var read) ~f:(mode_var variance);
        Option.iter (Arrow_modes.Side.var write) ~f:(mode_var variance));
      ty variance t;
      row variance rest
    | RVar { id; state = Link target; _ } ->
      if first_visit id variance then row variance target
    | RVar var -> row_var variance var.id
  in
  ty
;;

let compute ~con ~params (kind : Signature.Type_decl.Kind.t) =
  if List.is_empty params
  then []
  else (
    let ty_index =
      List.filter_mapi params ~f:(fun index (arg : Type.arg) ->
        match arg with
        | ATy (TVar var) -> Some (var.id, index)
        | ARow (RVar var) -> Some (var.id, index)
        | ATy _ | ARow _ | AMode _ -> None)
      |> Int.Map.of_alist_reduce ~f:(fun first _ -> first)
    in
    let mode_index =
      List.filter_mapi params ~f:(fun index (arg : Type.arg) ->
        match arg with
        | AMode (Var var) -> Some (Mode.Var.id var, index)
        | ATy _ | ARow _ | AMode (Fixed _) -> None)
      |> Int.Map.of_alist_reduce ~f:(fun first _ -> first)
    in
    let variances = Array.create ~len:(List.length params) Variance.Bivariant in
    let occurs map id variance =
      Option.iter (Map.find map id) ~f:(fun i ->
        variances.(i) <- Variance.join variances.(i) variance)
    in
    let ty_var variance id = occurs ty_index id variance in
    let mode_var variance var = occurs mode_index (Mode.Var.id var) variance in
    let ty =
      walker
        ~con
        ~frame_slot:Variance.Invariant
        ~ty_var
        ~row_var:ty_var
        ~mode_var
    in
    let modality (modality : Member_modality.t) =
      match modality with
      | Param i -> variances.(i) <- Variance.join variances.(i) Covariant
      | Id | Meet _ -> ()
    in
    (match kind with
     | Abstract | Abstract_unsized ->
       Array.fill variances ~pos:0 ~len:(Array.length variances) Invariant
     | Alias t -> ty Covariant t
     | Record fields ->
       List.iter fields ~f:(fun (field : Signature.Field.t) ->
         ty Covariant field.ty;
         modality field.modality)
     | Variant constructors ->
       List.iter constructors ~f:(fun (ctor : Signature.Constructor.t) ->
         List.iter ctor.args ~f:(ty Covariant);
         List.iter ctor.modalities ~f:modality));
    Array.to_list variances)
;;

let of_frames ~con frames ty =
  let index =
    List.mapi frames ~f:(fun i (var : (Type.ty, Nothing.t) Type.Var.t) ->
      var.id, i)
    |> Int.Map.of_alist_reduce ~f:(fun first _ -> first)
  in
  let variances = Array.create ~len:(List.length frames) Variance.Bivariant in
  let ty_var variance id =
    Option.iter (Map.find index id) ~f:(fun i ->
      variances.(i) <- Variance.join variances.(i) variance)
  in
  walker
    ~con
    ~frame_slot:Variance.Covariant
    ~ty_var
    ~row_var:(fun _ _ -> ())
    ~mode_var:(fun _ _ -> ())
    Covariant
    ty;
  Array.to_list variances
;;
