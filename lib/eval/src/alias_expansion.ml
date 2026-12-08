open! Import

let expand_once ~find ~fresh_id name args =
  match find name with
  | Some ({ params; kind = Alias body; _ } : Signature.Type_decl.t)
    when List.length params = List.length args ->
    let tys = ref Int.Map.empty in
    let rows = ref Int.Map.empty in
    let modes = ref Int.Map.empty in
    let fixed = ref Int.Map.empty in
    List.iter2_exn params args ~f:(fun (param : Type.arg) (arg : Type.arg) ->
      match param, arg with
      | ATy param, ATy arg ->
        (match Type.canonical_ty param with
         | TVar { id; _ } -> tys := Map.set !tys ~key:id ~data:arg
         | _ -> ())
      | ATy param, ARow row ->
        (match Type.canonical_ty param with
         | TVar { id; _ } ->
           tys
           := Map.set
                !tys
                ~key:id
                ~data:(Type.TRecord { id = fresh_id (); row })
         | _ -> ())
      | ARow param, ARow arg ->
        (match Type.canonical_row param with
         | RVar { id; _ } -> rows := Map.set !rows ~key:id ~data:arg
         | _ -> ())
      | AMode (Var param), AMode (Var arg) ->
        modes := Map.set !modes ~key:(Mode.Var.id param) ~data:arg
      | AMode (Var param), AMode (Fixed { stage; provenance }) ->
        fixed
        := Map.set
             !fixed
             ~key:(Mode.Var.id param)
             ~data:
               { Mode.Const.stage
               ; provenance
               ; locality = Global
               ; access = Writable
               }
      | AMode (Fixed _), _ | _, AMode _ | AMode _, _ | ARow _, ATy _ -> ());
    let tys = !tys
    and rows = !rows
    and modes = !modes
    and fixed = !fixed in
    let body =
      if Map.is_empty tys && Map.is_empty rows && Map.is_empty modes
      then body
      else
        Type.map_ty
          { keeps =
              (fun var ->
                (not (Map.mem tys var.id)) && not (Map.mem rows var.id))
          ; ty =
              (fun var ->
                match Map.find tys var.id with
                | Some ty -> ty
                | None -> TVar var)
          ; row =
              (fun var ->
                match Map.find rows var.id with
                | Some row -> row
                | None -> RVar var)
          ; presence = (fun var -> PVar var)
          ; mode =
              (fun var ->
                Map.find modes (Mode.Var.id var) |> Option.value ~default:var)
          ; id = fresh_id
          }
          body
    in
    Some
      (if Map.is_empty fixed
       then body
       else
         Type.fix_modes
           body
           ~fix:(fun var -> Map.find fixed (Mode.Var.id var))
           ~id:fresh_id)
  | Some _ | None -> None
;;
