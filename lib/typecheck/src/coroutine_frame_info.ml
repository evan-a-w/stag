open! Import

type t = Frame_decl.t

let captures_cell ({ held; layout; _ } : t) =
  let held = Array.of_list held in
  List.exists layout.captures ~f:(fun index ->
    Frame_decl.Held.Storage.equal held.(index).storage Cell)
;;

(* The copy is of the highest rank of [args]' variables, and is what is bound:
   matching it to [args] lowers none of theirs. *)
let held_at (t : t) fresh ~args =
  let rank =
    List.fold (Scheme.free_vars args) ~init:0 ~f:(fun acc -> function
      | Scheme.Reached.Ty var -> Int.max acc (Type.Var.rank_exn var)
      | Row var -> Int.max acc (Type.Var.rank_exn var)
      | Presence var -> Int.max acc (Type.Var.rank_exn var))
  in
  (* A [Static] value is not in the frame, and an [Instance] is shared: there is
     nothing of them to copy or free, as of a [unit]. *)
  let held =
    List.map t.held ~f:(fun (held : Frame_decl.Held.t) ->
      match held.storage with
      | Value | Cell -> held.ty
      | Static | Instance -> Type.unit)
  in
  match
    Scheme.instantiate fresh ~rank (TTuple (t.args @ held)) |> Type.canonical_ty
  with
  | TTuple instantiated ->
    let #(frame_args, held) = List.split_n instantiated (List.length t.args) in
    (match List.zip frame_args args with
     | Unequal_lengths -> None
     | Ok pairs ->
       (match
          Unify.atomically (fun () ->
            List.fold_result pairs ~init:() ~f:(fun () (ty1, ty2) ->
              Unify.unify_ty fresh ~ty1 ~ty2))
        with
        | Ok () -> Some held
        | Error (_ : Unification_error.t) -> None))
  | _ -> None
;;

let owned_use (error : Mode.Error.t) =
  let at (reason : Mode.Reason.t) =
    if Loc.equal reason.loc Loc.none
    then reason.what
    else sprintf "%s (at %s)" reason.what (Loc.to_string reason.loc)
  in
  match error with
  | Mismatch { upper_because; _ } ->
    (* From the capture, through its use, to what needs it owned. *)
    (match List.rev upper_because with
     | [] -> "a capture is used as owned"
     | [ only ] -> at only
     | captured :: use :: rest ->
       let needs =
         match List.last rest with
         | Some origin -> sprintf ", which needs it owned: %s" (at origin)
         | None -> ""
       in
       sprintf "%s, but %s%s" (at captured) (at use) needs)
  | Unequal _ | Exceeds _ | Has_pointers _ -> "a capture is used as owned"
;;
