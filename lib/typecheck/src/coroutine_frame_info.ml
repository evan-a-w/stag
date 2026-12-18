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
  (* A recursive caller can request the instance before its component closes the
     declaration over the implicit parameters. *)
  let t = Frame_decl.abstract_self_types t ~id:(fun () -> Fresh.id fresh) in
  let rank =
    List.fold (Scheme.free_vars args) ~init:0 ~f:(fun acc -> function
      | Scheme.Reached.Ty var -> Int.max acc (Type.Var.rank_exn var)
      | Row var -> Int.max acc (Type.Var.rank_exn var)
      | Presence var -> Int.max acc (Type.Var.rank_exn var))
  in
  (* A [Static] value is not in the frame, and an [Instance] is shared: there is
     nothing of them to copy or free. Leaving them out, a [Copy] of the frame
     does not depend on which instances it holds, which its code decides only
     after such a [Copy] can be chosen. *)
  let indices, held =
    List.filter_mapi t.held ~f:(fun index (held : Frame_decl.Held.t) ->
      match held.storage with
      | Value | Cell -> Some (index, held.ty)
      | Static | Instance -> None)
    |> List.unzip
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
        | Ok () -> Some (List.zip_exn indices held)
        | Error (_ : Unification_error.t) -> None))
  | _ -> None
;;
