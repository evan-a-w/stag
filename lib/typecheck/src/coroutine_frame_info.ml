open! Import

module Layout = struct
  type t =
    { captures : int list
    ; live : int list list
    }
  [@@deriving sexp_of]
end

type t =
  { frame_args : Type.ty list
  ; held : Type.ty list
  ; layout : Layout.t
  ; captures_cell : bool
  }

(* The copy is of the highest rank of [args]' variables, and is what is bound:
   matching it to [args] lowers none of theirs. *)
let held_at t fresh ~args =
  let rank =
    List.fold (Scheme.free_vars args) ~init:0 ~f:(fun acc -> function
      | Scheme.Reached.Ty var -> Int.max acc (Type.Var.rank_exn var)
      | Row var -> Int.max acc (Type.Var.rank_exn var)
      | Presence var -> Int.max acc (Type.Var.rank_exn var))
  in
  match
    Scheme.instantiate fresh ~rank (TTuple (t.frame_args @ t.held))
    |> Type.canonical_ty
  with
  | TTuple instantiated ->
    let #(frame_args, held) =
      List.split_n instantiated (List.length t.frame_args)
    in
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
