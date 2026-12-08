open! Import

module Side = struct
  (* An unbound variable a side reaches, as it was before unification: its id,
     and what its id and rank are now, if it is still unbound. *)
  module Var = struct
    type t =
      { rank : Type.Rank.t
      ; now : unit -> (Type.Id.t * Type.Rank.t) option
      }
  end

  type t =
    { vars : Var.t Queue.t
    ; modes : Mode.Var.t Queue.t
    }

  let unbound = function
    | Type.Var.Unbound rank -> Some rank
    | Generic | Link _ -> None
  ;;

  let collect args =
    let seen = Int.Hash_set.create () in
    let vars = Queue.create () in
    let modes = Queue.create () in
    let add (var : (_, _) Type.Var.t) ~now =
      match unbound var.state with
      | Some rank when not (Hash_set.mem seen var.id) ->
        Hash_set.add seen var.id;
        Queue.enqueue vars { Var.rank; now }
      | Some _ | None -> ()
    in
    let iter : Nothing.t Type.Iter.t =
      { ty =
          (fun ~guarded:_ var ->
            add var ~now:(fun () ->
              match Type.canonical_ty (TVar var) with
              | TVar { state = Unbound rank; id; _ } -> Some (id, rank)
              | _ -> None);
            Ok ())
      ; row =
          (fun ~guarded:_ var ->
            add var ~now:(fun () ->
              match Type.canonical_row (RVar var) with
              | RVar { state = Unbound rank; id; _ } -> Some (id, rank)
              | _ -> None);
            Ok ())
      ; presence =
          (fun ~guarded:_ var ->
            add var ~now:(fun () ->
              match Type.canonical_presence (PVar var) with
              | PVar { state = Unbound rank; id; _ } -> Some (id, rank)
              | _ -> None);
            Ok ())
      ; mode =
          (fun var ->
            Queue.enqueue modes var;
            Ok ())
      }
    in
    List.iter args ~f:(fun (arg : Type.arg) ->
      match
        match arg with
        | ATy ty -> Type.iter_ty iter ty
        | ARow row -> Type.iter_row iter row
        | AMode mode -> Mode_arg.iter_result mode ~f:iter.mode
      with
      | Ok () -> ()
      | Error _ -> .);
    { vars; modes }
  ;;

  (* The ids its variables have now, if each is still an unbound variable of the
     rank it had, and distinct from the others. *)
  let renamed t =
    let ids =
      Queue.to_list t.vars
      |> List.map ~f:(fun (var : Var.t) ->
        match var.now () with
        | Some (id, rank) when Type.Rank.equal rank var.rank -> Some id
        | Some _ | None -> None)
      |> Option.all
    in
    Option.bind ids ~f:(fun ids ->
      let set = Int.Set.of_list ids in
      Option.some_if (Set.length set = List.length ids) set)
  ;;
end

let unify t (a : Type.arg) (b : Type.arg) =
  match a, b with
  | ATy ty1, ATy ty2 -> Result.is_ok (Unify.unify_ty t ~ty1 ~ty2)
  | ARow row1, ARow row2 -> Result.is_ok (Unify.unify_row t ~row1 ~row2)
  | AMode a, AMode b -> Result.is_ok (Mode_arg.equate a b)
  | (ATy _ | ARow _ | AMode _), _ -> false
;;

let equivalent t ~rank sides =
  let result = ref (Ok false) in
  let (_ : (unit, unit) Result.t) =
    Mode.Private.Undo.atomically (fun () ->
      (result
       := match sides () with
          | Error _ as error -> error
          | Ok pairs ->
            let a = Side.collect (List.map pairs ~f:fst) in
            let b = Side.collect (List.map pairs ~f:snd) in
            let general (side : Side.t) =
              Mode.Var.Generality.take (Queue.to_list side.modes) ~rank
            in
            let general_a = general a in
            let general_b = general b in
            Ok
              (List.for_all pairs ~f:(fun (x, y) -> unify t x y)
               && (match Side.renamed a, Side.renamed b with
                   | Some a, Some b -> Set.equal a b
                   | _ -> false)
               && Result.is_ok (Mode.Var.Generality.check general_a)
               && Result.is_ok (Mode.Var.Generality.check general_b)));
      Error ())
  in
  !result
;;
