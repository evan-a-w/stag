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

  (* Whether each of its variables is still an unbound variable of the rank it
     had, distinct from the others. *)
  let still_general t =
    let ids = Int.Hash_set.create () in
    Queue.for_all t.vars ~f:(fun (var : Var.t) ->
      match var.now () with
      | Some (id, rank) when Type.Rank.equal rank var.rank ->
        Hash_set.strict_add ids id |> Hash_set.Ok_or_duplicate.is_ok
      | Some _ | None -> false)
  ;;
end

let unify t (a : Type.arg) (b : Type.arg) =
  match a, b with
  | ATy ty1, ATy ty2 -> Result.is_ok (Unify.unify_ty t ~ty1 ~ty2)
  | ARow row1, ARow row2 -> Result.is_ok (Unify.unify_row t ~row1 ~row2)
  | AMode a, AMode b -> Result.is_ok (Mode_arg.equate a b)
  | (ATy _ | ARow _ | AMode _), _ -> false
;;

let tys args =
  List.filter_map args ~f:(fun (arg : Type.arg) ->
    match arg with
    | ATy ty -> Some ty
    | ARow _ | AMode _ -> None)
;;

(* Whether [general], unified with [other], is still as general as it was. *)
let at_least_as_general t ~rank ~general ~other =
  let side = Side.collect general in
  let bounds = Seal_bounds.take t ~rank (tys general) in
  let layouts = Layout_generality.take (tys general) in
  let modes = Mode.Var.Generality.take (Queue.to_list side.modes) ~rank in
  List.for_all2_exn general other ~f:(unify t)
  && Side.still_general side
  && Seal_bounds.implied bounds ~implementation:(tys other)
  && layouts ()
  && Result.is_ok (Mode.Var.Generality.check modes)
;;

let equivalent t ~rank sides =
  let direction ~general =
    let result = ref (Ok false) in
    let (_ : (unit, unit) Result.t) =
      Mode.Private.Undo.atomically (fun () ->
        (result
         := let%map.Result pairs = sides () in
            let a = List.map pairs ~f:fst in
            let b = List.map pairs ~f:snd in
            match general with
            | `First -> at_least_as_general t ~rank ~general:a ~other:b
            | `Second -> at_least_as_general t ~rank ~general:b ~other:a);
        Error ())
    in
    !result
  in
  let%bind.Result first = direction ~general:`First in
  if first then direction ~general:`Second else Ok false
;;
