open! Import

(* See docs/modes.md, "Sealing bounds", for the algorithm. *)

module Written = struct
  type t =
    | Ty of (Type.ty, Nothing.t) Type.Var.t
    | Row of (Type.row, Type.bound) Type.Var.t * Type.bound list
    | Presence of
        (Type.presence, Type.presence_bound) Type.Var.t
        * Type.presence_bound list
end

type t =
  { fresh : Fresh.t
  ; rank : Type.Rank.t
  ; written : Written.t list
  }

let take fresh ~rank tys =
  { fresh
  ; rank
  ; written =
      List.map (Scheme.reached_vars ~rank tys) ~f:(function
        | Ty var -> Written.Ty var
        | Row var -> Row (var, var.bounds)
        | Presence var -> Presence (var, var.bounds))
  }
;;

let unbound_rank (var : _ Type.Var.t) =
  match var.state with
  | Unbound rank -> Some rank
  | Generic | Link _ -> None
;;

let canonical_row_var var =
  match Type.canonical_row (RVar var) with
  | RVar var -> Option.some_if (Option.is_some (unbound_rank var)) var
  | REmpty | RExtend _ -> None
;;

let canonical_presence_var var =
  match Type.canonical_presence (PVar var) with
  | PVar var -> Option.some_if (Option.is_some (unbound_rank var)) var
  | Present | Absent -> None
;;

(* The ids of the signature's variables, if each is still a distinct unbound
   variable of the signature's rank: one of a lesser rank is (or is reached by)
   a variable outside the declaration, which no instance of the signature may
   choose. *)
let universal_ids t =
  let ids = Int.Hash_set.create () in
  let add (var : _ Type.Var.t) =
    match unbound_rank var with
    | Some rank when rank >= t.rank ->
      Hash_set.strict_add ids var.id |> Hash_set.Ok_or_duplicate.is_ok
    | Some _ | None -> false
  in
  let general =
    List.for_all t.written ~f:(function
      | Written.Ty var ->
        (match Type.canonical_ty (TVar var) with
         | TVar var -> add var
         | TCon _
         | TArrow _
         | TTuple _
         | TCode _
         | TRecord _
         | TVariant _
         | TPackage _
         | TImplicit _
         | TCoroutine _
         | TFrame _ -> false)
      | Row (var, _) ->
        (match Type.canonical_row (RVar var) with
         | RVar var -> add var
         | REmpty | RExtend _ -> false)
      | Presence (var, _) ->
        (match Type.canonical_presence (PVar var) with
         | PVar var -> add var
         | Present | Absent -> false))
  in
  Option.some_if general ids
;;

(* The variables the implementation's own bounds introduce: unbound, of the
   signature's rank, and not the signature's. The rest are universal. *)
let existential t ~universal (var : _ Type.Var.t) =
  match unbound_rank var with
  | Some rank -> rank >= t.rank && not (Hash_set.mem universal var.id)
  | None -> false
;;

(* Whether a bound of a variable of a lesser rank than the signature's reaches
   one of the signature's variables, through any bounds: a constraint between
   the signature's variables and the rest of the program, which the signature
   can't state. *)
let leaks ~universal ~outer =
  let seen = Int.Hash_set.create () in
  let exception Leak in
  let rec iter : Nothing.t Type.Iter.t =
    { ty =
        (fun ~guarded:_ var ->
          if Hash_set.mem universal var.id then raise Leak;
          Ok ())
    ; row =
        (fun ~guarded:_ var ->
          if Hash_set.mem universal var.id then raise Leak;
          row_bounds var;
          Ok ())
    ; presence =
        (fun ~guarded:_ var ->
          if Hash_set.mem universal var.id then raise Leak;
          presence_bounds var;
          Ok ())
    ; mode = (fun _ -> Ok ())
    }
  and row_bounds (var : (Type.row, Type.bound) Type.Var.t) =
    if Hash_set.strict_add seen var.id |> Hash_set.Ok_or_duplicate.is_ok
    then
      List.iter var.bounds ~f:(fun bound ->
        match Type.iter_row iter bound.row with
        | Ok () -> ()
        | Error _ -> .)
  and presence_bounds (var : (Type.presence, Type.presence_bound) Type.Var.t) =
    if Hash_set.strict_add seen var.id |> Hash_set.Ok_or_duplicate.is_ok
    then
      List.iter var.bounds ~f:(fun bound ->
        let result =
          match bound with
          | At_most p | At_least p ->
            (match Type.canonical_presence p with
             | PVar var -> iter.presence ~guarded:false var
             | Present | Absent -> Ok ())
          | If_present (ty1, ty2) ->
            let%bind.Result () = Type.iter_ty iter ty1 in
            Type.iter_ty iter ty2
          | If_assigned assign -> Type.iter_ty iter assign.ty
        in
        match result with
        | Ok () -> ()
        | Error _ -> .)
  in
  match
    List.iter outer ~f:(function
      | Scheme.Reached.Ty _ -> ()
      | Row var -> Option.iter (canonical_row_var var) ~f:row_bounds
      | Presence var ->
        Option.iter (canonical_presence_var var) ~f:presence_bounds)
  with
  | () -> false
  | exception Leak -> true
;;

(* What the signature's written bounds entail, with the transitive closure of
   its row bounds and the order its presence bounds give. *)
module Closure = struct
  type nonrec t =
    { rows : Type.bound list Int.Table.t
    ; above : Type.presence list Int.Table.t
    ; equalities : (Type.presence * Type.ty * Type.ty) list
    ; assigns : (Type.presence * Type.assign_constraint) list
    }

  let rec entries row =
    match Type.canonical_row row with
    | RExtend (name, presence, assigned, mode, ty, rest) ->
      let rest, tail = entries rest in
      (name, presence, assigned, mode, ty) :: rest, tail
    | (REmpty | RVar _) as tail -> [], tail
  ;;

  let rebuild entries tail =
    List.fold_right entries ~init:tail ~f:(fun (name, p, a, m, ty) rest ->
      Type.RExtend (name, p, a, m, ty, rest))
  ;;

  (* [c] of [a] with tail [b], and [d] of [b]: entries of [a] not in [c]'s are
     [b]'s, constrained by [d]. Only when the locks of the composition are those
     of one of the two, as both chains would apply to different entries
     otherwise. *)
  let compose (c : Type.bound) (d : Type.bound) : Type.bound option =
    let first, _ = entries c.row in
    let names =
      String.Set.of_list (List.map first ~f:(fun (n, _, _, _, _) -> n))
    in
    let shadowed = Set.union c.shadowed (Set.diff d.shadowed names) in
    if List.is_empty c.locks && List.is_empty first
    then Some { d with shadowed }
    else if List.is_empty d.locks
    then Some { c with row = rebuild first d.row; shadowed }
    else None
  ;;

  let max_bounds = 1000

  let create (written : Written.t list) =
    let written_rows = Int.Table.create () in
    let above = Int.Table.create () in
    let equalities = Queue.create () in
    let assigns = Queue.create () in
    let add_above (var : _ Type.Var.t) presence =
      Hashtbl.add_multi above ~key:var.id ~data:presence
    in
    List.iter written ~f:(function
      | Written.Ty _ -> ()
      | Row (var, bounds) ->
        Option.iter (canonical_row_var var) ~f:(fun var ->
          List.iter bounds ~f:(fun bound ->
            Hashtbl.add_multi written_rows ~key:var.id ~data:bound))
      | Presence (var, bounds) ->
        Option.iter (canonical_presence_var var) ~f:(fun var ->
          List.iter bounds ~f:(function
            | At_most p -> add_above var p
            | At_least p ->
              (match Type.canonical_presence p with
               | PVar lower -> add_above lower (PVar var)
               | Present | Absent -> ())
            | If_present (ty1, ty2) ->
              Queue.enqueue equalities (Type.PVar var, ty1, ty2)
            | If_assigned assign -> Queue.enqueue assigns (Type.PVar var, assign))));
    let rows = Int.Table.create () in
    Hashtbl.iteri written_rows ~f:(fun ~key:id ~data:bounds ->
      let closed = Queue.of_list bounds in
      let rec extend (bound : Type.bound) ~through =
        if Queue.length closed < max_bounds
        then (
          match Type.tail_var bound.row with
          | Some tail when not (Set.mem through tail.id) ->
            List.iter
              (Option.value (Hashtbl.find written_rows tail.id) ~default:[])
              ~f:(fun next ->
                Option.iter (compose bound next) ~f:(fun composed ->
                  Queue.enqueue closed composed;
                  extend composed ~through:(Set.add through tail.id)))
          | Some _ | None -> ())
      in
      List.iter bounds ~f:(extend ~through:(Int.Set.singleton id));
      Hashtbl.set rows ~key:id ~data:(Queue.to_list closed));
    { rows
    ; above
    ; equalities = Queue.to_list equalities
    ; assigns = Queue.to_list assigns
    }
  ;;

  (* Whether [p <= q]: if [p] is present so is [q]. *)
  let at_most t (p : Type.presence) (q : Type.presence) =
    match Type.canonical_presence p, Type.canonical_presence q with
    | Absent, _ | _, Present -> true
    | Present, _ -> false
    | PVar p, q ->
      let seen = Int.Hash_set.create () in
      let rec reaches (var : (Type.presence, _) Type.Var.t) =
        (match q with
         | PVar q -> q.id = var.id
         | Present | Absent -> false)
        || (Hash_set.strict_add seen var.id |> Hash_set.Ok_or_duplicate.is_ok
            && List.exists
                 (Option.value (Hashtbl.find t.above var.id) ~default:[])
                 ~f:(fun above ->
                   match Type.canonical_presence above with
                   | Absent -> true
                   | Present ->
                     (match q with
                      | Present -> true
                      | PVar _ | Absent -> false)
                   | PVar above -> reaches above))
      in
      reaches p
  ;;

  let rows t (var : _ Type.Var.t) =
    Option.value (Hashtbl.find t.rows var.id) ~default:[]
  ;;
end

let reason = Mode.Reason.create "the signature's bound is the implementation's"

let equate_side (a : Arrow_modes.Side.t) (b : Arrow_modes.Side.t) =
  match a, b with
  | Fixed a, Fixed b -> if Mode.Const.equal a b then Ok () else Error ()
  | Var a, Var b -> Mode.Var.equate a b reason |> Result.map_error ~f:ignore
  | Var_at a, Var_at b when Mode.Locality.equal a.locality b.locality ->
    Mode.Var.equate a.var b.var reason |> Result.map_error ~f:ignore
  | (Fixed _ | Var _ | Var_at _), _ -> Error ()
;;

let equate_locks locks locks' =
  match
    List.map2
      locks
      locks'
      ~f:
        (fun
          (lock : Mode.Lock_chain.Lock.t) (lock' : Mode.Lock_chain.Lock.t) ->
        match lock, lock' with
        | Closure a, Closure b ->
          Mode.Var.equate a b reason |> Result.map_error ~f:ignore
        | Region, Region | Exclave, Exclave -> Ok ()
        | (Closure _ | Region | Exclave), _ -> Error ())
  with
  | Ok results -> Result.all_unit results
  | Unequal_lengths -> Error ()
;;

module Check = struct
  type nonrec t =
    { t : t
    ; closure : Closure.t
    ; outer : Scheme.Reached.t list
        (* The variables of lesser rank the implementation reaches. *)
    ; universal : Int.Hash_set.t
    ; solved_rows : Type.bound list ref
    ; solved_presences : Type.presence_bound list ref
    (* Bounds entailed once their existential variables were bound: the modes
       they equated may still be different variables. *)
    }

  let existential c var = existential c.t ~universal:c.universal var

  (* The signature's variables general, and the outer ones unbound before still
     unbound: what unifying may only bind is existential. *)
  let solving c f =
    let unbound =
      List.filter c.outer ~f:(function
        | Scheme.Reached.Ty var -> Option.is_some (unbound_rank var)
        | Row var -> Option.is_some (unbound_rank var)
        | Presence var -> Option.is_some (unbound_rank var))
    in
    let still_unbound () =
      List.for_all unbound ~f:(function
        | Scheme.Reached.Ty var -> Option.is_some (unbound_rank var)
        | Row var -> Option.is_some (unbound_rank var)
        | Presence var -> Option.is_some (unbound_rank var))
    in
    let universal = c.universal in
    let result =
      Mode.Private.Undo.atomically (fun () ->
        let%bind.Result () = f () in
        match universal_ids c.t with
        | Some ids
          when Hash_set.length ids = Hash_set.length universal
               && Hash_set.for_all universal ~f:(Hash_set.mem ids)
               && still_unbound () -> Ok ()
        | Some _ | None -> Error ())
    in
    Result.is_ok result
  ;;

  let unify_ty c ty1 ty2 =
    Unify.unify_ty c.t.fresh ~ty1 ~ty2 |> Result.map_error ~f:ignore
  ;;

  let unify_presence c presence1 presence2 =
    Unify.unify_presence c.t.fresh ~presence1 ~presence2
    |> Result.map_error ~f:ignore
  ;;

  module Outcome = struct
    type t =
      | Entailed
      | Solved (** By binding existential variables. *)
      | Not_entailed
  end

  let first_of attempts : Outcome.t =
    if List.exists attempts ~f:(fun attempt -> attempt ())
    then Solved
    else Not_entailed
  ;;

  let row_bound c (var : (Type.row, Type.bound) Type.Var.t) (bound : Type.bound)
    : Outcome.t
    =
    let reflexive =
      List.is_empty bound.locks
      &&
      match Type.canonical_row bound.row with
      | RVar var' -> phys_equal var var'
      | REmpty | RExtend _ -> false
    in
    let candidates =
      List.filter (Closure.rows c.closure var) ~f:(fun written ->
        Set.is_subset written.shadowed ~of_:bound.shadowed)
    in
    let closed (written : Type.bound) =
      match Type.canonical_row written.row with
      | REmpty -> true
      | RExtend _ | RVar _ -> false
    in
    if reflexive
       || List.exists candidates ~f:(fun written ->
         closed written
         || (Set.equal written.shadowed bound.shadowed
             && Type.same_bound bound written))
    then Entailed
    else
      first_of
        (List.map candidates ~f:(fun (written : Type.bound) () ->
           solving c (fun () ->
             let%bind.Result () = equate_locks bound.locks written.locks in
             Unify.unify_row c.t.fresh ~row1:bound.row ~row2:written.row
             |> Result.map_error ~f:ignore))
         @ [ (fun () ->
               (* [{..'i}] of an existential ['i]: the least it can be is the
                  variable itself. *)
               List.is_empty bound.locks
               &&
               match Type.canonical_row bound.row with
               | RVar var' when existential c var' ->
                 solving c (fun () ->
                   Unify.unify_row c.t.fresh ~row1:bound.row ~row2:(RVar var)
                   |> Result.map_error ~f:ignore)
               | RVar _ | REmpty | RExtend _ -> false)
           ])
  ;;

  let lowers (var : (Type.presence, Type.presence_bound) Type.Var.t) =
    List.filter_map var.bounds ~f:(function
      | At_least p -> Some (Type.canonical_presence p)
      | At_most _ | If_present _ | If_assigned _ -> None)
  ;;

  let uppers (var : (Type.presence, Type.presence_bound) Type.Var.t) =
    List.filter_map var.bounds ~f:(function
      | At_most p -> Some (Type.canonical_presence p)
      | At_least _ | If_present _ | If_assigned _ -> None)
  ;;

  (* An existential presence is chosen as the least its lower bounds allow:
     [Absent] if it has none, else the one, else [upper], under which the lower
     ones must then be. *)
  let least c (var : (Type.presence, Type.presence_bound) Type.Var.t) ~upper =
    let lowers =
      List.fold (lowers var) ~init:[] ~f:(fun distinct lower ->
        if List.mem distinct lower ~equal:Type.same_presence
        then distinct
        else lower :: distinct)
    in
    solving c (fun () ->
      match lowers with
      | [] -> unify_presence c (PVar var) Absent
      | [ lower ] -> unify_presence c (PVar var) lower
      | _ :: _ :: _ ->
        (match upper with
         | Some upper -> unify_presence c (PVar var) upper
         | None -> Error ()))
  ;;

  let presence_bound
    c
    (var : (Type.presence, Type.presence_bound) Type.Var.t)
    (bound : Type.presence_bound)
    : Outcome.t
    =
    let guard = Type.PVar var in
    let entailed b : Outcome.t = if b then Entailed else Not_entailed in
    match bound with
    | At_most p ->
      (match Type.canonical_presence p with
       | PVar upper when existential c upper ->
         if least c upper ~upper:(Some guard) then Solved else Not_entailed
       | p -> entailed (Closure.at_most c.closure guard p))
    | At_least p ->
      (match Type.canonical_presence p with
       | PVar lower when existential c lower ->
         if least c lower ~upper:(Some guard) then Solved else Not_entailed
       | p -> entailed (Closure.at_most c.closure p guard))
    | If_present (ty1, ty2) ->
      if Type.same_ty ty1 ty2
      then Entailed
      else (
        let candidates =
          List.filter c.closure.equalities ~f:(fun (written, _, _) ->
            Closure.at_most c.closure guard written)
        in
        if List.exists candidates ~f:(fun (_, u1, u2) ->
             (Type.same_ty ty1 u1 && Type.same_ty ty2 u2)
             || (Type.same_ty ty1 u2 && Type.same_ty ty2 u1))
        then Entailed
        else
          first_of
            (List.concat_map candidates ~f:(fun (_, u1, u2) ->
               [ (fun () ->
                   solving c (fun () ->
                     let%bind.Result () = unify_ty c ty1 u1 in
                     unify_ty c ty2 u2))
               ; (fun () ->
                   solving c (fun () ->
                     let%bind.Result () = unify_ty c ty1 u2 in
                     unify_ty c ty2 u1))
               ])
             @ [ (fun () -> solving c (fun () -> unify_ty c ty1 ty2)) ]))
    | If_assigned assign ->
      let candidates =
        List.filter c.closure.assigns ~f:(fun (written, written_assign) ->
          String.equal assign.name written_assign.name
          && Closure.at_most c.closure guard written)
      in
      if List.exists candidates ~f:(fun (_, written) ->
           Type.same_assign_constraint assign written)
      then Entailed
      else
        first_of
          (List.map
             candidates
             ~f:(fun (_, (written : Type.assign_constraint)) () ->
               solving c (fun () ->
                 let%bind.Result () = unify_ty c assign.ty written.ty in
                 let%bind.Result () = equate_side assign.outer written.outer in
                 let%bind.Result () = equate_side assign.inner written.inner in
                 equate_locks assign.locks written.locks)))
  ;;

  (* Each bound of the signature's variables, taking the variables as they are
     now: [Solved] restarts, as binding passes bounds on. *)
  let pass c : Outcome.t =
    let rows = Int.Table.create () in
    let presences = Int.Table.create () in
    List.iter c.t.written ~f:(function
      | Written.Ty _ -> ()
      | Row (var, _) ->
        Option.iter (canonical_row_var var) ~f:(fun var ->
          Hashtbl.set rows ~key:var.id ~data:var)
      | Presence (var, _) ->
        Option.iter (canonical_presence_var var) ~f:(fun var ->
          Hashtbl.set presences ~key:var.id ~data:var));
    let check var bounds ~f : Outcome.t =
      List.fold_until
        bounds
        ~init:Outcome.Entailed
        ~finish:Fn.id
        ~f:(fun outcome bound ->
          match f var bound with
          | Outcome.Entailed -> Continue outcome
          | (Solved | Not_entailed) as outcome -> Stop outcome)
    in
    let all =
      List.map (Hashtbl.data rows) ~f:(fun var () ->
        check var var.Type.Var.bounds ~f:(fun var bound ->
          if List.mem !(c.solved_rows) bound ~equal:phys_equal
          then Entailed
          else (
            let outcome = row_bound c var bound in
            (match outcome with
             | Solved -> c.solved_rows := bound :: !(c.solved_rows)
             | Entailed | Not_entailed -> ());
            outcome)))
      @ List.map (Hashtbl.data presences) ~f:(fun var () ->
        check var var.Type.Var.bounds ~f:(fun var bound ->
          if List.mem !(c.solved_presences) bound ~equal:phys_equal
          then Entailed
          else (
            let outcome = presence_bound c var bound in
            (match outcome with
             | Solved -> c.solved_presences := bound :: !(c.solved_presences)
             | Entailed | Not_entailed -> ());
            outcome)))
    in
    List.fold_until all ~init:Outcome.Entailed ~finish:Fn.id ~f:(fun _ check ->
      match check () with
      | Outcome.Entailed -> Continue Outcome.Entailed
      | (Solved | Not_entailed) as outcome -> Stop outcome)
  ;;
end

let max_passes = 1000

let implied t ~implementation =
  match universal_ids t with
  | None -> false
  | Some universal ->
    let outer =
      List.filter (Scheme.reached_vars ~rank:0 implementation) ~f:(function
        | Scheme.Reached.Ty var ->
          Option.exists (unbound_rank var) ~f:(fun r -> r < t.rank)
        | Row var -> Option.exists (unbound_rank var) ~f:(fun r -> r < t.rank)
        | Presence var ->
          Option.exists (unbound_rank var) ~f:(fun r -> r < t.rank))
    in
    let c =
      { Check.t
      ; closure = Closure.create t.written
      ; outer
      ; universal
      ; solved_rows = ref []
      ; solved_presences = ref []
      }
    in
    let rec loop passes =
      match Check.pass c with
      | Entailed -> true
      | Not_entailed -> false
      | Solved -> passes < max_passes && loop (passes + 1)
    in
    (not (leaks ~universal ~outer)) && loop 1 && not (leaks ~universal ~outer)
;;
