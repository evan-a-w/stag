open! Import

module Taken = struct
  type t =
    | Ty of (Type.ty, Nothing.t) Type.Var.t
    | Row of (Type.row, Type.bound) Type.Var.t * Type.bound list
    | Presence of
        (Type.presence, Type.presence_bound) Type.Var.t
        * Type.presence_bound list
end

type t =
  { fresh : Fresh.t
  ; taken : Taken.t list
  ; unified_rows : Type.bound list ref
  ; unified_presences : Type.presence_bound list ref
  (* Bounds made to hold by unifying, whose types may still differ in their
     modes. *)
  }

let take fresh ~rank ty =
  { fresh
  ; taken =
      List.map (Scheme.reached_vars ~rank [ ty ]) ~f:(function
        | Ty var -> Taken.Ty var
        | Row var -> Row (var, var.bounds)
        | Presence var -> Presence (var, var.bounds))
  ; unified_rows = ref []
  ; unified_presences = ref []
  }
;;

let canonical_row var =
  match Type.canonical_row (RVar var) with
  | RVar ({ state = Unbound _ | Generic; _ } as var) -> Some var
  | RVar { state = Link _; _ } | REmpty | RExtend _ -> None
;;

let canonical_presence var =
  match Type.canonical_presence (PVar var) with
  | PVar ({ state = Unbound _ | Generic; _ } as var) -> Some var
  | PVar { state = Link _; _ } | Present | Absent -> None
;;

let distinct t =
  let seen = Int.Hash_set.create () in
  let fresh id =
    Hash_set.strict_add seen id |> Hash_set.Ok_or_duplicate.is_ok
  in
  List.for_all t.taken ~f:(function
    | Taken.Ty var ->
      (match Type.canonical_ty (TVar var) with
       | TVar ({ state = Unbound _ | Generic; _ } as var) -> fresh var.id
       | TVar { state = Link _; _ } | TCon _ | TArrow _ | TTuple _ | TCode _ ->
         false
       | TRecord _ | TVariant _ -> false)
    | Row (var, _) ->
      Option.exists (canonical_row var) ~f:(fun var -> fresh var.id)
    | Presence (var, _) ->
      Option.exists (canonical_presence var) ~f:(fun var -> fresh var.id))
;;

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

let unify_ty t ty1 ty2 =
  Unify.unify_ty t.fresh ~ty1 ~ty2 |> Result.map_error ~f:ignore
;;

let unify_row_bound t (bound : Type.bound) (taken : Type.bound) =
  if not (Set.equal bound.shadowed taken.shadowed)
  then Error ()
  else (
    let%bind.Result () = equate_locks bound.locks taken.locks in
    Unify.unify_row t.fresh ~row1:bound.row ~row2:taken.row
    |> Result.map_error ~f:ignore)
;;

let unify_presence_bound
  t
  (bound : Type.presence_bound)
  (taken : Type.presence_bound)
  =
  match bound, taken with
  | At_most p, At_most p' | At_least p, At_least p' ->
    if Type.same_presence p p' then Ok () else Error ()
  | If_present (a, b), If_present (a', b') ->
    let%bind.Result () = unify_ty t a a' in
    unify_ty t b b'
  | If_assigned assign, If_assigned assign' ->
    if not (String.equal assign.name assign'.name)
    then Error ()
    else (
      let%bind.Result () = unify_ty t assign.ty assign'.ty in
      let%bind.Result () = equate_side assign.outer assign'.outer in
      let%bind.Result () = equate_side assign.inner assign'.inner in
      equate_locks assign.locks assign'.locks)
  | (At_most _ | At_least _ | If_present _ | If_assigned _), _ -> Error ()
;;

let same_presence_bound
  (bound : Type.presence_bound)
  (taken : Type.presence_bound)
  =
  match bound, taken with
  | At_most p, At_most p' | At_least p, At_least p' -> Type.same_presence p p'
  | If_assigned a, If_assigned a' -> Type.same_assign_constraint a a'
  | If_present (a, b), If_present (a', b') ->
    Type.same_ty a a' && Type.same_ty b b'
  | (At_most _ | At_least _ | If_present _ | If_assigned _), _ -> false
;;

module Pass = struct
  type t =
    | Unmatched
    | Unified
    | Implied
  [@@deriving equal]
end

(* How bounds of one kind, of a variable of type ['var], are implied. *)
module Kind = struct
  type ('var, 'bound) t =
    { same : 'bound -> 'bound -> bool
    ; unify : 'bound -> 'bound -> (unit, unit) Result.t
    ; trivial : 'var -> 'bound -> bool
    (** As [unify], with a bound that always holds, which variables of the
        implementation only it reaches can be unified to give. *)
    ; trivialize : 'var -> 'bound -> (unit, unit) Result.t
    ; unified : 'bound list ref
    }
end

let row_kind t : (_, Type.bound) Kind.t =
  { unified = t.unified_rows
  ; same = (fun bound taken -> Type.same_bound bound taken)
  ; unify = unify_row_bound t
  ; trivial =
      (fun var bound ->
        List.is_empty bound.locks
        &&
        match Type.canonical_row bound.row with
        | RVar var' -> phys_equal var var'
        | REmpty | RExtend _ -> false)
  ; trivialize =
      (fun var bound ->
        if List.is_empty bound.locks
        then
          Unify.unify_row t.fresh ~row1:(RVar var) ~row2:bound.row
          |> Result.map_error ~f:ignore
        else Error ())
  }
;;

let presence_kind t : (_, Type.presence_bound) Kind.t =
  { unified = t.unified_presences
  ; same = same_presence_bound
  ; unify = unify_presence_bound t
  ; trivial =
      (fun _ -> function
        | If_present (a, b) -> Type.same_ty a b
        | At_most _ | At_least _ | If_assigned _ -> false)
  ; trivialize =
      (fun _ -> function
        | If_present (a, b) -> unify_ty t a b
        | At_most _ | At_least _ | If_assigned _ -> Error ())
  }
;;

(* Unifies only if the signature's variables stay distinct. *)
let attempt t f =
  Mode.Private.Undo.atomically (fun () ->
    let%bind.Result () = f () in
    if distinct t then Ok () else Error ())
  |> Result.is_ok
;;

(* [taken] are the bounds of the signature's variables that are [var] now. *)
let match_bounds t (kind : _ Kind.t) (var : (_, _) Type.Var.t) ~taken : Pass.t =
  List.fold_until
    var.bounds
    ~init:Pass.Implied
    ~finish:Fn.id
    ~f:(fun pass bound ->
      if kind.trivial var bound
         || List.mem !(kind.unified) bound ~equal:phys_equal
         || List.exists taken ~f:(fun taken ->
           phys_equal bound taken || kind.same bound taken)
      then Continue pass
      else if List.exists taken ~f:(fun taken ->
                attempt t (fun () -> kind.unify bound taken))
              || attempt t (fun () -> kind.trivialize var bound)
      then (
        kind.unified := bound :: !(kind.unified);
        Stop Pass.Unified)
      else Stop Unmatched)
;;

let pass t : Pass.t =
  let rows = Int.Table.create () in
  let presences = Int.Table.create () in
  let add table (var : _ Type.Var.t) bounds =
    Hashtbl.update table var.id ~f:(function
      | None -> var, bounds
      | Some (var, taken) -> var, bounds @ taken)
  in
  List.iter t.taken ~f:(function
    | Taken.Ty _ -> ()
    | Row (var, bounds) ->
      Option.iter (canonical_row var) ~f:(fun var -> add rows var bounds)
    | Presence (var, bounds) ->
      Option.iter (canonical_presence var) ~f:(fun var ->
        add presences var bounds));
  let results =
    List.map (Hashtbl.data rows) ~f:(fun (var, taken) ->
      match_bounds t (row_kind t) var ~taken)
    @ List.map (Hashtbl.data presences) ~f:(fun (var, taken) ->
      match_bounds t (presence_kind t) var ~taken)
  in
  if List.mem results Unmatched ~equal:Pass.equal
  then Unmatched
  else if List.mem results Unified ~equal:Pass.equal
  then Unified
  else Implied
;;

(* Each unification may pass bounds to other variables, checked again. *)
let max_passes = 100

let implied t =
  let rec loop passes =
    distinct t
    &&
    match pass t with
    | Implied -> true
    | Unmatched -> false
    | Unified -> passes < max_passes && loop (passes + 1)
  in
  loop 1
;;
