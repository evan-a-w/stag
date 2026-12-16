open! Import

module Presence_var = struct
  type t = (Type.presence, Type.presence_bound) Type.Var.t
end

module Row_var = struct
  type t = (Type.row, Type.bound) Type.Var.t
end

(* What instances need once the whole type is copied. *)
module Pending = struct
  type t =
    | Presence_bounds of Presence_var.t * Presence_var.t
    | Row_bounds of Row_var.t * Row_var.t
    | Kept of Type.kept
end

let ok_exn sexp_of_error result ~what =
  match result with
  | Ok () -> ()
  | Error error ->
    raise_s [%message "Scheme: bound failed" what (error : error)]
;;

let presence_at_most_exn fresh ~presence ~bound =
  Unify.presence_at_most fresh ~presence ~bound
  |> ok_exn [%sexp_of: Unify.Presence_error.t] ~what:"presence"
;;

let unify_if_present_exn fresh ~presence ~ty1 ~ty2 =
  Unify.unify_if_present fresh ~presence ~ty1 ~ty2
  |> ok_exn [%sexp_of: Unification_error.t] ~what:"equality"
;;

let constrain_row_exn fresh ~row ~(bound : Type.bound) =
  Unify.constrain_row
    ~locks:bound.locks
    ~loc:bound.loc
    ~viewpoint:bound.viewpoint
    fresh
    ~row
    ~bound:bound.row
    ~shadowed:bound.shadowed
  |> ok_exn [%sexp_of: Unification_error.t] ~what:"row"
;;

let constrain_if_assigned_exn fresh ~assigned assign =
  Unify.constrain_if_assigned fresh ~assigned assign
  |> ok_exn [%sexp_of: Unification_error.t] ~what:"assign"
;;

let iter_locks (iter : _ Type.Iter.t) locks =
  List.fold_result locks ~init:() ~f:(fun () -> function
    | Mode.Lock_chain.Lock.Closure closure -> iter.mode closure
    | Region | Exclave -> Ok ())
;;

let map_locks (mapper : Type.Mapper.t) locks =
  List.map locks ~f:(function
    | Mode.Lock_chain.Lock.Closure closure ->
      Mode.Lock_chain.Lock.Closure (mapper.mode closure)
    | (Region | Exclave) as lock -> lock)
;;

let iter_assign (iter : _ Type.Iter.t) (assign : Type.assign_constraint) =
  let%bind.Result () = Type.iter_ty iter assign.ty in
  let%bind.Result () = Arrow_modes.iter_side assign.outer ~f:iter.mode in
  let%bind.Result () = Arrow_modes.iter_side assign.inner ~f:iter.mode in
  iter_locks iter assign.locks
;;

let map_assign (mapper : Type.Mapper.t) (assign : Type.assign_constraint)
  : Type.assign_constraint
  =
  { assign with
    ty = Type.map_ty mapper assign.ty
  ; outer = Arrow_modes.map_side assign.outer ~f:mapper.mode
  ; inner = Arrow_modes.map_side assign.inner ~f:mapper.mode
  ; locks = map_locks mapper assign.locks
  }
;;

let iter_bound (iter : _ Type.Iter.t) (bound : Type.bound) =
  let%bind.Result () = Type.iter_row iter bound.row in
  iter_locks iter bound.locks
;;

let map_bound (mapper : Type.Mapper.t) (bound : Type.bound) =
  { bound with
    row = Type.map_row mapper bound.row
  ; locks = map_locks mapper bound.locks
  }
;;

let enqueue_kept ~pending ~seen_kept kept =
  if Hash_set.strict_add seen_kept (Type.kept_id kept)
     |> Hash_set.Ok_or_duplicate.is_ok
  then Queue.enqueue pending (Pending.Kept kept)
;;

let instantiator
  ?at
  ?(row_overrides = Int.Map.empty)
  ?recorded_rows
  fresh
  ~rank
  ~(pending : Pending.t Queue.t)
  ~seen_kept
  : Type.Mapper.t
  =
  let tys = Int.Table.create () in
  let rows = Int.Table.create () in
  let modes = Mode.Var.Instance.create (Fresh.modes fresh) ~rank in
  let presences = Int.Table.create () in
  let inst table (var : _ Type.Var.t) ~create ~wrap ~bounds =
    match var.state with
    | Unbound _ | Link _ -> wrap var
    | Generic ->
      (match Hashtbl.find table var.id with
       | Some instance -> instance
       | None ->
         let (var' : _ Type.Var.t) = create () in
         if var.in_record then Type.Var.mark_in_record var';
         Type.Var.set_watchers
           var'
           (Watcher.instantiate ?at var.watchers @ var'.watchers);
         let instance = wrap var' in
         Hashtbl.set table ~key:var.id ~data:instance;
         bounds var var';
         List.iter var.kept ~f:(enqueue_kept ~pending ~seen_kept);
         instance)
  in
  { ty =
      (fun var ->
        inst
          tys
          var
          ~create:(fun () -> Unify.join_var fresh ~rank)
          ~wrap:(fun var -> Type.TVar var)
          ~bounds:(fun _ _ -> ()))
  ; row =
      (fun var ->
        match var.state with
        | Generic ->
          (match Map.find row_overrides var.id with
           | Some concrete_row -> concrete_row
           | None ->
             inst
               rows
               var
               ~create:(fun () -> Fresh.var fresh ~rank)
               ~wrap:(fun var -> Type.RVar var)
               ~bounds:(fun var var' ->
                 (match recorded_rows with
                  | Some q ->
                    let rimps = Type.Var.row_implicits var in
                    if not (List.is_empty rimps)
                    then Queue.enqueue q (var.id, rimps, var')
                  | None -> ());
                 Queue.enqueue pending (Row_bounds (var, var'))))
        | Unbound _ | Link _ -> Type.RVar var)
  ; presence =
      (fun var ->
        inst
          presences
          var
          ~create:(fun () -> Fresh.var fresh ~rank)
          ~wrap:(fun var -> Type.PVar var)
          ~bounds:(fun var var' ->
            Queue.enqueue pending (Presence_bounds (var, var'))))
  ; keeps =
      (fun var ->
        match var.state with
        | Generic -> false
        | Unbound _ | Link _ -> true)
  ; mode = Mode.Var.Instance.instantiate modes
  ; id = (fun () -> Fresh.id fresh)
  }
;;

(* Bounds are added as constraints, so that a variable that is not generalized
   gets the reverse presence bound, or the row bound's entries, and propagates
   what is known. Generalization keeps the bounds that held through the
   generalized variables, so this succeeds. *)
let rec add_instance_bounds fresh (mapper : Type.Mapper.t) pending =
  match Queue.dequeue pending with
  | None -> ()
  | Some (Pending.Presence_bounds (var, instance)) ->
    let instantiate presence =
      match Type.canonical_presence presence with
      | PVar var -> mapper.presence var
      | (Present | Absent) as presence -> presence
    in
    List.iter var.bounds ~f:(function
      | At_most bound ->
        presence_at_most_exn
          fresh
          ~presence:(PVar instance)
          ~bound:(instantiate bound)
      | At_least lower ->
        presence_at_most_exn
          fresh
          ~presence:(instantiate lower)
          ~bound:(PVar instance)
      | If_present (ty1, ty2) ->
        unify_if_present_exn
          fresh
          ~presence:(PVar instance)
          ~ty1:(Type.map_ty mapper ty1)
          ~ty2:(Type.map_ty mapper ty2)
      | If_assigned assign ->
        let viewpoint = (Fresh.cons fresh).current_viewpoint () in
        constrain_if_assigned_exn
          fresh
          ~assigned:(PVar instance)
          { (map_assign mapper assign) with viewpoint });
    add_instance_bounds fresh mapper pending
  | Some (Row_bounds (var, instance)) ->
    let viewpoint = (Fresh.cons fresh).current_viewpoint () in
    List.iter (List.rev var.bounds) ~f:(fun bound ->
      constrain_row_exn
        fresh
        ~row:(RVar instance)
        ~bound:{ (map_bound mapper bound) with viewpoint });
    add_instance_bounds fresh mapper pending
  | Some (Kept (Row_bound { lower; bound; _ })) ->
    let viewpoint = (Fresh.cons fresh).current_viewpoint () in
    constrain_row_exn
      fresh
      ~row:(RVar lower)
      ~bound:{ (map_bound mapper bound) with viewpoint };
    add_instance_bounds fresh mapper pending
  | Some (Kept (If_present_kept { presence; ty1; ty2; _ })) ->
    unify_if_present_exn
      fresh
      ~presence:(PVar presence)
      ~ty1:(Type.map_ty mapper ty1)
      ~ty2:(Type.map_ty mapper ty2);
    add_instance_bounds fresh mapper pending
  | Some (Kept (If_assigned_kept { presence; assign; _ })) ->
    let viewpoint = (Fresh.cons fresh).current_viewpoint () in
    constrain_if_assigned_exn
      fresh
      ~assigned:(PVar presence)
      { (map_assign mapper assign) with viewpoint };
    add_instance_bounds fresh mapper pending
;;

let instantiate ?at fresh ~rank =
  let pending = Queue.create () in
  let mapper =
    instantiator ?at fresh ~rank ~pending ~seen_kept:(Int.Hash_set.create ())
  in
  fun ty ->
    let ty = Type.map_ty mapper ty in
    add_instance_bounds fresh mapper pending;
    ty
;;

let instantiate_with_rows ?at ?(row_overrides = Int.Map.empty) fresh ~rank ty =
  let pending = Queue.create () in
  let recorded_rows = Queue.create () in
  let mapper =
    instantiator
      ?at
      ~row_overrides
      ~recorded_rows
      fresh
      ~rank
      ~pending
      ~seen_kept:(Int.Hash_set.create ())
  in
  let ty = Type.map_ty mapper ty in
  add_instance_bounds fresh mapper pending;
  ty, Queue.to_list recorded_rows
;;

let row_implicit_vars ty =
  let seen = Int.Hash_set.create () in
  let acc = Queue.create () in
  let rec iter : Nothing.t Type.Iter.t =
    { ty = (fun ~guarded:_ _ -> Ok ())
    ; row =
        (fun ~guarded:_ var ->
          match var.state with
          | Generic ->
            if Hash_set.strict_add seen var.id |> Hash_set.Ok_or_duplicate.is_ok
            then (
              let rimps = Type.Var.row_implicits var in
              if not (List.is_empty rimps) then Queue.enqueue acc (var.id, rimps);
              List.fold_result
                var.bounds
                ~init:()
                ~f:(fun () (bound : Type.bound) -> iter_bound iter bound))
            else Ok ()
          | Unbound _ | Link _ -> Ok ())
    ; presence = (fun ~guarded:_ _ -> Ok ())
    ; mode = (fun _ -> Ok ())
    }
  in
  (match Type.iter_ty iter ty with
   | Ok () -> ()
   | Error _ -> .);
  Queue.to_list acc
;;

let instantiate_args ?at fresh ~rank args =
  let pending = Queue.create () in
  let mapper =
    instantiator ?at fresh ~rank ~pending ~seen_kept:(Int.Hash_set.create ())
  in
  let args =
    List.map args ~f:(function
      | Type.ATy ty -> Type.ATy (Type.map_ty mapper ty)
      | ARow row -> ARow (Type.map_row mapper row)
      | AMode mode -> AMode (Mode_arg.map mode ~f:mapper.mode))
  in
  add_instance_bounds fresh mapper pending;
  args
;;

module Visitor = struct
  type t =
    { ty : (Type.ty, Nothing.t) Type.Var.t -> unit
    ; row : (Type.row, Type.bound) Type.Var.t -> unit
    ; presence : Presence_var.t -> unit
    ; mode : Mode.Var.t -> unit
    }
end

(* Visits, once each, the variables [generalize] generalizes: those unbound of
   [tys] with rank greater than [rank], with those reached through their bounds,
   and the mode variables of rank greater than [rank]. *)
let iter_generalizable ~rank tys (visitor : Visitor.t) =
  let seen = Int.Hash_set.create () in
  let first (var : _ Type.Var.t) =
    match var.state with
    | Unbound rank' when rank' > rank ->
      Hash_set.strict_add seen var.id |> Hash_set.Ok_or_duplicate.is_ok
    | Unbound _ | Generic | Link _ -> false
  in
  let rec iter : Nothing.t Type.Iter.t =
    { ty =
        (fun ~guarded:_ var ->
          if first var then visitor.ty var;
          Ok ())
    ; row =
        (fun ~guarded:_ var ->
          if first var
          then (
            visitor.row var;
            List.fold_result
              var.bounds
              ~init:()
              ~f:(fun () (bound : Type.bound) -> iter_bound iter bound))
          else Ok ())
    ; presence =
        (fun ~guarded var ->
          if first var
          then (
            visitor.presence var;
            List.fold_result var.bounds ~init:() ~f:(fun () bound ->
              match bound with
              | At_most _ | At_least _ ->
                (match Type.presence_bound_var bound with
                 | Some other -> iter.presence ~guarded other
                 | None -> Ok ())
              | If_present (ty1, ty2) ->
                let%bind.Result () = Type.iter_ty iter ty1 in
                Type.iter_ty iter ty2
              | If_assigned assign -> iter_assign iter assign))
          else Ok ())
    ; mode =
        (fun var ->
          (match Mode.Var.rank var with
           | Some rank' when rank' > rank -> visitor.mode var
           | Some _ | None -> ());
          Ok ())
    }
  in
  match
    List.fold_result tys ~init:() ~f:(fun () ty -> Type.iter_ty iter ty)
  with
  | Ok () -> ()
  | Error _ -> .
;;

module Reached = struct
  type t =
    | Ty of (Type.ty, Nothing.t) Type.Var.t
    | Row of (Type.row, Type.bound) Type.Var.t
    | Presence of Presence_var.t
end

let collect_vars ~above tys =
  let vars = Queue.create () in
  iter_generalizable
    ~rank:above
    tys
    { ty = (fun var -> Queue.enqueue vars (Reached.Ty var))
    ; row = (fun var -> Queue.enqueue vars (Reached.Row var))
    ; presence = (fun var -> Queue.enqueue vars (Reached.Presence var))
    ; mode = ignore
    };
  Queue.to_list vars
;;

let reached_vars ~rank tys = collect_vars ~above:(rank - 1) tys
let free_vars tys = collect_vars ~above:Int.min_value tys

let fix_joins_into fresh ~rank tys errors =
  iter_generalizable
    ~rank
    tys
    { ty =
        (fun var ->
          Result.iter_error (Unify.fix_join fresh var) ~f:(Queue.enqueue errors))
    ; row = ignore
    ; presence = ignore
    ; mode = ignore
    }
;;

(* The joins first: what a variable is made equal to decides its layout, which
   generalizing it alone would decide has pointers. *)
let generalize_watchers fresh ~rank tys =
  let errors = Queue.create () in
  fix_joins_into fresh ~rank tys errors;
  iter_generalizable
    ~rank
    tys
    { ty =
        (fun var -> Queue.enqueue_all errors (Watcher.generalize var.watchers))
    ; row =
        (fun var -> Queue.enqueue_all errors (Watcher.generalize var.watchers))
    ; presence =
        (fun var -> Queue.enqueue_all errors (Watcher.generalize var.watchers))
    ; mode = ignore
    };
  Queue.to_list errors
;;

let fix_joins fresh tys =
  let errors = Queue.create () in
  fix_joins_into fresh ~rank:Int.min_value tys errors;
  Queue.to_list errors
;;

let uppers (var : Presence_var.t) =
  List.filter_map var.bounds ~f:(function
    | At_most _ as bound -> Type.presence_bound_var bound
    | At_least _ | If_present _ | If_assigned _ -> None)
;;

let lowers (var : Presence_var.t) =
  List.filter_map var.bounds ~f:(function
    | At_least _ as bound -> Type.presence_bound_var bound
    | At_most _ | If_present _ | If_assigned _ -> None)
;;

let has_equalities (var : Presence_var.t) =
  List.exists var.bounds ~f:(function
    | If_present _ | If_assigned _ -> true
    | At_most _ | At_least _ -> false)
;;

let outside (var : Presence_var.t) =
  match var.state with
  | Generic -> false
  | Unbound _ | Link _ -> true
;;

(* Bounds are not transitively closed, so a bound [l <= u] between variables
   that are not generalized may only hold through generalized ones, which leave
   the bounds of the others, as instances get their own. Returns the generalized
   variables that may become [Present] through a variable that is not
   generalized, and then have equalities, which only an instance can impose on
   the others. *)
let close_presence_bounds fresh (generalized : Presence_var.t list) =
  let ids =
    Int.Hash_set.of_list (List.map generalized ~f:(fun var -> var.id))
  in
  let is_generalized (var : Presence_var.t) = Hash_set.mem ids var.id in
  let above (var : Presence_var.t) =
    let visited = Int.Hash_set.create () in
    let equalities = ref (has_equalities var) in
    let rec go acc var =
      List.fold (uppers var) ~init:acc ~f:(fun acc upper ->
        if outside upper
        then upper :: acc
        else if is_generalized upper && not (Hash_set.mem visited upper.id)
        then (
          Hash_set.add visited upper.id;
          if has_equalities upper then equalities := true;
          go acc upper)
        else acc)
    in
    Hash_set.add visited var.id;
    let above = go [] var in
    above, !equalities
  in
  let implied, with_equalities =
    List.filter_map generalized ~f:(fun var ->
      match List.filter (lowers var) ~f:outside with
      | [] -> None
      | lowers ->
        let above, equalities = above var in
        Some (List.cartesian_product lowers above, Option.some_if equalities var))
    |> List.unzip
  in
  List.iter generalized ~f:(fun var ->
    List.iter
      (uppers var @ lowers var)
      ~f:(fun (other : Presence_var.t) ->
        if outside other
        then
          Type.Var.set_bounds
            other
            (List.filter other.bounds ~f:(fun bound ->
               match Type.presence_bound_var bound with
               | Some var -> not (is_generalized var)
               | None -> true))));
  List.iter (List.concat implied) ~f:(fun (lower, upper) ->
    presence_at_most_exn fresh ~presence:(PVar lower) ~bound:(PVar upper));
  List.filter_opt with_equalities
;;

(* The bounds in [bounds] with generalized variables are kept, their other
   variables being lowered as they are not generalized with them. An earlier
   generalization kept the bounds of a variable that may be used by its
   generalized variables, and one that may not be used stays so, as only
   constraints on variables that are used reach others. So the generalized
   variables are those of this generalization. *)
let keep_with_generalized fresh ~rank ~args ~kept bounds =
  let iter bound iter =
    List.fold_result (args bound) ~init:() ~f:(fun () -> function
      | Type.ATy ty -> Type.iter_ty iter ty
      | ARow row -> Type.iter_row iter row
      | AMode mode -> Mode_arg.iter_result mode ~f:iter.mode)
  in
  let has_generalized ~guarded:_ (var : _ Type.Var.t) =
    match var.state with
    | Generic -> Error ()
    | Unbound _ | Link _ -> Ok ()
  in
  let lowerer ~guarded:_ var : (unit, Nothing.t) Result.t =
    Type.Var.lower_rank var ~rank;
    Ok ()
  in
  List.partition_map bounds ~f:(fun bound ->
    match
      iter
        bound
        { Type.Iter.ty = has_generalized
        ; row = has_generalized
        ; presence = has_generalized
        ; mode = (fun _ -> Ok ())
        }
    with
    | Ok () -> Second bound
    | Error () ->
      (match
         iter
           bound
           { ty = lowerer
           ; row = lowerer
           ; presence = lowerer
           ; mode = (fun _ -> Ok ())
           }
       with
       | Ok () -> ()
       | Error _ -> .);
      First (kept bound ~id:(Fresh.id fresh)))
;;

let iter_kept (kept : Type.kept) iter =
  match kept with
  | Row_bound { bound; _ } -> iter_bound iter bound
  | If_present_kept { ty1; ty2; _ } ->
    let%bind.Result () = Type.iter_ty iter ty1 in
    Type.iter_ty iter ty2
  | If_assigned_kept { assign; _ } -> iter_assign iter assign
;;

(* Each generalized variable of a kept bound keeps it, so that an instance of
   any of them adds it. This is done once the scheme is simplified, which may
   replace generalized variables. *)
let attach_kept ~is_generalized kept =
  List.iter kept ~f:(fun kept ->
    let attach ~guarded:_ (var : _ Type.Var.t) : (unit, Nothing.t) Result.t =
      (match var.state with
       | Generic ->
         if not (is_generalized var.id)
         then
           raise_s
             [%message "Scheme: bound with an earlier generalized variable"];
         (match var.kept with
          | last :: _ when phys_equal last kept -> ()
          | _ -> Type.Var.set_kept var (kept :: var.kept))
       | Unbound _ | Link _ -> ());
      Ok ()
    in
    match
      iter_kept
        kept
        { ty = attach
        ; row = attach
        ; presence = attach
        ; mode = (fun _ -> Ok ())
        }
    with
    | Ok () -> ()
    | Error _ -> .)
;;

let lock_mode_args locks =
  List.filter_map locks ~f:(function
    | Mode.Lock_chain.Lock.Closure closure -> Some (Type.AMode (Var closure))
    | Region | Exclave -> None)
;;

let side_mode_args side =
  Option.to_list
    (Option.map (Arrow_modes.Side.var side) ~f:(fun var -> Type.AMode (Var var)))
;;

let lower_locks_modes ~rank locks =
  List.iter locks ~f:(function
    | Mode.Lock_chain.Lock.Closure closure -> Mode.Var.lower_rank ~rank closure
    | Region | Exclave -> ())
;;

let lower_assign_modes ~rank (assign : Type.assign_constraint) =
  Option.iter (Arrow_modes.Side.var assign.outer) ~f:(Mode.Var.lower_rank ~rank);
  Option.iter (Arrow_modes.Side.var assign.inner) ~f:(Mode.Var.lower_rank ~rank);
  lower_locks_modes ~rank assign.locks
;;

let keep_row_bounds fresh (var : Row_var.t) ~rank =
  let kept, bounds =
    keep_with_generalized
      fresh
      ~rank
      var.bounds
      ~args:(fun (bound : Type.bound) ->
        Type.ARow bound.row :: lock_mode_args bound.locks)
      ~kept:(fun bound ~id -> Type.Row_bound { id; lower = var; bound })
  in
  List.iter bounds ~f:(fun (bound : Type.bound) ->
    lower_locks_modes ~rank bound.locks);
  Type.Var.set_bounds var bounds;
  if not (List.is_empty kept) then Type.Var.lower_rank ~rank var;
  kept
;;

let keep_equalities fresh (var : Presence_var.t) ~rank =
  let kept, bounds =
    keep_with_generalized
      fresh
      ~rank
      var.bounds
      ~args:(function
        | Type.If_present (ty1, ty2) -> [ Type.ATy ty1; ATy ty2 ]
        | If_assigned assign ->
          Type.ATy assign.ty
          :: (side_mode_args assign.outer
              @ side_mode_args assign.inner
              @ lock_mode_args assign.locks)
        | At_most _ | At_least _ -> [])
      ~kept:(fun bound ~id ->
        match bound with
        | If_present (ty1, ty2) ->
          Type.If_present_kept { id; presence = var; ty1; ty2 }
        | If_assigned assign ->
          Type.If_assigned_kept { id; presence = var; assign }
        | At_most _ | At_least _ -> assert false)
  in
  List.iter bounds ~f:(function
    | Type.If_assigned assign -> lower_assign_modes ~rank assign
    | If_present _ | At_most _ | At_least _ -> ());
  Type.Var.set_bounds var bounds;
  if not (List.is_empty kept) then Type.Var.lower_rank ~rank var;
  kept
;;

(* Whether a variable may be reached once the variables of rank greater than
   [rank] that are not generalized are out of scope: reaching them from outside
   goes through bounds, as variables in a type have at most its rank. Answers
   are remembered: a variable a search reaches outside from may be used, and all
   those a failed search visits can't be. *)
let may_be_used ~rank =
  let known = Int.Table.create () in
  let visited = Int.Hash_set.create () in
  fun bounded ->
    let rec go (bounded : Type.bounded) =
      let visit (var : _ Type.Var.t) ~next =
        match var.state with
        | Unbound rank' when rank' <= rank -> true
        | Unbound _ ->
          (match Hashtbl.find known var.id with
           | Some used -> used
           | None ->
             Hash_set.strict_add visited var.id
             |> Hash_set.Ok_or_duplicate.is_ok
             && (List.exists var.in_bounds_of ~f:go || next ())
             &&
             (Hashtbl.set known ~key:var.id ~data:true;
              true))
        | Generic | Link _ -> false
      in
      match bounded with
      | Row_var var -> visit var ~next:(fun () -> false)
      | Presence_var var ->
        visit var ~next:(fun () ->
          List.exists
            (uppers var @ lowers var)
            ~f:(fun var -> go (Presence_var var)))
    in
    Hash_set.clear visited;
    let used = go bounded in
    if not used
    then
      Hash_set.iter visited ~f:(fun id -> Hashtbl.set known ~key:id ~data:false);
    used
;;

(* Whether the witness of a kept bound [l <= {..g}] can be left out: if [g] has
   no bounds and nothing else in the witness has it, an instance of [g] can be
   [l]. *)
let trivial_witnesses ~kept ~(with_equalities : Presence_var.t list) =
  let occurrences = Int.Table.create () in
  let rec counter : Nothing.t Type.Iter.t =
    let count (var : _ Type.Var.t) ~bounds =
      match
        Hashtbl.incr occurrences var.id;
        var.state
      with
      | Generic when Hashtbl.find_exn occurrences var.id = 1 -> bounds var
      | Generic | Unbound _ | Link _ -> Ok ()
    in
    { ty = (fun ~guarded:_ var -> count var ~bounds:(fun _ -> Ok ()))
    ; row =
        (fun ~guarded:_ var ->
          count var ~bounds:(fun (var : Row_var.t) ->
            List.fold_result var.bounds ~init:() ~f:(fun () bound ->
              Type.iter_row counter bound.row)))
    ; presence = (fun ~guarded:_ var -> count var ~bounds:presence_bounds)
    ; mode = (fun _ -> Ok ())
    }
  and presence_bounds (var : Presence_var.t) =
    List.fold_result var.bounds ~init:() ~f:(fun () -> function
      | (At_most _ | At_least _) as bound ->
        (match Type.presence_bound_var bound with
         | Some other -> counter.presence ~guarded:false other
         | None -> Ok ())
      | If_present (ty1, ty2) ->
        let%bind.Result () = Type.iter_ty counter ty1 in
        Type.iter_ty counter ty2
      | If_assigned assign -> Type.iter_ty counter assign.ty)
  in
  (match
     List.fold_result kept ~init:() ~f:(fun () -> function
       | Type.Row_bound { bound; _ } -> Type.iter_row counter bound.row
       | If_present_kept { ty1; ty2; _ } ->
         let%bind.Result () = Type.iter_ty counter ty1 in
         Type.iter_ty counter ty2
       | If_assigned_kept { assign; _ } -> Type.iter_ty counter assign.ty)
     |> Result.bind ~f:(fun () ->
       List.fold_result with_equalities ~init:() ~f:(fun () var ->
         counter.presence ~guarded:false var))
   with
   | Ok () -> ()
   | Error _ -> .);
  fun (bound : Type.bound) ->
    match Type.canonical_row bound.row with
    | RVar ({ state = Generic; bounds = []; _ } as var) ->
      [%equal: int option] (Hashtbl.find occurrences var.id) (Some 1)
    | RVar _ | REmpty | RExtend _ -> false
;;

(* A row within a bound without entries has only entries the bound shadows, so
   is within every bound shadowing them too. *)
(* Whether the outer bounds already imply an instance of [kept]: an assignment
   of its generalized variables makes each kept bound one of the outer bounds,
   and the bounds of the variables assigned hold, so the variables of the
   instance, used nowhere else, can be chosen as such. Only bounds that are the
   same once assigned are recognized. *)
let side_witness
  : Arrow_modes.Side.t -> [ `Var of Mode.Var.t | `Const of Mode.Const.t ] option
  = function
  | Var var -> Some (`Var var)
  | Fixed const -> Some (`Const const)
  | Var_at _ -> None
;;

let same_mode_witness a b =
  match a, b with
  | `Var a, `Var b -> Mode.Var.id a = Mode.Var.id b
  | `Const a, `Const b -> Mode.Const.equal a b
  | (`Var _ | `Const _), _ -> false
;;

let outside_witnessed ~kept =
  let tys = Int.Table.create () in
  let rows = Int.Table.create () in
  let presences = Int.Table.create () in
  let modes = Int.Table.create () in
  let assign table (var : _ Type.Var.t) witness ~same =
    match Hashtbl.find table var.id with
    | Some (_, assigned) -> same assigned witness
    | None ->
      Hashtbl.set table ~key:var.id ~data:(var, witness);
      true
  in
  let assign_mode var witness =
    match Hashtbl.find modes (Mode.Var.id var) with
    | Some (_, assigned) -> same_mode_witness assigned witness
    | None ->
      Hashtbl.set modes ~key:(Mode.Var.id var) ~data:(var, witness);
      true
  in
  let generic_free ty =
    match
      Type.iter_ty
        (let check ~guarded:_ (var : _ Type.Var.t) =
           match var.state with
           | Generic -> Error ()
           | Unbound _ | Link _ -> Ok ()
         in
         { ty = check; row = check; presence = check; mode = (fun _ -> Ok ()) })
        ty
    with
    | Ok () -> true
    | Error () -> false
  in
  let match_ty ty ty' =
    match Type.canonical_ty ty with
    | TVar ({ state = Generic; _ } as var) ->
      assign tys var ty' ~same:Type.same_ty
    | ty -> generic_free ty && Type.same_ty ty ty'
  in
  let match_presence presence presence' =
    match Type.canonical_presence presence with
    | PVar ({ state = Generic; _ } as var) ->
      assign presences var presence' ~same:Type.same_presence
    | presence -> Type.same_presence presence presence'
  in
  let match_side side side' =
    match side, side' with
    | Arrow_modes.Side.Var var, side' when Mode.Var.is_generic var ->
      (match side_witness side' with
       | Some witness -> assign_mode var witness
       | None -> Arrow_modes.same_side side side')
    | _ -> Arrow_modes.same_side side side'
  in
  let match_mode mode mode' =
    match mode, mode' with
    | Some (m : Entry_modes.t), Some (m' : Entry_modes.t) ->
      match_side m.read m'.read && match_side m.write m'.write
    | None, None -> true
    | Some _, None | None, Some _ -> false
  in
  let rec match_row row row' =
    match Type.canonical_row row, Type.canonical_row row' with
    | ( RExtend (label, presence, assigned, mode, ty, rest)
      , RExtend (label', presence', assigned', mode', ty', rest') ) ->
      String.equal label label'
      && match_presence presence presence'
      && match_presence assigned assigned'
      && match_mode mode mode'
      && match_ty ty ty'
      && match_row rest rest'
    | RVar ({ state = Generic; bounds = []; _ } as var), row' ->
      assign rows var row' ~same:Type.same_row
    | RExtend _, _ -> false
    | ((RVar _ | REmpty) as row), row' -> Type.same_row row row'
  in
  let instance_ty ty =
    match Type.canonical_ty ty with
    | TVar ({ state = Generic; _ } as var) ->
      Option.map (Hashtbl.find tys var.id) ~f:snd
    | ty -> Option.some_if (generic_free ty) ty
  in
  let instance_presence presence =
    match Type.canonical_presence presence with
    | PVar ({ state = Generic; _ } as var) ->
      Option.map (Hashtbl.find presences var.id) ~f:snd
    | presence -> Some presence
  in
  let has_bound presence ~f =
    match Type.canonical_presence presence with
    | PVar var -> List.exists var.bounds ~f
    | Present | Absent -> false
  in
  let holds lower upper =
    match Type.canonical_presence lower, Type.canonical_presence upper with
    | Absent, _ | _, Present -> true
    | lower, upper ->
      Type.same_presence lower upper
      || has_bound lower ~f:(function
        | At_most other -> Type.same_presence other upper
        | At_least _ | If_present _ | If_assigned _ -> false)
      || has_bound upper ~f:(function
        | At_least other -> Type.same_presence other lower
        | At_most _ | If_present _ | If_assigned _ -> false)
  in
  let has_equality presence ty1 ty2 =
    Type.same_ty ty1 ty2
    || has_bound presence ~f:(function
      | If_present (ty1', ty2') ->
        (Type.same_ty ty1 ty1' && Type.same_ty ty2 ty2')
        || (Type.same_ty ty1 ty2' && Type.same_ty ty2 ty1')
      | If_assigned _ | At_most _ | At_least _ -> false)
  in
  let row_bounds_match =
    List.for_all kept ~f:(function
      | Type.Row_bound { lower; bound; _ } ->
        List.exists lower.bounds ~f:(fun (bound' : Type.bound) ->
          Set.equal bound.shadowed bound'.shadowed
          && List.equal Mode.Lock_chain.Lock.equal bound.locks bound'.locks
          &&
          let snapshot table = Hashtbl.copy table in
          let tys' = snapshot tys
          and rows' = snapshot rows
          and presences' = snapshot presences
          and modes' = snapshot modes in
          match_row bound.row bound'.row
          ||
          let restore table saved =
            Hashtbl.clear table;
            Hashtbl.iteri saved ~f:(fun ~key ~data ->
              Hashtbl.set table ~key ~data)
          in
          restore tys tys';
          restore rows rows';
          restore presences presences';
          restore modes modes';
          false)
      | If_present_kept _ -> true
      | If_assigned_kept _ -> false)
  in
  row_bounds_match
  && Mode.Var.witnessed (Hashtbl.data modes)
  && List.for_all kept ~f:(function
    | Type.Row_bound _ -> true
    | If_present_kept { presence; ty1; ty2; _ } ->
      (match instance_ty ty1, instance_ty ty2 with
       | Some ty1, Some ty2 -> has_equality (PVar presence) ty1 ty2
       | None, _ | _, None -> false)
    | If_assigned_kept _ -> false)
  && Hashtbl.for_all presences ~f:(fun ((var : Presence_var.t), witness) ->
    List.for_all var.bounds ~f:(function
      | At_most upper ->
        Option.value_map
          (instance_presence upper)
          ~default:false
          ~f:(fun upper -> holds witness upper)
      | At_least lower ->
        Option.value_map
          (instance_presence lower)
          ~default:false
          ~f:(fun lower -> holds lower witness)
      | If_present (ty1, ty2) ->
        (match instance_ty ty1, instance_ty ty2 with
         | Some ty1, Some ty2 -> has_equality witness ty1 ty2
         | None, _ | _, None -> false)
      | If_assigned _ -> false))
;;

let drop_subsumed_row_bounds (var : Row_var.t) =
  let rec empty row =
    match Type.canonical_row row with
    | REmpty -> true
    | RExtend (_, presence, _, _, _, rest) ->
      (match Type.canonical_presence presence with
       | Absent -> empty rest
       | Present | PVar _ -> false)
    | RVar _ -> false
  in
  match
    List.find var.bounds ~f:(fun (bound : Type.bound) -> empty bound.row)
  with
  | Some empty ->
    Type.Var.set_bounds
      var
      (List.filter var.bounds ~f:(fun bound ->
         phys_equal bound empty
         || not (Set.is_subset empty.shadowed ~of_:bound.shadowed)))
  | None -> ()
;;

(* Calls [f] on the variables in [tys], [kept], and the bounds of [rows] and
   [presences] that [except_row] and [except_presence] don't accept, for each
   occurrence that is not reached again through a [Link], record or variant, and
   [link] on each occurrence of a [Link]. *)
let iter_used_vars
  ?(link = fun (_ : Type.Id.t) -> ())
  ?(mode = fun (_ : Mode.Var.t) -> ())
  ?(except_row = fun (_ : Type.bound) -> false)
  ?(except_presence = fun (_ : Type.presence_bound) -> false)
  ~tys
  ~(presences : Presence_var.t list)
  ~(rows : Row_var.t list)
  ~kept
  ~f
  ()
  =
  let nodes = Int.Hash_set.create () in
  let links = Int.Hash_set.create () in
  let iter_side (side : Arrow_modes.Side.t) =
    Option.iter (Arrow_modes.Side.var side) ~f:mode
  in
  let iter_locks locks =
    List.iter locks ~f:(function
      | Mode.Lock_chain.Lock.Closure var -> mode var
      | Region | Exclave -> ())
  in
  let rec iter_ty ~bound_ty ~bound_row ~bound_mode (ty : Type.ty) =
    match ty with
    | TVar { state = Link target; id; _ } ->
      link id;
      if Hash_set.strict_add links id |> Hash_set.Ok_or_duplicate.is_ok
      then iter_ty ~bound_ty ~bound_row ~bound_mode target
    | TVar var -> if not (Set.mem bound_ty var.id) then f var.id
    | TCon (_, args) ->
      List.iter args ~f:(function
        | ATy ty -> iter_ty ~bound_ty ~bound_row ~bound_mode ty
        | ARow row -> iter_row ~bound_ty ~bound_row ~bound_mode row
        | AMode m ->
          (match
             Mode_arg.iter_result m ~f:(fun v ->
               if not (Set.mem bound_mode (Mode.Var.id v)) then mode v;
               Ok ())
           with
           | Ok () -> ()
           | Error (_ : Nothing.t) -> .))
    | TArrow (ty1, ty2, modes) ->
      iter_ty ~bound_ty ~bound_row ~bound_mode ty1;
      iter_ty ~bound_ty ~bound_row ~bound_mode ty2;
      (match
         Arrow_modes.iter_result modes ~f:(fun v ->
           if not (Set.mem bound_mode (Mode.Var.id v)) then mode v;
           Ok ())
       with
       | Ok () -> ()
       | Error (_ : Nothing.t) -> .)
    | TTuple tys -> List.iter tys ~f:(iter_ty ~bound_ty ~bound_row ~bound_mode)
    | TCoroutine { arg; yield; ret; frame; modes } ->
      List.iter
        [ arg; yield; ret; frame ]
        ~f:(iter_ty ~bound_ty ~bound_row ~bound_mode);
      (match
         Coroutine_modes.iter_result modes ~f:(fun v ->
           if not (Set.mem bound_mode (Mode.Var.id v)) then mode v;
           Ok ())
       with
       | Ok () -> ()
       | Error (_ : Nothing.t) -> .)
    | TFrame { id = _; args } ->
      List.iter args ~f:(iter_ty ~bound_ty ~bound_row ~bound_mode)
    | TCode { inner; context; mode = m } ->
      iter_ty ~bound_ty ~bound_row ~bound_mode inner;
      iter_row ~bound_ty ~bound_row ~bound_mode context;
      (match Arrow_modes.Side.var m with
       | Some v when Set.mem bound_mode (Mode.Var.id v) -> ()
       | _ -> iter_side m)
    | TRecord { id; row } | TVariant { id; row } ->
      if Hash_set.strict_add nodes id |> Hash_set.Ok_or_duplicate.is_ok
      then iter_row ~bound_ty ~bound_row ~bound_mode row
    | TPackage pkg -> iter_package_sig ~bound_ty ~bound_row ~bound_mode pkg
    | TImplicit { param; body } ->
      List.iter param.with_types ~f:(fun w ->
        let bound_ty, bound_row, bound_mode =
          List.fold
            w.params
            ~init:(bound_ty, bound_row, bound_mode)
            ~f:(fun (bt, br, bm) -> function
            | ATy (TVar v) -> Set.add bt v.id, br, bm
            | ARow (RVar v) -> bt, Set.add br v.id, bm
            | AMode (Var v) -> bt, br, Set.add bm (Mode.Var.id v)
            | ATy _ | ARow _ | AMode (Fixed _) -> bt, br, bm)
        in
        iter_ty ~bound_ty ~bound_row ~bound_mode w.rhs);
      List.iter param.sig_types ~f:(fun (_, st) ->
        Option.iter st ~f:(iter_ty ~bound_ty ~bound_row ~bound_mode));
      Option.iter
        param.inline_sig
        ~f:(iter_package_sig ~bound_ty ~bound_row ~bound_mode);
      iter_ty ~bound_ty ~bound_row ~bound_mode body
  and iter_package_sig ~bound_ty ~bound_row ~bound_mode (pkg : Type.package_sig)
    =
    List.iter pkg.items ~f:(function
      | PType { params; kind; _ } ->
        let bound_ty, bound_row, bound_mode =
          List.fold
            params
            ~init:(bound_ty, bound_row, bound_mode)
            ~f:(fun (bt, br, bm) -> function
            | ATy (TVar v) -> Set.add bt v.id, br, bm
            | ARow (RVar v) -> bt, Set.add br v.id, bm
            | AMode (Var v) -> bt, br, Set.add bm (Mode.Var.id v)
            | ATy _ | ARow _ | AMode (Fixed _) -> bt, br, bm)
        in
        (match kind with
         | PAbstract -> ()
         | PAlias ty -> iter_ty ~bound_ty ~bound_row ~bound_mode ty
         | PVariant ctors ->
           List.iter ctors ~f:(fun (_, args, _) ->
             List.iter args ~f:(iter_ty ~bound_ty ~bound_row ~bound_mode))
         | PRecord fields ->
           List.iter fields ~f:(fun (_, ty, _) ->
             iter_ty ~bound_ty ~bound_row ~bound_mode ty))
      | PVal { ty; _ } -> iter_ty ~bound_ty ~bound_row ~bound_mode ty
      | PException { args; _ } ->
        List.iter args ~f:(iter_ty ~bound_ty ~bound_row ~bound_mode)
      | PModule { sig_; _ } | PModule_type { sig_; _ } ->
        iter_package_sig ~bound_ty ~bound_row ~bound_mode sig_
      | PModule_alias _ -> ())
  and iter_row ~bound_ty ~bound_row ~bound_mode (row : Type.row) =
    match row with
    | RVar { state = Link target; id; _ } ->
      link id;
      if Hash_set.strict_add links id |> Hash_set.Ok_or_duplicate.is_ok
      then iter_row ~bound_ty ~bound_row ~bound_mode target
    | RVar var -> if not (Set.mem bound_row var.id) then f var.id
    | REmpty -> ()
    | RExtend (_, presence, assigned, entry_mode, ty, rest) ->
      let iter_side_b s =
        match Arrow_modes.Side.var s with
        | Some v when Set.mem bound_mode (Mode.Var.id v) -> ()
        | _ -> iter_side s
      in
      let iter_entry_mode (m : Entry_modes.t) =
        iter_side_b m.read;
        match Type.canonical_presence assigned with
        | Absent -> ()
        | Present | PVar _ -> iter_side_b m.write
      in
      (match Type.canonical_presence presence with
       | Absent -> ()
       | Present ->
         Option.iter entry_mode ~f:iter_entry_mode;
         iter_ty ~bound_ty ~bound_row ~bound_mode ty
       | PVar var ->
         f var.id;
         Option.iter entry_mode ~f:iter_entry_mode;
         iter_ty ~bound_ty ~bound_row ~bound_mode ty);
      (match Type.canonical_presence assigned with
       | Absent | Present -> ()
       | PVar var -> f var.id);
      iter_row ~bound_ty ~bound_row ~bound_mode rest
  in
  let iter_ty =
    iter_ty
      ~bound_ty:Int.Set.empty
      ~bound_row:Int.Set.empty
      ~bound_mode:Int.Set.empty
  in
  let iter_row =
    iter_row
      ~bound_ty:Int.Set.empty
      ~bound_row:Int.Set.empty
      ~bound_mode:Int.Set.empty
  in
  List.iter tys ~f:iter_ty;
  List.iter rows ~f:(fun var ->
    List.iter var.bounds ~f:(fun (bound : Type.bound) ->
      if not (except_row bound)
      then (
        iter_locks bound.locks;
        iter_row bound.row)));
  List.iter presences ~f:(fun var ->
    List.iter var.bounds ~f:(fun bound ->
      match bound with
      | If_present (ty1, ty2) when not (except_presence bound) ->
        iter_ty ty1;
        iter_ty ty2
      | If_assigned assign when not (except_presence bound) ->
        iter_ty assign.ty;
        iter_side assign.outer;
        iter_side assign.inner;
        iter_locks assign.locks
      | If_present _ | If_assigned _ | At_most _ | At_least _ -> ()));
  List.iter kept ~f:(function
    | Type.Row_bound { bound; _ } ->
      iter_locks bound.locks;
      iter_row bound.row
    | If_present_kept { presence; ty1; ty2; _ } ->
      f presence.id;
      iter_ty ty1;
      iter_ty ty2
    | If_assigned_kept { presence; assign; _ } ->
      f presence.id;
      iter_ty assign.ty;
      iter_side assign.outer;
      iter_side assign.inner;
      iter_locks assign.locks)
;;

let used_vars ?except_row ?except_presence ~tys ~presences ~rows ~kept () =
  let used = Int.Hash_set.create () in
  iter_used_vars
    ?except_row
    ?except_presence
    ~tys
    ~presences
    ~rows
    ~kept
    ~f:(Hash_set.add used)
    ();
  used
;;

let only_generalized_bounds_have
  (var : _ Type.Var.t)
  ~is_generalized
  ~may_be_used
  =
  List.for_all var.in_bounds_of ~f:(fun bounded ->
    match bounded with
    | Row_var { id; _ } | Presence_var { id; _ } ->
      is_generalized id || not (may_be_used bounded))
;;

(* A bound [..'g] of a generalized row, where ['g] is generalized, has no bounds
   and is used nowhere else, holds whatever the row: ['g] can be it. *)
let drop_trivial_row_bounds
  ~tys
  ~is_generalized
  ~may_be_used
  ~presences
  ~(rows : Row_var.t list)
  ~kept
  =
  let bare_var (bound : Type.bound) =
    match Type.canonical_row bound.row with
    | RVar ({ state = Generic; bounds = []; _ } as var)
      when only_generalized_bounds_have var ~is_generalized ~may_be_used ->
      Some var
    | RVar _ | REmpty | RExtend _ -> None
  in
  let used =
    used_vars
      ~except_row:(fun bound -> Option.is_some (bare_var bound))
      ~tys
      ~presences
      ~rows
      ~kept
      ()
  in
  let bare = Int.Table.create () in
  List.iter rows ~f:(fun var ->
    List.iter var.bounds ~f:(fun bound ->
      Option.iter (bare_var bound) ~f:(fun bare_var ->
        Hashtbl.incr bare bare_var.id)));
  let trivial bound =
    match bare_var bound with
    | Some var ->
      (not (Hash_set.mem used var.id)) && Hashtbl.find_exn bare var.id = 1
    | None -> false
  in
  List.iter rows ~f:(fun var ->
    Type.Var.set_bounds
      var
      (List.filter var.bounds ~f:(fun bound -> not (trivial bound))))
;;

(* Likewise an equality [p => t = 'a] holds whatever [p] and [t] if ['a] is used
   nowhere else: ['a] can be [t]. *)
let drop_trivial_equalities
  ~tys
  ~is_generalized
  ~may_be_used
  ~(presences : Presence_var.t list)
  ~rows
  ~kept
  =
  let free (ty : Type.ty) =
    match Type.canonical_ty ty with
    | TVar ({ state = Generic; _ } as var)
      when only_generalized_bounds_have var ~is_generalized ~may_be_used ->
      Some var
    | TVar _
    | TCon _
    | TArrow _
    | TTuple _
    | TCode _
    | TRecord _
    | TVariant _
    | TPackage _
    | TImplicit _
    | TCoroutine _
    | TFrame _ -> None
  in
  let candidates : Type.presence_bound -> _ = function
    | If_present (ty1, ty2) -> List.filter_opt [ free ty1; free ty2 ]
    | If_assigned _ | At_most _ | At_least _ -> []
  in
  let used =
    used_vars
      ~except_presence:(fun bound -> not (List.is_empty (candidates bound)))
      ~tys
      ~presences
      ~rows
      ~kept
      ()
  in
  let vars_of ty = used_vars ~tys:[ ty ] ~presences:[] ~rows:[] ~kept:[] () in
  let references = Int.Table.create () in
  let with_sides =
    List.map presences ~f:(fun var ->
      ( var
      , List.map var.bounds ~f:(fun bound ->
          match bound with
          | If_present (ty1, ty2) when not (List.is_empty (candidates bound)) ->
            let vars1 = vars_of ty1 in
            let vars2 = vars_of ty2 in
            Hash_set.iter
              (Hash_set.union vars1 vars2)
              ~f:(Hashtbl.incr references);
            bound, Some (ty1, vars1, vars2)
          | If_present _ | If_assigned _ | At_most _ | At_least _ -> bound, None)
      ))
  in
  let trivial bound (ty1, vars1, vars2) =
    List.exists (candidates bound) ~f:(fun (var : _ Type.Var.t) ->
      let other =
        match free ty1 with
        | Some var1 when var1.id = var.id -> vars2
        | Some _ | None -> vars1
      in
      (not (Hash_set.mem used var.id))
      && (not (Hash_set.mem other var.id))
      && Hashtbl.find_exn references var.id = 1)
  in
  List.iter with_sides ~f:(fun ((var : Presence_var.t), bounds) ->
    Type.Var.set_bounds
      var
      (List.filter_map bounds ~f:(fun (bound, sides) ->
         match sides with
         | Some sides when trivial bound sides -> None
         | Some _ | None -> Some bound)))
;;

(* A bound [B] of a generalized row whose entries' presences and types and tail
   may be variables [L] used nowhere else, but in bounds between the presences
   of [L] and others and in equalities [q => s = t] with [t] in [L], holds
   whenever another bound [B'] of the row does, if [L] can be the corresponding
   parts of [B'] with those bounds and equalities then ones the scheme has: an
   instance can choose [L] so. Instances of schemes with such bounds pile them
   up. *)
let drop_witnessed_row_bounds
  ~tys
  ~is_generalized
  ~is_generalized_mode
  ~may_be_used
  ~(presences : Presence_var.t list)
  ~(rows : Row_var.t list)
  ~kept
  ~(with_equalities : Presence_var.t list)
  =
  let counts = Int.Table.create () in
  let mode_counts = Int.Table.create () in
  let links = Int.Table.create () in
  iter_used_vars
    ~link:(Hashtbl.incr links)
    ~mode:(fun var -> Hashtbl.incr mode_counts (Mode.Var.id var))
    ~tys
    ~presences
    ~rows
    ~kept
    ~f:(Hashtbl.incr counts)
    ();
  let count id = Hashtbl.find counts id |> Option.value ~default:0 in
  let mode_count id = Hashtbl.find mode_counts id |> Option.value ~default:0 in
  let rec unshared_ty (ty : Type.ty) =
    match ty with
    | TVar { state = Link target; id; _ } ->
      if [%equal: int option] (Hashtbl.find links id) (Some 1)
      then unshared_ty target
      else ty
    | ty -> ty
  in
  let rec unshared_row (row : Type.row) =
    match row with
    | RVar { state = Link target; id; _ } ->
      if [%equal: int option] (Hashtbl.find links id) (Some 1)
      then unshared_row target
      else row
    | row -> row
  in
  let with_equalities =
    Int.Hash_set.of_list
      (List.map with_equalities ~f:(fun (var : Presence_var.t) -> var.id))
  in
  let presences = List.filter presences ~f:(fun var -> not (outside var)) in
  let relations = Int.Table.create () in
  let equalities = Int.Table.create () in
  let assigns = Int.Table.create () in
  List.iter presences ~f:(fun owner ->
    List.iter owner.bounds ~f:(fun bound ->
      match bound with
      | At_most _ | At_least _ ->
        Option.iter (Type.presence_bound_var bound) ~f:(fun var ->
          Hashtbl.add_multi relations ~key:var.id ~data:(owner, bound))
      | If_present (ty1, ty2) ->
        let side (ty : Type.ty) other =
          match ty with
          | TVar ({ state = Generic; _ } as var) ->
            Hashtbl.add_multi equalities ~key:var.id ~data:(owner, bound, other)
          | TVar _
          | TCon _
          | TArrow _
          | TTuple _
          | TCode _
          | TRecord _
          | TVariant _
          | TPackage _
          | TImplicit _
          | TCoroutine _
          | TFrame _ -> ()
        in
        side ty1 ty2;
        side ty2 ty1
      | If_assigned assign ->
        (match assign.outer with
         | Arrow_modes.Side.Var var when Mode.Var.is_generic var ->
           Hashtbl.add_multi
             assigns
             ~key:(Mode.Var.id var)
             ~data:(owner, bound, assign)
         | Var _ | Fixed _ | Var_at _ -> ())));
  let has (owner : Presence_var.t) bound =
    List.exists owner.bounds ~f:(phys_equal bound)
  in
  let usable (var : _ Type.Var.t) =
    is_generalized var.id
    && only_generalized_bounds_have var ~is_generalized ~may_be_used
  in
  let local_presence presence =
    match Type.canonical_presence presence with
    | PVar ({ state = Generic; _ } as var)
      when count var.id = 1
           && (not (Hash_set.mem with_equalities var.id))
           && (not (has_equalities var))
           && usable var -> Some var
    | PVar _ | Present | Absent -> None
  in
  let local_ty presence ty =
    match Type.canonical_presence presence, unshared_ty ty with
    | (Present | PVar _), TVar ({ state = Generic; _ } as var)
      when count var.id = 1 + List.length (Hashtbl.find_multi equalities var.id)
           && usable var -> Some var
    | (Present | PVar _ | Absent), _ -> None
  in
  let local_row row =
    match unshared_row row with
    | RVar ({ state = Generic; bounds = []; _ } as var)
      when count var.id = 1 && usable var -> true
    | RVar _ | REmpty | RExtend _ -> false
  in
  let local_side side =
    match side with
    | Arrow_modes.Side.Var var
      when Mode.Var.is_generic var
           && is_generalized_mode (Mode.Var.id var)
           && mode_count (Mode.Var.id var)
              = 1 + List.length (Hashtbl.find_multi assigns (Mode.Var.id var))
      -> Some var
    | Var _ | Fixed _ | Var_at _ -> None
  in
  let witness_side side side' modes =
    match local_side side with
    | Some var ->
      (match side_witness side' with
       | Some target -> Some ((var, target) :: modes)
       | None -> Option.some_if (Arrow_modes.same_side side side') modes)
    | None -> Option.some_if (Arrow_modes.same_side side side') modes
  in
  (* The variables of [L] with what they are in [row'], if [row] is [row'] but
     for them. The positions of [L] are reached through [Link]s used nowhere
     else, as [iter_used_vars] counts what they reach once. *)
  let rec witness row (row' : Type.row) ~presences ~tys ~modes =
    match unshared_row row, Type.canonical_row row' with
    | ( RExtend (label, presence, assigned, mode, ty, rest)
      , RExtend (label', presence', assigned', mode', ty', rest') )
      when String.equal label label' ->
      let%bind.Option modes =
        match mode, mode' with
        | Some (m : Entry_modes.t), Some (m' : Entry_modes.t) ->
          let%bind.Option modes = witness_side m.read m'.read modes in
          witness_side m.write m'.write modes
        | None, None -> Some modes
        | Some _, None | None, Some _ -> None
      in
      let witness_presence presence presence' presences =
        match local_presence presence with
        | Some var -> Some ((var, presence') :: presences)
        | None ->
          Option.some_if (Type.same_presence presence presence') presences
      in
      let%bind.Option presences =
        witness_presence presence presence' presences
      in
      let%bind.Option presences =
        witness_presence assigned assigned' presences
      in
      let%bind.Option tys =
        match local_ty presence ty with
        | Some var -> Some ((var, ty') :: tys)
        | None -> Option.some_if (Type.same_ty ty ty') tys
      in
      witness rest rest' ~presences ~tys ~modes
    | RExtend _, _ | RVar { state = Link _; _ }, _ -> None
    | (RVar _ | REmpty), row' ->
      Option.some_if
        (local_row row || Type.same_row row row')
        (presences, tys, modes)
  in
  let holds (lower : Type.presence) (upper : Type.presence) =
    match Type.canonical_presence lower, Type.canonical_presence upper with
    | Absent, _ | _, Present -> true
    | lower, upper when Type.same_presence lower upper -> true
    | lower, upper ->
      let bounded (presence : Type.presence) ~f =
        match presence with
        | PVar var -> List.exists var.bounds ~f
        | Present | Absent -> false
      in
      bounded lower ~f:(function
        | At_most other -> Type.same_presence other upper
        | At_least _ | If_present _ | If_assigned _ -> false)
      || bounded upper ~f:(function
        | At_least other -> Type.same_presence other lower
        | At_most _ | If_present _ | If_assigned _ -> false)
  in
  let witnessed ~presences:local_presences ~tys:local_tys ~modes:local_modes =
    let locals = Int.Hash_set.create () in
    List.iter local_presences ~f:(fun ((var : Presence_var.t), _) ->
      Hash_set.add locals var.id);
    List.iter local_tys ~f:(fun ((var : (Type.ty, Nothing.t) Type.Var.t), _) ->
      Hash_set.add locals var.id);
    let local_mode_ids = Int.Hash_set.create () in
    List.iter local_modes ~f:(fun (var, _) ->
      Hash_set.add local_mode_ids (Mode.Var.id var));
    let not_local (presence : Type.presence) =
      match Type.canonical_presence presence with
      | PVar var -> not (Hash_set.mem locals var.id)
      | Present | Absent -> true
    in
    let no_locals ty =
      let found = ref false in
      iter_used_vars
        ~tys:[ ty ]
        ~presences:[]
        ~rows:[]
        ~kept:[]
        ~f:(fun id -> if Hash_set.mem locals id then found := true)
        ~mode:(fun var ->
          if Hash_set.mem local_mode_ids (Mode.Var.id var) then found := true)
        ();
      not !found
    in
    let side_has_no_local_mode side =
      match Arrow_modes.Side.var side with
      | Some var -> not (Hash_set.mem local_mode_ids (Mode.Var.id var))
      | None -> true
    in
    let locks_have_no_local_mode locks =
      List.for_all locks ~f:(function
        | Mode.Lock_chain.Lock.Closure var ->
          not (Hash_set.mem local_mode_ids (Mode.Var.id var))
        | Region | Exclave -> true)
    in
    let side_of_target = function
      | `Var var -> Arrow_modes.Side.Var var
      | `Const const -> Arrow_modes.Side.Fixed const
    in
    List.for_all local_presences ~f:(fun ((var : Presence_var.t), witness) ->
      List.for_all var.bounds ~f:(function
        | At_most upper -> not_local upper && holds witness upper
        | At_least lower -> not_local lower && holds lower witness
        | If_present _ | If_assigned _ -> false)
      && List.for_all
           (Hashtbl.find_multi relations var.id)
           ~f:(fun ((owner : Presence_var.t), bound) ->
             (not (has owner bound))
             || (not_local (PVar owner)
                 &&
                 match bound with
                 | At_most _ -> holds (PVar owner) witness
                 | At_least _ -> holds witness (PVar owner)
                 | If_present _ | If_assigned _ -> false)))
    && List.for_all
         local_tys
         ~f:(fun ((var : (Type.ty, Nothing.t) Type.Var.t), witness) ->
           List.for_all
             (Hashtbl.find_multi equalities var.id)
             ~f:(fun ((owner : Presence_var.t), bound, other) ->
               (not (has owner bound))
               || (no_locals other
                   && (Type.same_ty other witness
                       || List.exists owner.bounds ~f:(function
                         | If_present (ty1, ty2) ->
                           (Type.same_ty ty1 other && Type.same_ty ty2 witness)
                           || (Type.same_ty ty1 witness
                               && Type.same_ty ty2 other)
                         | If_assigned _ | At_most _ | At_least _ -> false)))))
    && List.for_all local_modes ~f:(fun (var, target) ->
      let outer' = side_of_target target in
      List.for_all
        (Hashtbl.find_multi assigns (Mode.Var.id var))
        ~f:
          (fun
            ((owner : Presence_var.t), bound, (assign : Type.assign_constraint))
          ->
          (not (has owner bound))
          || (not_local (PVar owner)
              && no_locals assign.ty
              && side_has_no_local_mode assign.inner
              && locks_have_no_local_mode assign.locks
              && List.exists owner.bounds ~f:(function
                | If_assigned assign' ->
                  Type.same_assign_constraint
                    { assign with outer = outer' }
                    assign'
                | If_present _ | At_most _ | At_least _ -> false))))
  in
  let drop ~presences:local_presences ~tys:local_tys ~modes:local_modes =
    let remove (owner : Presence_var.t) bound =
      Type.Var.set_bounds
        owner
        (List.filter owner.bounds ~f:(fun other -> not (phys_equal other bound)))
    in
    List.iter local_presences ~f:(fun ((var : Presence_var.t), _) ->
      List.iter (Hashtbl.find_multi relations var.id) ~f:(fun (owner, bound) ->
        remove owner bound);
      Type.Var.set_bounds var []);
    List.iter local_tys ~f:(fun ((var : (Type.ty, Nothing.t) Type.Var.t), _) ->
      List.iter
        (Hashtbl.find_multi equalities var.id)
        ~f:(fun (owner, bound, _) -> remove owner bound));
    List.iter local_modes ~f:(fun (var, _) ->
      List.iter
        (Hashtbl.find_multi assigns (Mode.Var.id var))
        ~f:(fun (owner, bound, _) -> remove owner bound))
  in
  List.iter rows ~f:(fun row ->
    List.iter row.bounds ~f:(fun (bound : Type.bound) ->
      let witness =
        List.find_map row.bounds ~f:(fun (other : Type.bound) ->
          if phys_equal other bound
             || (not (Set.equal other.shadowed bound.shadowed))
             || not
                  (List.equal
                     Mode.Lock_chain.Lock.equal
                     other.locks
                     bound.locks)
          then None
          else (
            match
              witness bound.row other.row ~presences:[] ~tys:[] ~modes:[]
            with
            | Some (presences, tys, modes)
              when Mode.Var.witnessed modes && witnessed ~presences ~tys ~modes
              -> Some (presences, tys, modes)
            | Some _ | None -> None))
      in
      Option.iter witness ~f:(fun (presences, tys, modes) ->
        drop ~presences ~tys ~modes;
        Type.Var.set_bounds
          row
          (List.filter row.bounds ~f:(fun other -> not (phys_equal other bound))))));
  let dropped = Int.Hash_set.create () in
  List.iter kept ~f:(function
    | Type.Row_bound { id; lower; bound } ->
      let witness =
        List.find_map kept ~f:(function
          | Type.Row_bound other
            when other.id <> id
                 && (not (Hash_set.mem dropped other.id))
                 && phys_equal other.lower lower
                 && Set.equal other.bound.shadowed bound.shadowed
                 && List.equal
                      Mode.Lock_chain.Lock.equal
                      other.bound.locks
                      bound.locks ->
            (match
               witness bound.row other.bound.row ~presences:[] ~tys:[] ~modes:[]
             with
             | Some (presences, tys, modes)
               when Mode.Var.witnessed modes && witnessed ~presences ~tys ~modes
               -> Some (presences, tys, modes)
             | Some _ | None -> None)
          | Row_bound _ | If_present_kept _ | If_assigned_kept _ -> None)
      in
      Option.iter witness ~f:(fun (presences, tys, modes) ->
        drop ~presences ~tys ~modes;
        Hash_set.add dropped id)
    | If_present_kept _ | If_assigned_kept _ -> ());
  List.filter kept ~f:(function
    | Type.Row_bound { id; _ } -> not (Hash_set.mem dropped id)
    | If_present_kept _ | If_assigned_kept _ -> true)
;;

(* A generalized presence that nothing uses, which is not the upper bound of
   another, can be [Absent]: no instance can make it [Present], and its other
   bounds then hold. Such presences come from instances whose types were
   dropped, or are of absent entries, whose types don't matter. *)
let rec drop_unused_presences
  ~tys
  ~is_generalized
  ~may_be_used
  ~(presences : Presence_var.t list)
  ~(rows : Row_var.t list)
  ~kept
  =
  let used = used_vars ~tys ~presences ~rows ~kept () in
  let unused (var : Presence_var.t) =
    (not (Hash_set.mem used var.id))
    && List.for_all var.bounds ~f:(function
      | At_least _ -> false
      | At_most _ | If_present _ | If_assigned _ -> true)
    && only_generalized_bounds_have var ~is_generalized ~may_be_used
  in
  match List.partition_tf presences ~f:unused with
  | [], _ -> ()
  | unused, presences ->
    List.iter unused ~f:(fun var ->
      List.iter (uppers var) ~f:(fun upper ->
        Type.Var.set_bounds
          upper
          (List.filter upper.bounds ~f:(function
            | At_least lower -> not (Type.same_presence lower (PVar var))
            | At_most _ | If_present _ | If_assigned _ -> true)));
      Type.Var.set_state var (Link Absent);
      Type.Var.set_bounds var []);
    drop_unused_presences
      ~tys
      ~is_generalized
      ~may_be_used
      ~presences
      ~rows
      ~kept
;;

(* A generalized presence with an equality between types that [clash] can only
   be [Absent]. One that is the upper bound of others is left as is, as they
   would have to be [Absent] too. *)
let decide_clashing_presences (presences : Presence_var.t list) =
  List.iter presences ~f:(fun var ->
    match var.state with
    | Generic
      when (not
              (List.exists var.bounds ~f:(function
                | At_least _ -> true
                | At_most _ | If_present _ | If_assigned _ -> false)))
           && List.exists var.bounds ~f:(function
             | If_present (ty1, ty2) -> Unify.clash ty1 ty2
             | If_assigned _ | At_most _ | At_least _ -> false) ->
      List.iter (uppers var) ~f:(fun (upper : Presence_var.t) ->
        Type.Var.set_bounds
          upper
          (List.filter upper.bounds ~f:(function
            | At_least lower -> not (Type.same_presence lower (PVar var))
            | At_most _ | If_present _ | If_assigned _ -> true)));
      Type.Var.set_state var (Link Absent);
      Type.Var.set_bounds var []
    | Generic | Unbound _ | Link _ -> ())
;;

(* [close_presence_bounds] removed the bounds variables outside a scheme had
   with its variables: a reopened [var] gives them back, so that what the
   outside ones become flows into it again. *)
let restore_reverse_bounds (var : Presence_var.t) =
  let restore bound ~(reverse : Type.presence_bound) =
    match Type.presence_bound_var bound with
    | Some (other : Presence_var.t) when outside other ->
      let has_reverse =
        List.exists other.bounds ~f:(fun existing ->
          match existing, reverse with
          | At_most p, At_most q | At_least p, At_least q ->
            Type.same_presence p q
          | (At_most _ | At_least _ | If_present _ | If_assigned _), _ -> false)
      in
      if not has_reverse then Type.Var.add_bound other reverse
    | Some _ | None -> ()
  in
  List.iter var.bounds ~f:(fun bound ->
    match bound with
    | At_most _ -> restore bound ~reverse:(At_least (PVar var))
    | At_least _ -> restore bound ~reverse:(At_most (PVar var))
    | If_present _ | If_assigned _ -> ())
;;

let reopen fresh ~rank tys =
  Mode.Private.Undo.assert_not_atomic "Scheme.reopen";
  let kept = Queue.create () in
  let seen_kept = Int.Hash_set.create () in
  let presences = Queue.create () in
  let reopened (var : _ Type.Var.t) =
    match var.state with
    | Generic ->
      Type.Var.set_state var (Unbound rank);
      List.iter var.kept ~f:(enqueue_kept ~pending:kept ~seen_kept);
      Type.Var.set_kept var [];
      true
    | Unbound _ | Link _ -> false
  in
  let rec reopener : Nothing.t Type.Iter.t =
    { ty =
        (fun ~guarded:_ var ->
          ignore (reopened var : bool);
          Ok ())
    ; row =
        (fun ~guarded:_ var ->
          if reopened var
          then
            List.fold_result
              var.bounds
              ~init:()
              ~f:(fun () (bound : Type.bound) ->
                Type.iter_row reopener bound.row)
          else Ok ())
    ; presence =
        (fun ~guarded var ->
          if reopened var
          then (
            Queue.enqueue presences var;
            List.fold_result var.bounds ~init:() ~f:(fun () bound ->
              match bound with
              | At_most _ | At_least _ ->
                (match Type.presence_bound_var bound with
                 | Some other -> reopener.presence ~guarded other
                 | None -> Ok ())
              | If_present (ty1, ty2) ->
                let%bind.Result () = Type.iter_ty reopener ty1 in
                Type.iter_ty reopener ty2
              | If_assigned assign -> iter_assign reopener assign))
          else Ok ())
    ; mode =
        (fun var ->
          if Mode.Var.is_generic var then Mode.Var.reopen var ~rank;
          Ok ())
    }
  in
  let iter_kept_vars kept =
    match iter_kept kept reopener with
    | Ok () -> ()
    | Error _ -> .
  in
  (match
     List.fold_result tys ~init:() ~f:(fun () ty -> Type.iter_ty reopener ty)
   with
   | Ok () -> ()
   | Error _ -> .);
  (* What the scheme kept of the constraints with the variables it was not
     generalized with hold again, as for an instance. *)
  let rec add_kept () =
    match Queue.dequeue kept with
    | None -> Ok ()
    | Some (Pending.Kept kept') ->
      iter_kept_vars kept';
      let%bind.Result () =
        match kept' with
        | Row_bound { lower; bound; _ } ->
          Unify.constrain_row
            ~locks:bound.locks
            ~loc:bound.loc
            ~viewpoint:bound.viewpoint
            fresh
            ~row:(RVar lower)
            ~bound:bound.row
            ~shadowed:bound.shadowed
        | If_present_kept { presence; ty1; ty2; _ } ->
          Unify.unify_if_present fresh ~presence:(PVar presence) ~ty1 ~ty2
        | If_assigned_kept { presence; assign; _ } ->
          Unify.constrain_if_assigned fresh ~assigned:(PVar presence) assign
      in
      add_kept ()
    | Some (Presence_bounds _ | Row_bounds _) -> add_kept ()
  in
  Queue.iter presences ~f:restore_reverse_bounds;
  add_kept ()
;;

let generalize fresh ~rank tys =
  Mode.Private.Undo.assert_not_atomic "Scheme.generalize";
  let presences = Queue.create () in
  let rows = Queue.create () in
  let in_bounds_of = Queue.create () in
  let modes = Int.Table.create () in
  let generalized = Int.Hash_set.create () in
  let generalize (var : _ Type.Var.t) =
    Type.Var.set_state var Generic;
    Hash_set.add generalized var.id;
    Queue.enqueue in_bounds_of var.in_bounds_of
  in
  iter_generalizable
    ~rank
    tys
    { ty = generalize
    ; row =
        (fun var ->
          generalize var;
          Queue.enqueue rows var)
    ; presence =
        (fun var ->
          generalize var;
          Queue.enqueue presences var)
    ; mode = (fun var -> Hashtbl.set modes ~key:(Mode.Var.id var) ~data:var)
    };
  let is_generalized = Hash_set.mem generalized in
  let may_be_used = may_be_used ~rank in
  let bounded = Int.Hash_set.create () in
  let kept =
    Queue.to_list in_bounds_of
    |> List.concat
    |> List.concat_map ~f:(fun (var : Type.bounded) ->
      let unbound (var : _ Type.Var.t) =
        match var.state with
        | Unbound _ ->
          Hash_set.strict_add bounded var.id |> Hash_set.Ok_or_duplicate.is_ok
        | Generic | Link _ -> false
      in
      match var with
      | Row_var row_var when unbound row_var && may_be_used var ->
        keep_row_bounds fresh row_var ~rank
      | Presence_var presence_var when unbound presence_var && may_be_used var
        -> keep_equalities fresh presence_var ~rank
      | Row_var _ | Presence_var _ -> [])
  in
  let collect_kept_mode var =
    (match Mode.Var.rank var with
     | Some rank' when rank' > rank ->
       Hashtbl.set modes ~key:(Mode.Var.id var) ~data:var
     | Some _ | None -> ());
    Ok ()
  in
  List.iter kept ~f:(fun kept ->
    match
      iter_kept
        kept
        { ty = (fun ~guarded:_ _ -> Ok ())
        ; row = (fun ~guarded:_ _ -> Ok ())
        ; presence = (fun ~guarded:_ _ -> Ok ())
        ; mode = collect_kept_mode
        }
    with
    | Ok () -> ()
    | Error (_ : Nothing.t) -> .);
  Mode.Var.generalize
    (Hashtbl.data modes
     |> List.sort ~compare:(Comparable.lift Int.compare ~f:Mode.Var.id))
    ~rank;
  decide_clashing_presences (Queue.to_list presences);
  Entry_types.simplify
    ~is_generalized
    ~tys
    ~presences:(Queue.to_list presences)
    ~rows:(Queue.to_list rows)
    ~kept;
  Entry_types.dedup
    ~presences:(Queue.to_list presences)
    ~rows:(Queue.to_list rows);
  let kept = Entry_types.dedup_kept kept in
  let with_equalities = close_presence_bounds fresh (Queue.to_list presences) in
  List.iter (Queue.to_list rows) ~f:drop_subsumed_row_bounds;
  drop_trivial_row_bounds
    ~tys
    ~is_generalized
    ~may_be_used
    ~presences:(Queue.to_list presences)
    ~rows:(Queue.to_list rows)
    ~kept;
  drop_trivial_equalities
    ~tys
    ~is_generalized
    ~may_be_used
    ~presences:(Queue.to_list presences)
    ~rows:(Queue.to_list rows)
    ~kept;
  let kept =
    drop_witnessed_row_bounds
      ~tys
      ~is_generalized
      ~is_generalized_mode:(Hashtbl.mem modes)
      ~may_be_used
      ~presences:(Queue.to_list presences)
      ~rows:(Queue.to_list rows)
      ~kept
      ~with_equalities
  in
  drop_unused_presences
    ~tys
    ~is_generalized
    ~may_be_used
    ~presences:
      (Queue.to_list presences
       |> List.filter ~f:(fun (var : Presence_var.t) ->
         match var.state with
         | Generic -> true
         | Unbound _ | Link _ -> false))
    ~rows:(Queue.to_list rows)
    ~kept;
  attach_kept ~is_generalized kept;
  (* The outside constraints the kept bounds and equalities imply are those of
     an instance, whose variables are not used elsewhere. *)
  if not
       ((List.is_empty kept && List.is_empty with_equalities)
        || (List.is_empty with_equalities && outside_witnessed ~kept))
  then (
    let pending = Queue.create () in
    let seen_kept = Int.Hash_set.create () in
    let mapper = instantiator fresh ~rank ~pending ~seen_kept in
    let trivial = trivial_witnesses ~kept ~with_equalities in
    List.iter kept ~f:(fun kept ->
      match kept with
      | Row_bound { bound; _ } when trivial bound -> ()
      | Row_bound { bound; _ } ->
        ignore (Type.map_row mapper bound.row : Type.row);
        enqueue_kept ~pending ~seen_kept kept
      | If_present_kept { ty1; ty2; _ } ->
        ignore (Type.map_ty mapper ty1 : Type.ty);
        ignore (Type.map_ty mapper ty2 : Type.ty);
        enqueue_kept ~pending ~seen_kept kept
      | If_assigned_kept { assign; _ } ->
        ignore (map_assign mapper assign : Type.assign_constraint);
        enqueue_kept ~pending ~seen_kept kept);
    List.iter with_equalities ~f:(fun var ->
      ignore (mapper.presence var : Type.presence));
    add_instance_bounds fresh mapper pending)
;;

let generalize fresh ~rank tys =
  Timings.record Generalize (fun () -> generalize fresh ~rank tys)
;;

let generalizes ~rank ty =
  let any = ref false in
  let found _ = any := true in
  iter_generalizable
    ~rank
    [ ty ]
    { ty = found; row = found; presence = found; mode = found };
  !any
;;

let reachable_ids ~rank tys =
  let ids = Int.Hash_set.create () in
  let add (var : _ Type.Var.t) = Hash_set.add ids var.id in
  iter_generalizable
    ~rank
    tys
    { ty = add; row = add; presence = add; mode = ignore };
  ids
;;

let named_modes ~reached tys =
  (* The modes of functions' sides and types' mode arguments: [curry] relates
     only how local a tail call's partial application may be. *)
  let visited = Int.Hash_set.create () in
  let visited_links = Int.Hash_set.create () in
  let visited_row_links = Int.Hash_set.create () in
  let rec sides (ty : Type.ty) =
    match ty with
    | TVar { state = Link target; id; _ } ->
      (* An [as] cycle is through a link. *)
      if Hash_set.strict_add visited_links id |> Hash_set.Ok_or_duplicate.is_ok
      then sides target
      else []
    | TArrow (arg, res, modes) ->
      let side : Arrow_modes.Side.t -> _ = function
        | Fixed _ -> []
        | Var var | Var_at { var; _ } -> [ var ]
      in
      side modes.arg @ side modes.res @ sides arg @ sides res
    | TCon (_, args) ->
      List.concat_map args ~f:(function
        | ATy ty -> sides ty
        | ARow row -> row_sides row
        | AMode (Var var) -> [ var ]
        | AMode (Fixed _) -> [])
    | TTuple tys -> List.concat_map tys ~f:sides
    | TCoroutine { arg; yield; ret; frame; modes } ->
      List.filter_map
        [ modes.arg; modes.yield; modes.ret ]
        ~f:Arrow_modes.Side.var
      @ List.concat_map [ arg; yield; ret; frame ] ~f:sides
    | TFrame { id = _; args } -> List.concat_map args ~f:sides
    | TCode { inner; context; mode } ->
      Option.to_list (Arrow_modes.Side.var mode)
      @ sides inner
      @ row_sides context
    | TRecord { id; row } | TVariant { id; row } ->
      if Hash_set.mem visited id
      then []
      else (
        Hash_set.add visited id;
        row_sides row)
    | TPackage pkg -> package_sides pkg
    | TImplicit { param; body } ->
      List.concat_map param.with_types ~f:(fun w ->
        let bound_modes =
          List.filter_map w.params ~f:(function
            | AMode (Var v) -> Some (Mode.Var.id v)
            | ATy _ | ARow _ | AMode (Fixed _) -> None)
          |> Int.Set.of_list
        in
        List.filter (sides w.rhs) ~f:(fun v ->
          not (Set.mem bound_modes (Mode.Var.id v))))
      @ List.concat_map param.sig_types ~f:(fun (_, st) ->
        Option.value_map st ~default:[] ~f:sides)
      @ Option.value_map param.inline_sig ~default:[] ~f:package_sides
      @ sides body
    | TVar _ -> []
  and package_sides (pkg : Type.package_sig) =
    List.concat_map pkg.items ~f:(function
      | PType { params; kind; _ } ->
        let bound_modes =
          List.filter_map params ~f:(function
            | AMode (Var v) -> Some (Mode.Var.id v)
            | ATy _ | ARow _ | AMode (Fixed _) -> None)
          |> Int.Set.of_list
        in
        let raw =
          match kind with
          | PAbstract -> []
          | PAlias ty -> sides ty
          | PVariant ctors ->
            List.concat_map ctors ~f:(fun (_, args, _) ->
              List.concat_map args ~f:sides)
          | PRecord fields ->
            List.concat_map fields ~f:(fun (_, ty, _) -> sides ty)
        in
        List.filter raw ~f:(fun v -> not (Set.mem bound_modes (Mode.Var.id v)))
      | PVal { ty; _ } -> sides ty
      | PException { args; _ } -> List.concat_map args ~f:sides
      | PModule { sig_; _ } | PModule_type { sig_; _ } -> package_sides sig_
      | PModule_alias _ -> [])
  and row_sides (row : Type.row) =
    match row with
    | RVar { state = Link target; id; _ } ->
      if Hash_set.strict_add visited_row_links id
         |> Hash_set.Ok_or_duplicate.is_ok
      then row_sides target
      else []
    | RExtend (_, _, _, mode, ty, rest) ->
      (match mode with
       | None -> []
       | Some ({ read; write } : Entry_modes.t) ->
         Option.to_list (Arrow_modes.Side.var read)
         @ Option.to_list (Arrow_modes.Side.var write))
      @ sides ty
      @ row_sides rest
    | REmpty | RVar _ -> []
  in
  let side (side : Arrow_modes.Side.t) =
    Option.to_list (Arrow_modes.Side.var side)
  in
  let locks locks =
    List.filter_map locks ~f:(function
      | Mode.Lock_chain.Lock.Closure var -> Some var
      | Region | Exclave -> None)
  in
  (* Those a signature's bounds name are as general as its types' sides. *)
  let in_bounds =
    List.concat_map reached ~f:(function
      | Reached.Ty _ -> []
      | Row var ->
        List.concat_map var.bounds ~f:(fun (bound : Type.bound) ->
          row_sides bound.row @ locks bound.locks)
      | Presence var ->
        List.concat_map var.bounds ~f:(function
          | At_most _ | At_least _ -> []
          | If_present (ty1, ty2) -> sides ty1 @ sides ty2
          | If_assigned assign ->
            side assign.outer
            @ side assign.inner
            @ locks assign.locks
            @ sides assign.ty))
  in
  List.concat_map tys ~f:sides @ in_bounds
;;

let general_modes ~rank tys =
  named_modes ~reached:(reached_vars ~rank tys) tys
  |> List.filter ~f:(fun var ->
    Option.exists (Mode.Var.rank var) ~f:(fun rank' -> rank' >= rank))
;;

let modes tys = named_modes ~reached:(free_vars tys) tys
