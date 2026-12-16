open! Import

let atomically = Mode.Private.Undo.atomically

(* Canonicalizes the bounds of [var], dropping the ones that are met: bounds by
   known presences have been propagated, and ones by [var] itself or repeated
   arise from unifying bounded variables. *)
let tidy (var : (Type.presence, Type.presence_bound) Type.Var.t) =
  let presences, equalities =
    List.partition_map var.bounds ~f:(fun bound ->
      match Type.presence_bound_var bound, bound with
      | Some other, At_most _ when not (phys_equal other var) ->
        First (Some (`At_most, other))
      | Some other, At_least _ when not (phys_equal other var) ->
        First (Some (`At_least, other))
      | (Some _ | None), (At_most _ | At_least _) -> First None
      | _, If_present (ty1, ty2) ->
        if Type.same_ty ty1 ty2 then First None else Second bound
      | _, If_assigned _ -> Second bound)
  in
  Type.Var.set_bounds
    var
    ((List.filter_opt presences
      |> List.dedup_and_sort ~compare:(fun (side1, var1) (side2, var2) ->
        [%compare: [ `At_most | `At_least ] * Type.Id.t]
          (side1, var1.Type.Var.id)
          (side2, var2.id))
      |> List.map ~f:(function
        | `At_most, other -> Type.At_most (PVar other)
        | `At_least, other -> At_least (PVar other)))
     @ equalities)
;;

module Presence_error = struct
  type t =
    | Conflict
    | Unification of Unification_error.t
  [@@deriving sexp_of]

  let unification error = Unification error
end

let on_conflict result ~error =
  Result.map_error result ~f:(function
    | Presence_error.Conflict -> error ()
    | Unification unification_error -> unification_error)
;;

(* Binds [var] to [target], running its watchers. If one fails, none of their
   changes are made, and [var] is bound to [failed] without them: what they
   would decide is never decided, nor what failed added later, so the error is
   reported once. Join edges settled by the binding are restored unsettled, and
   classes and edge lists merged apart. *)
(* The watchers see [bound_to], what [target] stands for, by default itself. *)
let link ?bound_to (var : (_, _) Type.Var.t) target ~failed =
  Mode.Layout.attempt (fun () ->
    Type.Var.set_state var (Link target);
    Watcher.bind var.watchers (Option.value bound_to ~default:target))
  |> Result.map_error ~f:(fun error ->
    Type.Var.set_state var (Link failed);
    error)
;;

(* Entries for variables no longer unbound have no bounds to keep, so are
   dropped. *)
let add_in_bounds_of (var : _ Type.Var.t) bounded =
  let unbound_id (bounded : Type.bounded) =
    match bounded with
    | Row_var { state = Unbound _; id; _ }
    | Presence_var { state = Unbound _; id; _ } -> Some id
    | Row_var _ | Presence_var _ -> None
  in
  match var.state with
  | Unbound _ ->
    List.iter bounded ~f:(fun bounded ->
      match unbound_id bounded with
      | None -> ()
      | Some id ->
        if not
             (List.exists var.in_bounds_of ~f:(fun bounded ->
                [%equal: int option] (unbound_id bounded) (Some id)))
        then
          Type.Var.set_in_bounds_of
            var
            (bounded
             :: List.filter var.in_bounds_of ~f:(fun bounded ->
               Option.is_some (unbound_id bounded))))
  | Generic | Link _ -> ()
;;

(* Records [bounded] in the variables of a bound it gets. *)
let record_in_bounds_of
  (iter : Nothing.t Type.Iter.t -> (unit, Nothing.t) Result.t)
  bounded
  =
  let record ~guarded:_ var : (unit, Nothing.t) Result.t =
    add_in_bounds_of var [ bounded ];
    Ok ()
  in
  match
    iter
      { Type.Iter.ty = record
      ; row = record
      ; presence = record
      ; mode = (fun _ -> Ok ())
      }
  with
  | Ok () -> ()
  | Error _ -> .
;;

let check_path_escape ~active_self ~rank path =
  if Set.exists active_self ~f:(fun self ->
       Module_path.mentions_self_id path ~self)
     || Option.exists (Module_path.max_local_rank path) ~f:(fun local_rank ->
       local_rank > rank)
  then Error (Unification_error.Abstract_type_escapes path)
  else Ok ()
;;

(* Bounds may relate variables of any ranks, so are not followed. *)
let adjuster ~rank ~seen ~in_bounds_of ~rigid_vars ~rigid_error
  : Unification_error.t Type.Iter.t
  =
  let adjust ~guarded:_ (var : _ Type.Var.t) =
    if Set.mem rigid_vars var.id
    then Error (rigid_error ())
    else (
      seen var.id;
      add_in_bounds_of var in_bounds_of;
      Type.Var.lower_rank var ~rank;
      Ok ())
  in
  { ty = adjust
  ; row = adjust
  ; presence = adjust
  ; mode =
      (fun var ->
        Mode.Var.lower_rank var ~rank;
        Ok ())
  }
;;

let adjust_binding
  fresh
  ~active_self
  ~rigid_vars
  ~iter_paths
  iter
  ~id
  ~rank
  ~in_bounds_of
  ~occurs
  ~rigid_error
  target
  =
  let%bind.Result () = iter_paths (check_path_escape ~active_self ~rank) in
  let recursive = ref false in
  let%bind.Result () =
    iter
      (adjuster ~rank ~in_bounds_of ~rigid_vars ~rigid_error ~seen:(fun other ->
         if id = other then recursive := true))
  in
  if not !recursive
  then Ok ()
  else if Value_layout.reaches_unguarded
            ~con:(Fresh.cons fresh).value_parameters
            ~needs_structure:false
            ~var:id
            [ target ]
  then Error (Unification_error.Occurs_check_failed occurs)
  else Ok ()
;;

(* Repeated pairs are assumed equal. Cuts through links also cover cycles
   without a structural record or variant, including different unrollings. *)
module State = struct
  type t =
    { fresh : Fresh.t
    ; nodes : Id_pair.Hash_set.t
    ; links : Id_pair.Hash_set.t
    ; unaligned : Type.ty Type.Link_pairs.t
    ; rows : Type.row Type.Link_pairs.t
    ; active_self : Int.Set.t
    ; rigid_vars : Int.Set.t
    }

  let create fresh =
    { fresh
    ; nodes = Id_pair.Hash_set.create ()
    ; links = Id_pair.Hash_set.create ()
    ; unaligned = Type.Link_pairs.create ()
    ; rows = Type.Link_pairs.create ()
    ; active_self = Int.Set.empty
    ; rigid_vars = Int.Set.empty
    }
  ;;

  let assume set id1 id2 =
    Id_pair.Hash_set.mem_or_add set (Id_pair.create id1 id2)
  ;;
end

let presence_mismatch_reason name ~found
  : Unification_error.Row_mismatch_reason.t
  =
  match found with
  | None -> Missing_label name
  | Some (_ : Type.ty) -> Presence_mismatch name
;;

(* Whether binding [var] to a row with [ty] would leave [ty] unchanged. *)
let fits state ty ~(var : (Type.row, Type.bound) Type.Var.t) =
  let rank = Type.Var.rank_exn var in
  let check ~guarded:_ (var' : _ Type.Var.t) =
    match var'.state with
    | Unbound rank' when rank' <= rank && var'.id <> var.id -> Ok ()
    | Unbound _ | Generic | Link _ -> Error ()
  in
  Result.is_ok
    (Type.iter_scoped_paths_ty
       ty
       ~f:(check_path_escape ~active_self:state.State.active_self ~rank))
  && Type.iter_ty
       { ty = check
       ; row = check
       ; presence = check
       ; mode =
           (fun var ->
             match Mode.Var.rank var with
             | Some rank' when rank' <= rank -> Ok ()
             | Some _ | None -> Error ())
       }
       ty
     |> Result.is_ok
;;

let fits_presence presence ~(var : (Type.row, Type.bound) Type.Var.t) =
  match Type.canonical_presence presence with
  | Present | Absent -> true
  | PVar var' ->
    (match var'.state with
     | Unbound rank' -> rank' <= Type.Var.rank_exn var
     | Generic | Link _ -> false)
;;

let fits_mode
  (mode : Arrow_modes.Side.t)
  ~(var : (Type.row, Type.bound) Type.Var.t)
  =
  match Arrow_modes.Side.var mode with
  | None -> true
  | Some var' ->
    (match Mode.Var.rank var' with
     | Some rank' -> rank' <= Type.Var.rank_exn var
     | None -> false)
;;

let apply_lock_chain state ~assign (c : Type.assign_constraint) =
  if List.is_empty c.locks && Arrow_modes.same_side c.outer c.inner
  then Ok ()
  else (
    let ids = Fresh.modes state.State.fresh in
    let rank_of side =
      Option.bind (Arrow_modes.Side.var side) ~f:Mode.Var.rank
    in
    let rank =
      match rank_of c.outer, rank_of c.inner with
      | Some r1, Some r2 -> Int.max r1 r2
      | Some r, None | None, Some r -> r
      | None, None -> 0
    in
    let outer = Arrow_modes.Side.to_var ids ~rank c.outer in
    let inner = Arrow_modes.Side.to_var ids ~rank c.inner in
    let crossing =
      (Fresh.cons state.fresh).crossing ~viewpoint:c.viewpoint c.ty
    in
    Mode.Lock_chain.apply
      ~ids
      ~rank
      ~crossing
      ~assign
      ~name:c.name
      ?loc:(Option.some_if (not (Loc.is_none c.loc)) c.loc)
      c.locks
      ~outer
      ~inner)
;;

(* Whether entries of [presence] of types [ty1] and [ty2] are known to have
   equal types when present, so bounds with either are equivalent. *)
let bounded_id : Type.bounded -> Type.Id.t = function
  | Row_var var -> var.id
  | Presence_var var -> var.id
;;

(* Whether a bound of [bounded] may have [ty]: a variable not in one has no
   [in_bounds_of] entry for it. Saves looking through many bounds. *)
let may_be_in_bounds_of ty ~(bounded : _ Type.Var.t) =
  let has (var : _ Type.Var.t) =
    List.exists var.in_bounds_of ~f:(fun other -> bounded_id other = bounded.id)
  in
  match ty with
  | `Ty ty ->
    (match Type.canonical_ty ty with
     | TVar ({ state = Unbound _; _ } as var) -> has var
     | _ -> true)
  | `Row row ->
    (match Type.tail_var row with
     | Some ({ state = Unbound _; _ } as var) -> has var
     | Some _ | None -> true)
;;

let equal_if_present presence ty1 ty2 =
  match Type.canonical_presence presence with
  | Absent -> true
  | Present -> false
  | PVar var
    when not
           (may_be_in_bounds_of (`Ty ty1) ~bounded:var
            && may_be_in_bounds_of (`Ty ty2) ~bounded:var) -> false
  | PVar var ->
    List.exists var.bounds ~f:(function
      | If_present (ty1', ty2') ->
        (Type.same_ty ty1 ty1' && Type.same_ty ty2 ty2')
        || (Type.same_ty ty1 ty2' && Type.same_ty ty2 ty1')
      | If_assigned _ | At_most _ | At_least _ -> false)
;;

(* The lists must have the same length. *)
let iter2_result xs ys ~(local_ f) =
  let rec loop xs ys =
    match xs, ys with
    | x :: xs, y :: ys ->
      (match f x y with
       | Ok () -> loop xs ys
       | Error _ as error -> error)
    | [], [] -> Ok ()
    | _ -> raise_s [%message "Unify.iter2_result: lengths differ"]
  in
  loop xs ys [@nontail]
;;

(* Like [iter2_result], but applying [f] to every pair, returning the first
   error. *)
let iter2_all xs ys ~(local_ f) =
  let rec loop xs ys ~first =
    match xs, ys with
    | x :: xs, y :: ys ->
      let result = f x y in
      loop
        xs
        ys
        ~first:
          (match first with
           | Ok () -> result
           | Error _ -> first)
    | [], [] -> first
    | _ -> raise_s [%message "Unify.iter2_all: lengths differ"]
  in
  loop xs ys ~first:(Ok ()) [@nontail]
;;

(* Whether two types can't be unified whatever their variables are. The depth
   bounds the search through cyclic types. *)
let clash ty1 ty2 =
  let rec clash ~depth ty1 ty2 =
    let all tys1 tys2 =
      List.length tys1 <> List.length tys2
      || List.exists2_exn tys1 tys2 ~f:(clash ~depth:(depth - 1))
    in
    depth > 0
    &&
    match Type.canonical_ty ty1, Type.canonical_ty ty2 with
    | TVar _, _ | _, TVar _ -> false
    | TCon (name1, args1), TCon (name2, args2) ->
      (not (Canonical_name.equal name1 name2))
      || List.length args1 <> List.length args2
      || List.exists2_exn args1 args2 ~f:(fun arg1 arg2 ->
        match arg1, arg2 with
        | ATy ty1, ATy ty2 -> clash ~depth:(depth - 1) ty1 ty2
        | ARow _, ARow _ | AMode _, AMode _ -> false
        | (ATy _ | ARow _ | AMode _), _ -> true)
    | TArrow (arg1, res1, _), TArrow (arg2, res2, _) ->
      clash ~depth:(depth - 1) arg1 arg2 || clash ~depth:(depth - 1) res1 res2
    | TTuple tys1, TTuple tys2 -> all tys1 tys2
    | TCode { inner = inner1; _ }, TCode { inner = inner2; _ } ->
      clash ~depth:(depth - 1) inner1 inner2
    | TRecord _, TRecord _ | TVariant _, TVariant _ -> false
    | TCoroutine c1, TCoroutine c2 ->
      all
        [ c1.arg; c1.yield; c1.ret; c1.frame ]
        [ c2.arg; c2.yield; c2.ret; c2.frame ]
    | TFrame f1, TFrame f2 ->
      (not (Frame_id.equal f1.id f2.id)) || all f1.args f2.args
    | TPackage p1, TPackage p2 ->
      List.length p1.items <> List.length p2.items
      || List.exists2_exn
           p1.items
           p2.items
           ~f:(package_item_clash ~depth:(depth - 1))
    | TImplicit { param = p1; body = b1 }, TImplicit { param = p2; body = b2 }
      ->
      (not (Option.equal Canonical_name.equal p1.sig_name p2.sig_name))
      || (not (Canonical_name.Set.equal p1.named_sigs p2.named_sigs))
      || List.length p1.with_types <> List.length p2.with_types
      || List.length p1.sig_types <> List.length p2.sig_types
      || clash ~depth:(depth - 1) b1 b2
    | ( ( TCon _
        | TArrow _
        | TTuple _
        | TCode _
        | TRecord _
        | TVariant _
        | TPackage _
        | TImplicit _
        | TCoroutine _
        | TFrame _ )
      , _ ) -> true
  and package_item_clash ~depth item1 item2 =
    match item1, item2 with
    | PType t1, PType t2 ->
      (not (String.equal t1.name t2.name))
      || List.length t1.params <> List.length t2.params
    | PVal v1, PVal v2 ->
      (not (String.equal v1.name v2.name))
      || (not (Bool.equal v1.mut_ v2.mut_))
      || (not (Bool.equal v1.unsized v2.unsized))
      || (not (Mode.Stage.equal v1.stage v2.stage))
      || (not (Mode.Provenance.equal v1.provenance v2.provenance))
      || (not (Mode.Access.equal v1.access v2.access))
      || clash ~depth v1.ty v2.ty
    | PException e1, PException e2 ->
      (not (String.equal e1.name e2.name))
      || List.length e1.args <> List.length e2.args
      || not (List.equal Member_modality.equal e1.modalities e2.modalities)
    | PModule { name = n1; sig_ = s1 }, PModule { name = n2; sig_ = s2 }
    | ( PModule_type { name = n1; sig_ = s1 }
      , PModule_type { name = n2; sig_ = s2 } ) ->
      (not (String.equal n1 n2)) || List.length s1.items <> List.length s2.items
    | PModule_alias a1, PModule_alias a2 -> not (String.equal a1.name a2.name)
    | ( ( PType _
        | PVal _
        | PException _
        | PModule _
        | PModule_alias _
        | PModule_type _ )
      , _ ) -> true
  in
  clash ~depth:8 ty1 ty2
;;

let poison ty =
  let bind ~guarded:_ (var : _ Type.Var.t) =
    (match var.state with
     | Unbound _ -> Type.Var.set_state var (Link Type.error)
     | Generic | Link _ -> ());
    Ok ()
  in
  let ignore ~guarded:_ _ = Ok () in
  Type.iter_ty
    { ty = bind; row = ignore; presence = ignore; mode = (fun _ -> Ok ()) }
    ty
;;

(* Each step of unification, and each variable or edge one looks through. *)
let work = Work.create "types.unify"

(* [lower <= upper] between type variables not bound yet ([sub_ty]): the two are
   to have the same structure, with their modes related by variance, once either
   is bound. Kept on both, by a watcher which settles them once its variable is
   bound to a structure, relating each as [sub_ty] would have, or makes all its
   variable's class equal if none is bound when one is generalized. *)
module Sub_edge = struct
  type t =
    { lower : Type.ty
    ; upper : Type.ty
    ; mutable settled : bool
    }

  type edge = t
  type var = (Type.ty, Nothing.t) Type.Var.t

  (* The variables related by edges, transitively: binding one binds them all,
     to its structure, so a class never splits while its variables are unbound.
     [members] may also hold ones bound since. *)
  module Class = struct
    type t =
      { members : var list
      ; uppers : Int.Set.t Int.Map.t
      ; size : int
      }

    let create var = { members = [ var ]; uppers = Int.Map.empty; size = 1 }

    let mem_pair t ~lower ~upper =
      match Map.find t.uppers lower with
      | Some uppers -> Set.mem uppers upper
      | None -> false
    ;;

    let add_pair t ~lower ~upper =
      { t with
        uppers =
          Map.update t.uppers lower ~f:(function
            | Some uppers -> Set.add uppers upper
            | None -> Int.Set.singleton upper)
      }
    ;;

    let merge a b =
      let small, large = if a.size <= b.size then a, b else b, a in
      { members = List.rev_append small.members large.members
      ; uppers =
          Map.merge_skewed small.uppers large.uppers ~combine:(fun ~key:_ a b ->
            Set.union a b)
      ; size = a.size + b.size
      }
    ;;
  end

  (* The edges of the variables bound to one another, settled once one of them
     is bound to a structure. *)
  module Edges = struct
    type t =
      { edges : edge list
      ; count : int
      }

    let empty = { edges = []; count = 0 }

    let merge a b =
      let small, large = if a.count <= b.count then a, b else b, a in
      { edges = List.rev_append small.edges large.edges
      ; count = a.count + b.count
      }
    ;;
  end

  (* Merges are undone with an enclosing [atomically], as a link is: a link
     rolled back leaves its variables' classes and edges apart. *)
  module State = struct
    type t =
      { class_ : Class.t Undoable_union_find.t
      ; edges : Edges.t Undoable_union_find.t
      ; mutable join : bool
      }
  end

  let key : State.t Type_equal.Id.t =
    Type_equal.Id.create ~name:"sub_edges" sexp_of_opaque
  ;;

  let state (var : _ Type.Var.t) = Watcher.find var.watchers key

  let is_join var =
    match state var with
    | Some state -> state.join
    | None -> false
  ;;

  let same_class var other =
    match state var, state other with
    | Some state, Some other ->
      Undoable_union_find.same_class state.class_ other.class_
    | _ -> false
  ;;

  let union (state : State.t) (other : State.t) =
    Undoable_union_find.union state.class_ other.class_ ~f:Class.merge
  ;;

  (* [state]'s variable is bound to [other]'s: their edges are one's. *)
  let merge_edges (state : State.t) (other : State.t) =
    union state other;
    Undoable_union_find.union state.edges other.edges ~f:Edges.merge
  ;;

  let add (state : State.t) edge =
    let { Edges.edges; count } = Undoable_union_find.get state.edges in
    Undoable_union_find.set
      state.edges
      { edges = edge :: edges; count = count + 1 }
  ;;

  (* Drops the members of [var]'s class bound since they joined it. *)
  let prune (var : var) =
    Option.iter (state var) ~f:(fun state ->
      let class_ = Undoable_union_find.get state.class_ in
      let members =
        List.filter class_.members ~f:(fun member ->
          Work.incr work;
          match member.state with
          | Unbound _ -> true
          | Generic | Link _ -> false)
      in
      Undoable_union_find.set
        state.class_
        { class_ with
          members
        ; size = class_.size - (List.length class_.members - List.length members)
        })
  ;;

  (* The unbound variables other than [var] whose structure is to be [var]'s. *)
  let related (var : var) =
    match state var with
    | None -> []
    | Some state ->
      List.filter
        (Undoable_union_find.get state.class_).members
        ~f:(fun member ->
          Work.incr work;
          member.id <> var.id
          &&
          match member.state with
          | Unbound _ -> true
          | Generic | Link _ -> false)
  ;;

  (* Those of [ty]'s unbound variables that are [var] or to have its structure. *)
  let in_ (var : var) ty =
    let found = Int.Table.create () in
    let visit ~guarded:_ (other : var) =
      if (other.id = var.id || same_class var other)
         && not (Hashtbl.mem found other.id)
      then Hashtbl.set found ~key:other.id ~data:other;
      Ok ()
    in
    let ignore ~guarded:_ _ = Ok () in
    let iter : Nothing.t Type.Iter.t =
      { ty = visit; row = ignore; presence = ignore; mode = (fun _ -> Ok ()) }
    in
    match Type.iter_ty iter ty with
    | Ok () -> Hashtbl.data found
    | Error _ -> .
  ;;
end

let rec unify_ty' state ~ty1 ~ty2 : (unit, Unification_error.t) Result.t =
  Work.incr work;
  match ty1, ty2 with
  | ( Type.TVar { id = id1; state = Link _; _ }
    , Type.TVar { id = id2; state = Link _; _ } )
    when State.assume state.State.links id1 id2 -> Ok ()
  | Type.TVar { state = Link _; _ }, Type.TVar { state = Link _; _ } ->
    unify_structure state ~ty1 ~ty2
  | _ when Type.Link_pairs.ty state.State.unaligned ty1 ty2 -> Ok ()
  | _ -> unify_structure state ~ty1 ~ty2

and unify_structure state ~ty1 ~ty2 =
  let written1 = ty1 in
  let written2 = ty2 in
  let ty1 = Type.canonical_ty ty1 in
  let ty2 = Type.canonical_ty ty2 in
  let same_length xs ys : (unit, Unification_error.t) Result.t =
    let length1 = List.length xs in
    let length2 = List.length ys in
    if length1 = length2
    then Ok ()
    else
      Error (Type_mismatch (ty1, ty2, Args_length_mismatch (length1, length2)))
  in
  (* Distinct structures may be equal as the current viewpoint sees them: a
     type the seal of a module it is in hides is what that module defines it
     as. *)
  let or_seen_through error =
    let seen (ty : Type.ty) =
      match ty with
      | TCon (name, args) -> (Fresh.cons state.fresh).seen_through name args
      | _ -> None
    in
    match seen ty1 with
    | Some ty1 -> unify_ty' state ~ty1 ~ty2
    | None ->
      (match seen ty2 with
       | Some ty2 -> unify_ty' state ~ty1 ~ty2
       | None -> Error error)
  in
  match ty1, ty2 with
  | _ when phys_equal ty1 ty2 -> Ok ()
  | _, _ when Type.is_error ty1 -> poison ty2
  | _, _ when Type.is_error ty2 -> poison ty1
  | TCon (name1, args1), TCon (name2, args2) ->
    if not (Canonical_name.equal name1 name2)
    then
      or_seen_through
        (Type_mismatch (ty1, ty2, Base_types_not_equal (name1, name2)))
    else (
      let%bind.Result () = same_length args1 args2 in
      iter2_result args1 args2 ~f:(fun arg1 arg2 ->
        match arg1, arg2 with
        | ATy ty1, ATy ty2 -> unify_ty' state ~ty1 ~ty2
        | ARow row1, ARow row2 -> unify_row' state ~row1 ~row2
        | AMode mode1, AMode mode2 ->
          if Fresh.is_ignoring_modes state.fresh
          then Ok ()
          else
            Mode_arg.equate mode1 mode2
            |> Result.map_error ~f:(fun error ->
              Unification_error.Type_mismatch (ty1, ty2, Modes error))
        | (ATy _ | ARow _ | AMode _), _ ->
          Error (Type_mismatch (ty1, ty2, Mismatch_arg_kind (arg1, arg2)))))
  | TArrow (arg1, res1, modes1), TArrow (arg2, res2, modes2) ->
    let%bind.Result () = unify_ty' state ~ty1:arg1 ~ty2:arg2 in
    let%bind.Result () = unify_ty' state ~ty1:res1 ~ty2:res2 in
    if Fresh.is_ignoring_modes state.fresh
    then Ok ()
    else
      Arrow_modes.equate modes1 modes2
      |> Result.map_error ~f:(fun error ->
        Unification_error.Type_mismatch (ty1, ty2, Modes error))
  | TTuple tys1, TTuple tys2 ->
    let%bind.Result () = same_length tys1 tys2 in
    iter2_all tys1 tys2 ~f:(fun ty1 ty2 -> unify_ty' state ~ty1 ~ty2)
  | ( TCode { inner = inner1; context = row1; mode = mode1 }
    , TCode { inner = inner2; context = row2; mode = mode2 } ) ->
    let%bind.Result () = unify_ty' state ~ty1:inner1 ~ty2:inner2 in
    let%bind.Result () = unify_row' state ~row1 ~row2 in
    if Fresh.is_ignoring_modes state.fresh
    then Ok ()
    else
      Arrow_modes.equate_code mode1 mode2
      |> Result.map_error ~f:(fun error ->
        Unification_error.Type_mismatch (ty1, ty2, Modes error))
  | TCoroutine c1, TCoroutine c2 ->
    let%bind.Result () = unify_ty' state ~ty1:c1.frame ~ty2:c2.frame in
    let%bind.Result () = unify_ty' state ~ty1:c1.arg ~ty2:c2.arg in
    let%bind.Result () = unify_ty' state ~ty1:c1.yield ~ty2:c2.yield in
    let%bind.Result () = unify_ty' state ~ty1:c1.ret ~ty2:c2.ret in
    if Fresh.is_ignoring_modes state.fresh
    then Ok ()
    else
      Coroutine_modes.equate c1.modes c2.modes
      |> Result.map_error ~f:(fun error ->
        Unification_error.Type_mismatch (ty1, ty2, Modes error))
  | TFrame f1, TFrame f2 ->
    if not (Frame_id.equal f1.id f2.id)
    then
      Error (Type_mismatch (ty1, ty2, Distinct_coroutine_frames (f1.id, f2.id)))
    else (
      let%bind.Result () = same_length f1.args f2.args in
      iter2_all f1.args f2.args ~f:(fun ty1 ty2 -> unify_ty' state ~ty1 ~ty2))
  | TRecord { id = id1; row = row1 }, TRecord { id = id2; row = row2 }
  | TVariant { id = id1; row = row1 }, TVariant { id = id2; row = row2 } ->
    if State.assume state.State.nodes id1 id2
    then Ok ()
    else unify_row' state ~row1 ~row2
  | TPackage p1, TPackage p2 ->
    unify_package_sig
      state
      ~outer:(ty1, ty2)
      ~val_ty:(fun state ~mut_:_ t1 t2 -> unify_ty' state ~ty1:t1 ~ty2:t2)
      p1
      p2
  | TImplicit { param = p1; body = b1 }, TImplicit { param = p2; body = b2 } ->
    unify_implicit
      state
      ~outer:(ty1, ty2)
      ~body_ty:(fun state t1 t2 -> unify_ty' state ~ty1:t1 ~ty2:t2)
      p1
      b1
      p2
      b2
  | TVar var1, TVar var2 when phys_equal var1 var2 -> Ok ()
  | TVar ({ state = Unbound _; _ } as var), ty
  | ty, TVar ({ state = Unbound _; _ } as var) ->
    let%bind.Result () = equate_related state var ty in
    let%bind.Result () =
      adjust_binding
        state.State.fresh
        ~active_self:state.State.active_self
        ~rigid_vars:state.State.rigid_vars
        ~iter_paths:(fun f -> Type.iter_scoped_paths_ty ty ~f)
        (fun f -> Type.iter_ty f ty)
        ~id:var.id
        ~rank:(Type.Var.rank_exn var)
        ~in_bounds_of:var.in_bounds_of
        ~occurs:(ATy (TVar var))
        ~rigid_error:(fun () ->
          Unification_error.Type_mismatch (ty1, ty2, Structural_mismatch))
        (ATy ty)
    in
    (* Through an abbreviation, kept for printing. *)
    let rec abbreviation : Type.ty -> _ = function
      | TVar { abbreviation = Some _; _ } as abbreviation -> Some abbreviation
      | TVar { state = Link target; _ } -> abbreviation target
      | _ -> None
    in
    let target =
      abbreviation (if phys_equal ty ty2 then written2 else written1)
      |> Option.value ~default:ty
    in
    link var target ~bound_to:ty ~failed:Type.error
  | TVar { state = Generic; _ }, _ | _, TVar { state = Generic; _ } ->
    Error (Type_mismatch (ty1, ty2, Structural_mismatch))
  | _ -> or_seen_through (Type_mismatch (ty1, ty2, Structural_mismatch))

and unify_implicit
  state
  ~outer:(outer1, outer2)
  ~body_ty
  (p1 : Type.implicit_sig)
  b1
  (p2 : Type.implicit_sig)
  b2
  : (unit, Unification_error.t) Result.t
  =
  let mismatch () =
    Error
      (Unification_error.Type_mismatch (outer1, outer2, Structural_mismatch))
  in
  if (not (Option.equal Canonical_name.equal p1.sig_name p2.sig_name))
     || (not (Canonical_name.Set.equal p1.named_sigs p2.named_sigs))
     || List.length p1.with_types <> List.length p2.with_types
     || List.length p1.sig_types <> List.length p2.sig_types
  then mismatch ()
  else (
    let%bind.Result () =
      iter2_result p1.with_types p2.with_types ~f:(fun w1 w2 ->
        if (not (List.equal String.equal w1.module_path w2.module_path))
           || (not (String.equal w1.name w2.name))
           || List.length w1.params <> List.length w2.params
        then mismatch ()
        else if List.is_empty w1.params
        then unify_ty' state ~ty1:w1.rhs ~ty2:w2.rhs
        else (
          let%bind.Result state', rhs1, rhs2 =
            let map_ty = Int.Table.create () in
            let map_row = Int.Table.create () in
            let map_mode = Int.Table.create () in
            let rigid = ref state.rigid_vars in
            let%map.Result () =
              iter2_result w1.params w2.params ~f:(fun a1 a2 ->
                match a1, a2 with
                | ATy (TVar v1), ATy (TVar v2) ->
                  let shared = Fresh.id state.fresh in
                  let shared_var = Type.Var.create shared Generic in
                  rigid := Set.add !rigid shared;
                  Hashtbl.set map_ty ~key:v1.id ~data:(Type.TVar shared_var);
                  Hashtbl.set map_ty ~key:v2.id ~data:(Type.TVar shared_var);
                  Ok ()
                | ARow (RVar v1), ARow (RVar v2) ->
                  let shared = Fresh.id state.fresh in
                  let shared_var = Type.Var.create shared Generic in
                  rigid := Set.add !rigid shared;
                  Hashtbl.set map_row ~key:v1.id ~data:(Type.RVar shared_var);
                  Hashtbl.set map_row ~key:v2.id ~data:(Type.RVar shared_var);
                  Ok ()
                | AMode (Var m1), AMode (Var m2) ->
                  let shared =
                    Mode.Var.create (Fresh.modes state.fresh) ~rank:0
                  in
                  Hashtbl.set map_mode ~key:(Mode.Var.id m1) ~data:shared;
                  Hashtbl.set map_mode ~key:(Mode.Var.id m2) ~data:shared;
                  Ok ()
                | _ -> mismatch ())
            in
            let mapper : Type.Mapper.t =
              { ty =
                  (fun v ->
                    Hashtbl.find map_ty v.id
                    |> Option.value ~default:(Type.TVar v))
              ; row =
                  (fun v ->
                    Hashtbl.find map_row v.id
                    |> Option.value ~default:(Type.RVar v))
              ; presence = (fun v -> Type.PVar v)
              ; keeps =
                  (fun (type a b) (v : (a, b) Type.Var.t) ->
                    (not (Hashtbl.mem map_ty v.id))
                    && not (Hashtbl.mem map_row v.id))
              ; id = (fun () -> Fresh.id state.fresh)
              ; mode =
                  (fun m ->
                    Hashtbl.find map_mode (Mode.Var.id m)
                    |> Option.value ~default:m)
              }
            in
            ( { state with rigid_vars = !rigid }
            , Type.map_ty mapper w1.rhs
            , Type.map_ty mapper w2.rhs )
          in
          unify_ty' state' ~ty1:rhs1 ~ty2:rhs2))
    in
    let%bind.Result () =
      iter2_result p1.sig_types p2.sig_types ~f:(fun (n1, t1) (n2, t2) ->
        if not (String.equal n1 n2)
        then mismatch ()
        else (
          match t1, t2 with
          | None, None -> Ok ()
          | Some ty1, Some ty2 -> unify_ty' state ~ty1 ~ty2
          | Some _, None | None, Some _ -> mismatch ()))
    in
    let id () = Fresh.id state.State.fresh in
    let shared_id = Fresh.id state.fresh in
    let target = Module_path.self shared_id [] in
    let state' =
      { state with active_self = Set.add state.active_self shared_id }
    in
    let%bind.Result () =
      match p1.inline_sig, p2.inline_sig with
      | None, None -> Ok ()
      | Some s1, Some s2 ->
        let s1' =
          Type.substitute_package_sig_self ~self:p1.self ~target ~id s1
        in
        let s2' =
          Type.substitute_package_sig_self ~self:p2.self ~target ~id s2
        in
        unify_package_sig
          state'
          ~outer:(outer1, outer2)
          ~val_ty:(fun state ~mut_:_ t1 t2 -> unify_ty' state ~ty1:t1 ~ty2:t2)
          s1'
          s2'
      | Some _, None | None, Some _ -> mismatch ()
    in
    let b1' = Type.substitute_package_self ~self:p1.self ~target ~id b1 in
    let b2' = Type.substitute_package_self ~self:p2.self ~target ~id b2 in
    body_ty state' b1' b2')

and unify_package_sig
  state
  ~outer:(outer1, outer2)
  ~val_ty
  (p1 : Type.package_sig)
  (p2 : Type.package_sig)
  : (unit, Unification_error.t) Result.t
  =
  let mismatch () =
    Error
      (Unification_error.Type_mismatch (outer1, outer2, Structural_mismatch))
  in
  let id () = Fresh.id state.State.fresh in
  let%bind.Result state, items1, items2 =
    match p1.self, p2.self with
    | { root = Self id1; segments = [] }, { root = Self id2; segments = [] } ->
      let shared_id = Fresh.id state.fresh in
      let target = Module_path.self shared_id [] in
      let p1' = Type.substitute_package_sig_self ~self:id1 ~target ~id p1 in
      let p2' = Type.substitute_package_sig_self ~self:id2 ~target ~id p2 in
      Ok
        ( { state with active_self = Set.add state.active_self shared_id }
        , p1'.items
        , p2'.items )
    | { root = Self id1; segments = [] }, target ->
      let p1' = Type.substitute_package_sig_self ~self:id1 ~target ~id p1 in
      Ok (state, p1'.items, p2.items)
    | target, { root = Self id2; segments = [] } ->
      let p2' = Type.substitute_package_sig_self ~self:id2 ~target ~id p2 in
      Ok (state, p1.items, p2'.items)
    | s1, s2 ->
      if Module_path.equal s1 s2
      then Ok (state, p1.items, p2.items)
      else mismatch ()
  in
  if List.length items1 <> List.length items2
  then mismatch ()
  else
    iter2_result items1 items2 ~f:(fun item1 item2 ->
      match item1, item2 with
      | ( PType { name = n1; params = params1; kind = k1 }
        , PType { name = n2; params = params2; kind = k2 } ) ->
        if (not (String.equal n1 n2))
           || List.length params1 <> List.length params2
        then mismatch ()
        else
          unify_package_type state ~outer:(outer1, outer2) params1 k1 params2 k2
      | ( PVal
            { name = n1
            ; mut_ = m1
            ; unsized = u1
            ; ty = t1
            ; stage = s1
            ; provenance = pr1
            ; access = a1
            }
        , PVal
            { name = n2
            ; mut_ = m2
            ; unsized = u2
            ; ty = t2
            ; stage = s2
            ; provenance = pr2
            ; access = a2
            } ) ->
        if String.equal n1 n2
           && Bool.equal m1 m2
           && Bool.equal u1 u2
           && Mode.Stage.equal s1 s2
           && Mode.Provenance.equal pr1 pr2
           && Mode.Access.equal a1 a2
        then val_ty state ~mut_:m1 t1 t2
        else mismatch ()
      | ( PException { name = n1; args = args1; modalities = mods1 }
        , PException { name = n2; args = args2; modalities = mods2 } ) ->
        if String.equal n1 n2
           && List.length args1 = List.length args2
           && List.equal Member_modality.equal mods1 mods2
        then
          iter2_result args1 args2 ~f:(fun ty1 ty2 -> unify_ty' state ~ty1 ~ty2)
        else mismatch ()
      | PModule { name = n1; sig_ = s1 }, PModule { name = n2; sig_ = s2 } ->
        if String.equal n1 n2
        then unify_package_sig state ~outer:(outer1, outer2) ~val_ty s1 s2
        else mismatch ()
      | ( PModule_type { name = n1; sig_ = s1 }
        , PModule_type { name = n2; sig_ = s2 } ) ->
        if String.equal n1 n2
        then
          unify_package_sig
            state
            ~outer:(outer1, outer2)
            ~val_ty:(fun state ~mut_:_ t1 t2 -> unify_ty' state ~ty1:t1 ~ty2:t2)
            s1
            s2
        else mismatch ()
      | ( PModule_alias { name = n1; target = t1 }
        , PModule_alias { name = n2; target = t2 } ) ->
        if String.equal n1 n2 && Module_path.equal t1 t2
        then Ok ()
        else mismatch ()
      | ( ( PType _
          | PVal _
          | PException _
          | PModule _
          | PModule_alias _
          | PModule_type _ )
        , _ ) -> mismatch ())

and unify_package_type state ~outer:(outer1, outer2) params1 k1 params2 k2 =
  let mismatch () =
    Error
      (Unification_error.Type_mismatch (outer1, outer2, Structural_mismatch))
  in
  let ty_map1 = Int.Table.create () in
  let ty_map2 = Int.Table.create () in
  let row_map1 = Int.Table.create () in
  let row_map2 = Int.Table.create () in
  let mode_map1 = Int.Table.create () in
  let mode_map2 = Int.Table.create () in
  let rigid_ids = ref state.State.rigid_vars in
  let shared_modes = ref [] in
  let mode_rank = Int.max_value in
  let%bind.Result () =
    iter2_result params1 params2 ~f:(fun p1 p2 ->
      match p1, p2 with
      | Type.ATy (TVar v1), Type.ATy (TVar v2) ->
        let shared = Type.Var.create (Fresh.id state.fresh) Generic in
        rigid_ids := Set.add !rigid_ids shared.id;
        Hashtbl.set ty_map1 ~key:v1.id ~data:(Type.TVar shared);
        Hashtbl.set ty_map2 ~key:v2.id ~data:(Type.TVar shared);
        Ok ()
      | Type.ARow (RVar v1), Type.ARow (RVar v2) ->
        let shared = Type.Var.create (Fresh.id state.fresh) Generic in
        rigid_ids := Set.add !rigid_ids shared.id;
        Hashtbl.set row_map1 ~key:v1.id ~data:(Type.RVar shared);
        Hashtbl.set row_map2 ~key:v2.id ~data:(Type.RVar shared);
        Ok ()
      | Type.AMode (Var m1), Type.AMode (Var m2) ->
        let shared =
          Mode.Var.create (Fresh.modes state.fresh) ~rank:mode_rank
        in
        shared_modes := shared :: !shared_modes;
        Hashtbl.set mode_map1 ~key:(Mode.Var.id m1) ~data:shared;
        Hashtbl.set mode_map2 ~key:(Mode.Var.id m2) ~data:shared;
        Ok ()
      | _ -> mismatch ())
  in
  let make_mapper ty_map row_map mode_map : Type.Mapper.t =
    { ty =
        (fun var ->
          Hashtbl.find ty_map var.id |> Option.value ~default:(Type.TVar var))
    ; row =
        (fun var ->
          Hashtbl.find row_map var.id |> Option.value ~default:(Type.RVar var))
    ; presence = (fun var -> Type.PVar var)
    ; keeps =
        (fun var ->
          not (Hashtbl.mem ty_map var.id || Hashtbl.mem row_map var.id))
    ; id = (fun () -> Fresh.id state.fresh)
    ; mode =
        (fun var ->
          Hashtbl.find mode_map (Mode.Var.id var) |> Option.value ~default:var)
    }
  in
  let map_ty1 ty =
    if Hashtbl.is_empty ty_map1
       && Hashtbl.is_empty row_map1
       && Hashtbl.is_empty mode_map1
    then ty
    else Type.map_ty (make_mapper ty_map1 row_map1 mode_map1) ty
  in
  let map_ty2 ty =
    if Hashtbl.is_empty ty_map2
       && Hashtbl.is_empty row_map2
       && Hashtbl.is_empty mode_map2
    then ty
    else Type.map_ty (make_mapper ty_map2 row_map2 mode_map2) ty
  in
  let state = { state with rigid_vars = !rigid_ids } in
  let check_kind () =
    match k1, k2 with
    | Type.PAbstract, Type.PAbstract -> Ok ()
    | PAlias t1, PAlias t2 ->
      unify_ty' state ~ty1:(map_ty1 t1) ~ty2:(map_ty2 t2)
    | PVariant cs1, PVariant cs2 ->
      if List.length cs1 <> List.length cs2
      then mismatch ()
      else
        iter2_result cs1 cs2 ~f:(fun (n1, args1, mods1) (n2, args2, mods2) ->
          if String.equal n1 n2
             && List.length args1 = List.length args2
             && List.equal Member_modality.equal mods1 mods2
          then
            iter2_result args1 args2 ~f:(fun t1 t2 ->
              unify_ty' state ~ty1:(map_ty1 t1) ~ty2:(map_ty2 t2))
          else mismatch ())
    | PRecord fs1, PRecord fs2 ->
      if List.length fs1 <> List.length fs2
      then mismatch ()
      else
        iter2_result fs1 fs2 ~f:(fun (n1, t1, m1) (n2, t2, m2) ->
          if String.equal n1 n2 && Member_modality.equal m1 m2
          then unify_ty' state ~ty1:(map_ty1 t1) ~ty2:(map_ty2 t2)
          else mismatch ())
    | (PAbstract | PAlias _ | PVariant _ | PRecord _), _ -> mismatch ()
  in
  match !shared_modes with
  | [] -> check_kind ()
  | modes ->
    Mode.Layout.attempt (fun () ->
      let generality = Mode.Var.Generality.take modes ~rank:(mode_rank - 1) in
      let%bind.Result () = check_kind () in
      match Mode.Var.Generality.check generality with
      | Ok () -> Ok ()
      | Error _ -> mismatch ())

(* What is to have [var]'s structure ([Sub_edge.related]) and is in [ty] is made
   equal to [var], as copying [ty]'s structure to it would not end: [var] is
   then in [ty], which the occurs check sees. *)
and equate_related state var ty =
  match Type.canonical_ty ty, Sub_edge.state var with
  | TVar _, _ | _, None -> Ok ()
  | _, Some _ ->
    Sub_edge.in_ var ty
    |> List.fold_result ~init:() ~f:(fun () (other : Sub_edge.var) ->
      if other.id = var.id
      then Ok ()
      else unify_ty' state ~ty1:(TVar other) ~ty2:(TVar var))

and bind_rvar state (var : _ Type.Var.t) row =
  let%bind.Result () =
    adjust_binding
      state.State.fresh
      ~active_self:state.State.active_self
      ~rigid_vars:state.State.rigid_vars
      ~iter_paths:(fun f -> Type.iter_scoped_paths_row row ~f)
      (fun f -> Type.iter_row f row)
      ~id:var.id
      ~rank:(Type.Var.rank_exn var)
      ~in_bounds_of:var.in_bounds_of
      ~occurs:(ARow (RVar var))
      ~rigid_error:(fun () ->
        Unification_error.Row_mismatch (RVar var, row, Structural_mismatch))
      (ARow row)
  in
  let%bind.Result () = link var row ~failed:row in
  let%bind.Result () =
    if var.in_record then in_record' state row ~whole:row else Ok ()
  in
  let bounds = var.bounds in
  Type.Var.set_bounds var [];
  List.fold_result bounds ~init:() ~f:(fun () (bound : Type.bound) ->
    constrain_row'
      state
      ~row
      ~bound:bound.row
      ~shadowed:bound.shadowed
      ~locks:bound.locks
      ~loc:bound.loc
      ~viewpoint:bound.viewpoint)

and in_record' state row ~whole =
  match Type.canonical_row row with
  | REmpty -> Ok ()
  | RExtend (name, _, assigned, _, _, rest) ->
    let%bind.Result () =
      unify_presence' state ~presence1:assigned ~presence2:Type.Absent
      |> on_conflict ~error:(fun () ->
        Unification_error.Assigned_in_record (name, whole))
    in
    in_record' state rest ~whole
  | RVar var ->
    Type.Var.mark_in_record var;
    Ok ()

and unify_row' state ~row1 ~row2 : (unit, Unification_error.t) Result.t =
  if Type.Link_pairs.row state.State.rows row1 row2
  then Ok ()
  else unify_row_structure state ~row1 ~row2

and unify_row_structure state ~row1 ~row2 =
  let row1 = Type.canonical_row row1 in
  let row2 = Type.canonical_row row2 in
  match row1, row2 with
  | REmpty, REmpty -> Ok ()
  | RExtend (x, p1, a1, m1, t1, rest1), c2 ->
    let tail1 = Type.tail_var rest1 in
    let%bind.Result p2, a2, m2, t2, rest2 =
      rewrite
        state
        ~against:row1
        ~whole:c2
        ~with_mode:(Option.is_some m1)
        ?mode:m1
        x
        c2
        ~entry:t1
        ~assigned:a1
    in
    let%bind.Result () =
      match tail1 with
      | Some { state = Link _; _ } ->
        Error (Unification_error.Row_mismatch (row1, row2, Cyclic_row))
      | _ -> Ok ()
    in
    let%bind.Result () =
      unify_presence' state ~presence1:p1 ~presence2:p2
      |> on_conflict ~error:(fun () ->
        Unification_error.Row_mismatch
          (row1, row2, presence_mismatch_reason x ~found:t2))
    in
    let%bind.Result () =
      unify_presence' state ~presence1:a1 ~presence2:a2
      |> on_conflict ~error:(fun () ->
        Unification_error.Row_mismatch (row1, row2, Assigned x))
    in
    let%bind.Result () =
      match Type.canonical_presence p1, m1, m2 with
      | Absent, _, _ | _, None, _ | _, _, None -> Ok ()
      | (Present | PVar _), Some m1, Some m2 ->
        if Fresh.is_ignoring_modes state.fresh
        then Ok ()
        else (
          let write =
            match Type.canonical_presence a1 with
            | Absent -> false
            | Present | PVar _ -> true
          in
          Entry_modes.equate ~write m1 m2
          |> Result.map_error ~f:(fun error ->
            Unification_error.Row_mismatch (row1, row2, Modes (x, error))))
    in
    let%bind.Result () =
      match t2 with
      | None -> Ok ()
      | Some t2 -> unify_if_present' state ~presence:p1 ~ty1:t1 ~ty2:t2
    in
    unify_row' state ~row1:rest1 ~row2:rest2
  | REmpty, RExtend (x, p2, _, _, _, rest2) ->
    let%bind.Result () =
      unify_presence' state ~presence1:Absent ~presence2:p2
      |> on_conflict ~error:(fun () ->
        Unification_error.Row_mismatch (row1, row2, Missing_label x))
    in
    unify_row' state ~row1 ~row2:rest2
  | RVar var1, RVar var2 when phys_equal var1 var2 -> Ok ()
  | RVar ({ state = Unbound _; _ } as var), row
  | row, RVar ({ state = Unbound _; _ } as var) -> bind_rvar state var row
  | RVar { state = Generic | Link _; _ }, _
  | _, RVar { state = Generic | Link _; _ } ->
    Error (Row_mismatch (row1, row2, Structural_mismatch))

(* Finds the first entry for [name], which has no type if [row] lacks [name]
   entirely. A variable tail gets the entry, with type [entry] if given and it
   can be bound there as is: the entry has that type if present, so this is as
   general as a fresh type equal to it if present. Its [assigned] is the one
   given if so (the entry is to be unified with one that has it), else fresh. *)
and rewrite
  ?(with_mode = false)
  ?against
  ?whole
  ?mode
  ?entry
  ?assigned
  state
  name
  (row : Type.row)
  : ( Type.presence
      * Type.presence
      * Entry_modes.t option
      * Type.ty option
      * Type.row
      , Unification_error.t )
      Result.t
  =
  match Type.canonical_row row with
  | REmpty -> Ok (Absent, Absent, None, None, REmpty)
  | RExtend (x, presence, assigned', mode', ty, rest) ->
    (match String.equal x name with
     | true -> Ok (presence, assigned', mode', Some ty, rest)
     | false ->
       let%map.Result presence', assigned'', mode'', ty', rest' =
         rewrite
           ~with_mode
           ?against
           ?whole
           ?mode
           ?entry
           ?assigned
           state
           name
           rest
       in
       ( presence'
       , assigned''
       , mode''
       , ty'
       , Type.RExtend (x, presence, assigned', mode', ty, rest') ))
  | RVar { state = Generic; _ } ->
    Error
      (Unification_error.Row_mismatch
         ( Option.value against ~default:row
         , Option.value whole ~default:row
         , Missing_label name ))
  | RVar var ->
    let rank = Type.Var.rank_exn var in
    let px = Type.PVar (Fresh.var state.fresh ~rank) in
    let ax =
      match assigned with
      | Some assigned when fits_presence assigned ~var -> assigned
      | Some _ | None -> Type.PVar (Fresh.var state.fresh ~rank)
    in
    let mx =
      if var.in_record || not with_mode
      then None
      else (
        let side_for s =
          if fits_mode s ~var
          then s
          else
            Arrow_modes.Side.Var
              (Mode.Var.create (Fresh.modes state.fresh) ~rank)
        in
        Some
          (match mode with
           | Some ({ Entry_modes.read; write } : Entry_modes.t) ->
             Entry_modes.create ~read:(side_for read) ~write:(side_for write)
           | None -> Entry_modes.fresh (Fresh.modes state.fresh) ~rank))
    in
    let tx =
      match entry with
      | Some ty when fits state ty ~var -> ty
      | Some _ | None -> Type.TVar (Fresh.var state.fresh ~rank)
    in
    let rest = Type.RVar (Fresh.var state.fresh ~rank) in
    let%map.Result () =
      bind_rvar state var (RExtend (name, px, ax, mx, tx, rest))
    in
    px, ax, mx, Some tx, rest

and constrain_row' state ~row ~bound ~shadowed ~locks ~loc ~viewpoint =
  match Type.canonical_row row with
  | REmpty -> Ok ()
  | RExtend (name, presence, assigned, mode, ty, rest) ->
    let%bind.Result () =
      match Type.canonical_presence presence with
      | _ when Set.mem shadowed name -> Ok ()
      | Absent -> Ok ()
      | Present | PVar _ ->
        let%bind.Result ( bound_presence
                        , bound_assigned
                        , bound_mode
                        , bound_ty
                        , (_ : Type.row) )
          =
          rewrite
            state
            ~against:row
            ~whole:bound
            ~with_mode:(Option.is_some mode)
            name
            bound
        in
        let%bind.Result () =
          presence_at_most' state ~presence:assigned ~bound:bound_assigned
          |> on_conflict ~error:(fun () ->
            Unification_error.Row_mismatch (row, bound, Assigned name))
        in
        let%bind.Result () =
          presence_at_most' state ~presence ~bound:bound_presence
          |> on_conflict ~error:(fun () ->
            Unification_error.Row_mismatch
              (row, bound, presence_mismatch_reason name ~found:bound_ty))
        in
        let%bind.Result () =
          match mode, bound_mode with
          | Some (inner : Entry_modes.t), Some (outer : Entry_modes.t) ->
            if Fresh.is_ignoring_modes state.fresh
            then Ok ()
            else (
              let read_c : Type.assign_constraint =
                { name
                ; ty
                ; outer = outer.read
                ; inner = inner.read
                ; locks
                ; loc
                ; viewpoint
                }
              in
              let write_c : Type.assign_constraint =
                { name
                ; ty
                ; outer = outer.write
                ; inner = inner.write
                ; locks
                ; loc
                ; viewpoint
                }
              in
              let%bind.Result () =
                apply_lock_chain state ~assign:false read_c
                |> Result.map_error ~f:(fun error ->
                  Unification_error.Row_mismatch
                    (row, bound, Modes (name, error)))
              in
              constrain_if_assigned' state ~assigned write_c
              |> Result.map_error ~f:(fun error ->
                Unification_error.Row_mismatch (row, bound, Modes (name, error))))
          | None, _ | _, None -> Ok ()
        in
        (match bound_ty with
         | None -> Ok ()
         | Some bound_ty ->
           unify_if_present' state ~presence ~ty1:ty ~ty2:bound_ty)
    in
    constrain_row'
      state
      ~row:rest
      ~bound
      ~shadowed:(Set.add shadowed name)
      ~locks
      ~loc
      ~viewpoint
  | RVar var ->
    (match Type.canonical_row bound with
     | RVar var' when phys_equal var var' && List.is_empty locks -> Ok ()
     | _
       when may_be_in_bounds_of (`Row bound) ~bounded:var
            && List.exists var.bounds ~f:(fun bound' ->
              Option.equal Module_path.equal bound'.viewpoint viewpoint
              && Type.same_bound
                   ~same_entry_ty:equal_if_present
                   { row = bound; shadowed; locks; loc; viewpoint }
                   bound') -> Ok ()
     | _ ->
       record_in_bounds_of (fun iter -> Type.iter_row iter bound) (Row_var var);
       Type.Var.add_bound var { row = bound; shadowed; locks; loc; viewpoint };
       Ok ())

(* Binding a variable passes its bounds on to what it is bound to. *)
and unify_presence' state ~presence1 ~presence2
  : (unit, Presence_error.t) Result.t
  =
  match
    Type.canonical_presence presence1, Type.canonical_presence presence2
  with
  | Present, Present | Absent, Absent -> Ok ()
  | Present, Absent | Absent, Present -> Error Conflict
  | PVar var1, PVar var2 when phys_equal var1 var2 -> Ok ()
  | PVar var, presence | presence, PVar var ->
    (match presence with
     | PVar var' ->
       Type.Var.lower_rank var' ~rank:(Type.Var.rank_exn var);
       add_in_bounds_of var' var.in_bounds_of
     | Present | Absent -> ());
    let%bind.Result () =
      link var presence ~failed:presence
      |> Result.map_error ~f:Presence_error.unification
    in
    let bounds = var.bounds in
    Type.Var.set_bounds var [];
    let%map.Result () =
      List.fold_result bounds ~init:() ~f:(fun () -> function
        | At_most bound -> presence_at_most' state ~presence ~bound
        | At_least lower ->
          presence_at_most' state ~presence:lower ~bound:presence
        | If_present (ty1, ty2) ->
          unify_if_present' state ~presence ~ty1 ~ty2
          |> Result.map_error ~f:Presence_error.unification
        | If_assigned assign ->
          constrain_if_assigned' state ~assigned:presence assign
          |> Result.map_error ~f:(fun error ->
            Presence_error.Unification (Bound_var error)))
    in
    (match Type.canonical_presence presence with
     | PVar var -> tidy var
     | Present | Absent -> ())

and presence_at_most' state ~presence ~bound =
  match Type.canonical_presence presence, Type.canonical_presence bound with
  | Absent, _ | _, Present -> Ok ()
  | Present, _ | _, Absent ->
    unify_presence' state ~presence1:presence ~presence2:bound
  | PVar lower, PVar upper when phys_equal lower upper -> Ok ()
  | PVar lower, PVar upper ->
    let has bounds ~side ~(other : (Type.presence, _) Type.Var.t) =
      List.exists bounds ~f:(fun (bound : Type.presence_bound) ->
        match side, bound with
        | `At_most, At_most presence | `At_least, At_least presence ->
          (match Type.canonical_presence presence with
           | PVar var -> phys_equal var other
           | Present | Absent -> false)
        | ( (`At_most | `At_least)
          , (At_most _ | At_least _ | If_present _ | If_assigned _) ) -> false)
    in
    let known =
      if Stdlib.List.compare_lengths lower.bounds upper.bounds <= 0
      then has lower.bounds ~side:`At_most ~other:upper
      else has upper.bounds ~side:`At_least ~other:lower
    in
    if not known
    then (
      Type.Var.add_bound lower (At_most (PVar upper));
      Type.Var.add_bound upper (At_least (PVar lower)));
    Ok ()

(* The types of entries with [presence] matter only if it is [Present], so their
   equality waits until it is known, or is [Absent] if they can't be equal. *)
and unify_if_present' state ~presence ~ty1 ~ty2 =
  if Type.same_ty ty1 ty2
  then Ok ()
  else (
    match Type.canonical_presence presence with
    | Present -> unify_ty' state ~ty1 ~ty2
    | Absent -> Ok ()
    | PVar _ when equal_if_present presence ty1 ty2 -> Ok ()
    | PVar _ when clash ty1 ty2 ->
      unify_presence' state ~presence1:presence ~presence2:Absent
      |> on_conflict ~error:(fun () ->
        Unification_error.Type_mismatch (ty1, ty2, Structural_mismatch))
      |> Result.map_error ~f:(fun error ->
        match unify_ty' state ~ty1 ~ty2 with
        | Ok () -> error
        | Error error -> error)
    | PVar var ->
      Type.Var.add_bound var (If_present (ty1, ty2));
      List.iter [ ty1; ty2 ] ~f:(fun ty ->
        record_in_bounds_of
          (fun iter -> Type.iter_ty iter ty)
          (Presence_var var));
      Ok ())

and constrain_if_assigned' state ~assigned (assign : Type.assign_constraint) =
  if Fresh.is_ignoring_modes state.fresh
  then Ok ()
  else (
    match Type.canonical_presence assigned with
    | Absent -> Ok ()
    | Present -> apply_lock_chain state ~assign:true assign
    | PVar var ->
      if List.exists var.bounds ~f:(function
           | Type.If_assigned assign' ->
             Option.equal Module_path.equal assign.viewpoint assign'.viewpoint
             && Type.same_assign_constraint assign assign'
           | At_most _ | At_least _ | If_present _ -> false)
      then Ok ()
      else (
        Type.Var.add_bound var (If_assigned assign);
        record_in_bounds_of
          (fun iter -> Type.iter_ty iter assign.ty)
          (Presence_var var);
        Ok ()))
;;

(* [lower <= upper]: their structures are unified, but the modes inside them are
   related by their positions' variances. Records, variants and code contexts
   are unified exactly. *)
let modes_error ty1 ty2 error =
  Unification_error.Type_mismatch (ty1, ty2, Modes error)
;;

(* [ty]'s structure with a new variable of [rank] at each mode and type variable
   that [sub_ty] relates by variance, rather than equates: a type every value of
   [ty]'s structure may be used at, if its modes allow. [None] if [ty] has no
   such places. What is shared (through links, or a variable) is copied once, so
   a cycle's copy is a cycle. *)
let fresh_modes_copy fresh ~rank top =
  let ids = Fresh.modes fresh in
  let var () = Mode.Var.create ids ~rank in
  let in_progress = Int.Table.create () in
  let copies = Int.Table.create () in
  let variables = Int.Table.create () in
  (* [top] is shared like what a link points to, as a cycle may come back to it. *)
  let top_key = -1 in
  let rec copy (ty : Type.ty) : Type.ty option =
    match ty with
    | TVar { id; state = Link target; _ } ->
      shared ~key:(if phys_equal target top then top_key else id) target
    | TVar { id; state = Unbound _; _ } ->
      Some
        (Hashtbl.find_or_add variables id ~default:(fun () ->
           Type.TVar (Fresh.var fresh ~rank)))
    | TVar { state = Generic; _ } | TRecord _ | TVariant _ | TCon (_, []) ->
      None
    | TCon (name, args) ->
      let variances =
        match (Fresh.cons fresh).variances name with
        | Some variances when List.length variances = List.length args ->
          variances
        | Some _ | None -> List.map args ~f:(fun _ -> Variance.Invariant)
      in
      let copied =
        List.map2_exn args variances ~f:(fun (arg : Type.arg) variance ->
          match arg, (variance : Variance.t) with
          | _, (Invariant | Bivariant) | ARow _, _ -> None
          | ATy ty, (Covariant | Contravariant) ->
            Option.map (copy ty) ~f:(fun ty -> Type.ATy ty)
          | AMode _, (Covariant | Contravariant) ->
            Some (Type.AMode (Var (var ()))))
      in
      if List.for_all copied ~f:Option.is_none
      then None
      else
        Some
          (TCon
             ( name
             , List.map2_exn args copied ~f:(fun arg copied ->
                 Option.value copied ~default:arg) ))
    | TArrow (arg, res, modes) ->
      Some
        (TArrow
           ( Option.value (copy arg) ~default:arg
           , Option.value (copy res) ~default:res
           , { modes with arg = Var (var ()); res = Var (var ()) } ))
    | TTuple tys ->
      let copied = List.map tys ~f:copy in
      if List.for_all copied ~f:Option.is_none
      then None
      else
        Some
          (TTuple
             (List.map2_exn tys copied ~f:(fun ty copied ->
                Option.value copied ~default:ty)))
    | TCode { inner; context; mode = _ } ->
      Some
        (TCode
           { inner = Option.value (copy inner) ~default:inner
           ; context
           ; mode = Var (var ())
           })
    | TPackage pkg ->
      Option.map (copy_package_sig pkg) ~f:(fun pkg -> Type.TPackage pkg)
    | TImplicit { param; body } ->
      Option.map (copy body) ~f:(fun body -> Type.TImplicit { param; body })
    | TCoroutine { arg; yield; ret; frame; modes = _ } ->
      Some
        (TCoroutine
           { arg = Option.value (copy arg) ~default:arg
           ; yield = Option.value (copy yield) ~default:yield
           ; ret = Option.value (copy ret) ~default:ret
           ; frame
           ; modes =
               { arg = Var (var ()); yield = Var (var ()); ret = Var (var ()) }
           })
    | TFrame _ -> None
  and copy_package_sig (pkg : Type.package_sig) =
    let copied = List.map pkg.items ~f:copy_package_item in
    if List.for_all copied ~f:Option.is_none
    then None
    else
      Some
        { pkg with
          items =
            List.map2_exn pkg.items copied ~f:(fun item copied ->
              Option.value copied ~default:item)
        }
  and copy_package_item (item : Type.package_item) =
    match item with
    | PVal ({ mut_ = false; ty; _ } as v) ->
      Option.map (copy ty) ~f:(fun ty -> Type.PVal { v with ty })
    | PModule { name; sig_ } ->
      Option.map (copy_package_sig sig_) ~f:(fun sig_ ->
        Type.PModule { name; sig_ })
    | PType _
    | PVal { mut_ = true; _ }
    | PException _ | PModule_alias _ | PModule_type _ -> None
  (* Copied once, behind a link of its own, as what a link points to is: a cycle
     back to it while it is copied is to that link. *)
  and shared ~key target =
    match Hashtbl.find copies key, Hashtbl.find in_progress key with
    | Some copied, _ -> copied
    | None, Some (link, used) ->
      used := true;
      Some (Type.TVar link)
    | None, None ->
      let link = Fresh.var fresh ~rank in
      let used = ref false in
      Hashtbl.set in_progress ~key ~data:(link, used);
      let copied =
        match copy target with
        | Some copied ->
          Type.Var.set_state link (Link copied);
          Some (Type.TVar link)
        | None when !used ->
          raise_s
            [%message
              "Unify: a cycle's copy is used, but has nothing to relate"]
        | None -> None
      in
      Hashtbl.remove in_progress key;
      Hashtbl.set copies ~key ~data:copied;
      copied
  in
  match top with
  | _ when Type.is_error top -> None
  | TVar { state = Link _; _ } -> copy top
  | _ -> shared ~key:top_key top
;;

(* What is related has the same structure, so settling or fixing a join fails by
   modes, reported as what binding the variable needs. *)
let as_bound
  : (unit, Unification_error.t) Result.t -> (unit, Unification_error.t) Result.t
  = function
  | Error (Type_mismatch (_, _, Modes error)) -> Error (Bound_var error)
  | result -> result
;;

(* Which of [lower] and [upper] errors name as the expected type: [Upper], but
   in a contravariant position. *)
module Expected = struct
  type t =
    | Lower
    | Upper

  let flip = function
    | Lower -> Upper
    | Upper -> Lower
  ;;
end

(* Relates by variance even while a side is unknown if [join], or either side is
   a join variable ([join_var]): then within it too. *)
let rec sub_ty' state sub ~join ~expected ~lower ~upper
  : (unit, Unification_error.t) Result.t
  =
  Work.incr work;
  let rec is_join : Type.ty -> bool = function
    | TVar ({ state = Link ty; _ } as var) -> Sub_edge.is_join var || is_join ty
    | TVar var -> Sub_edge.is_join var
    | _ -> false
  in
  let join = join || is_join lower || is_join upper in
  if Type.Link_pairs.Directional.ty sub lower upper
  then Ok ()
  else sub_structure state sub ~join ~expected ~lower ~upper

and sub_structure state sub ~join ~expected:side ~lower ~upper =
  let ty1 = Type.canonical_ty lower in
  let ty2 = Type.canonical_ty upper in
  let expected, actual =
    match side with
    | Expected.Lower -> ty1, ty2
    | Upper -> ty2, ty1
  in
  let modes_error error = modes_error expected actual error in
  let co ~lower ~upper = sub_ty' state sub ~join ~expected:side ~lower ~upper in
  let contra ~lower ~upper =
    sub_ty' state sub ~join ~expected:(Expected.flip side) ~lower ~upper
  in
  (* Exact unification, naming the expected type first. *)
  let unify_ty ~lower ~upper =
    match side with
    | Lower -> unify_ty' state ~ty1:lower ~ty2:upper
    | Upper -> unify_ty' state ~ty1:upper ~ty2:lower
  in
  let mode_arg (variance : Variance.t) mode1 mode2 =
    if Fresh.is_ignoring_modes state.fresh
    then Ok ()
    else
      (match variance with
       | Covariant -> Mode_arg.sub ~lower:mode1 ~upper:mode2
       | Contravariant -> Mode_arg.sub ~lower:mode2 ~upper:mode1
       | Invariant | Bivariant ->
         (match side with
          | Lower -> Mode_arg.equate mode1 mode2
          | Upper -> Mode_arg.equate mode2 mode1))
      |> Result.map_error ~f:modes_error
  in
  (* [var], not bound yet, takes [ty]'s structure with modes and variables of
     its own, which [ty]'s are related to by variance: [ty]'s structure equal,
     unless it has nothing to relate, or has [var]'s structure in it. *)
  let bind_copy (var : (Type.ty, Nothing.t) Type.Var.t) ty =
    let has_var = not (List.is_empty (Sub_edge.in_ var ty)) in
    match
      if has_var
      then None
      else fresh_modes_copy state.fresh ~rank:(Type.Var.rank_exn var) ty
    with
    | None -> unify_ty ~lower ~upper
    | Some copy ->
      let%bind.Result () = unify_ty' state ~ty1:(TVar var) ~ty2:copy in
      co ~lower:ty1 ~upper:ty2
  in
  match ty1, ty2 with
  | _ when phys_equal ty1 ty2 -> Ok ()
  | TVar var1, TVar var2 when phys_equal var1 var2 -> Ok ()
  | ( TVar ({ state = Unbound _; _ } as var1)
    , TVar ({ state = Unbound _; _ } as var2) )
    when join -> Ok (add_edge state.fresh var1 var2)
  | TVar _, TVar _ -> unify_ty ~lower ~upper
  | TVar ({ state = Unbound _; _ } as var), _ when join -> bind_copy var ty2
  | _, TVar ({ state = Unbound _; _ } as var) when join -> bind_copy var ty1
  | TCon (name1, args1), TCon (name2, args2)
    when Canonical_name.equal name1 name2
         && List.length args1 = List.length args2 ->
    let%bind.Result known, variances =
      match (Fresh.cons state.fresh).variances name1 with
      | Some variances when List.length variances = List.length args1 ->
        Ok (true, variances)
      | Some variances ->
        Error
          (Unification_error.Type_mismatch
             ( expected
             , actual
             , Args_length_mismatch (List.length variances, List.length args1)
             ))
      | None -> Ok (false, List.map args1 ~f:(fun _ -> Variance.Invariant))
    in
    let unknown_variances : Unification_error.t -> Unification_error.t
      = function
      | Type_mismatch (_, _, Modes error) when not known ->
        Type_mismatch (expected, actual, Unknown_variances (name1, error))
      | error -> error
    in
    Result.map_error ~f:unknown_variances
    @@ iter2_result
         (List.zip_exn args1 args2)
         variances
         ~f:(fun (arg1, arg2) (variance : Variance.t) ->
           match arg1, arg2, variance with
           | ATy lower, ATy upper, Covariant -> co ~lower ~upper
           | ATy upper, ATy lower, Contravariant -> contra ~lower ~upper
           | ATy lower, ATy upper, (Invariant | Bivariant) ->
             unify_ty ~lower ~upper
           | AMode mode1, AMode mode2, variance -> mode_arg variance mode1 mode2
           | ARow row1, ARow row2, _ -> unify_row' state ~row1 ~row2
           | (ATy _ | ARow _ | AMode _), _, _ ->
             Error
               (Type_mismatch (expected, actual, Mismatch_arg_kind (arg1, arg2))))
  | TArrow (arg1, res1, modes1), TArrow (arg2, res2, modes2) ->
    let%bind.Result () = contra ~lower:arg2 ~upper:arg1 in
    let%bind.Result () = co ~lower:res1 ~upper:res2 in
    if Fresh.is_ignoring_modes state.fresh
    then Ok ()
    else
      Arrow_modes.sub ~lower:modes1 ~upper:modes2
      |> Result.map_error ~f:modes_error
  | TTuple tys1, TTuple tys2 when List.length tys1 = List.length tys2 ->
    iter2_all tys1 tys2 ~f:(fun lower upper -> co ~lower ~upper)
  | TCoroutine c1, TCoroutine c2 ->
    let%bind.Result () = unify_ty ~lower:c1.frame ~upper:c2.frame in
    let%bind.Result () = contra ~lower:c2.arg ~upper:c1.arg in
    let%bind.Result () = co ~lower:c1.yield ~upper:c2.yield in
    let%bind.Result () = co ~lower:c1.ret ~upper:c2.ret in
    if Fresh.is_ignoring_modes state.fresh
    then Ok ()
    else
      Coroutine_modes.sub ~lower:c1.modes ~upper:c2.modes
      |> Result.map_error ~f:modes_error
  | ( TCode { inner = inner1; context = row1; mode = mode1 }
    , TCode { inner = inner2; context = row2; mode = mode2 } ) ->
    let%bind.Result () = co ~lower:inner1 ~upper:inner2 in
    let%bind.Result () =
      if Fresh.is_ignoring_modes state.fresh
      then Ok ()
      else (
        let crossing = (Fresh.cons state.fresh).crossing inner1 in
        Arrow_modes.sub_side ~crossing mode1 mode2
        |> Result.map_error ~f:modes_error)
    in
    (match side with
     | Lower -> unify_row' state ~row1 ~row2
     | Upper -> unify_row' state ~row1:row2 ~row2:row1)
  | TPackage p1, TPackage p2 ->
    unify_package_sig
      state
      ~outer:(expected, actual)
      ~val_ty:(fun state ~mut_ t1 t2 ->
        if mut_
        then (
          match side with
          | Lower -> unify_ty' state ~ty1:t1 ~ty2:t2
          | Upper -> unify_ty' state ~ty1:t2 ~ty2:t1)
        else sub_ty' state sub ~join ~expected:side ~lower:t1 ~upper:t2)
      p1
      p2
  | TImplicit { param = p1; body = b1 }, TImplicit { param = p2; body = b2 } ->
    unify_implicit
      state
      ~outer:(expected, actual)
      ~body_ty:(fun state t1 t2 ->
        sub_ty' state sub ~join ~expected:side ~lower:t1 ~upper:t2)
      p1
      b1
      p2
      b2
  | _ -> unify_ty ~lower ~upper

(* [lower <= upper], kept on both until either is bound to a structure, then
   settled as [sub_ty]. *)
and add_edge fresh (lower : Sub_edge.var) (upper : Sub_edge.var) =
  let (lower_state : Sub_edge.State.t) = edges fresh ~join:false lower in
  let (upper_state : Sub_edge.State.t) = edges fresh ~join:false upper in
  Sub_edge.union lower_state upper_state;
  let class_ = Undoable_union_find.get lower_state.class_ in
  if not (Sub_edge.Class.mem_pair class_ ~lower:lower.id ~upper:upper.id)
  then (
    Undoable_union_find.set
      lower_state.class_
      (Sub_edge.Class.add_pair class_ ~lower:lower.id ~upper:upper.id);
    let edge =
      { Sub_edge.lower = TVar lower; upper = TVar upper; settled = false }
    in
    Sub_edge.add lower_state edge;
    Sub_edge.add upper_state edge)

(* [var]'s state, given the watcher keeping it if it has none yet: a join
   variable if [join]. Its edges are settled once [var] is bound to a structure,
   and [var] is [fix]ed if generalized while still unbound. Bound to another
   unbound variable, [var]'s edges become that one's. *)
and edges fresh ~join (var : Sub_edge.var) =
  match Sub_edge.state var with
  | Some state -> state
  | None ->
    let state =
      { Sub_edge.State.class_ =
          Undoable_union_find.create (Sub_edge.Class.create var)
      ; edges = Undoable_union_find.create Sub_edge.Edges.empty
      ; join
      }
    in
    Type.Var.set_watchers
      var
      (Watcher.create
         Sub_edge.key
         state
         ~bind:(fun state ty ->
           match Type.canonical_ty ty with
           | TVar ({ state = Unbound _; _ } as other) ->
             let other_state = edges fresh ~join:state.join other in
             if state.join && not other_state.join
             then
               Mode.Private.Undo.change
                 ~undo:(fun () -> other_state.join <- false)
                 (fun () -> other_state.join <- true);
             Sub_edge.merge_edges state other_state;
             Ok ()
           | _ -> Fresh.settle (fun () -> settle fresh state))
         ~instantiate:(fun (_ : Sub_edge.State.t) ~at:_ -> None)
         ~generalize:(fun (_ : Sub_edge.State.t) -> fix fresh var)
       :: var.watchers);
    state

(* Each edge is settled once: it is in the lists of both its sides, which may be
   one list once merged, and [settled] skips it the second time. All are settled
   even after an error, so each adds what it can, and the first error is the
   bind's. *)
and settle fresh (state : Sub_edge.State.t) =
  let edges = List.rev (Undoable_union_find.get state.edges).edges in
  Undoable_union_find.set state.edges Sub_edge.Edges.empty;
  List.fold edges ~init:(Ok ()) ~f:(fun result (edge : Sub_edge.t) ->
    Work.incr work;
    if edge.settled
    then result
    else (
      Mode.Private.Undo.change
        ~undo:(fun () -> edge.settled <- false)
        (fun () -> edge.settled <- true);
      let settled =
        sub_ty'
          (State.create fresh)
          (Type.Link_pairs.Directional.create ())
          ~join:true
          ~expected:Upper
          ~lower:edge.lower
          ~upper:edge.upper
        |> as_bound
      in
      Result.combine result settled ~ok:Fn.const ~err:Fn.const))

(* All that is to have [var]'s structure is made equal to it: as no use has told
   them apart, one type variable stands for them, as [unify_ty] would have made
   it. *)
and fix fresh var =
  Sub_edge.prune var;
  List.fold (Sub_edge.related var) ~init:(Ok ()) ~f:(fun result other ->
    unify_ty' (State.create fresh) ~ty1:(TVar other) ~ty2:(TVar var)
    |> as_bound
    |> Result.combine result ~ok:Fn.const ~err:Fn.const)
;;

let join_var fresh ~rank =
  let var = Fresh.var fresh ~rank in
  ignore (edges fresh ~join:true var : Sub_edge.State.t);
  var
;;

let fix_join fresh var =
  match var.Type.Var.state, Sub_edge.state var with
  | Unbound _, Some _ -> fix fresh var
  | (Unbound _ | Generic | Link _), _ -> Ok ()
;;

let sub_ty fresh ~lower ~upper =
  sub_ty'
    (State.create fresh)
    (Type.Link_pairs.Directional.create ())
    ~join:false
    ~expected:Upper
    ~lower
    ~upper
;;

let lower_ty ~rank ty =
  match
    Type.iter_ty
      (adjuster
         ~rank
         ~seen:ignore
         ~in_bounds_of:[]
         ~rigid_vars:Int.Set.empty
         ~rigid_error:(fun () ->
           raise_s [%message "lower_ty: unexpected rigid var"]))
      ty
  with
  | Ok () -> ()
  | Error error ->
    raise_s [%message "lower_ty: occurs check" (error : Unification_error.t)]
;;

let check_no_escape ~rank ty =
  Type.iter_scoped_paths_ty
    ty
    ~f:(check_path_escape ~active_self:Int.Set.empty ~rank)
;;

let unify_ty fresh ~ty1 ~ty2 = unify_ty' (State.create fresh) ~ty1 ~ty2
let unify_row fresh ~row1 ~row2 = unify_row' (State.create fresh) ~row1 ~row2

(* Making a presence [Absent] drops its equalities and only makes others
   [Absent], so fails only if one is [Present]. *)
let make_absent fresh presence ~error =
  unify_presence' (State.create fresh) ~presence1:presence ~presence2:Absent
  |> Result.map_error ~f:(fun (_ : Presence_error.t) -> error)
;;

let presence_at_most fresh ~presence ~bound =
  presence_at_most' (State.create fresh) ~presence ~bound
;;

let unify_if_present fresh ~presence ~ty1 ~ty2 =
  unify_if_present' (State.create fresh) ~presence ~ty1 ~ty2
;;

let in_record fresh row = in_record' (State.create fresh) row ~whole:row

let constrain_row
  ?(locks = [])
  ?(loc = Loc.none)
  ?viewpoint
  fresh
  ~row
  ~bound
  ~shadowed
  =
  let viewpoint =
    match viewpoint with
    | Some viewpoint -> viewpoint
    | None -> (Fresh.cons fresh).current_viewpoint ()
  in
  constrain_row'
    (State.create fresh)
    ~row
    ~bound
    ~shadowed
    ~locks
    ~loc
    ~viewpoint
;;

let constrain_if_assigned fresh ~assigned assign =
  constrain_if_assigned' (State.create fresh) ~assigned assign
  |> Result.map_error ~f:(fun error -> Unification_error.Bound_var error)
;;

let present_entry ?(assigned = false) fresh ~row ~name ~rank =
  let state = State.create fresh in
  let%bind.Result presence, assigned', found_mode, found, (_ : Type.row) =
    rewrite state ~with_mode:true name row
  in
  let ty =
    Option.value_or_thunk found ~default:(fun () ->
      Type.TVar (Fresh.var fresh ~rank))
  in
  let mode =
    Option.value_or_thunk found_mode ~default:(fun () ->
      Entry_modes.fresh (Fresh.modes fresh) ~rank)
  in
  let%bind.Result () =
    unify_presence' state ~presence1:Present ~presence2:presence
    |> on_conflict ~error:(fun () ->
      Unification_error.Row_mismatch
        ( RExtend (name, Present, assigned', Some mode, ty, REmpty)
        , row
        , presence_mismatch_reason name ~found ))
  in
  if assigned
  then
    unify_presence' state ~presence1:Present ~presence2:assigned'
    |> on_conflict ~error:(fun () ->
      Unification_error.Row_mismatch
        ( RExtend (name, Present, Present, Some mode, ty, REmpty)
        , row
        , Assigned name ))
    |> Result.map ~f:(fun () -> ty, mode)
  else Ok (ty, mode)
;;

let unify_presence fresh ~presence1 ~presence2 =
  unify_presence' (State.create fresh) ~presence1 ~presence2
;;
