open! Import

module Pin = struct
  module T = struct
    type t =
      { var : int
      ; axis : int
      }
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Comparable.Make_plain (T)

  let of_node node =
    { var = Mode.Var.Node.var_id node
    ; axis = Mode.Axis.Any.index (Mode.Var.Node.axis node)
    }
  ;;
end

module Point = struct
  type t =
    { node : Mode.Var.Node.t
    ; point : int
    }

  let sexp_of_t { node = _; point } = [%sexp (point : int)]
end

type t =
  { pins : Point.t Pin.Map.t
  ; context : Point.t Pin.Map.t
  ; unpinned_to_lower : bool
  }
[@@deriving sexp_of]

let empty =
  { pins = Pin.Map.empty; context = Pin.Map.empty; unpinned_to_lower = false }
;;

let empty_global = { empty with unpinned_to_lower = true }

let clear_unpinned_to_lower t =
  if t.unpinned_to_lower then { t with unpinned_to_lower = false } else t
;;

let unpinned_to_lower t = t.unpinned_to_lower

let find t pin =
  match Map.find t.pins pin with
  | Some _ as point -> point
  | None -> Map.find t.context pin
;;

let bounds_assuming points node =
  match points with
  | [] -> Mode.Var.Node.lower node, Mode.Var.Node.upper node
  | points ->
    let reason = Mode.Reason.create "the instance has it" in
    (match
       Mode.Var.assuming
         (fun () ->
           List.map points ~f:(fun ({ node; point } : Point.t) ->
             Result.bind
               (Mode.Var.Node.at_least node point reason)
               ~f:(fun () -> Mode.Var.Node.at_most node point reason))
           |> Result.all_unit)
         ~read:(fun () -> Mode.Var.Node.lower node, Mode.Var.Node.upper node)
     with
     | Some bounds -> bounds
     | None ->
       raise_s
         [%message
           "Mode_instance: the points of an instance cannot hold together"
             ~points:
               (List.map points ~f:(fun { node; point } ->
                  ( Mode.Var.Node.var_id node
                  , Mode.Var.Node.axis node
                  , point
                  , Mode.Var.Node.lower node
                  , Mode.Var.Node.upper node ))
                : (int * Mode.Axis.Any.t * int * int * int) list)])
;;

let bounds t node =
  match find t (Pin.of_node node) with
  | Some { point; _ } -> point, point
  | None -> bounds_assuming (Map.data t.pins @ Map.data t.context) node
;;

let nodes var =
  List.map Mode.Axis.Any.all ~f:(fun (T axis) -> Mode.Var.node var axis)
;;

(* The point of a side of the instance on [axis], or [None] to read it from a
   variable. *)
module Side = struct
  type t =
    | Arrow of Arrow_modes.Side.t
    | Mode_arg of Mode_arg.t

  let on_axis (type a) t (axis : a Mode.Axis.t)
    : [ `Point of int | `Var of Mode.Var.t | `None ]
    =
    let index (point : a) =
      let (module C) = Mode.Axis.chain axis in
      `Point (C.index point)
    in
    match t with
    | Arrow side ->
      (match Arrow_modes.Side.on_axis side axis with
       | Point (point, _) -> index point
       | Var var -> `Var var)
    | Mode_arg (Fixed { stage; provenance }) ->
      (match axis with
       | Stage -> index stage
       | Provenance -> index provenance
       | Locality | Access -> `None)
    | Mode_arg (Var var) ->
      (match axis with
       | Stage | Provenance -> `Var var
       | Locality | Access -> `None)
  ;;

  let var = function
    | Arrow side -> Arrow_modes.Side.var side
    | Mode_arg (Fixed _) -> None
    | Mode_arg (Var var) -> Some var
  ;;
end

(* Each mode position of [ty], with that of [other] at the same position, if
   any, in order: once per record or variant node. *)
let walk_pairs ~expand (root : Type.arg) ~other ~f =
  let seen = Hash_set.Poly.create () in
  let rec walk (ty : Type.ty) (other : Type.ty option) =
    let other = Option.map other ~f:Type.canonical_ty in
    match Type.canonical_ty ty, other with
    | TVar _, _ -> ()
    | ( ((TArrow _ | TTuple _ | TCode _ | TRecord _ | TVariant _) as ty)
      , Some (TCon (name', args')) )
      when Option.is_some (expand name' args') -> walk ty (expand name' args')
    | TArrow (a, r, modes), other ->
      let a', r', modes' =
        match other with
        | Some (TArrow (a', r', modes')) -> Some a', Some r', Some modes'
        | _ -> None, None, None
      in
      let side get =
        f
          (Side.Arrow (get modes))
          (Option.map modes' ~f:(fun m -> Side.Arrow (get m)))
      in
      side (fun (m : Arrow_modes.t) -> m.arg);
      side (fun (m : Arrow_modes.t) -> m.res);
      side (fun (m : Arrow_modes.t) -> m.curry);
      walk a a';
      walk r r'
    | TTuple tys, other ->
      let others =
        match other with
        | Some (TTuple tys') when List.length tys = List.length tys' ->
          List.map tys' ~f:Option.some
        | _ -> List.map tys ~f:(fun _ -> None)
      in
      List.iter2_exn tys others ~f:walk
    | (TCon (name, args) as ty), other ->
      (match other with
       | Some (TCon (name', args'))
         when Canonical_name.equal name name'
              && List.length args = List.length args' ->
         List.iter2_exn args args' ~f:(fun arg arg' -> walk_arg arg (Some arg'))
       | Some other ->
         (match expand name args with
          | Some expanded -> walk expanded (Some other)
          | None ->
            (match other with
             | TCon (name', args') ->
               (match expand name' args' with
                | Some expanded' -> walk ty (Some expanded')
                | None -> List.iter args ~f:(fun arg -> walk_arg arg None))
             | _ -> List.iter args ~f:(fun arg -> walk_arg arg None)))
       | None -> List.iter args ~f:(fun arg -> walk_arg arg None))
    | TCode { inner; context; mode }, other ->
      let inner', context', mode' =
        match other with
        | Some (TCode { inner = inner'; context = context'; mode = mode' }) ->
          Some inner', Some context', Some mode'
        | _ -> None, None, None
      in
      f (Arrow mode) (Option.map mode' ~f:(fun m -> Side.Arrow m));
      walk inner inner';
      rows context context'
    | (TRecord { id; row } | TVariant { id; row }), other ->
      if not (Hash_set.mem seen id)
      then (
        Hash_set.add seen id;
        rows
          row
          (match other with
           | Some (TRecord { row; _ } | TVariant { row; _ }) -> Some row
           | _ -> None))
  and walk_arg (arg : Type.arg) (arg' : Type.arg option) =
    match arg, arg' with
    | ATy ty, Some (ATy ty') -> walk ty (Some ty')
    | ATy ty, _ -> walk ty None
    | ARow row, Some (ARow row') -> rows row (Some row')
    | ARow row, _ -> rows row None
    | AMode mode, Some (AMode mode') ->
      f (Mode_arg mode) (Some (Mode_arg mode'))
    | AMode mode, _ -> f (Mode_arg mode) None
  and rows (row : Type.row) (row' : Type.row option) =
    match Type.canonical_row row with
    | RExtend (name, _, _, modes, ty, rest) ->
      let entry =
        let%bind.Option row' in
        let rec find (row' : Type.row) =
          match Type.canonical_row row' with
          | RExtend (name', pres', _, modes', ty', rest') ->
            if String.equal name name'
            then (
              match Type.canonical_presence pres' with
              | Absent -> None
              | Present | PVar _ -> Some (modes', ty'))
            else find rest'
          | REmpty | RVar _ -> None
        in
        find row'
      in
      (match modes with
       | None -> ()
       | Some ({ read; write } : Entry_modes.t) ->
         let modes' = Option.bind entry ~f:fst in
         f
           (Arrow read)
           (Option.map modes' ~f:(fun (m : Entry_modes.t) -> Side.Arrow m.read));
         f
           (Arrow write)
           (Option.map modes' ~f:(fun (m : Entry_modes.t) -> Side.Arrow m.write)));
      walk ty (Option.map entry ~f:snd);
      rows rest row'
    | REmpty | RVar _ -> ()
  in
  walk_arg root other
;;

let vars ty =
  let vars = Queue.create () in
  let (_ : (unit, Nothing.t) Result.t) =
    Type.iter_ty
      { ty = (fun ~guarded:_ _ -> Ok ())
      ; row = (fun ~guarded:_ _ -> Ok ())
      ; presence = (fun ~guarded:_ _ -> Ok ())
      ; mode =
          (fun var ->
            Queue.enqueue vars var;
            Ok ())
      }
      ty
  in
  Queue.to_list vars
;;

let axes ~observed =
  if observed then Mode.Axis.Any.all else [ Mode.Axis.Any.T Locality ]
;;

let least ~observed scheme =
  List.fold (vars scheme) ~init:empty ~f:(fun t var ->
    List.fold
      (List.map (axes ~observed) ~f:(fun (T axis) -> Mode.Var.node var axis))
      ~init:t
      ~f:(fun t node ->
        let pin = Pin.of_node node in
        if Map.mem t.pins pin
        then t
        else (
          let lower, _ = bounds t node in
          { t with
            pins = Map.set t.pins ~key:pin ~data:{ node; point = lower }
          })))
;;

(* What the instance [side] is on [axis], read through [parent]. A variable
   [parent] leaves open is at its least solution, as the checker defaults it,
   but for locality, where code is laid out for the most local it may be, but at
   heap-escaping boundaries. *)
let read ~parent (side : Side.t) (T axis : Mode.Axis.Any.t) =
  match Side.on_axis side axis with
  | `Point point -> Some point
  | `None -> None
  | `Var var ->
    let node = Mode.Var.node var axis in
    let lower, upper = bounds parent node in
    (match axis with
     | Locality
       when not
              (parent.unpinned_to_lower
               && Option.is_none (find parent (Pin.of_node node))) -> Some upper
     | Stage | Provenance | Locality | Access -> Some lower)
;;

let match_ ~expand ~parent ~caller ~nested ~observed ~scheme ~instance =
  let pairs = Queue.create () in
  walk_pairs
    ~expand
    (ATy scheme)
    ~other:(Some (Type.ATy instance))
    ~f:(fun side side' ->
      match Side.var side, side' with
      | Some var, Some side' when Mode.Var.is_generic var ->
        Queue.enqueue pairs (var, side')
      | _ -> ());
  let pairs =
    Queue.to_list pairs
    |> List.filter ~f:(fun (var, side') ->
      (* A nested definition used at its own variable keeps [parent]'s point. *)
      not
        (nested && Option.exists (Side.var side') ~f:(Arrow_modes.same_var var)))
  in
  let context =
    List.fold (vars instance) ~init:Pin.Map.empty ~f:(fun context var ->
      List.fold (nodes var) ~init:context ~f:(fun context node ->
        let pin = Pin.of_node node in
        match find caller pin with
        | Some point -> Map.set context ~key:pin ~data:point
        | None -> context))
  in
  let init =
    if nested
    then (
      let repinned =
        List.map pairs ~f:(fun (var, _) ->
          Mode.Var.Node.var_id (Mode.Var.node var Locality))
        |> Int.Set.of_list
      in
      { pins =
          Map.filter_keys parent.pins ~f:(fun pin ->
            not (Set.mem repinned pin.var))
      ; context =
          Map.merge_skewed parent.context context ~combine:(fun ~key:_ _ c -> c)
      ; unpinned_to_lower = false
      })
    else { empty with context }
  in
  List.fold pairs ~init ~f:(fun t (var, side') ->
    List.fold (axes ~observed) ~init:t ~f:(fun t axis ->
      match read ~parent:caller side' axis with
      | None -> t
      | Some used ->
        let (T axis') = axis in
        let node = Mode.Var.node var axis' in
        let lower, upper = bounds t node in
        { t with
          pins =
            Map.set
              t.pins
              ~key:(Pin.of_node node)
              ~data:{ node; point = Int.max lower (Int.min used upper) }
        }))
;;

module Key = struct
  type t = (Pin.t * int) list [@@deriving compare, equal, hash, sexp_of]

  let empty = []
end

let key t =
  Map.to_alist t.pins |> List.map ~f:(fun (pin, { point; _ }) -> pin, point)
;;

module Resolved = struct
  type t =
    | Point of int
    | Open of int
  [@@deriving compare, equal, hash, sexp_of]
end

let resolve t var (T axis : Mode.Axis.Any.t) ~number =
  let lower, upper = bounds t (Mode.Var.node var axis) in
  if lower = upper
  then Resolved.Point lower
  else if Mode.Var.is_generic var
  then Open (number var)
  else Point lower
;;

module Atoms = struct
  type t = Resolved.t list [@@deriving compare, equal, hash, sexp_of]

  let empty = []
end

let atoms t args =
  let numbers = Int.Table.create () in
  let number var =
    Hashtbl.find_or_add numbers (Mode.Var.id var) ~default:(fun () ->
      Hashtbl.length numbers)
  in
  let atoms = Queue.create () in
  List.iter args ~f:(fun arg ->
    walk_pairs
      ~expand:(fun _ _ -> None)
      arg
      ~other:None
      ~f:(fun side _ ->
        List.iter Mode.Axis.Any.all ~f:(fun (T axis' as axis) ->
          match Side.on_axis side axis' with
          | `None -> ()
          | `Point point -> Queue.enqueue atoms (Resolved.Point point)
          | `Var var -> Queue.enqueue atoms (resolve t var axis ~number))));
  Queue.to_list atoms
;;

let set_point (const : Mode.Const.t) (T axis : Mode.Axis.Any.t) point =
  let (module C) = Mode.Axis.chain axis in
  Mode.Const.set const axis (C.of_index_exn point)
;;

let const t var =
  List.fold_until
    Mode.Axis.Any.all
    ~init:Mode.Const.min
    ~f:(fun const axis ->
      match resolve t var axis ~number:(fun _ -> 0) with
      | Point point -> Continue (set_point const axis point)
      | Open _ -> Stop None)
    ~finish:Option.some
;;

let least_const t var =
  List.fold
    Mode.Axis.Any.all
    ~init:Mode.Const.min
    ~f:(fun const (T axis' as axis) ->
      match resolve t var axis ~number:(fun _ -> 0) with
      | Point point -> set_point const axis point
      | Open _ ->
        set_point const axis (fst (bounds t (Mode.Var.node var axis'))))
;;

let fixed t ty ~polymorphic =
  List.fold (vars ty) ~init:Int.Map.empty ~f:(fun fixed var ->
    let id = Mode.Var.id var in
    if Map.mem fixed id
    then fixed
    else (
      match if polymorphic then const t var else Some (least_const t var) with
      | Some const -> Map.set fixed ~key:id ~data:const
      | None -> fixed))
;;

let binding t mode =
  match mode with
  | Some var -> least_const t var
  | None -> Mode.Const.min
;;
