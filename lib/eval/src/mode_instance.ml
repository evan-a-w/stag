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

let to_lower_unpinned t =
  if t.unpinned_to_lower then t else { t with unpinned_to_lower = true }
;;

let clear_unpinned_to_lower t =
  if t.unpinned_to_lower then { t with unpinned_to_lower = false } else t
;;

let unpinned_to_lower t = t.unpinned_to_lower

let find t pin =
  match Map.find t.pins pin with
  | Some _ as point -> point
  | None -> Map.find t.context pin
;;

let points t = Map.data t.pins @ Map.data t.context

let assert_point ({ node; point } : Point.t) =
  let reason = Mode.Reason.create "the instance has it" in
  Result.bind (Mode.Var.Node.at_least node point reason) ~f:(fun () ->
    Mode.Var.Node.at_most node point reason)
;;

let cannot_hold points =
  raise_s
    [%message
      "Mode_instance: the points of an instance cannot hold together"
        ~points:
          (List.map points ~f:(fun ({ node; point } : Point.t) ->
             ( Mode.Var.Node.var_id node
             , Mode.Var.Node.axis node
             , point
             , Mode.Var.Node.lower node
             , Mode.Var.Node.upper node ))
           : (int * Mode.Axis.Any.t * int * int * int) list)]
;;

(* [f ()] while [points] hold, with what [f] fixes, all then undone. *)
let fixing_all points ~f =
  match
    Mode.Var.assuming
      (fun () -> List.map points ~f:assert_point |> Result.all_unit)
      ~read:f
  with
  | Some result -> result
  | None -> cannot_hold points
;;

let assuming_all points ~f =
  match points with
  | [] -> f ()
  | points -> fixing_all points ~f
;;

let check_connected =
  ref (Option.is_some (Sys.getenv "STAG_CHECK_MODE_CONNECTED"))
;;

let with_connected_checked f =
  let before = !check_connected in
  check_connected := true;
  Exn.protect ~f ~finally:(fun () -> check_connected := before)
;;

let node_bounds node = Mode.Var.Node.lower node, Mode.Var.Node.upper node

(* What [reads]' bounds are once [points] hold, or [None] if they cannot. *)
let bounds_assuming ~reads points =
  Mode.Var.assuming
    (fun () -> List.map points ~f:assert_point |> Result.all_unit)
    ~read:(fun () -> List.map reads ~f:node_bounds)
;;

let connected ~reads points =
  let joined =
    Mode.Var.Node.connected
      ~targets:reads
      points
      ~node:(fun (point : Point.t) -> point.node)
  in
  if !check_connected
  then (
    let all = bounds_assuming ~reads points in
    let some = bounds_assuming ~reads joined in
    if not ([%equal: (int * int) list option] all some)
    then
      raise_s
        [%message
          "Mode_instance: the points joined to what is read imply other bounds \n\
          \           than all of them"
            (all : (int * int) list option)
            (some : (int * int) list option)]);
  joined
;;

(* [f ()] while [points] hold, which are then undone: the bounds of every node
   of [reads] are those [points] imply, as [f] reads them. Only the points
   joined to [reads] by constraints are asserted: no other can change them. *)
let assuming ~reads points ~f =
  match points with
  | [] -> f ()
  | points -> assuming_all (connected ~reads points) ~f
;;

(* As [assuming], with what [f] fixes of [reads] undone too. *)
let fixing ~reads points ~f = fixing_all (connected ~reads points) ~f

(* Within [assuming], [point] fixed too. *)
let fix point =
  match assert_point point with
  | Ok () -> ()
  | Error (_ : Mode.Error.t) -> cannot_hold [ point ]
;;

let bounds t node =
  match find t (Pin.of_node node) with
  | Some { point; _ } -> point, point
  | None -> assuming ~reads:[ node ] (points t) ~f:(fun () -> node_bounds node)
;;

let reading t ~f =
  match points t with
  | [] -> f node_bounds
  | points -> assuming_all points ~f:(fun () -> f node_bounds)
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

(* Each of [nodes] not yet in [pins] fixed to its bound [point_of] gives, once
   those before it are: within [fixing]. *)
let fix_all nodes ~pins ~point_of =
  List.fold nodes ~init:pins ~f:(fun pins (node, x) ->
    let pin = Pin.of_node node in
    if Map.mem pins pin
    then pins
    else (
      let point = { Point.node; point = point_of node x } in
      fix point;
      Map.set pins ~key:pin ~data:point))
;;

let least ~observed scheme =
  let nodes =
    List.concat_map (vars scheme) ~f:(fun var ->
      List.map (axes ~observed) ~f:(fun (T axis) -> Mode.Var.node var axis, ()))
  in
  let pins =
    fixing_all [] ~f:(fun () ->
      fix_all nodes ~pins:Pin.Map.empty ~point_of:(fun node () ->
        Mode.Var.Node.lower node))
  in
  { empty with pins }
;;

(* What the instance [side] is on [axis], read through [parent], within
   [assuming (points parent)]. A variable [parent] leaves open is at its least
   solution, as the checker defaults it, but for locality, where code is laid
   out for the most local it may be, but at heap-escaping boundaries. *)
let read ~parent (side : Side.t) (T axis : Mode.Axis.Any.t) =
  match Side.on_axis side axis with
  | `Point point -> Some point
  | `None -> None
  | `Var var ->
    let node = Mode.Var.node var axis in
    let lower, upper = node_bounds node in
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
  match pairs with
  | [] -> init
  | pairs ->
    let reads =
      List.concat_map pairs ~f:(fun (_, side') ->
        List.filter_map (axes ~observed) ~f:(fun (T axis) ->
          match Side.on_axis side' axis with
          | `Var var -> Some (Mode.Var.node var axis)
          | `Point _ | `None -> None))
    in
    let used =
      assuming ~reads (points caller) ~f:(fun () ->
        List.concat_map pairs ~f:(fun (var, side') ->
          List.filter_map (axes ~observed) ~f:(fun (T axis as any) ->
            read ~parent:caller side' any
            |> Option.map ~f:(fun used -> Mode.Var.node var axis, used))))
    in
    let pins =
      fixing ~reads:(List.map used ~f:fst) (points init) ~f:(fun () ->
        List.fold used ~init:init.pins ~f:(fun pins (node, used) ->
          let lower, upper = node_bounds node in
          let point =
            { Point.node; point = Int.max lower (Int.min used upper) }
          in
          fix point;
          Map.set pins ~key:(Pin.of_node node) ~data:point))
    in
    { init with pins }
;;

module Key = struct
  type t = (Pin.t * int) list [@@deriving compare, equal, hash, sexp_of]

  let empty = []
end

let key t =
  Map.to_alist t.pins |> List.map ~f:(fun (pin, { point; _ }) -> pin, point)
;;

let equal a b =
  let same_points =
    Map.equal (fun (a : Point.t) (b : Point.t) -> a.point = b.point)
  in
  phys_equal a b
  || (Bool.equal a.unpinned_to_lower b.unpinned_to_lower
      && same_points a.pins b.pins
      && same_points a.context b.context)
;;

module Resolved = struct
  type t =
    | Point of int
    | Open of int
  [@@deriving compare, equal, hash, sexp_of]
end

(* Within [assuming]. *)
let resolve var (T axis : Mode.Axis.Any.t) ~number =
  let lower, upper = node_bounds (Mode.Var.node var axis) in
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
  let sides = Queue.create () in
  List.iter args ~f:(fun arg ->
    walk_pairs
      ~expand:(fun _ _ -> None)
      arg
      ~other:None
      ~f:(fun side _ -> Queue.enqueue sides side));
  let on_axes =
    Queue.to_list sides
    |> List.concat_map ~f:(fun side ->
      List.map Mode.Axis.Any.all ~f:(fun (T axis' as axis) ->
        axis, Side.on_axis side axis'))
  in
  let reads =
    List.filter_map on_axes ~f:(fun ((T axis : Mode.Axis.Any.t), on_axis) ->
      match on_axis with
      | `Var var -> Some (Mode.Var.node var axis)
      | `Point _ | `None -> None)
  in
  assuming ~reads (points t) ~f:(fun () ->
    List.filter_map on_axes ~f:(fun (axis, on_axis) ->
      match on_axis with
      | `None -> None
      | `Point point -> Some (Resolved.Point point)
      | `Var var -> Some (resolve var axis ~number)))
;;

let set_point (const : Mode.Const.t) (T axis : Mode.Axis.Any.t) point =
  let (module C) = Mode.Axis.chain axis in
  Mode.Const.set const axis (C.of_index_exn point)
;;

(* Within [assuming]. *)
let const var =
  List.fold_until
    Mode.Axis.Any.all
    ~init:Mode.Const.min
    ~f:(fun const axis ->
      match resolve var axis ~number:(fun _ -> 0) with
      | Point point -> Continue (set_point const axis point)
      | Open _ -> Stop None)
    ~finish:Option.some
;;

(* Within [assuming]. *)
let least_const var =
  List.fold
    Mode.Axis.Any.all
    ~init:Mode.Const.min
    ~f:(fun const (T axis' as axis) ->
      match resolve var axis ~number:(fun _ -> 0) with
      | Point point -> set_point const axis point
      | Open _ ->
        set_point const axis (Mode.Var.Node.lower (Mode.Var.node var axis')))
;;

(* Within [assuming]. *)
let bounds_const var =
  List.fold
    Mode.Axis.Any.all
    ~init:(Mode.Const.min, Mode.Const.max)
    ~f:(fun (lo, hi) (T axis' as axis) ->
      let lower, upper = node_bounds (Mode.Var.node var axis') in
      set_point lo axis lower, set_point hi axis upper)
;;

let fixed t ty ~polymorphic =
  match vars ty with
  | [] -> Int.Map.empty
  | vars ->
    assuming ~reads:(List.concat_map vars ~f:nodes) (points t) ~f:(fun () ->
      List.fold vars ~init:Int.Map.empty ~f:(fun fixed var ->
        let id = Mode.Var.id var in
        if Map.mem fixed id
        then fixed
        else (
          match if polymorphic then const var else Some (least_const var) with
          | Some const -> Map.set fixed ~key:id ~data:const
          | None -> fixed)))
;;

let bounds_fixed t ty =
  match points t with
  | [] -> Int.Map.empty
  | pts ->
    (match vars ty with
     | [] -> Int.Map.empty
     | vars ->
       let raw =
         List.fold vars ~init:Int.Map.empty ~f:(fun raw var ->
           let id = Mode.Var.id var in
           if Map.mem raw id
           then raw
           else
             Map.set raw ~key:id ~data:(Mode.Var.lower var, Mode.Var.upper var))
       in
       assuming ~reads:(List.concat_map vars ~f:nodes) pts ~f:(fun () ->
         List.fold vars ~init:Int.Map.empty ~f:(fun bounds var ->
           let id = Mode.Var.id var in
           if Map.mem bounds id || not (Mode.Var.is_generic var)
           then bounds
           else (
             let lo, hi = bounds_const var in
             if Mode.Const.equal lo hi
             then bounds
             else (
               let raw_lo, raw_hi = Map.find_exn raw id in
               if Mode.Const.equal lo raw_lo && Mode.Const.equal hi raw_hi
               then bounds
               else Map.set bounds ~key:id ~data:(lo, hi))))))
;;

let binding t var =
  assuming ~reads:(nodes var) (points t) ~f:(fun () -> least_const var)
;;

let close t ty ~id =
  let fixed = fixed t ty ~polymorphic:false in
  if Map.is_empty fixed
  then ty
  else Type.fix_modes ty ~id ~fix:(fun var -> Map.find fixed (Mode.Var.id var))
;;
