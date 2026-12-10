open! Import

module Modes = struct
  type t =
    { binding : Mode.Const.t
    ; fixed : Mode.Const.t Int.Map.t
    }
  [@@deriving sexp_of]

  let compile_time = { binding = Mode.Const.min; fixed = Int.Map.empty }

  let apply t ty ~id =
    if Map.is_empty t.fixed
    then ty
    else
      Type.fix_modes ty ~id ~fix:(fun var -> Map.find t.fixed (Mode.Var.id var))
  ;;
end

module Entry = struct
  type t =
    | Plain of
        { ty : Type.ty
        ; modes : Modes.t
        }
    | Polymorphic of
        { ty : Type.ty
        ; modes : Modes.t
        ; reaches : (Typed.Ident.t * t) list
        }
  [@@deriving sexp_of]
end

module Capture = struct
  module Kind = struct
    type t =
      | Bound
      | Polymorphic
      | Reached
    [@@deriving sexp_of]
  end

  type t =
    { ident : Typed.Ident.t
    ; ty : Type.ty
    ; modes : Modes.t
    ; kind : Kind.t
    }
  [@@deriving sexp_of]
end

type t = Capture.t list [@@deriving sexp_of]

let of_entries entries =
  let rec entry ~(kind : Capture.Kind.t) (ident, (entry' : Entry.t)) =
    match entry' with
    | Plain { ty; modes } -> [ { Capture.ident; ty; modes; kind } ]
    | Polymorphic { ty; modes; reaches } ->
      { Capture.ident
      ; ty
      ; modes
      ; kind =
          (match kind with
           | Bound -> Polymorphic
           | (Polymorphic | Reached) as kind -> kind)
      }
      :: List.concat_map reaches ~f:(entry ~kind:Reached)
  in
  List.concat_map entries ~f:(entry ~kind:Bound)
;;

let of_bound bound =
  List.map bound ~f:(fun (ident, ty, modes) ->
    { Capture.ident; ty; modes; kind = Bound })
;;

let to_list t = t

let bindings t ~id =
  List.filter_map t ~f:(fun ({ ident; ty; modes; kind } : Capture.t) ->
    match kind with
    | Bound | Polymorphic ->
      Some (ident, Modes.apply modes ty ~id, modes.binding)
    | Reached -> None)
;;

let at_unknown_type t =
  List.filter t ~f:(fun ({ ty; _ } : Capture.t) -> Type.has_weak_variable ty)
  |> List.stable_sort ~compare:(fun (a : Capture.t) (b : Capture.t) ->
    Value_name.compare a.ident.name b.ident.name)
  |> List.hd
;;

let free_locals ~bound ~in_scope body =
  let order = Queue.create () in
  let seen = Typed.Ident.Hash_set.create () in
  let rec scan bound (e : Typed.Expr.t) =
    Typed.Expr.iter_own_refs e ~f:(function
      | Free _ | Binder (Toplevel _) -> ()
      | Binder (Local ident) ->
        if (not (Set.mem bound ident))
           && in_scope ident
           && not (Hash_set.mem seen ident)
        then (
          Hash_set.add seen ident;
          Queue.enqueue order ident));
    Typed.Expr.iter_children e ~f:(fun child sub ->
      let bound = List.fold child.binds ~init:bound ~f:Set.add in
      scan bound sub)
  in
  scan bound body;
  Queue.to_list order
;;

module Instance = struct
  type t =
    { fixes : Type.Id.t -> bool
    ; bounds : Stag_mode.Var.Node.t -> int * int
    }

  let none =
    { fixes = (fun _ -> false)
    ; bounds =
        (fun node ->
          Stag_mode.Var.Node.lower node, Stag_mode.Var.Node.upper node)
    }
  ;;
end

let is_polymorphic ?(instance = Instance.none) ~followed ty =
  followed
  ||
  let generic (var : _ Type.Var.t) =
    match var.state with
    | Generic when not (instance.fixes var.id) -> Error ()
    | Generic | Unbound _ | Link _ -> Ok ()
  in
  Result.is_error
    (Type.iter_ty
       { ty = (fun ~guarded:_ var -> generic var)
       ; row = (fun ~guarded:_ var -> generic var)
       ; presence = (fun ~guarded:_ var -> generic var)
       ; mode =
           (fun var ->
             if not (Stag_mode.Var.is_generic var)
             then Ok ()
             else if List.exists Stag_mode.Axis.Any.all ~f:(fun (T axis) ->
                       let lower, upper =
                         instance.bounds (Stag_mode.Var.node var axis)
                       in
                       lower < upper)
             then Error ()
             else Ok ())
       }
       ty)
;;
