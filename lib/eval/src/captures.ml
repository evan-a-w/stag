open! Import

module Entry = struct
  type t =
    | Plain of Type.ty
    | Polymorphic of
        { ty : Type.ty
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
    ; kind : Kind.t
    }
  [@@deriving sexp_of]
end

type t = Capture.t list [@@deriving sexp_of]

let of_entries entries =
  let rec entry ~(kind : Capture.Kind.t) (ident, (entry' : Entry.t)) =
    match entry' with
    | Plain ty -> [ { Capture.ident; ty; kind } ]
    | Polymorphic { ty; reaches } ->
      { Capture.ident
      ; ty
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
  List.map bound ~f:(fun (ident, ty) -> { Capture.ident; ty; kind = Bound })
;;

let to_list t = t

let bound t =
  List.filter_map t ~f:(fun ({ ident; ty; kind } : Capture.t) ->
    match kind with
    | Bound -> Some (ident, ty)
    | Polymorphic | Reached -> None)
;;

let at_unknown_type t =
  List.filter t ~f:(fun ({ ty; _ } : Capture.t) -> Type.has_weak_variable ty)
  |> List.stable_sort ~compare:(fun (a : Capture.t) (b : Capture.t) ->
    String.compare a.ident.name b.ident.name)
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

let is_polymorphic ty =
  let generic (var : _ Type.Var.t) =
    match var.state with
    | Generic -> Error ()
    | Unbound _ | Link _ -> Ok ()
  in
  Result.is_error
    (Type.iter_ty
       { ty = (fun ~guarded:_ var -> generic var)
       ; row = (fun ~guarded:_ var -> generic var)
       ; presence = (fun ~guarded:_ var -> generic var)
       ; mode =
           (fun var ->
             let node = Stag_mode.Var.node var Locality in
             if Stag_mode.Var.Node.lower node < Stag_mode.Var.Node.upper node
             then Error ()
             else Ok ())
       }
       ty)
;;
