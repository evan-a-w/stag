open! Import

let in_spine f x =
  let is_mut (expr : Source.Expr.t) =
    match Source.Expr.view expr with
    | Mut_arg _ -> true
    | _ -> false
  in
  let rec spine (f : Source.Expr.t) =
    match Source.Expr.view f with
    | App (f, x) -> is_mut x || spine f
    | _ -> false
  in
  is_mut x || spine f
;;

module Step = struct
  type t =
    | Field of string
    | Deref
    | Any (** An array element or an offset: overlaps any step. *)

  let overlap t1 t2 =
    match t1, t2 with
    | Any, _ | _, Any | Deref, Deref -> true
    | Field a, Field b -> String.equal a b
    | (Field _ | Deref), _ -> false
  ;;
end

module Place = struct
  type t =
    { root : Typed.Ident.t
    ; steps : Step.t list (** Outermost last. *)
    }

  (* One is a prefix of the other. *)
  let overlap t1 t2 =
    Typed.Ident.equal t1.root t2.root
    &&
    let rec go s1 s2 =
      match s1, s2 with
      | [], _ | _, [] -> true
      | a :: s1, b :: s2 -> Step.overlap a b && go s1 s2
    in
    go t1.steps t2.steps
  ;;
end

(* The place [expr] accesses, if it is one, and the expressions it evaluates to
   reach it (indices and offsets). *)
let rec place (expr : Typed.Expr.t) =
  let step inner step ~also =
    Option.map (place inner) ~f:(fun ((place : Place.t), others) ->
      { place with steps = place.steps @ [ step ] }, also @ others)
  in
  match expr.desc with
  | Var
      ( Bound (Local root | Toplevel root)
      | Persistent (Local root | Toplevel root) ) ->
    Some ({ Place.root; steps = [] }, [])
  | Field (inner, field) ->
    step inner (Field (Typed.Field_ref.name field)) ~also:[]
  | Poly_field (inner, label) -> step inner (Field label) ~also:[]
  | Deref inner -> step inner Deref ~also:[]
  | Index (arr, idx) -> step arr Any ~also:[ idx ]
  | At_offset (inner, offset) -> step inner Any ~also:[ offset ]
  | Addr inner -> place inner
  | _ -> None
;;

(* The places [expr] accesses. *)
let rec accessed (expr : Typed.Expr.t) =
  match place expr with
  | Some (place, others) -> place :: List.concat_map others ~f:accessed
  | None ->
    Typed.Expr.fold_children expr ~init:[] ~f:(fun acc _ child ->
      accessed child @ acc)
;;

let name (place : Place.t) = place.root.name

let check (app : Typed.Expr.t) =
  let rec args (expr : Typed.Expr.t) acc =
    match expr.desc with
    | App (f, x) -> args f (x :: acc)
    | _ -> acc
  in
  let args = args app [] in
  (* Each argument's place passed [mut], and the other places it accesses. *)
  let args =
    List.map args ~f:(fun (arg : Typed.Expr.t) ->
      match arg.desc with
      | Mut_arg inner ->
        (match place inner with
         | Some (place, others) ->
           Some place, List.concat_map others ~f:accessed
         | None -> None, accessed inner)
      | _ -> None, accessed arg)
    |> List.to_array
  in
  let overlapping =
    List.concat_mapi (Array.to_list args) ~f:(fun i (mut_place, _) ->
      match mut_place with
      | None -> []
      | Some mut_place ->
        List.filter_mapi (Array.to_list args) ~f:(fun j (other_mut, others) ->
          if i = j
          then None
          else if j > i
                  && Option.exists other_mut ~f:(fun other ->
                    Place.overlap mut_place other)
          then
            Some
              (sprintf
                 "%s is passed [mut] twice, at overlapping places"
                 (name mut_place))
          else if List.exists others ~f:(Place.overlap mut_place)
          then
            Some
              (sprintf
                 "%s is passed [mut], and another argument accesses an \
                  overlapping place"
                 (name mut_place))
          else None))
  in
  overlapping
;;

let complete (app : Typed.Expr.t) ~final =
  match Type.canonical_ty app.ty with
  | TArrow _ ->
    Error
      "a call with a [mut] argument must be complete: its result can't be a \
       function"
  | TVar _ when final ->
    Error
      "a call with a [mut] argument must be complete: its result can't be of \
       an unknown type, which could be a function"
  | TVar _ -> Ok false
  | _ -> Ok true
;;
