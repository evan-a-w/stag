open! Import
module Repr = Runtime_types.Repr

module Atom = struct
  type t =
    | Bytes of Type.Id.t
    | Fields of Type.Id.t
    | Largest of Type.Id.t
    | Present of Type.Id.t
  [@@deriving compare, equal, sexp_of]

  let var = function
    | Bytes id | Fields id | Largest id | Present id -> id
  ;;
end

module Size = struct
  type t =
    | Const of int
    | Atom of Atom.t
    | Sum of t list
    | Max of t list
    | If_present of Type.Id.t * t
  [@@deriving sexp_of]

  let const = function
    | Const n -> Some n
    | Atom _ | Sum _ | Max _ | If_present _ -> None
  ;;

  let sum sizes =
    let sizes =
      List.concat_map sizes ~f:(function
        | Sum sizes -> sizes
        | size -> [ size ])
    in
    let consts, rest =
      List.partition_map sizes ~f:(function
        | Const n -> First n
        | size -> Second size)
    in
    let total = List.sum (module Int) consts ~f:Fn.id in
    match rest with
    | [] -> Const total
    | [ size ] when total = 0 -> size
    | _ -> Sum ((if total = 0 then [] else [ Const total ]) @ rest)
  ;;

  (* Of no sizes, 0. *)
  let max sizes =
    let sizes =
      List.concat_map sizes ~f:(function
        | Max sizes -> sizes
        | size -> [ size ])
    in
    let consts, rest =
      List.partition_map sizes ~f:(function
        | Const n -> First n
        | size -> Second size)
    in
    let largest = List.fold consts ~init:0 ~f:Int.max in
    match rest with
    | [] -> Const largest
    | [ size ] when largest = 0 -> size
    | _ -> Max ((if largest = 0 then [] else [ Const largest ]) @ rest)
  ;;

  let if_present var size =
    match size with
    | Const 0 -> size
    | _ -> If_present (var, size)
  ;;

  let atoms t =
    let rec go acc = function
      | Const _ -> acc
      | Atom atom -> atom :: acc
      | Sum sizes | Max sizes -> List.fold sizes ~init:acc ~f:go
      | If_present (var, size) -> go (Atom.Present var :: acc) size
    in
    go [] t |> List.rev |> List.stable_dedup ~compare:Atom.compare
  ;;
end

let slot = 8
let header = 16
let object_ sizes = Size.sum (Const header :: sizes)

(* [declared] has the sizes of the [Declared] reprs already sized. *)
let rec size declared (repr : Repr.t) : Size.t =
  let size = size declared in
  match repr with
  | Declared { id; repr } ->
    Repr.memo_declared declared ~id ~f:(fun () -> size repr)
  | Scalar _ | Unit | Ptr -> Const slot
  | Var id -> Atom (Bytes id)
  | Row _ | Maybe _ ->
    raise_s [%message "Js_size: a row's entry outside a row" (repr : Repr.t)]
  | Tuple fields -> Size.sum [ Const slot; object_ (List.map fields ~f:size) ]
  | Record fields ->
    Size.sum [ Const slot; object_ [ fields_of declared fields ] ]
  | Variant cases ->
    Size.sum
      [ Const slot
      ; object_
          [ Const slot
          ; Size.max
              (List.map cases ~f:(fun args -> Size.sum (List.map args ~f:size)))
          ]
      ]
  | Structural_variant cases ->
    Size.sum
      [ Const slot
      ; object_
          [ Const slot; Size.max [ Const slot; largest_of declared cases ] ]
      ]
  | Frame { held; layout = { captures; live }; cases = _ } ->
    let held = Array.of_list held in
    let array indices =
      object_
        (List.map indices ~f:(fun index ->
           match held.(index) with
           | Repr.Frame.Held.Value repr -> size repr
           | Cell | Instance _ | Static -> Const slot))
    in
    (* Its step, state, captures and live values. *)
    Size.sum
      [ Const slot
      ; object_
          [ Const slot
          ; Const slot
          ; Size.sum [ Const slot; array captures ]
          ; Const slot
          ]
      ; Size.max (List.map live ~f:array)
      ]

and entry declared ~row (repr : Repr.t) =
  match repr with
  | Row id -> Size.Atom (row id)
  | Maybe { presence; repr } -> Size.if_present presence (size declared repr)
  | _ -> size declared repr

and fields_of declared entries =
  Size.sum
    (List.map entries ~f:(entry declared ~row:(fun id -> Atom.Fields id)))

and largest_of declared entries =
  Size.max
    (List.map entries ~f:(entry declared ~row:(fun id -> Atom.Largest id)))
;;

let size repr = size (Int.Table.create ()) repr
let fields entries = fields_of (Int.Table.create ()) entries
let largest entries = largest_of (Int.Table.create ()) entries

let bytes repr =
  match Size.const (size repr) with
  | Some bytes -> bytes
  | None -> raise_s [%message "Js_size.bytes: an open repr" (repr : Repr.t)]
;;
