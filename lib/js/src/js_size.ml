open! Import
module Repr = Runtime_types.Repr

let slot = 8
let header = 16
let object_ sizes = header + List.sum (module Int) sizes ~f:Fn.id

let largest sizes =
  List.max_elt sizes ~compare:Int.compare |> Option.value ~default:0
;;

let bytes repr =
  let declared = Int.Table.create () in
  let rec bytes (repr : Repr.t) =
    match repr with
    | Declared { id; repr } ->
      Repr.memo_declared declared ~id ~f:(fun () -> bytes repr)
    | Scalar _ | Unit | Ptr -> slot
    | Tuple fields | Record fields -> slot + object_ (List.map fields ~f:bytes)
    | Variant cases ->
      slot
      + object_
          [ slot; largest (List.map cases ~f:(List.sum (module Int) ~f:bytes)) ]
    | Structural_variant cases ->
      slot + object_ [ slot; largest (slot :: List.map cases ~f:bytes) ]
    | Frame { held; layout = { captures; live }; cases = _ } ->
      let held = Array.of_list held in
      let array indices =
        object_
          (List.map indices ~f:(fun index ->
             match held.(index) with
             | Repr.Frame.Held.Value repr -> bytes repr
             | Cell | Instance _ | Static -> slot))
      in
      (* Its step, state, captures and live values. *)
      slot
      + object_ [ slot; slot; slot + array captures; slot ]
      + largest (List.map live ~f:array)
  in
  bytes repr
;;
