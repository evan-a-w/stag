open! Import

let morphism (axis : Mode.Axis.Any.t) =
  match axis with
  | T Stage | T Provenance -> Some (Mode.Morphism.identity axis)
  | T Locality -> Some Mode.Morphism.release
  | T Access | T Ownership -> None
;;

let floor : Mode.Const.t =
  { Mode.Const.min with stage = Portable; provenance = Gc }
;;

let hold ~held partial reason =
  List.fold_result Mode.Axis.Any.all ~init:() ~f:(fun () axis ->
    match morphism axis with
    | None -> Ok ()
    | Some m -> Mode.Var.relate held m partial reason)
;;

let index (T axis : Mode.Axis.Any.t) (const : Mode.Const.t) =
  let module C = (val Mode.Axis.chain axis) in
  C.index (Mode.Const.get const axis)
;;

let joined axis ~init ~held =
  match morphism axis with
  | None -> init
  | Some m ->
    List.fold held ~init ~f:(fun acc point ->
      Int.max acc (Mode.Morphism.left m point))
;;

let bounds axis ~(held : int option list) =
  let lower =
    joined axis ~init:(index axis floor) ~held:(List.filter_opt held)
  in
  let upper =
    match morphism axis, Option.all held with
    | Some _, Some held ->
      joined axis ~init:(index axis Arrow_modes.default_const) ~held
    | None, _ | _, None -> Mode_node.max axis
  in
  lower, upper
;;

let fixed var any =
  let lower = index any (Mode.Var.lower var) in
  Option.some_if (lower = index any (Mode.Var.upper var)) lower
;;

let known (side : Arrow_modes.Side.t) (T axis as any : Mode.Axis.Any.t) ~var =
  let module C = (val Mode.Axis.chain axis) in
  match Arrow_modes.Side.on_axis side axis with
  | Point (point, _) -> Some (C.index point)
  | Var held -> var held any
;;

let constrain partial ~captured reason =
  List.fold_result Mode.Axis.Any.all ~init:() ~f:(fun () (T axis as any) ->
    let module C = (val Mode.Axis.chain axis) in
    let%bind.Result () =
      match morphism any with
      | None -> Ok ()
      | Some m ->
        List.fold_result captured ~init:() ~f:(fun () side ->
          match Arrow_modes.Side.on_axis side axis with
          | Var held -> Mode.Var.relate held m partial reason
          | Point _ -> Ok ())
    in
    let lower, upper =
      bounds
        any
        ~held:(List.map captured ~f:(fun side -> known side any ~var:fixed))
    in
    let%bind.Result () =
      Mode.Var.at_least partial axis (C.of_index_exn lower) reason
    in
    if upper < Mode_node.max any
    then Mode.Var.at_most partial axis (C.of_index_exn upper) reason
    else Ok ())
;;

let known_upper axis ~held =
  match morphism axis, Option.all held with
  | Some _, Some _ -> Some (snd (bounds axis ~held))
  | None, _ | _, None -> None
;;

let curry ~(upper : Mode.Locality.t) : Mode.Locality.t =
  match upper with
  | Local -> Local
  | Global | Regional -> Arrow_modes.default_curry_const.locality
;;

let unwritten_curry ~held =
  curry ~upper:(Mode.Locality.of_index_exn (snd (bounds (T Locality) ~held)))
;;

let constrain_curry curry ~res reason =
  let on_default (type a) (axis : a Mode.Axis.t) =
    let point = Mode.Const.get Arrow_modes.default_const axis in
    let%bind.Result () = Mode.Var.at_least curry axis point reason in
    Mode.Var.at_most curry axis point reason
  in
  let%bind.Result () = on_default Stage in
  let%bind.Result () = on_default Provenance in
  let%bind.Result () = on_default Access in
  let%bind.Result () = Mode.Var.at_least curry Locality Regional reason in
  let%bind.Result () = Mode.Var.submode_on res curry Locality reason in
  Mode.Var.relate curry Mode.Morphism.join_regional res reason
;;

let curry_reads_back (curry : Arrow_modes.Side.t) ~expected =
  match Arrow_modes.Side.on_axis curry Locality with
  | Point (locality, _) -> Mode.Locality.equal locality expected
  | Var var ->
    Mode.Locality.compare (Mode.Var.lower var).locality expected <= 0
    && Mode.Locality.compare expected (Mode.Var.upper var).locality <= 0
;;
