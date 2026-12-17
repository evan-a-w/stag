open! Import

module Side = struct
  type t =
    | Fixed of Mode.Const.t
    | Var of Mode.Var.t
    | Var_at of
        { var : Mode.Var.t
        ; locality : Mode.Locality.t
        ; why : Mode.Reason.t
        }

  let var = function
    | Fixed _ -> None
    | Var var | Var_at { var; _ } -> Some var
  ;;

  let fix side ~fix =
    match side with
    | Fixed _ -> side
    | Var var ->
      (match fix var with
       | Some const -> Fixed const
       | None -> side)
    | Var_at { var; locality; why = _ } ->
      (match fix var with
       | Some const -> Fixed { const with Mode.Const.locality }
       | None -> side)
  ;;

  let fixed_var_reason =
    Mode.Reason.create "the mode is fixed by a type annotation"
  ;;

  let to_var ids ~rank = function
    | Var var -> var
    | Fixed const ->
      let var = Mode.Var.create ids ~rank in
      Mode.Error.ok_exn (Mode.Var.at_least_const var const fixed_var_reason);
      Mode.Error.ok_exn (Mode.Var.at_most_const var const fixed_var_reason);
      var
    | Var_at { var; locality; why } ->
      let v = Mode.Var.create ids ~rank in
      List.iter Mode.Axis.Any.all ~f:(fun (T axis) ->
        match axis with
        | Locality ->
          Mode.Error.ok_exn (Mode.Var.at_least v Locality locality why);
          Mode.Error.ok_exn (Mode.Var.at_most v Locality locality why)
        | Stage | Provenance | Access | Ownership ->
          Mode.Error.ok_exn (Mode.Var.submode_on v var axis why);
          Mode.Error.ok_exn (Mode.Var.submode_on var v axis why));
      v
  ;;

  module On_axis = struct
    type 'a t =
      | Point of 'a * Mode.Reason.t option
      | Var of Mode.Var.t
  end

  let on_axis (type a) t (axis : a Mode.Axis.t) : a On_axis.t =
    match t, axis with
    | Fixed const, _ -> Point (Mode.Const.get const axis, None)
    | Var var, _ -> Var var
    | Var_at { locality; why; _ }, Locality -> Point (locality, Some why)
    | Var_at { var; _ }, (Stage | Provenance | Access | Ownership) -> Var var
  ;;
end

type t =
  { arg : Side.t
  ; res : Side.t
  ; curry : Side.t
  }

let default_const : Mode.Const.t =
  { stage = Nonportable
  ; provenance = Gc
  ; locality = Global
  ; access = Writable
  ; ownership = Owned
  }
;;

let default_curry_const : Mode.Const.t =
  { default_const with locality = Regional }
;;

let default_curry : Side.t = Fixed default_curry_const

let default =
  { arg = Fixed default_const
  ; res = Fixed default_const
  ; curry = default_curry
  }
;;

let fresh ids ~rank =
  { arg = Var (Mode.Var.create ids ~rank)
  ; res = Var (Mode.Var.create ids ~rank)
  ; curry = Var (Mode.Var.create ids ~rank)
  }
;;

let reason = Mode.Reason.create "the function types are unified"

let fixed_reason =
  Mode.Reason.create
    "a function type fixes it, as the function types are unified"
;;

let curry_reason =
  Mode.Reason.create
    "the function types are unified, including whether their results may take \
     arguments after the region ends (not printed)"
;;

let equate_side (side1 : Side.t) (side2 : Side.t) ~reason =
  match side1, side2 with
  | Var var, Fixed const | Fixed const, Var var ->
    let%bind.Result () = Mode.Var.at_least_const var const fixed_reason in
    Mode.Var.at_most_const var const fixed_reason
  | Var var1, Var var2 -> Mode.Var.equate var1 var2 reason
  | (Fixed _ | Var_at _), _ | Var _, Var_at _ ->
    let on (type a) (axis : a Mode.Axis.t) =
      match Side.on_axis side1 axis, Side.on_axis side2 axis with
      | Point (p1, _), Point (p2, _) -> Mode.Error.equal_on axis p1 p2 reason
      | Var var, Point (p, why) | Point (p, why), Var var ->
        let why = Option.value why ~default:fixed_reason in
        let%bind.Result () = Mode.Var.at_least var axis p why in
        Mode.Var.at_most var axis p why
      | Var var1, Var var2 ->
        let%bind.Result () = Mode.Var.submode_on var1 var2 axis reason in
        Mode.Var.submode_on var2 var1 axis reason
    in
    let%bind.Result () = on Stage in
    let%bind.Result () = on Provenance in
    let%bind.Result () = on Locality in
    on Access
;;

let equate t1 t2 =
  let%bind.Result () = equate_side t1.arg t2.arg ~reason in
  let%bind.Result () = equate_side t1.res t2.res ~reason in
  equate_side t1.curry t2.curry ~reason:curry_reason
;;

let iter_side (side : Side.t) ~(local_ f) =
  match Side.var side with
  | Some var -> f var [@nontail]
  | None -> Ok ()
;;

let iter_result t ~(local_ f) =
  match iter_side t.arg ~f with
  | Error _ as error -> error
  | Ok () ->
    (match iter_side t.res ~f with
     | Error _ as error -> error
     | Ok () -> iter_side t.curry ~f [@nontail])
;;

let code_reason = Mode.Reason.create "the code types are unified"
let equate_code side1 side2 = equate_side side1 side2 ~reason:code_reason

let exists_side (side : Side.t) ~(local_ f) =
  match Side.var side with
  | Some var -> f var [@nontail]
  | None -> false
;;

let exists t ~(local_ f) =
  exists_side t.arg ~f || exists_side t.res ~f || exists_side t.curry ~f
;;

let map_side (side : Side.t) ~f : Side.t =
  match side with
  | Fixed _ -> side
  | Var var ->
    let var' = f var in
    if phys_equal var var' then side else Var var'
  | Var_at at ->
    let var' = f at.var in
    if phys_equal at.var var' then side else Var_at { at with var = var' }
;;

let map t ~f =
  let arg = map_side t.arg ~f in
  let res = map_side t.res ~f in
  let curry = map_side t.curry ~f in
  if phys_equal arg t.arg && phys_equal res t.res && phys_equal curry t.curry
  then t
  else { arg; res; curry }
;;

let same_var a b = Mode.Var.id a = Mode.Var.id b

let same_side ?(same_var = same_var) (a : Side.t) (b : Side.t) =
  match a, b with
  | Fixed a, Fixed b -> Mode.Const.equal a b
  | Var a, Var b -> same_var a b
  | Var_at a, Var_at b ->
    Mode.Locality.equal a.locality b.locality && same_var a.var b.var
  | (Fixed _ | Var _ | Var_at _), _ -> false
;;

let same ?same_var t t' =
  same_side ?same_var t.arg t'.arg
  && same_side ?same_var t.res t'.res
  && same_side ?same_var t.curry t'.curry
;;

let sub_reason =
  Mode.Reason.create
    ~shown:If_alone
    "a function is used at a type with other modes"
;;

let sub_fixed_reason =
  Mode.Reason.create
    "a function type fixes it, as a function is used at a type with other modes"
;;

let sub_side ?(crossing = Mode.Crossing.none) (lower : Side.t) (upper : Side.t) =
  let always : Mode.Crossing.When.t -> Mode.Crossing.When.t = function
    | Always -> Always
    | Never | While_pointer_free _ -> Never
  in
  let crossing : Mode.Crossing.t =
    { stage = always crossing.stage
    ; provenance = always crossing.provenance
    ; locality = always crossing.locality
    ; access = always crossing.access
    ; ownership = always crossing.ownership
    }
  in
  (* Off stage, where crossing is to [portable] only, what crosses is unrelated. *)
  let crossed (type a) (axis : a Mode.Axis.t) =
    let (when_ : Mode.Crossing.When.t) =
      match axis with
      | Stage -> Never
      | Provenance -> crossing.provenance
      | Locality -> crossing.locality
      | Access -> crossing.access
      | Ownership -> crossing.ownership
    in
    match when_ with
    | Always -> true
    | Never | While_pointer_free _ -> false
  in
  let crosses_stage =
    match crossing.stage with
    | Always -> true
    | Never | While_pointer_free _ -> false
  in
  let crosses_any =
    crosses_stage
    || List.exists Mode.Axis.Any.all ~f:(fun (T axis) -> crossed axis)
  in
  match lower, upper with
  | Var var, Fixed const ->
    Mode.Var.at_most_const ~crossing var const sub_fixed_reason
  | Fixed const, Var var when not crosses_any ->
    Mode.Var.at_least_const var const sub_fixed_reason
  | Var lower, Var upper -> Mode.Var.submode ~crossing lower upper sub_reason
  | (Fixed _ | Var_at _), _ | Var _, Var_at _ ->
    let lower_point (type a) (axis : a Mode.Axis.t) (p : a) : a =
      match axis with
      | Stage when crosses_stage -> Mode.Stage.meet p Portable
      | Stage | Provenance | Locality | Access | Ownership -> p
    in
    let on (type a) (axis : a Mode.Axis.t) =
      if crossed axis
      then Ok ()
      else (
        match Side.on_axis lower axis, Side.on_axis upper axis with
        | Point (lower, _), Point (upper, _) ->
          Mode.Error.le_on
            axis
            ~lower:(lower_point axis lower)
            ~upper
            sub_reason
        | Var var, Point (p, why) ->
          Mode.Var.at_most
            ~crossing
            var
            axis
            p
            (Option.value why ~default:sub_fixed_reason)
        | Point (p, why), Var var ->
          Mode.Var.at_least
            var
            axis
            (lower_point axis p)
            (Option.value why ~default:sub_fixed_reason)
        | Var lower, Var upper ->
          Mode.Var.submode_on ~crossing lower upper axis sub_reason)
    in
    let%bind.Result () = on Stage in
    let%bind.Result () = on Provenance in
    let%bind.Result () = on Locality in
    on Access
;;

let sub_curry' ~reason ~fixed_reason (lower : Side.t) (upper : Side.t) =
  match Side.on_axis lower Locality, Side.on_axis upper Locality with
  | Point (lower, _), Point (upper, _) ->
    Mode.Error.le_on Locality ~lower ~upper reason
  | Var var, Point (p, why) ->
    Mode.Var.at_most var Locality p (Option.value why ~default:fixed_reason)
  | Point (p, why), Var var ->
    Mode.Var.at_least var Locality p (Option.value why ~default:fixed_reason)
  | Var lower, Var upper -> Mode.Var.submode_on lower upper Locality reason
;;

let sub_curry lower upper =
  sub_curry' ~reason:sub_reason ~fixed_reason:sub_fixed_reason lower upper
;;

let sub ~lower ~upper =
  let%bind.Result () = sub_side upper.arg lower.arg in
  let%bind.Result () = sub_side lower.res upper.res in
  sub_curry' ~reason:curry_reason ~fixed_reason upper.curry lower.curry
;;

let join_known (const : Mode.Const.t) (side : Side.t) ~var =
  let on (type a) (axis : a Mode.Axis.t) (const : Mode.Const.t) =
    let module C = (val Mode.Axis.chain axis) in
    let joined point =
      Mode.Const.set const axis (C.join (Mode.Const.get const axis) point)
    in
    match Side.on_axis side axis with
    | Point (point, _) -> joined point
    | Var v ->
      let lower, upper = var v in
      let lower = Mode.Const.get lower axis in
      if C.equal lower (Mode.Const.get upper axis) then joined lower else const
  in
  const |> on Stage |> on Provenance |> on Locality |> on Access
;;

let override_known (const : Mode.Const.t) (side : Side.t) ~var =
  let on (type a) (axis : a Mode.Axis.t) (const : Mode.Const.t) =
    let module C = (val Mode.Axis.chain axis) in
    match Side.on_axis side axis with
    | Point (point, _) -> Mode.Const.set const axis point
    | Var v ->
      let lower, upper = var v in
      let lower = Mode.Const.get lower axis in
      if C.equal lower (Mode.Const.get upper axis)
      then Mode.Const.set const axis lower
      else const
  in
  const |> on Stage |> on Provenance |> on Locality |> on Access
;;
