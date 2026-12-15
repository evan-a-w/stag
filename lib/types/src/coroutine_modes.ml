open! Import

type t =
  { arg : Arrow_modes.Side.t
  ; yield : Arrow_modes.Side.t
  ; ret : Arrow_modes.Side.t
  }

let default =
  { arg = Fixed Arrow_modes.default_const
  ; yield = Fixed Arrow_modes.default_const
  ; ret = Fixed Arrow_modes.default_const
  }
;;

let fresh ids ~rank =
  { arg = Var (Mode.Var.create ids ~rank)
  ; yield = Var (Mode.Var.create ids ~rank)
  ; ret = Var (Mode.Var.create ids ~rank)
  }
;;

let reason = Mode.Reason.create "the coroutine types are unified"

let equate t1 t2 =
  let%bind.Result () = Arrow_modes.equate_side t1.arg t2.arg ~reason in
  let%bind.Result () = Arrow_modes.equate_side t1.yield t2.yield ~reason in
  Arrow_modes.equate_side t1.ret t2.ret ~reason
;;

let sub ~lower ~upper =
  let%bind.Result () = Arrow_modes.sub_side upper.arg lower.arg in
  let%bind.Result () = Arrow_modes.sub_side lower.yield upper.yield in
  Arrow_modes.sub_side lower.ret upper.ret
;;

let iter_result t ~(local_ f) =
  match Arrow_modes.iter_side t.arg ~f with
  | Error _ as error -> error
  | Ok () ->
    (match Arrow_modes.iter_side t.yield ~f with
     | Error _ as error -> error
     | Ok () -> Arrow_modes.iter_side t.ret ~f [@nontail])
;;

let exists t ~(local_ f) =
  Arrow_modes.exists_side t.arg ~f
  || Arrow_modes.exists_side t.yield ~f
  || Arrow_modes.exists_side t.ret ~f
;;

let map t ~f =
  let arg = Arrow_modes.map_side t.arg ~f in
  let yield = Arrow_modes.map_side t.yield ~f in
  let ret = Arrow_modes.map_side t.ret ~f in
  if phys_equal arg t.arg && phys_equal yield t.yield && phys_equal ret t.ret
  then t
  else { arg; yield; ret }
;;

let same ?same_var t t' =
  Arrow_modes.same_side ?same_var t.arg t'.arg
  && Arrow_modes.same_side ?same_var t.yield t'.yield
  && Arrow_modes.same_side ?same_var t.ret t'.ret
;;

let fix t ~fix =
  let arg = Arrow_modes.Side.fix t.arg ~fix in
  let yield = Arrow_modes.Side.fix t.yield ~fix in
  let ret = Arrow_modes.Side.fix t.ret ~fix in
  if phys_equal arg t.arg && phys_equal yield t.yield && phys_equal ret t.ret
  then t
  else { arg; yield; ret }
;;

let unboxed_closure_ret : Arrow_modes.Side.t = Fixed Mode.Const.min
let unboxed_closure ~arg ~yield = { arg; yield; ret = unboxed_closure_ret }
