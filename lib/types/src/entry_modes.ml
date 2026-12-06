open! Import

type t =
  { read : Arrow_modes.Side.t
  ; write : Arrow_modes.Side.t
  }

let create ~read ~write = { read; write }
let same_mode side = { read = side; write = side }

let fresh ids ~rank =
  { read = Var (Mode.Var.create ids ~rank)
  ; write = Var (Mode.Var.create ids ~rank)
  }
;;

let equate ?(write = true) a b =
  let%bind.Result () = Arrow_modes.equate_code a.read b.read in
  if write then Arrow_modes.equate_code a.write b.write else Ok ()
;;

let iter_result { read; write } ~(local_ f) =
  match Arrow_modes.iter_side read ~f with
  | Error _ as error -> error
  | Ok () -> Arrow_modes.iter_side write ~f
;;

let exists { read; write } ~(local_ f) =
  Arrow_modes.exists_side read ~f || Arrow_modes.exists_side write ~f
;;

let map ({ read; write } as t) ~f =
  let read' = Arrow_modes.map_side read ~f in
  let write' = Arrow_modes.map_side write ~f in
  if phys_equal read' read && phys_equal write' write
  then t
  else { read = read'; write = write' }
;;

let same ?same_var a b =
  Arrow_modes.same_side ?same_var a.read b.read
  && Arrow_modes.same_side ?same_var a.write b.write
;;
