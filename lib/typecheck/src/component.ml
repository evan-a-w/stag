open! Import

type t =
  { mutable state : state
  ; mutable failed : Error_sink.Reported.t option
  }

and state =
  | Open
  | Merged of t
  | Abandoned
  | Finished

let create () = { state = Open; failed = None }

let rec root t =
  match t.state with
  | Merged into -> root into
  | Open | Abandoned | Finished -> t
;;

let failed t = (root t).failed
let same t u = phys_equal (root t) (root u)

let fail t reported =
  let t = root t in
  if Option.is_none t.failed then t.failed <- Some reported
;;

let is_abandoned t =
  match (root t).state with
  | Abandoned -> true
  | Open | Merged _ | Finished -> false
;;

let is_open t =
  match (root t).state with
  | Open -> true
  | Merged _ | Abandoned | Finished -> false
;;

let set_state t state ~from =
  let t = root t in
  match t.state with
  | Open -> t.state <- state
  | Merged _ | Abandoned | Finished ->
    raise_s [%message "Component: not open" (from : string)]
;;

let merge t ~into =
  let t = root t
  and into = root into in
  if not (phys_equal t into)
  then (
    if Option.is_none into.failed then into.failed <- t.failed;
    set_state t (Merged into) ~from:"merge")
;;

let abandon t = set_state t Abandoned ~from:"abandon"
let finish t = set_state t Finished ~from:"finish"
