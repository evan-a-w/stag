open! Import

type t = { mutable decided : Held_members.t option } [@@deriving sexp_of]

let undecided () = { decided = None }
let decided members = { decided = Some members }

let decide t members =
  match t.decided with
  | None -> t.decided <- Some members
  | Some decided ->
    raise_s
      [%message
        "Held_instances.decide: decided already"
          (decided : Held_members.t)
          (members : Held_members.t)]
;;

let decided_exn t =
  match t.decided with
  | Some decided -> decided
  | None -> raise_s [%message "Held_instances: not decided"]
;;

let may_hold t member =
  match t.decided with
  | None -> true
  | Some decided -> Held_members.mem decided member
;;

let holds_exn t member = Held_members.mem (decided_exn t) member
