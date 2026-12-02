open! Import

type t = { mutable next : int }

let create ?(first = 0) () = { next = first }

let next t =
  let id = t.next in
  t.next <- id + 1;
  id
;;

let peek t = t.next
