open! Import

type t = { mutable next : int }

let create ?(first = 0) () = { next = first }

let next t =
  let stamp = t.next in
  t.next <- stamp + 1;
  stamp
;;

let peek t = t.next
