open! Import

type t =
  | Opaque
  | Free
  | Copy
[@@deriving compare, equal, hash, sexp_of]

let allows t kind =
  match t, kind with
  | Copy, (`Copy | `Free) | Free, `Free -> true
  | Free, `Copy | Opaque, (`Copy | `Free) -> false
;;

let to_string = function
  | Opaque -> None
  | Free -> Some "Free"
  | Copy -> Some "Copy"
;;

let of_string = function
  | "Free" -> Some Free
  | "Copy" -> Some Copy
  | _ -> None
;;
