open! Import

module Capture = struct
  module Kind = struct
    type t =
      | Bound
      | Polymorphic
      | Reached
    [@@deriving sexp_of]
  end

  type t =
    { ident : Typed.Ident.t
    ; ty : Type.ty
    ; kind : Kind.t
    }
  [@@deriving sexp_of]
end

(* Latest first. *)
type t = Capture.t list

let sexp_of_t t = [%sexp (List.rev t : Capture.t list)]
let empty = []
let add t capture = capture :: t
let to_list = List.rev
let of_list = List.rev
let append a b = b @ a

let reached t =
  List.map t ~f:(fun (capture : Capture.t) -> { capture with kind = Reached })
;;

let bound t =
  List.filter_map (to_list t) ~f:(fun ({ ident; ty; kind } : Capture.t) ->
    match kind with
    | Bound -> Some (ident, ty)
    | Polymorphic | Reached -> None)
;;

let at_unknown_type t =
  List.find (to_list t) ~f:(fun ({ ty; _ } : Capture.t) ->
    Type.has_weak_variable ty)
;;
