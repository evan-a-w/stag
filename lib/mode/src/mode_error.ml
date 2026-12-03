open! Import

module Bound = struct
  type t =
    { reason : Reason.t
    ; instance : Loc.t option
    }
  [@@deriving compare, equal, hash, sexp_of]
end

type t =
  | Mismatch :
      { var : int
      ; axis : 'a Axis.t
      ; lower : 'a
      ; upper : 'a
      ; lower_because : Reason.t list
      ; upper_because : Reason.t list
      }
      -> t
  | Unequal :
      { axis : 'a Axis.t
      ; first : 'a
      ; second : 'a
      ; because : Reason.t
      }
      -> t
  | Exceeds :
      { axis : 'a Axis.t
      ; lower : 'a
      ; upper : 'a
      ; because : Reason.t
      }
      -> t
  | Has_pointers :
      { because : Reason.t list
      ; bound : Bound.t
      }
      -> t

type error = t

module Key = struct
  type t =
    | Mismatch of
        { var : int
        ; axis : int
        ; lower : int
        ; upper : int
        ; lower_because : Reason.t list
        ; upper_because : Reason.t list
        }
    | Unequal of
        { axis : int
        ; first : int
        ; second : int
        ; because : Reason.t
        }
    | Exceeds of
        { axis : int
        ; lower : int
        ; upper : int
        ; because : Reason.t
        }
    | Has_pointers of
        { because : Reason.t list
        ; bound : Bound.t
        }
  [@@deriving compare, equal, hash]

  let of_error : error -> t = function
    | Mismatch { var; axis; lower; upper; lower_because; upper_because } ->
      let module C = (val Axis.chain axis) in
      Mismatch
        { var
        ; axis = Axis.Any.index (T axis)
        ; lower = C.index lower
        ; upper = C.index upper
        ; lower_because
        ; upper_because
        }
    | Unequal { axis; first; second; because } ->
      let module C = (val Axis.chain axis) in
      Unequal
        { axis = Axis.Any.index (T axis)
        ; first = C.index first
        ; second = C.index second
        ; because
        }
    | Exceeds { axis; lower; upper; because } ->
      let module C = (val Axis.chain axis) in
      Exceeds
        { axis = Axis.Any.index (T axis)
        ; lower = C.index lower
        ; upper = C.index upper
        ; because
        }
    | Has_pointers { because; bound } -> Has_pointers { because; bound }
  ;;
end

let compare a b = Key.compare (Key.of_error a) (Key.of_error b)
let equal a b = Key.equal (Key.of_error a) (Key.of_error b)
let hash t = Key.hash (Key.of_error t)
let hash_fold_t state t = Key.hash_fold_t state (Key.of_error t)

let sexp_of_t = function
  | Mismatch { var; axis; lower; upper; lower_because; upper_because } ->
    let module C = (val Axis.chain axis) in
    let var = sprintf "m%d" var in
    [%message
      "Mode mismatch"
        (var : string)
        ~axis:(Axis.Any.T axis : Axis.Any.t)
        (lower : C.t)
        (upper : C.t)
        (lower_because : Reason.t list)
        (upper_because : Reason.t list)]
  | Unequal { axis; first; second; because } ->
    let module C = (val Axis.chain axis) in
    [%message
      "Modes unequal"
        ~axis:(Axis.Any.T axis : Axis.Any.t)
        (first : C.t)
        (second : C.t)
        (because : Reason.t)]
  | Exceeds { axis; lower; upper; because } ->
    let module C = (val Axis.chain axis) in
    [%message
      "Mode exceeds"
        ~axis:(Axis.Any.T axis : Axis.Any.t)
        (lower : C.t)
        (upper : C.t)
        (because : Reason.t)]
  | Has_pointers { because; bound } ->
    [%message "Has pointers" (because : Reason.t list) (bound : Bound.t)]
;;

let equal_on (type a) (axis : a Axis.t) (first : a) (second : a) because =
  let module C = (val Axis.chain axis) in
  if C.equal first second
  then Ok ()
  else Error (Unequal { axis; first; second; because })
;;

let le_on (type a) (axis : a Axis.t) ~(lower : a) ~(upper : a) because =
  let module C = (val Axis.chain axis) in
  if C.le lower upper
  then Ok ()
  else Error (Exceeds { axis; lower; upper; because })
;;

let ok_exn = function
  | Ok () -> ()
  | Error t -> raise_s (sexp_of_t t)
;;
