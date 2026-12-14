open! Import

type 'a field =
  { binder : int
  ; slot_index : int
  ; label : string
  ; signature : Canonical_name.t
  ; value : 'a
  }
[@@deriving sexp_of]

type 'a t =
  { scheme : Type.ty
  ; fields : 'a field list
  }
[@@deriving sexp_of]

(** Each slot's field has its own binder, even if its payload type is identical
    to another field's. The link makes it transparent to unification. *)
val bind
  :  Fresh.t
  -> slot_index:int
  -> label:string
  -> signature:Canonical_name.t
  -> Type.ty
  -> 'a
  -> Type.ty * 'a field

val canonical_fields : 'a field list -> 'a field list

val environment
  :  'a t option
  -> f:('a -> 'b)
  -> (Canonical_name.t * 'b) Int.Map.t

val find
  :  (Canonical_name.t * 'a) Int.Map.t
  -> signature:Canonical_name.t
  -> Type.ty
  -> 'a option
