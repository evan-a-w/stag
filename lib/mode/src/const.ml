open! Import

type t =
  { stage : Axis.Stage.t
  ; provenance : Axis.Provenance.t
  ; locality : Axis.Locality.t
  ; access : Axis.Access.t
  ; ownership : Axis.Ownership.t
  }
[@@deriving sexp, compare, equal]

let min =
  { stage = Axis.Stage.min
  ; provenance = Axis.Provenance.min
  ; locality = Axis.Locality.min
  ; access = Axis.Access.min
  ; ownership = Axis.Ownership.min
  }
;;

let max =
  { stage = Axis.Stage.max
  ; provenance = Axis.Provenance.max
  ; locality = Axis.Locality.max
  ; access = Axis.Access.max
  ; ownership = Axis.Ownership.max
  }
;;

let le a b =
  Axis.Stage.le a.stage b.stage
  && Axis.Provenance.le a.provenance b.provenance
  && Axis.Locality.le a.locality b.locality
  && Axis.Access.le a.access b.access
  && Axis.Ownership.le a.ownership b.ownership
;;

let join a b =
  { stage = Axis.Stage.join a.stage b.stage
  ; provenance = Axis.Provenance.join a.provenance b.provenance
  ; locality = Axis.Locality.join a.locality b.locality
  ; access = Axis.Access.join a.access b.access
  ; ownership = Axis.Ownership.join a.ownership b.ownership
  }
;;

let meet a b =
  { stage = Axis.Stage.meet a.stage b.stage
  ; provenance = Axis.Provenance.meet a.provenance b.provenance
  ; locality = Axis.Locality.meet a.locality b.locality
  ; access = Axis.Access.meet a.access b.access
  ; ownership = Axis.Ownership.meet a.ownership b.ownership
  }
;;

let get (type a) t (axis : a Axis.t) : a =
  match axis with
  | Stage -> t.stage
  | Provenance -> t.provenance
  | Locality -> t.locality
  | Access -> t.access
  | Ownership -> t.ownership
;;

let set (type a) t (axis : a Axis.t) (point : a) =
  match axis with
  | Stage -> { t with stage = point }
  | Provenance -> { t with provenance = point }
  | Locality -> { t with locality = point }
  | Access -> { t with access = point }
  | Ownership -> { t with ownership = point }
;;
