open! Import

type t =
  { schemes : (Canonical_name.t * Type.ty) list
  ; locals : (Module_scope.t * Type.ty) list
  ; mutable uses : Quoted_use.t list
  }

let sexp_of_t { uses; _ } = [%sexp (uses : Quoted_use.t list)]
