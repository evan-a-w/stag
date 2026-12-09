open! Import

type t = { instantiate : Type.ty -> Type.ty }

let sexp_of_t (_ : t) = Sexp.Atom "<instance types>"
let as_they_are = { instantiate = Fn.id }
