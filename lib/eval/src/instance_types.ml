open! Import

type t =
  { instantiate : Type.ty -> Type.ty
  ; fix : Mode.Var.t list -> Mode.Const.t Int.Map.t
  }

let sexp_of_t (_ : t) = Sexp.Atom "<instance types>"
let as_they_are = { instantiate = Fn.id; fix = (fun _ -> Int.Map.empty) }
