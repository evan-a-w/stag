open! Import

type t =
  { decl : string -> Reflected_decl.Reflection.t Or_error.t
  ; type_path :
      Decl_ref.t -> [ `Prelude of string list | `Program of string list ]
  }
