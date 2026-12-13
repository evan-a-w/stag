open! Import

type t =
  { decl : Syntax.Decl_name.t -> Reflected_decl.Reflection.t Or_error.t
  ; type_path :
      Decl_ref.t -> [ `Prelude of string list | `Program of string list ] option
  }
