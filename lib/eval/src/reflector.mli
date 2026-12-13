open! Import

(** What compile-time code reflects on, as seen from where it runs (a splice's
    module). *)
type t =
  { decl : Syntax.Decl_name.t -> Reflected_decl.Reflection.t Or_error.t
  (** [Stag.Type.decl] of the type of this canonical name. *)
  ; type_path :
      Decl_ref.t -> [ `Prelude of string list | `Program of string list ] option
  (** [Stag.Type_ref.path], as [Decl_ref.root_path_opt] but for where it runs:
      within a functor's body or instances, the same in each. *)
  }
