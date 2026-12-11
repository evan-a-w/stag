open! Import

(** A name in the source resolved to the declaration of a type, module type,
    constructor or field, for tools to follow (eg. the language server's go to
    definition). *)

type t =
  { name : Canonical_name.t (** Canonical. *)
  ; declaration : Loc.t (** Of its declared name. *)
  }
