open! Import

(** The declarations that [Type.TCon] names, by canonical name. A program's
    types are only in it if its signature is added, and the prelude's if the
    prelude's is.

    Every signature and declaration added must come from types made by one
    [Fresh.t]: a declaration's parameters and structural types are identified by
    their ids. *)
type t

val empty : t

(** [add_decl t ~name ~decl] adds [decl] under canonical [name]. The first
    declaration of a name added wins. *)
val add_decl : t -> name:Canonical_name.t -> decl:Signature.Type_decl.t -> t

(** [add t ~module_ signature] adds the declarations of [signature], as those of
    the module [module_] (the program's or the prelude's root). The first
    declaration of a name added wins, so add a program's before the prelude's. *)
val add : t -> module_:Module_path.t -> Signature.t -> t

val of_signatures : (Module_path.t * Signature.t) list -> t

(** By canonical name. *)
val find : t -> Canonical_name.t -> Signature.Type_decl.t option
