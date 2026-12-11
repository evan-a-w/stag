open! Import

(** The names of a file's syntax, classified by where they are written. *)

module Kind : sig
  type t =
    | Module
    | Module_type
    | Type (** A declared type, in a type expression or declaration. *)
    | Constructor (** Also of an exception. *)
    | Field
    | Poly_field (** Of a polymorphic record. *)
    | Poly_tag (** Of a polymorphic variant. *)
    | Value (** A variable used. *)
    | Forgotten (** A name in [forget x in ...]. *)
    | Let of { is_function : bool } (** A [let]'s name. *)
    | Parameter
    | Pattern_var
  [@@deriving sexp_of, equal]
end

module Occurrence : sig
  type t =
    { loc : Loc.t
    (** Of the whole path, eg. [M.N.x], whose last name is of [kind] and the
        others modules. *)
    ; kind : Kind.t
    ; path : string list
    ; declaration : bool
    ; quoted : bool
    (** In a struct quote, so resolved where the declarations are spliced, not
        here. *)
    }
  [@@deriving sexp_of]
end

(** Whether a syntactic type expression is an arrow type (possibly wrapped in
    modes, modalities, constraints, bounds or recursion). *)
val is_function_type : Syntax.Type_expr.t -> bool

(** The occurrences in [toplevels], in no particular order, and in the inline
    expansions [walk_expansion] accepts (by default, all). *)
val of_toplevels
  :  ?walk_expansion:(Syntax.Toplevel.t list Located.t -> bool)
  -> Syntax.Toplevel.t list
  -> Occurrence.t list

(** The occurrences in a module type. *)
val of_module_type : Syntax.Module_type.t -> Occurrence.t list

(** The occurrences in an interface file. *)
val of_interface : Interface.t -> Occurrence.t list
