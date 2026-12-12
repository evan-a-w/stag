open! Import

(** What the type checker knows of the abstract types it gives meaning to: the
    builtins it declares, and the prelude's abstract types it treats specially.
    Their layouts and reached cells are read from here only.

    (Branch audit-fixes-modules' [Abstract_layout], the parameters an abstract
    type stores by value, is the same kind of table: it belongs here as a field,
    a per-parameter list next to [params].) *)

module Param : sig
  type t =
    | Ty of string
    | Mode of string
  [@@deriving sexp_of]
end

(** Whether a value of the type holds pointers. *)
module Layout : sig
  type t =
    | Pointer_free
    | Has_pointers
  [@@deriving sexp_of]
end

(** Whether a value of the type reaches a cell ([ptr] or [array]: what can be
    written through it, so what its access axis is about). *)
module Cells : sig
  type t =
    | None_reached
    | Reached
    | Of_contents (** Those its argument reaches: [box]'s contents. *)
  [@@deriving sexp_of]
end

module Kind : sig
  type t =
    | Int
    | Bool
    | Char
    | Unit
    | String
    | Exn
    | Exn_tag
    | Error
    | Ptr
    | Array
    | Box
    | Offset
    | Raw_ptr
  [@@deriving sexp_of, equal, compare]
end

module Mode_sugar : sig
  type t =
    { arity : int
    ; default : Mode_arg.Const.t
    }
  [@@deriving sexp_of]
end

type t =
  { name : Canonical_name.t
  ; kind : Kind.t
  ; declared : Param.t list option
  (** The checker declares it, with these parameters; [None]: the prelude does. *)
  ; layout : Layout.t
  ; cells : Cells.t
  ; variances : Variance.t list
  ; mode_sugar : Mode_sugar.t option
  (** Types with [t[.., a @@ m]] sugar and an omitted-mode default. *)
  ; by_value_indirection : bool
  (** Stores its type argument behind a pointer rather than inline by value. *)
  }
[@@deriving sexp_of]

val all : t list

(** The ones the checker declares. *)
val declared : t list

val name : Kind.t -> Canonical_name.t
val find : Canonical_name.t -> t option
val find_kind : Canonical_name.t -> Kind.t option
val by_value_indirection : Canonical_name.t -> bool
