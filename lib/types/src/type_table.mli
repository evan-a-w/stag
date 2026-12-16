open! Import

(** Types as a table of entries referring to each other by index: how code
    values record the exact type of each node (see [docs/plans.md], "Code wire
    format"). A table is one instance of the types of a piece of code: its
    variables are numbered within it, and each [Materialiser] makes them fresh.
    Of a variable only its sharing and kind are kept, not its bounds. *)

module Mode_side : sig
  type t =
    | Fixed of Mode.Const.t
    | Var of int
    | Var_at of int * Mode.Locality.t
    (** The variable on every axis but locality, which is at the point. *)
  [@@deriving compare, equal, sexp_of]
end

module Mode_arg : sig
  type t =
    | Fixed of Mode.Stage.t * Mode.Provenance.t
    | Var of int
  [@@deriving compare, equal, sexp_of]
end

module Arg : sig
  type t =
    | Ty of int
    | Row of int
    | Mode of Mode_arg.t
  [@@deriving compare, equal, sexp_of]
end

module Package_type_kind : sig
  type t =
    | Abstract
    | Alias of int
    | Variant of (string * int list * Member_modality.t list) list
    | Record of (string * int * Member_modality.t) list
  [@@deriving compare, equal, sexp_of]
end

module Package_sig : sig
  type item =
    | Type of
        { name : string
        ; params : Arg.t list
        ; kind : Package_type_kind.t
        }
    | Val of
        { name : string
        ; mut_ : bool
        ; unsized : bool
        ; ty : int
        ; stage : Mode.Stage.t
        ; provenance : Mode.Provenance.t
        ; access : Mode.Access.t
        }
    | Exception of
        { name : string
        ; args : int list
        ; modalities : Member_modality.t list
        }
    | Module of
        { name : string
        ; sig_ : t
        }
    | Module_alias of
        { name : string
        ; target : Module_path.t
        }
    | Module_type of
        { name : string
        ; sig_ : t
        }

  and t =
    { self : Module_path.t
    ; items : item list
    ; name : Canonical_name.t option
    }
  [@@deriving compare, equal, sexp_of]
end

module Entry : sig
  type t =
    | Con of Canonical_name.t * Arg.t list
    | Arrow of
        { arg : int
        ; res : int
        ; arg_mode : Mode_side.t
        ; res_mode : Mode_side.t
        ; curry : Mode_side.t
        }
    | Tuple of int list
    | Coroutine of
        { arg : int
        ; yield : int
        ; ret : int
        ; frame : int
        ; arg_mode : Mode_side.t
        ; yield_mode : Mode_side.t
        ; ret_mode : Mode_side.t
        }
    | Frame of Frame_id.t * int list
    | Code of
        { inner : int
        ; context : int
        ; mode : Mode_side.t
        }
    | Record of int (** Of its row; it may be cyclic through the record. *)
    | Variant of int
    | Package of Package_sig.t
    | Ty_var of int
    | Row_empty
    | Row_extend of
        { label : string
        ; presence : int
        ; assigned : int
        ; modes : (Mode_side.t * Mode_side.t) option (** Read, write. *)
        ; ty : int
        ; rest : int
        }
    | Row_var of int
    | Present
    | Absent
    | Presence_var of int
  [@@deriving compare, equal, sexp_of]
end

type t [@@deriving equal, sexp_of]

val entries : t -> Entry.t array

(** An error unless each of [entries]' references is in range and to an entry of
    the kind it needs, and each cycle of entries passes through a type
    constructor (an application, an arrow, a code type, a record or a variant):
    a table [Materialiser] makes any entry of, as a type. A cycle only through
    tuples, row extensions' rests or presences is no type ([Type.tail_var] of
    such a row would not end). *)
val of_entries : Entry.t array -> t Or_error.t

(** Whether entry [index] is a type's. *)
val is_ty : t -> int -> bool

module Builder : sig
  type table := t
  type t

  val create : unit -> t

  (** The index of [ty]'s entry. A cycle (through a link or a record) refers
      back to the index of the entry it reaches again. *)
  val ty : t -> Type.ty -> int

  (** The table of what was added, each mode variable [fix] gives a point
      written as that point. *)
  val finish : t -> fix:(Mode.Var.t list -> Mode.Const.t Int.Map.t) -> table
end

(** Builds a table's types, with fresh variables. An entry reached again while
    it is made is a fresh variable, linked to the entry once made. *)
module Materialiser : sig
  type table := t
  type t

  val create : table -> Fresh.t -> t

  (** The type of entry [index], which [is_ty]. Variables are made of rank
      [rank] when first met, and are shared by every type of the table. *)
  val ty : t -> int -> rank:Type.Rank.t -> Type.ty
end
