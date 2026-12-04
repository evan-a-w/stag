open! Import

(** How a written type's modes relate to those of what it describes, which
    decides what a side written without a mode reads back as: printing and
    elaborating a type agree through it. *)
type t =
  | Submode
  (** A value's: what it describes may be below what is written, so an
      unwritten side of a type that crosses modes is as general as a variable. *)
  | Equal
  (** A code context entry's, which unifying equates with the entry it
      describes, so no mode crosses, and an unwritten curried arrow's curry is
      any, as the implementation's is never printed. *)
[@@deriving sexp_of, equal]

(** Within a row: [Equal] for a code context's entries. *)
val of_row : t -> context:bool -> t

(** Whether an unwritten side of a type crossing a mode reads back as general as
    a variable on that mode. *)
val crosses : t -> bool

(** Whether an unwritten curry reads back as any. *)
val unwritten_curry_is_any : t -> bool
