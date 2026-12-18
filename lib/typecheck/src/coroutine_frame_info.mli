open! Import

(** What a coroutine literal's frame holds ([Frame_decl.t]), for its [Free] and
    [Copy]. *)

type t = Frame_decl.t

(** It captures a [let mut] from outside: the cell is shared, not owned, so a
    copy could not be independent. *)
val captures_cell : t -> bool

(** For an instance of the frame, with [args]: the types of the values it holds
    by value there (not those of [Static] values, nor [Instance]s), with their
    indices in [held]. A frame of other [args] (which no instance has) changes
    no variable. *)
val held_at : t -> Fresh.t -> args:Type.ty list -> (int * Type.ty) list option
