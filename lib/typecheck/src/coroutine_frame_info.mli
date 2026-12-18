open! Import

(** What a coroutine literal's frame holds ([Frame_decl.t]), for its [Free] and
    [Copy]. *)

type t = Frame_decl.t

(** It captures a [let mut] from outside: the cell is shared, not owned, so a
    copy could not be independent. *)
val captures_cell : t -> bool

(** For an instance of the frame, with [args]: the types it holds there, [unit]
    as a placeholder for each slot without an owned value. A frame of other
    [args] (which no instance has) changes no variable. *)
val held_at : t -> Fresh.t -> args:Type.ty list -> Type.ty list option
