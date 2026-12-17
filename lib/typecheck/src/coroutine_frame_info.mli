open! Import

(** What a coroutine literal's frame holds ([Frame_decl.t]), for its [Free] and
    [Copy]. *)

type t = Frame_decl.t

(** It captures a [let mut] from outside: the cell is shared, not owned, so a
    copy could not be independent. *)
val captures_cell : t -> bool

(** For an instance of the frame, with [args]: the types it holds there, [unit]
    of a [Static] value, which it does not hold. A frame of other [args] (which
    no instance has) changes no variable. *)
val held_at : t -> Fresh.t -> args:Type.ty list -> Type.ty list option

(** Why the frame's ownership can't be [borrowed]: a use of a capture as [owned]
    (returned, yielded, freed or stored), from the error making it so. *)
val owned_use : Mode.Error.t -> string
