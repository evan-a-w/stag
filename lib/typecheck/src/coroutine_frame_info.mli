open! Import

(** What a coroutine literal's frame holds, for its [Free] and [Copy]: the
    types, as at the literal, of its frame's arguments (see [Type.TFrame]) and
    of what it keeps between resumes. *)

(** Where each held value is, by its index in [held]: the literal's captures, in
    the order of [Suspension_plan.captures], and what is live across each
    suspension, in the order of [Suspension_plan.suspensions] and their [live]. *)
module Layout : sig
  type t =
    { captures : int list
    ; live : int list list
    }
  [@@deriving sexp_of]
end

type t =
  { frame_args : Type.ty list
  ; held : Type.ty list
  (** Of each local the frame holds (a capture, or live at a suspension), once.
      Their free variables are all in [frame_args]. *)
  ; layout : Layout.t
  ; captures_cell : bool
  (** It captures a [let mut] from outside: the cell is shared, not owned, so a
      copy could not be independent. *)
  }

(** For an instance of the frame, with [args]: the types it holds there. A frame
    of other [args] (which no instance has) changes no variable. *)
val held_at : t -> Fresh.t -> args:Type.ty list -> Type.ty list option
