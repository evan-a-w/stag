open! Import

(** The rest of the context of code spliced in a quote, once the splice is
    settled ([Typecheck.pending_splice]): what reaches it later passes through
    to the quote's context. An entry reaching it whose name a local or toplevel
    at the splice would bind is an error, as whether it is bound there would
    depend on what was known when. Kept on the row's variable as a watcher, so
    it is undone as unification is, and lost by its instances: entries of an
    instance, once generalized, are of a caller, and pass through. *)

module Site : sig
  type t =
    { splice : Loc.t
    ; binds : string -> bool
    (** Whether a name written at the splice would be bound there. *)
    }
end

val seal : Type.row -> Site.t -> (unit, Type.unification_error) Result.t
