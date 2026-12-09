open! Import

(** The rest of the context of code spliced in a quote, once the splice is
    settled ([Typecheck.pending_splice]): what reaches it later passes through
    to the quote's context. An entry reaching it whose name a local or toplevel
    at the splice would bind is an error, as whether it is bound there would
    depend on what was known when. Kept on the row's variable as a watcher, so
    it is undone as unification is, and lost by its instances: entries of an
    instance, once generalized, are of a caller, and pass through. A scheme
    reopened in place ([Scheme.reopen]) keeps it: what refines the scheme then
    is from outside the definition.

    Whether a toplevel binds a name depends on what the includes of its module
    generate, which may not be known when the entry arrives: so the seal only
    records the entries that reach it, and they are judged once every include is
    expanded ([Late.report]). *)

module Site : sig
  type t

  val create
    :  splice:Loc.t
    -> binds:(string -> bool)
         (** Whether a name written at the splice would be bound there, asked
             only once every include is expanded. *)
    -> report:(Typecheck_error.t -> unit)
    -> t
end

(** Checks of a program's spliced code's entries, of whether a toplevel binds
    them at their splice, made once every include of the program is expanded: of
    the entries that reached sealed rests, and of those a splice passed through
    that an include may generate. *)
module Late : sig
  type t

  val create : unit -> t

  (** [check] is run by [report] unless the entry, of [presence], is absent by
      then. Undone with unification. *)
  val add : t -> Type.presence -> check:(unit -> unit) -> unit

  val report : t -> unit
end

val seal : Late.t -> Type.row -> Site.t -> unit
