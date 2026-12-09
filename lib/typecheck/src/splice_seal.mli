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
    expanded, when the check it arrived in ends ([Late.within]). *)

(** Checks of a program's spliced code's entries, of whether a toplevel binds
    them at their splice, made once every include of the program is expanded: of
    the entries that reached sealed rests, and of those a splice passed through
    that an include may generate. Each check of the program (of its modules, or
    of code [Stag.Code.run] runs) runs [within] its own frame, which judges the
    entries recorded while it runs once it ends: so none is left unjudged, and
    none outlives its check. *)
module Late : sig
  type t

  val create : unit -> t

  (** [check] is run when the innermost check [within] ends, unless the entry,
      of [presence], is absent by then. Undone with unification. Raises outside
      [within]. *)
  val add : t -> Type.presence -> check:(unit -> unit) -> unit

  (** Runs the check [f], then judges the entries recorded while it ran, each
      name once per site, unless it is nested in another check, which is still
      in progress: then its includes may not all be expanded yet, so they pass
      to it. So code a nested check runs at compile time ([Stag.Code.run] in a
      splice) runs before its late entries are judged: an error among them still
      rejects the program, once the outermost check ends. *)
  val within : t -> f:(unit -> 'a) -> 'a
end

module Site : sig
  type t

  val create
    :  error:(string -> Typecheck_error.t option)
         (** The error of an entry, of this name, reaching the splice once it is
             settled, if any: asked once every include is expanded. *)
    -> report:(Typecheck_error.t -> unit)
    -> t
end

val seal : Late.t -> Type.row -> Site.t -> unit
