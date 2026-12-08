open! Import

(** Where a name is used, given its entry if it has one. *)
type t =
  | Local of Env.Entry.t
  (** Usable, and bound in the enclosing quote if there is one. *)
  | Embedded of Env.Entry.t
  (** Bound outside the enclosing quote, whose value the code embeds. *)
  | Free of
      { quote : Scope.quote
      ; name : string
      ; unusable : Env.Entry.t option
      }
  (** A free variable of the enclosing [quote], its context entry [name]:
      [unusable] is the local of the name, if one is bound that can't be used. *)
  | By_symbol of Env.Entry.t
  (** A toplevel from outside the enclosing quote whose value isn't embedded:
      the code refers to the toplevel itself, by symbol. *)
  | Unusable of Typecheck_error.Kind.t (** The error if the name is used. *)

(** [spliced]: [name] is a free variable of code spliced here, not written here.
    Such code is of the quote's level, so a local of an earlier level doesn't
    bind it, and it stays a free variable of the quote. *)
val of_entry
  :  ?spliced:bool
  -> Scope.t
  -> name:Value_name.t
  -> Env.Entry.t option
  -> t

(** Reconstructs a resolution of [name] from the static resolution recorded when
    the code was first checked, without re-checking modes. *)
val of_static
  :  Scope.t
  -> Typed.Static_resolution.t
  -> name:Value_name.t
  -> Env.Entry.t
  -> t
