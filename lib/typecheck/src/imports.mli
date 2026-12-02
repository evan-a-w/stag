open! Import

(** What a check imports of the prelude's units (see [Prelude_units]): their
    toplevels, and the errors of checking them, reported once used. *)

(** What an error is reported while checking. *)
module Attribution : sig
  type t =
    | Toplevel of Typed.Ident.t
    | Decl of string (** A type or exception, by canonical name. *)
  [@@deriving sexp_of, compare, hash]

  include Hashable.S_plain with type t := t
  include Comparable.S_plain with type t := t
end

type t

val create : unit -> t

(** The units added. *)
val units : t -> String.Hash_set.t

(** As [Type_env.set_import]. *)
val import : t -> string -> bool

val set_import : t -> (string -> bool) -> unit

(** Runs [f] while checking what [attribution] names. *)
val within : t -> Attribution.t -> f:(unit -> 'a) -> 'a

(** The innermost [within]. *)
val attribution : t -> Attribution.t option

(** An error as reported, which a check importing it reports alike. *)
module Report : sig
  type t =
    { error : Typecheck_error.t
    ; component : Component.t option
    ; once : string option
    ; fallback : bool
    }
end

(** Records that the innermost [within], or, if none, the unit, uses [used]. *)
val record_use : t -> Attribution.t -> unit

module Uses : sig
  type t =
    { by : (Attribution.t * Attribution.t list) list
    ; unattributed : Attribution.t list (** Outside any [within]. *)
    }
end

(** What [record_use] recorded. *)
val uses : t -> Uses.t

(** Adds a unit's toplevels, its uses, and its errors, those attributed kept for
    [report_used]. Returns the others, and the unattributed uses, which a check
    adding the unit [report_used]s. *)
val add
  :  t
  -> name:string
  -> members:string list
  -> shared:bool
  -> toplevels:Typed.Ident.t list
  -> sccs:(Typed.Scc.t * Typed.Allocation.t list) list
  -> uses:Uses.t
  -> errors:(Report.t * Attribution.t option) list
  -> Report.t list * Attribution.t list

(** Whether any error added is attributed, so that [report_used] may report
    something. *)
val has_attributed_errors : t -> bool

(** [report]s the errors of checking [attribution], and of what it used, not yet
    reported. *)
val report_used
  :  t
  -> Attribution.t
  -> report:(Report.t -> unit)
  -> add_scc:(Typed.Scc.t * Typed.Allocation.t list -> unit)
  -> unit

(** [report_used] gives the components of the unit toplevels used to [add_scc]
    once each, so a program's components are only those of the toplevels it
    uses, as when checked with the prelude. *)

(** [entry], of [toplevel], finished, with, for one of a unit, its errors
    [report_used], and, if the unit is [shared], its modes
    [Mode_rules.Binding.snapshot]s, the same for each use, so that this check
    changes nothing of the check that finished it. *)
val entry
  :  t
  -> Toplevel_binding.t
  -> Env.Entry.t
  -> modes:Mode.Id_source.t
  -> report:(Report.t -> unit)
  -> add_scc:(Typed.Scc.t * Typed.Allocation.t list -> unit)
  -> Env.Entry.t

(** Which errors are reported, to restore after code whose reports are dropped. *)
module Reported : sig
  type t
end

val reported : t -> Reported.t
val restore_reported : t -> Reported.t -> unit
