open! Import

(** Programs checked with the prelude's units shared between checks, and with
    each check's own. *)

(** Files of [tests/], by name. *)
val corpus : (string * string) list

(** Programs with errors, and uses of the prelude at compile time and in tests,
    by file name. *)
val inline : (string * string) list

(** [Units] not shared between checks. *)
val unshared_units : Typecheck.Prelude_checking.t

(** Everything a check of a program shows: its typed program, and its signature
    with modes or its errors, and, if [run], what running it and its tests
    prints. *)
val results
  :  ?run:bool
  -> ?prelude_checking:Typecheck.Prelude_checking.t
  -> string * string
  -> string * string
