open! Import

(** Keeping the [[%%generated]] blocks of [.stagi] files up to date. *)

module Correction : sig
  type t =
    { file : Source_file.t (** The [.stagi]. *)
    ; corrected : string
    ; stale : Loc.t list (** The out of date blocks, in order. *)
    }
end

(** The [[%%generated]] blocks of each [.stagi] in [files] (paired with its
    structured module path, eg. [["Mylib"; "Foo"]]) regenerated from the
    inferred signature of its implementation in [checked]: the corrections of
    the files with a stale block, and the errors of blocks that can't be
    generated (a second unnamed block, or a named block without items to hold),
    whose files get no correction. An unnamed block holds the items not declared
    elsewhere in the interface, nor named by a named block; a named block those
    of its name not declared elsewhere. Types are printed by the aliases they
    are written as if the interface declares them. *)
val corrections
  :  files:(Source_file.t * string list) list
  -> Typecheck.Checked.t
  -> Correction.t list * Diagnostic.t list

(** The error of a stale block at [loc]. *)
val stale_diagnostic : Loc.t -> Diagnostic.t

(** The interface of the module at [path] of [checked], as print-interface
    prints it: [None] if it isn't a module of the program. With [of_prelude],
    [checked] is the prelude's, whose names are printed as within it. [polar] is
    [Signature.interface_to_string_hum]'s. *)
val print
  :  ?of_prelude:bool
  -> ?polar:bool
  -> Typecheck.Checked.t
  -> path:string list
  -> string option
