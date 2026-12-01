open! Import

(** Keeping the [[%%generated]] blocks of [.stagi] files up to date. *)

module Correction : sig
  type t =
    { file : Source_file.t (** The [.stagi]. *)
    ; corrected : string
    ; stale : Loc.t list (** The out of date blocks, in order. *)
    }
end

(** The [[%%generated]] block of each [.stagi] in [files] regenerated from the
    inferred signature of its implementation in [checked]: those of the files
    with a stale block. *)
val corrections
  :  files:Source_file.t list
  -> Typecheck.Checked.t
  -> Correction.t list

(** The error of a stale block at [loc]. *)
val stale_diagnostic : Loc.t -> Diagnostic.t
