open! Import

(** A signature [val]'s modality: the modes a value has as seen from outside the
    seal, on the axes a modality gives. *)
type t =
  { stage : Mode.Stage.t
  ; provenance : Mode.Provenance.t
  ; access : Mode.Access.t
  }
[@@deriving sexp_of, equal, compare]

(** [nonportable gc writable], what a [val] written without a modality (and with
    no active modality default macro) has. *)
val default : t

(** [const static writable], what [@@ const] and [Stag.Sig.const_vals] give. *)
val const : t

(** The atoms written for [t] after [@@], none if it is [default]: the axes not
    written read back as [default]'s, but provenance as [static] with [const]. *)
val atoms : t -> string list

(** A [val]'s modality, as it is to be written: one whose type crosses access
    reads the same whatever its access. *)
module Of_val : sig
  type nonrec t =
    { modality : t
    ; crosses_access : bool
    }
end

(** The atoms written after a [val]'s [@@] where [default] is the modality of
    one written without: none if it reads back as [default], and [nonportable]
    for [default]'s own if the language default is not. *)
val written : Of_val.t -> default:t -> string list

(** The default modality to emit first in a signature whose [val]s are these,
    where without one they would read back as [base]: if it saves writing
    modalities, the one saving the most (the first of those). *)
val block_default : Of_val.t list -> base:t -> t option
