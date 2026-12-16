open! Import

(** The identity of a nominal coroutine frame type ([Type.TFrame]). *)
type t =
  | Literal of Coroutine_id.t (** The frame of a coroutine literal. *)
  | Sealed of
      { value : Canonical_name.t
      ; index : int
      ; ability : Frame_ability.t
      }
  (** The [index]th [_] frame of the [val] [value]'s type in a signature, which
      hides the frame its implementation gives there: one type, whatever its
      instance, distinct from every other frame. Its module is substituted as
      any other path into the signature is. Users may free or copy it as
      [ability] (written [_ : Copy]) says, which the implementation's frame
      must allow. *)
[@@deriving compare, equal, hash, sexp_of]

include Comparable.S_plain with type t := t
include Hashable.S_plain with type t := t

(** [t] with [Sealed]'s value renamed by [f]: [t] itself if unchanged. *)
val map_value : t -> f:(Canonical_name.t -> Canonical_name.t) -> t
