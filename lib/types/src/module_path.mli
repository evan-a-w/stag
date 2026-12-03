open! Import

module Root : sig
  type t =
    | Prelude
    | Program
  [@@deriving compare, equal, hash, sexp_of]
end

(** The canonical path of a module, rooted at either the prelude or the
    program. *)
type t =
  { root : Root.t
  ; segments : string list
  }
[@@deriving compare, equal, hash, sexp_of]

val program : string list -> t
val prelude : string list -> t

(** Converts a legacy segment list whose head may be [Prelude_path.root]. *)
val of_segments : string list -> t

(** Inverse of [of_segments]: prepends [Prelude_path.root] for [Prelude]. *)
val to_segments : t -> string list

val is_prefix : t -> prefix:t -> bool
val chop_prefix : t -> prefix:t -> string list option
val append : t -> string list -> t
val child : t -> string -> t
val to_string : t -> string
val to_string_hum : t -> string
