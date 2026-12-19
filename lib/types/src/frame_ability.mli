open! Import

(** What a signature lets users do with a frame it seals ([(a =[y]=> r)[_]]):
    nothing but resume it, or also free it ([[_ : Free]]) or also copy it
    ([[_ : Copy]], as [Copy] includes [Free]). *)
type t =
  | Opaque
  | Free
  | Copy
[@@deriving compare, equal, hash, sexp_of]

(** Whether [t] lets users copy ([`Copy]) or free ([`Free]) the frame. *)
val allows : t -> [ `Copy | `Free ] -> bool

(** As written after [_ :]: [None] for [Opaque]. *)
val to_string : t -> string option

val of_string : string -> t option
