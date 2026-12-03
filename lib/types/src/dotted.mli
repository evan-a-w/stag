open! Import

(** Dotted names, as canonical names are: [M.N.x]. A module's name may apply a
    functor to module paths, [F(A)(B.C)], whose dots don't separate names. *)

(** Splits on the dots outside parentheses. *)
val split : string -> string list

(** [F(A)(B.C)] of [F] and [["A"; "B.C"]]. *)
val apply : string -> string list -> string

(** The functor and arguments of a name that applies a functor: nothing but
    parenthesized arguments, at least one, follows the functor. *)
val application : string -> (string * string list) option

(** The last name and what is before it, if anything. *)
val split_last : string -> (string * string) option

(** Without its functor application's arguments: [F] of [F(A)(B)]. *)
val unapplied : string -> string

(** [name] with each argument of its functor applications [f]'d. *)
val map_args : string -> f:(string -> string) -> string
