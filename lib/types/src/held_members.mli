open! Import

(** Of the implicit parameters of the functions around a coroutine literal, the
    paths of the members its frame holds ([Frame_members]): each parameter known
    by its binder, which is the same in every check of the code. *)

module Param : sig
  type t =
    { name : string
    ; loc : Loc.t (** Of its name, where it is bound. *)
    }
  [@@deriving equal, sexp_of]
end

(** A member of a parameter, by its path in the parameter's signature. *)
module Member : sig
  type t = Param.t * string list [@@deriving equal, sexp_of]
end

type t = (Param.t * string list list) list [@@deriving equal, sexp_of]

val mem : t -> Member.t -> bool

(** Raises if [t] decides nothing of [param]: every check of the code binds the
    same parameters. *)
val find_exn : t -> Param.t -> string list list
