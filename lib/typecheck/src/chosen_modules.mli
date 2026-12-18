open! Import

(** The modules chosen as implicit arguments in some code (a coroutine literal's
    body, or a generalised local's definition), and those they are made of. *)
type t

val create : unit -> t
val add : t -> Module_path.t -> unit

(** The local values of chosen modules, including those reached through aliases. *)
val add_local : t -> Typed.Ident.t -> unit

val refers_to : t -> Typed.Ident.t -> bool

(** In the order added. *)
val to_list : t -> Module_path.t list
