open! Import

(** The modules chosen as implicit arguments in some code (a coroutine literal's
    body, or a generalised local's definition), and those they are made of. *)
type t

val create : unit -> t
val add : t -> Module_path.t -> unit

(** In the order added. *)
val to_list : t -> Module_path.t list
