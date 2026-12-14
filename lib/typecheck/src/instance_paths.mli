open! Import

(** Path transformations between a functor's body and its instances. *)

module Level : sig
  type t =
    { instance_path : Module_path.t
    ; functor_path : Module_path.t
    ; params : (string * Module_path.t) list
    }
end

(** [path], from within instances [levels] (innermost first), with each instance
    and its arguments named as the functor's body names them. *)
val unsubstitute : Level.t list -> Module_path.t -> Module_path.t

(** [name], as [unsubstitute] gives paths. *)
val unsubstitute_name : Level.t list -> Canonical_name.t -> Canonical_name.t

(** The inverse of [unsubstitute], given [levels] innermost first. *)
val resubstitute : Level.t list -> Module_path.t -> Module_path.t

(** The inverse of [unsubstitute_name], given [levels] innermost first. *)
val resubstitute_name : Level.t list -> Canonical_name.t -> Canonical_name.t

(** Every path the body may have written for what instances [levels] (innermost
    first) name [path]: as [unsubstitute], but each argument both as itself and
    as each parameter it is the argument of. *)
val body_paths : Level.t list -> Module_path.t -> Module_path.Set.t
