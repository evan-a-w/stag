open! Import

(** Targets checked against the interfaces of the libraries they depend on
    ([Program.against_interfaces]) without errors, warnings or corrections, so
    not checked again while what they saw is unchanged. Recorded in [dir]. *)

val dir : string

(** What a target checked against its libraries' interfaces sees: the sources of
    it and of the libraries it depends on but [hidden] (the implementations left
    out), their stanzas, [limits] and the checker itself. [None] with a
    checkout's prelude, whose sources it doesn't cover, or when one of them
    allows C calls at compile time, which depend on the C libraries and whatever
    they read. *)
module Key : sig
  type t

  val create
    :  Project.t
    -> Project.Target.t
    -> hidden:String.Set.t
    -> limits:Limits.t
    -> t option
end

(** Whether [target] checked with [key]. *)
val is_current : Project.t -> Project.Target.t -> Key.t -> bool

(** Records that [target] checked with [key]. *)
val record : Project.t -> Project.Target.t -> Key.t -> unit
