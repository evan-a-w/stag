open! Import

(** What a module path names, resolved structurally through compiled signatures:
    their submodules, functor applications and module aliases (each alias
    followed to its target). The one resolver both signature elaboration and
    signature matching use, so that they agree on what a path names. *)

type 'other t =
  | Sig of
      { path : Module_path.t (** The path its types are named by. *)
      ; sig_ : Compiled_sig.t
      ; describes : 'other option
      (** The module it is the signature of, if known: kept through its
          submodules, not through aliases or functor applications. *)
      }
  | Other of 'other (** A module no compiled signature describes. *)

module Unresolved : sig
  type t =
    | Unbound
    | Cycle of Module_path.t (** An alias whose target leads back to it. *)
  [@@deriving sexp_of]
end

(** The module at [path]: [lookup] of it, else of its longest prefix [lookup]
    knows, then its remaining segments entered ([member] entering a name of an
    [Other]). *)
val resolve
  :  Fresh.t
  -> lookup:(Module_path.t -> 'other t option)
  -> member:('other -> string -> 'other t option)
  -> Module_path.t
  -> ('other t, Unresolved.t) Result.t

(** The module [segments] name within [start], resolving alias targets as
    [resolve] does. *)
val descend
  :  Fresh.t
  -> lookup:(Module_path.t -> 'other t option)
  -> member:('other -> string -> 'other t option)
  -> 'other t
  -> Module_path.segment list
  -> ('other t, Unresolved.t) Result.t
