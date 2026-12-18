open! Import

(** Which sizes polymorphic code takes at run time on JavaScript, which does not
    monomorphise: what [Stag.Layout.size_of] of a type depending on a type
    variable reads.

    A binder (a toplevel, or a generalised local [let]) needs the size of each
    type its code sizes, or a binder it refers to needs at its instance there,
    that depends on a variable the binder itself generalises. It takes those
    sizes as leading arguments, its dictionary, and each reference to it passes
    them at the reference's instance. A size that depends on no binder's
    variables is fixed, or is a type no backend can size. *)

type t

val compute
  :  Runtime_types.t
  -> fresh_id:(unit -> Type.Id.t)
  -> Typed.Toplevel.t list
  -> t Or_error.t

(** The types whose sizes [binder] takes, in the order it takes them. *)
val needs : t -> Typed.Binder.t -> Type.ty list

(** The arguments [binder] is defined with: [0] for a value. *)
val arity : t -> Typed.Binder.t -> int

(** [needs] of [binder] at a reference to it of type [instance]. *)
val at_instance : t -> Typed.Binder.t -> instance:Type.ty -> Type.ty list

(** The size of a type that depends on no type variable's instance. *)
val static_bytes : t -> Type.ty -> int64 option

(** Whether two types have the same size whatever their variables are: the same
    up to modes. *)
val same_type : Type.ty -> Type.ty -> bool
