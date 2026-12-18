open! Import

(** Which sizes polymorphic code takes at run time on JavaScript, which does not
    monomorphise: what [Stag.Layout.size_of] of a type of a type variable reads.

    A size is computed at run time from what it is made of ([Js_size.Atom.t]):
    the sizes of the instances of generic type variables, of the entries of
    generic row variables, and whether generic presence variables are present. A
    binder (a toplevel, or a generalised local [let]) takes those of the
    variables it generalises that its code reads, itself or through the binders
    it refers to, as leading arguments: its dictionary. Each reference to it
    passes them at its instance there. *)

type t

val compute
  :  Runtime_types.t
  -> fresh_id:(unit -> Type.Id.t)
  -> Typed.Toplevel.t list
  -> t

(** Registers a closure of compile time, [ident] bound to one of [body], lifted
    into the program: its code is a copy of the code that ran, whose binders the
    program's code doesn't bind, so is analysed as it is lifted. It encloses no
    binder: it refers to the program's binders only at its instances. Taking a
    dictionary, it is lifted as a function of it to the closure ([arity] 0). *)
val lifted : t -> Typed.Ident.t -> body:Typed.Expr.t -> unit

(** What a dictionary entry is at an instance: a size, or a condition. *)
module Value : sig
  type t =
    | Size of Js_size.Size.t
    | Present of bool
    | Atom of Js_size.Atom.t (** A [Present] atom. *)
end

(** The dictionary [binder] takes, in order. *)
val dictionary : t -> Typed.Binder.t -> Js_size.Atom.t list

(** The arguments [binder] takes after its dictionary, if it is a function: a
    reference to one that takes a dictionary of none is a value made by applying
    its dictionary. *)
val arity : t -> Typed.Binder.t -> int

(** [dictionary] of [binder] at a reference to it of type [instance]. *)
val at_reference
  :  t
  -> Typed.Binder.t
  -> instance:Type.ty
  -> Value.t list Or_error.t

(** The size of a value of [ty], in terms of the dictionaries in scope. *)
val size : t -> Type.ty -> Js_size.Size.t Or_error.t

module Binding : sig
  (** What a [let] binds: [Elided] when it binds nothing to evaluate (a
      generalised one binds a value with no effect, and one of a wildcard is
      never read); a [Function] of its arguments with those of the functions its
      body is, returning [body]; otherwise a [Value]. *)
  type t =
    | Elided
    | Function of
        { params : Typed.Ident.t Nonempty_list.t
        ; body : Typed.Expr.t
        }
    | Value

  val of_let
    :  Typed.Ident.t
    -> generalized:bool
    -> args:Typed.Ident.t list
    -> body:Typed.Expr.t
    -> t
end
