open! Import

(** Shapes of concrete types, for laying out their values in runtime memory.

    A shape describes a value, not the blocks it points to: strings, [exn],
    functions and meta values (code, types and refs) are all [Shape.Ptr], as is
    [ptr] whatever it points to.

    Laying out a value's type needs the type to be concrete: a type variable no
    declaration binds, an open row, or a declaration the resolver does not have
    is an [Error], never a guess. So is a type that reaches itself without a
    [ptr], which has no finite layout. *)

module Error : module type of Shape_error

(** Where declarations come from. *)
module Resolver : module type of Resolver

module Repr : module type of struct
  include Repr
end

(** The canonical name [ptr] is recognised by, unless [create] says otherwise.

    [ptr] is checked before the builtins, so [~ptr_name:"int"] makes [int]
    [ptr]. *)
val ptr_name : Canonical_name.t

(** Keeps the shapes of the declarations it has expanded, for its later calls. *)
type t

val create : ?ptr_name:Canonical_name.t -> Resolver.t -> t

(** Adds [decl] under canonical [name], as [Resolver.add_decl] (first-added
    wins). Previously cached shapes remain valid: only successful expansions are
    cached, and first-added-wins never replaces an existing declaration. *)
val add_decl : t -> name:Canonical_name.t -> decl:Signature.Type_decl.t -> unit

val resolver : t -> Resolver.t

(** The frame types [shape] lays out: those of a program's check. *)
val set_frames : t -> Frames.t -> unit

val frames : t -> Frames.t

(** [shape].
    - [int] is [I64], [char] and [bool] [I8] ([bool] 0 or 1 only), [unit] empty,
      [string] and [exn] [Ptr].
    - [ptr], [box], [array], [Stag.Type.t] and the prelude ref types
      ([Stag.Type_ref.t], [Stag.Constructor_ref.t], [Stag.Field_ref.t],
      [Stag.Value_ref.t]) are [Ptr].
    - A tuple is a [Struct] of its components, in order.
    - A nominal record or variant is a [Struct] or [Union] of its fields or
      constructors, in declaration order.
    - A structural record or variant ([TRecord], [TVariant]) has its present
      entries sorted by label, which is the order the maps holding them iterate.
    - [TArrow] and [TCode] are [Ptr]: a closure or a meta value.
    - A coroutine is its frame. A sealed frame is what its witness stands for. A
      literal's frame ([Frames.find_literal]) is a [Struct] of a [Ptr] (the
      closure that resumes it, so that a frame of a type not known where it is
      resumed is) and a [Union] of [Frame_decl.cases], each a [Struct] of the
      values it holds at the instance the frame's arguments give: a cell is its
      [Ptr].
    - An alias is expanded, and a declaration applied to arguments is expanded
      once per instantiation however it was reached: [type u['a] = A of 'a] with
      [type r['a] = u['a]] has a finite layout at [r[r[int]]].
    - A declaration whose expansion does not terminate, as under polymorphic
      recursion, is [Error.Too_deep]. One whose shape grows exponentially with
      the depth of its expansions, as under nested polymorphic recursion
      ([type t['a] = L of 'a | N of t[('a * 'a)]]), or whose shape is too large
      as a tree however much of it is shared, is [Error.Too_large]. Neither
      depends on what earlier calls expanded. *)
val shape : t -> Type.ty -> (Shape.t, Error.t) Result.t

(** What [shape] describes, before it is laid out in native memory: for engines
    that represent values otherwise. *)
val repr : t -> Type.ty -> (Repr.t, Error.t) Result.t

(** [repr] of a type that may have generic variables: each one no binding gives
    is a leaf ([Repr.Var], [Row] and [Maybe]), for what computes from a [Repr.t]
    in terms of the instances of those variables. *)
val repr_open : t -> Type.ty -> (Repr.t, Error.t) Result.t

(** A coroutine's frame as [shape] lays it out, by the types of its parts, for
    what walks its values: field 0 is the [resume] closure, field 1 the union of
    [cases], each a struct of its types. *)
module Frame_parts : sig
  type t =
    { resume : Type.ty
    ; cases : Type.ty list list
    }
end

val frame_parts : t -> Type.ty -> (Frame_parts.t, Error.t) Result.t

(** [shape], laid out by [Layout.of_shape]. *)
val layout : t -> Type.ty -> (Layout.t, Error.t) Result.t

(** Apply concrete instance bindings and default any remaining open type, row or
    presence variables for physical layout only. *)
val concretize
  :  fresh_id:(unit -> int)
  -> ty_map:Type.ty Int.Map.t
  -> row_map:Type.row Int.Map.t
  -> pres_map:Type.presence Int.Map.t
  -> Type.ty
  -> Type.ty
