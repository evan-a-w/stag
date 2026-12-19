open! Import

module Array_buf : sig
  type 'a t

  val create : ?layout:Layout.t -> dummy:'a -> 'a list -> 'a t option
  val make : ?layout:Layout.t -> int64 -> 'a -> 'a t option
  val copy : 'a t -> dummy:'a -> 'a t
  val length : 'a t -> int
  val capacity : 'a t -> int
  val backing_array : 'a t -> 'a array option
  val check_index : 'a t -> int64 -> int option
  val address : 'a t -> int -> 'a array * int
  val get_unchecked : 'a t -> int -> 'a
  val get : 'a t -> int64 -> 'a option
  val set : 'a t -> int64 -> 'a -> bool
  val push : 'a t -> 'a -> dummy:'a -> unit option

  (** [pop] and [clear] leave the removed elements in the buffer, as compiled
      code leaves the scalars of an element: a pointer to the element still
      reads them until a [push] overwrites them. *)
  val pop : 'a t -> 'a option

  val clear : 'a t -> unit
end

(** The fields from a pointer's cell to the part it points to. *)
module Field_path : sig
  module Step : sig
    type t =
      | Field of
          { index : int
          ; name : string
          }
      | Poly_field of string
    [@@deriving sexp_of, equal]
  end

  type t = Step.t list [@@deriving sexp_of, equal]
end

module Exn_tag : sig
  type t =
    | Static of Canonical_name.t
    | Generative of
        { id : int64
        ; name : Canonical_name.t
        }
  [@@deriving equal, sexp_of]
end

type t =
  | Int of int64
  | Bool of bool
  | String of string
  | Char of char
  | Unit
  | Tuple of t list
  | Array of t Array_buf.t
  | Ptr of
      { cell : cell
      ; path : Field_path.t
      }
  | Raw_ptr of int64
  | Offset of Field_path.t (** What [(.a.`b)] is: a path into a record. *)
  | Box of t (** Immutable: what [Box.make] makes. *)
  | Construct of Typed.Constructor_ref.t * t list
  | Dynamic_exn of
      { id : int64
      ; name : Canonical_name.t
      ; args : t list
      }
  | Record of Typed.Record_type.t * t array (** By field index. *)
  | Poly_record of t String.Map.t
  | Poly_variant of string * t (** A tag without an argument has [Unit]. *)
  | Function of
      { args : Typed.Ident.t list (** Those not yet applied, non-empty. *)
      ; body : Typed.Expr.t
      ; env : t Env.t
      ; level : int
      ; type_subst : Type_subst.t
      ; viewpoint : Module_path.t option
      }
  | Code of code
  | Prim of
      { prim : Prim.t
      ; applied : t list (** Fewer than its arity, latest first. *)
      }
  | External of
      { symbol : string
      ; kind : External_kind.t
      ; applied : t list (** As [Prim]'s. *)
      }
  | Intrinsic of
      { intrinsic : Intrinsic.t
      ; applied : t list (** Fewer than its arity, latest first. *)
      ; viewpoint : Module_path.t option
      (** For [Erase], the program viewpoint where the first-class intrinsic was
          captured, matching [fun x -> Stag.Code.erase x]. *)
      }
  | Type of Syntax.Type_expr.t
  (** A [Stag.Type.t], its types named by canonical names. *)
  | Ref of Decl_ref.t
  (** A [Stag.Type_ref.t], [Stag.Constructor_ref.t], [Stag.Field_ref.t] or
      [Stag.Value_ref.t]. *)
  | Sealed_expr of Syntax.Sealed_expr.t
  (** A [Stag.Sealed_expr.t], opaque to user code. *)
  | Package of package_slot_value array
  | Coroutine of coroutine

(** A coroutine frame, immutable: resuming one in a place replaces it there. *)
and coroutine =
  { plan : Suspension_plan.t
  ; env : t Env.t (** Its captures. *)
  ; level : int
  ; type_subst : Type_subst.t
  ; viewpoint : Module_path.t option
  ; state : coroutine_state
  }

and coroutine_state =
  | Start
  | Suspended of
      { resume : Suspension_plan.Block_id.t
      ; live : (Typed.Ident.t * t Env.Slot.t) list
      (** The slots of what is live there, kept so pointers into them stay
          valid; a copy of the frame copies them. *)
      }
  | Done
  | Running

and package_slot_value =
  | Val of t
  | Mut of t Env.Slot.t
  | Exn of Exn_tag.t

and code =
  { expr : Typed.Expr.t
  ; persistent : captured Typed.Ident.Map.t
  (** The persistent binders [expr] embeds. *)
  ; type_subst : Type_subst.t
  (** Of the generic type variables of [expr]'s types, as where it was built:
      [Stag.Code.run] extends it with the type the code runs at. *)
  ; level : int (** Of [expr]: one above where the quote was built. *)
  ; viewpoint : Module_path.t
  ; scope : Scope.t (** Of [expr]'s binders. *)
  }

(** A value code embeds, and what [Captures] makes of it. *)
and captured =
  { value : t
  ; entry : Captures.Entry.t
  }

(** What a pointer points into. *)
and cell =
  | Slot of t Env.Slot.t
  (** A [Ptr.make] block, or the variable [&x] is of. Always set. *)
  | Element of
      { data : t array
      ; index : int
      }
  (** An element of an array, in the buffer the array had when the address was
      taken: once a [push] moves the array to a larger one, the pointer reads
      and writes the old buffer, unseen by the array. *)

val same_cell : cell -> cell -> bool

(** As [Interpreter_intf.Value.same]. *)
val same : t -> t -> same_name:(Module_path.t -> Module_path.t -> bool) -> bool

(** A pointer to a new cell holding [value]. *)
val ptr : t -> t

(** The part of [value] at [path]. *)
val project : t -> Field_path.t -> t Or_error.t

val load : cell:cell -> path:Field_path.t -> t Or_error.t

(** Replaces the part of the cell's contents at [path], copying the records on
    the way, so other holders of them are unchanged. *)
val store : cell:cell -> path:Field_path.t -> value:t -> unit Or_error.t

val to_prim : t -> Prim.Value.t or_null
val of_lit : Syntax.Lit.t -> t

(** Pointers expose their payload as [(Ptr v)], with [<cycle>] on a back-edge,
    and prelude lists are [(Cons x xs)]. Deep or excessively large values are
    bounded with [<truncated>]. Functions are [<fun>], as their envs may contain
    themselves. Here and in [to_string_hum], constructors of the prelude are
    named as within it ([Prelude_path.to_string_hum]). *)
val sexp_of_t : t -> Sexp.t

(** As stag syntax, eg. [C (1, `A)] and [Ptr.make (1, Nil)], for messages.
    Cycles and excessive depth/size use [<cycle>] and [<truncated>]. Functions
    are [<fun>], code [<code>]. If longer than [max_length], it is cut there and
    followed by [...]. Sharing is printed as repeated values; reparsing a
    printed pointer value does not preserve its identity. *)
val to_string_hum : ?max_length:int -> t -> string

(** [to_string_hum], cut at 1000 characters, followed by [...]. *)
val to_string_for_message : t -> string
