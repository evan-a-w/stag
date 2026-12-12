open! Import

(** Runtime object layouts, intern tables (closures, partial applications,
    exceptions), immutable flat-value snapshots, and [Handle_kind.t]
    registrations for [Shape.Ptr] objects. *)

module Value_snapshot : sig
  type t =
    { ty : Mono_type.Mono_ty.t
    ; layout : Layout.t
    ; scalars : bytes
    ; ptrs : Memory.Addr.t array
    }
  [@@deriving sexp_of]

  val of_memory
    :  ty:Type.ty
    -> layout:Layout.t
    -> src_s:Memory.Addr.t
    -> src_p:Memory.Addr.t
    -> t

  val write_to_memory : t -> dst_s:Memory.Addr.t -> dst_p:Memory.Addr.t -> unit
end

(** Descriptor for a partial-application block stored in [Heap] or [Data_stack].
    Word 0 holds [-(id + 1)] (negative, distinguishing it from an unapplied
    closure whose word 0 is [Fn_id.to_int fn_id >= 0]). *)
module Partial_desc : sig
  type t =
    { id : int
    ; fn_id : Compiled.Fn_id.t
    ; applied_count : int
    ; env_layout : Layout.t
    ; arg_layouts : Layout.t array
    ; env_slot : Slot.t
    ; arg_slots : Slot.t array
    ; payload_layout : Frame_layout.t
    }
  [@@deriving sexp_of]

  val tag_word : t -> int [@@zero_alloc]
  val payload_scalars : Memory.Addr.t -> Memory.Addr.t [@@zero_alloc]
  val payload_ptrs : t -> Memory.Addr.t -> Memory.Addr.t [@@zero_alloc]
end

(** Descriptor for a partial-application block of an intrinsic stored in [Heap]
    or [Data_stack]. Shares the negative word-0 tag space [-(id + 1)] with
    [Partial_desc]. *)
module Intrinsic_partial_desc : sig
  type t =
    { id : int
    ; intrinsic : Intrinsic.t
    ; intrinsic_info : Compiled.Intrinsic_info.t option
    ; arg_layouts : Layout.t array
    ; arg_slots : Slot.t array
    ; payload_layout : Frame_layout.t
    }
  [@@deriving sexp_of]

  val tag_word : t -> int [@@zero_alloc]
  val payload_scalars : Memory.Addr.t -> Memory.Addr.t [@@zero_alloc]
  val payload_ptrs : t -> Memory.Addr.t -> Memory.Addr.t [@@zero_alloc]
end

module Partial_table : sig
  module Entry : sig
    type t =
      | Fn of Partial_desc.t
      | Intrinsic of Intrinsic_partial_desc.t
    [@@deriving sexp_of]
  end

  type t

  val create : unit -> t

  val intern
    :  t
    -> fn_id:Compiled.Fn_id.t
    -> applied_count:int
    -> env_layout:Layout.t
    -> arg_layouts:Layout.t array
    -> Partial_desc.t

  val intern_intrinsic
    :  t
    -> intrinsic:Intrinsic.t
    -> intrinsic_info:Compiled.Intrinsic_info.t option
    -> arg_layouts:Layout.t array
    -> Intrinsic_partial_desc.t

  val find : t -> int -> Partial_desc.t
  val find_entry : t -> int -> Entry.t

  (** Forgets the descriptors of a function of [arity] parameters. *)
  val remove_fn : t -> fn_id:Compiled.Fn_id.t -> arity:int -> unit
end

(** Generative runtime exception IDs allocated by [Fresh_exn] start here
    ([1 lsl 60]), strictly above static IDs ([0..N]) and strictly below native
    [stag_exn_fresh_id] IDs ([1LL << 62]). *)
val generative_exn_id_base : int

val is_generative_exn_id : int -> bool

(** Descriptor for a fast exception block in [Heap]. Word 0 holds [id], followed
    by [payload_layout]'s scalars (at offset 8) and pointers. *)
module Exn_desc : sig
  type t =
    { id : int
    ; name : Canonical_name.t
    ; mutable arg_tys : Mono_type.Mono_ty.t array
    ; mutable payload_layout : Layout.t
    }
  [@@deriving sexp_of]
end

module Exn_table : sig
  type t

  val create : unit -> t

  val intern
    :  t
    -> name:Canonical_name.t
    -> arg_tys:Type.ty array
    -> payload_layout:Layout.t
    -> Exn_desc.t

  (** Allocates a fresh unique generative exception tag ID
      ([>= generative_exn_id_base]) and registers it under [name]. *)
  val fresh_generative : t -> name:Canonical_name.t -> int

  (** Resolves a dynamic exception tag (static or generative) for constructing
      an exception with [arg_tys] and [payload_layout]. For generative tags,
      preserves the exact [tag_id] so tag equality matches. *)
  val intern_for_tag
    :  t
    -> tag_id:int
    -> arg_tys:Type.ty array
    -> payload_layout:Layout.t
    -> Exn_desc.t

  val find : t -> int -> Exn_desc.t
  val find_opt : t -> int -> Exn_desc.t option
end

(** Reading tags and payload bases of closure and exception blocks. *)

val closure_tag : Memory.Addr.t -> int [@@zero_alloc]
val closure_env_scalars : Memory.Addr.t -> Memory.Addr.t [@@zero_alloc]
val closure_env_ptrs : Layout.t -> Memory.Addr.t -> Memory.Addr.t
val exn_id : Memory.Addr.t -> int [@@zero_alloc]
val exn_payload_scalars : Memory.Addr.t -> Memory.Addr.t [@@zero_alloc]
val exn_payload_ptrs : Layout.t -> Memory.Addr.t -> Memory.Addr.t

module Callable : sig
  type t =
    | Prim of
        { prim : Prim.t
        ; applied : Value_snapshot.t list
        }
    | Intrinsic of
        { intrinsic : Intrinsic.t
        ; intrinsic_info : Compiled.Intrinsic_info.t option
        }
    | External of
        { symbol : string
        ; signature : C_signature.t
        ; at_compile_time : Compile_time_c_calls.Policy.t
        ; applied : Value_snapshot.t list
        }
  [@@deriving sexp_of]

  val handle_kind : t Handle_kind.t
end

module Persistent_entry : sig
  type t =
    | Value of
        { snap : Value_snapshot.t
        ; capture_ty : Mono_type.Mono_ty.t
        ; capture_modes : Captures.Modes.t
        }
    | Poly_fn of
        { ident : Typed.Ident.t
        ; params : Typed.Ident.t list
        ; body : Typed.Expr.t
        ; partials : Typed.Allocation.Id.t list
        ; made : Typed.Allocation.Id.t option
        ; scheme : Mono_type.Mono_ty.t
        ; mode : Mode.Const.t
        ; owner : Typed.Allocation.Owner.t option
        ; viewpoint : Module_path.t option
        ; captures : (Typed.Ident.t * t) list
        ; parent_subst : Mono_type.Subst.t
        ; level : int
        }
    | Poly_value of
        { body : Typed.Expr.t
        ; scheme : Mono_type.Mono_ty.t
        ; mode : Mode.Const.t
        ; owner : Typed.Allocation.Owner.t option
        ; viewpoint : Module_path.t option
        ; captures : (Typed.Ident.t * t) list
        ; parent_subst : Mono_type.Subst.t
        ; level : int
        }
  [@@deriving sexp_of]

  (** The captures of code embedding [persistent]: its [Value]s [Bound], its
      polymorphic entries [Polymorphic] at their instances, and what those
      capture [Reached]. *)
  val captures : fresh_id:(unit -> int) -> t Typed.Ident.Map.t -> Captures.t
end

module Code : sig
  type t =
    { expr : Typed.Expr.t
    ; persistent : Persistent_entry.t Typed.Ident.Map.t
    ; level : int (** Of [expr]: one above where the quote was built. *)
    ; viewpoint : Module_path.t
    }
  [@@deriving sexp_of]

  val handle_kind : t Handle_kind.t
end

module Type_val : sig
  type t = Syntax.Type_expr.t [@@deriving sexp_of]

  val handle_kind : t Handle_kind.t
end

module Decl_ref_val : sig
  type t = Decl_ref.t [@@deriving sexp_of]

  val handle_kind : t Handle_kind.t
end

module Sealed_expr_val : sig
  type t = Syntax.Sealed_expr.t [@@deriving sexp_of]

  val handle_kind : t Handle_kind.t
end
