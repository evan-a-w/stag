open! Import

(** Owns the C-backed [Stag_runtime.Rt], root table, descriptor caches, and
    object intern tables for one runtime evaluator instance. *)

type t

val create : ?gc_config:Rt.Gc_config.t -> unit -> t

(** Frees all off-heap memory (C runtime, root table). Idempotent; also
    registered as an OCaml finaliser. Using [t] afterwards raises. *)
val destroy : t -> unit

val rt : t -> Rt.t
val root_table : t -> Root_table.t
val exn_table : t -> Runtime_objects.Exn_table.t
val partial_table : t -> Runtime_objects.Partial_table.t

(** Concrete runtime metadata recorded for heap-allocated first-class module
    packages so [Persistent_lift] can lift packages with inline unsized fields
    or abstract-typed slots without re-computing layouts from abstract
    signatures. *)
module Package_info : sig
  module Slot : sig
    type t =
      | Val of
          { place : Layout.Place.t
          ; ty : Type.ty
          }
      | Unsized_val_inline of
          { ptr_place : Layout.Place.t
          ; trail_place : Layout.Place.t
          ; trail_addr_offset : int
          ; ty : Type.ty
          }
      | Unsized_val_ptr of
          { ptr_place : Layout.Place.t
          ; ty : Type.ty
          }
      | Mut_ptr of
          { ptr_place : Layout.Place.t
          ; ty : Type.ty
          }
      | Mut_inline of
          { ptr_place : Layout.Place.t
          ; trail_place : Layout.Place.t
          ; trail_addr_offset : int
          ; ty : Type.ty
          }
      | Exn of { place : Layout.Place.t }
    [@@deriving sexp_of]

    val ty : t -> Type.ty option
  end

  type t =
    { layout : Layout.t
    ; slots : Slot.t array
    }
  [@@deriving sexp_of]
end

(** Concrete runtime metadata recorded for heap-allocated packages and cell/box
    blocks so [Persistent_lift] can lift values with inline unsized fields or
    abstract-typed pointers/boxes without re-computing layouts from abstract
    types. *)
module Block_meta : sig
  type t =
    | Package of Package_info.t
    | Cell of Type.ty
  [@@deriving sexp_of]
end

(** Records [Package_info.t] for a heap- or region-allocated package block. Heap
    entries live in [block_meta] (pruned on GC); data-stack entries live in
    [region_packages] (pruned on [region_exit]). *)
val register_package : t -> Memory.Addr.t -> Package_info.t -> unit

(** Records the concrete element type of a heap-allocated cell/box block
    ([Box_make], [Ptr_make], [Let_mut_cell], boxed mutable global). Ignored for
    non-heap blocks (data stack or immortal [empty_block]). *)
val register_cell : t -> Memory.Addr.t -> Type.ty -> unit

val find_block_meta : t -> Memory.Addr.t -> Block_meta.t option
val find_package : t -> Memory.Addr.t -> Package_info.t option
val find_cell_ty : t -> Memory.Addr.t -> Type.ty option

(** Enters and exits a LIFO data-stack region, pruning region-scoped package
    metadata whose blocks are no longer live on exit. *)
val region_enter : t -> Rt.Region_mark.t

val region_exit : t -> Rt.Region_mark.t -> unit
val check_invariants : t -> unit Or_error.t
val collect : t -> Rt.Gc_stats.t

(** {2 Cached headers and descriptors} *)

val header_of_layout : t -> Layout.t -> Header.t
val frame_desc_of_layout : t -> Frame_layout.t -> Header.t
val array_desc_of_layout : t -> Layout.t -> Memory.Addr.t

(** {2 Allocation helpers} *)

val alloc_heap_block : t -> Layout.t -> Memory.Addr.t
val alloc_region_block : t -> Layout.t -> Memory.Addr.t

(** [Heap] allocates on the GC heap; [Region] and [Caller_region] allocate on
    the data stack (allocating into the caller's region requires closing the
    inner region first via [exclave_], or being a call-site partial
    application). *)
val alloc_with_header
  :  t
  -> placement:Compiled.Placement.t
  -> Header.t
  -> Memory.Addr.t

val alloc_array_block
  :  t
  -> placement:Compiled.Placement.t
  -> desc:Memory.Addr.t
  -> capacity:int
  -> Memory.Addr.t

val alloc_block
  :  t
  -> placement:Compiled.Placement.t
  -> Layout.t
  -> Memory.Addr.t

val alloc_closure_block
  :  t
  -> placement:Compiled.Placement.t
  -> fn_id:Compiled.Fn_id.t
  -> env_layout:Layout.t
  -> Memory.Addr.t

(** Allocates an immortal captureless closure block in static data storing
    [fn_id] in word 0. *)
val alloc_immortal_closure_block : t -> fn_id:Compiled.Fn_id.t -> Memory.Addr.t

val alloc_partial_block
  :  t
  -> placement:Compiled.Placement.t
  -> Runtime_objects.Partial_desc.t
  -> Memory.Addr.t

val alloc_intrinsic_partial_block
  :  t
  -> placement:Compiled.Placement.t
  -> Runtime_objects.Intrinsic_partial_desc.t
  -> Memory.Addr.t

val alloc_exn_block
  :  t
  -> exn_id:int
  -> payload_layout:Layout.t
  -> Memory.Addr.t

val alloc_string : t -> string -> Memory.Addr.t
val alloc_static_string : t -> string -> Memory.Addr.t
val read_string : Memory.Addr.t -> string
val alloc_handle : t -> 'a Handle_kind.t -> 'a -> Memory.Addr.t
val get_handle : t -> 'a Handle_kind.t -> Memory.Addr.t -> 'a option
val alloc_global : t -> Layout.t -> Rt.Global.t
val free_global : t -> Rt.Global.t -> unit

(** Which run owns a function ([Lower.fn_owner]): a closure or partial
    application of one holds the owner's handle in a pointer word after its
    payload. *)
val set_fn_owner : t -> (Compiled.Fn_id.t -> Run_owner.t option) -> unit

(** {2 Root management & temporary stack frames} *)

val register_root : t -> Memory.Addr.t array -> Root_table.Id.t
val unregister_root : t -> Root_table.Id.t -> unit
val defer_unregister_root : t -> Root_table.Id.t -> unit

(** Runs [f] with a zeroed temporary unified shadow frame of [layout], popped on
    return or exception. *)
val with_temp_value : t -> Layout.t -> f:(addr:Memory.Addr.t -> 'a) -> 'a

(** Runs [f] with [snapshot] materialised in a temporary unified shadow frame. *)
val with_snapshot
  :  t
  -> Runtime_objects.Value_snapshot.t
  -> f:(addr:Memory.Addr.t -> 'a)
  -> 'a
