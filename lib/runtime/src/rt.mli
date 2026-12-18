open! Import

(** OCaml bindings to the C Stag runtime ([c_runtime/stag_rt.h]).

    Each [t] owns an independent [stag_rt_t] instance (GC heap, static data,
    data stack, shadow stack, global roots, extra root slots) plus an OCaml
    table mapping handle IDs to typed OCaml payloads.

    GC collections run purely in C with zero OCaml callbacks: dead handle IDs
    are queued in C during sweep and drained into OCaml immediately after
    allocating or collecting, and extra root slots live in C memory scanned
    directly by C. *)

module Gc_config : sig
  type t =
    { space_overhead : int
    ; min_words : int
    }
  [@@deriving sexp_of]
end

module Gc_stats : sig
  type t =
    { collections : int
    ; marked_blocks : int
    ; marked_words : int
    ; freed_blocks : int
    ; freed_words : int
    ; live_words : int
    }
  [@@deriving sexp_of]
end

module Region_mark : sig
  type t : immediate

  val equal : t -> t -> bool [@@zero_alloc]
  val sexp_of_t : t -> Sexp.t
end

module Global : sig
  type t

  val layout : t -> Layout.t
  val addr : t -> Memory.Addr.t [@@zero_alloc]
  val removed : t -> bool
end

module Handle_ref : sig
  type t

  val addr : t -> Memory.Addr.t
  val id : t -> int
  val sexp_of_t : t -> Sexp.t
end

type t

(** Without [gc_config], the runtime's default: collecting at every allocation
    when the environment variable [STAG_GC_DEBUG] is set (see
    docs/perf-calls.md). *)
val create : ?gc_config:Gc_config.t -> unit -> t

(** Frees the C runtime and clears the OCaml handle table. Idempotent. *)
val destroy : t -> unit

val is_destroyed : t -> bool [@@zero_alloc]

(** Shared immortal zero-size atoms from [c_runtime]. *)
val empty_block : unit -> Memory.Addr.t
[@@zero_alloc]

val empty_bytes : unit -> Memory.Addr.t [@@zero_alloc]

(** The first stamp of the binders the runtime makes, above every quote
    template's ([STAG_INITIAL_QUOTE_STAMP]). *)
val initial_quote_stamp : int

(** {2 GC & Heap} *)

val set_gc_config : t -> Gc_config.t -> unit

(** Allocates a block on the GC heap, collecting first if the policy says to.
    Raises on a [Free], [Handle], [Desc_array], or [Marked] header. *)
val gc_alloc : t -> Header.t -> Memory.Addr.t

(** Allocates a dynamic mixed array ([Desc_array]) on the GC heap with payload
    word 0 initialized to [capacity] and elements zeroed. *)
val gc_alloc_array : t -> desc:Memory.Addr.t -> capacity:int -> Memory.Addr.t

(** Interns a persistent [stag_type_desc_t] owned by [t]. *)
val alloc_type_desc
  :  t
  -> size_words:int
  -> ptr_bitmap:Bitmap.t
  -> Memory.Addr.t

(** Interns a persistent [stag_array_desc_t] owned by [t]. *)
val alloc_array_desc
  :  t
  -> elem_bytes:int
  -> elem_bitmap:Bitmap.t
  -> Memory.Addr.t

(** Builds the fixed header for [layout], interning a [stag_type_desc_t] if
    needed ([> 50] words). *)
val header_of_layout : t -> Layout.t -> Header.Color.t -> Header.t

val gc_collect : t -> Gc_stats.t
val gc_stats : t -> Gc_stats.t
val gc_collections : t -> int [@@zero_alloc]
val check_invariants : t -> unit Or_error.t
val heap_block_start : t -> Memory.Addr.t -> Memory.Addr.t [@@zero_alloc]
val heap_owns : t -> Memory.Addr.t -> bool [@@zero_alloc]
val heap_is_live : t -> Memory.Addr.t -> bool [@@zero_alloc]
val heap_live_words : t -> int [@@zero_alloc]
val heap_live_blocks : t -> int [@@zero_alloc]

(** {2 Handles} *)

val alloc_handle : t -> 'a Handle_kind.t -> 'a -> Memory.Addr.t
val get_handle : t -> 'a Handle_kind.t -> Memory.Addr.t -> 'a option
val handle_ref : t -> Memory.Addr.t -> Handle_ref.t
val get_handle_checked : t -> 'a Handle_kind.t -> Handle_ref.t -> 'a option
val handle_count : t -> int

(** {2 Static Data & Mutable Globals} *)

val static_alloc : t -> Header.t -> Memory.Addr.t
val static_owns : t -> Memory.Addr.t -> bool [@@zero_alloc]

(** Allocates a zeroed [Bytes] block in static data sized for [layout] and
    registers its pointer slots as GC global roots. *)
val alloc_global : t -> Layout.t -> Global.t

val remove_global : t -> Global.t -> unit

(** {2 Data Stack (LIFO Regions)} *)

val region_enter : t -> Region_mark.t [@@zero_alloc]
val region_exit : t -> Region_mark.t -> unit [@@zero_alloc]
val region_alloc : t -> Header.t -> Memory.Addr.t [@@zero_alloc]

val region_alloc_array
  :  t
  -> desc:Memory.Addr.t
  -> capacity:int
  -> Memory.Addr.t
[@@zero_alloc]

val data_stack_contains : t -> Memory.Addr.t -> bool [@@zero_alloc]
val data_stack_live_contains : t -> Memory.Addr.t -> bool [@@zero_alloc]

val clear_dead_region_ptrs : t -> Memory.Addr.t -> count:int -> unit
[@@zero_alloc]

val clear_dead_region_ptrs_frame
  :  t
  -> frame:Memory.Addr.t
  -> desc:Header.t
  -> unit
[@@zero_alloc]

val data_stack_depth : t -> int [@@zero_alloc]
val data_stack_segment_count : t -> int [@@zero_alloc]

(** {2 Shadow Stack} *)

val shadow_push_frame : t -> desc:Header.t -> Memory.Addr.t [@@zero_alloc]
val shadow_push : t -> slots:int -> Memory.Addr.t [@@zero_alloc]
val shadow_pop : t -> slots:int -> unit [@@zero_alloc]
val shadow_pop_frame : t -> unit [@@zero_alloc]

(** The functions below walk the frames, in time linear in the stack's depth:
    they are for tests and debugging. *)

val shadow_depth : t -> int [@@zero_alloc]
val shadow_slot_count : t -> int [@@zero_alloc]
val shadow_get : t -> int -> Memory.Addr.t [@@zero_alloc]
val shadow_set : t -> int -> Memory.Addr.t -> unit [@@zero_alloc]

(** {2 C-Backed Extra Root Slots}

    Contiguous array of pointer slots stored in C memory and scanned as GC extra
    roots ([holds_locals = false]). *)

val root_slot_push : t -> Memory.Addr.t -> int [@@zero_alloc]
val root_slot_pop : t -> unit [@@zero_alloc]
val root_slot_get : t -> int -> Memory.Addr.t [@@zero_alloc]
val root_slot_set : t -> int -> Memory.Addr.t -> unit [@@zero_alloc]
val root_slot_count : t -> int [@@zero_alloc]

module For_testing : sig
  val heap_iter : t -> f:(Memory.Addr.t -> unit) @ local -> unit
  val data_stack_iter : t -> f:(Memory.Addr.t -> unit) @ local -> unit
  val static_iter : t -> f:(Memory.Addr.t -> unit) @ local -> unit
  val mark_stack_capacity : t -> int [@@zero_alloc]
  val register_global_roots : t -> Memory.Addr.t -> count:int -> unit
  val unregister_global_roots : t -> Memory.Addr.t -> unit
  val register_global_roots_desc : t -> Memory.Addr.t -> desc:Header.t -> unit
  val unregister_global_roots_desc : t -> Memory.Addr.t -> unit
end
