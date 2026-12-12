open! Import

val round_up_word : int -> int
val header_scanned_i64 : size_words:int -> scalar_words:int -> int64

module Global_init_state : sig
  val uninitialized : int
  val evaluating : int
  val evaluated : int
  val failed : int
end

module Global_entry : sig
  type t =
    | Static_fn of Static_id.t option
    | Const_scalar of
        { data_g : Global_id.t
        ; layout : Layout.t
        }
    | Value of
        { data_g : Global_id.t
        ; state_g : Global_id.t
        ; init_fn : Fn_id.t
        ; force_fn : Fn_id.t option
        ; layout : Layout.t
        }
    | Boxed_mut of
        { data_g : Global_id.t
        ; state_g : Global_id.t
        ; init_fn : Fn_id.t
        ; force_fn : Fn_id.t
        ; content_layout : Layout.t
        }
end

module Fn_info : sig
  type t =
    { direct_id : Fn_id.t
    ; apply_ids : Fn_id.t array
    ; static_closure : Static_id.t option
    ; has_env : bool
    ; needs_region : bool
    ; uses_caller_region : bool
    ; owner_cell : Global_id.t option
    (** With run-time code generation, the cell of the owner of the run object
        the function is the run's own of ([Lower.Jit]): its closures and partial
        applications carry the owner, its frames hold it. *)
    }
end

module Caller_vp_key : sig
  type t = Module_path.t option [@@deriving compare, equal, hash, sexp_of]

  include Hashable.S_plain with type t := t
end

module Sealed_ty_key : sig
  type t = Syntax.Sealed_ty.t [@@deriving compare, equal, sexp_of]

  include Comparator.S with type t := t
end

module Extern_key : sig
  type t =
    { symbol : string
    ; signature : C_signature.t
    }
  [@@deriving compare, equal, hash, sexp_of]

  include Hashable.S_plain with type t := t
end

module Intrinsic_apply_key : sig
  type t =
    { intrinsic : Intrinsic.t
    ; loc : string
    ; intrinsic_info : Compiled.Intrinsic_info.t option
    ; param_layouts : Layout.t list
    ; result_layout : Layout.t
    ; placement : Compiled.Placement.t
    }
  [@@deriving compare, equal, hash, sexp_of]

  include Hashable.S_plain with type t := t
end

(** An immutable scanned static, by content. *)
module Scanned_constant : sig
  type t =
    { scalar_words : Static_data.Word.t array
    ; ptr_words : Static_data.Ptr_word.t array
    }

  include Comparable.S_plain with type t := t
end

module Poly_capture : sig
  module Kind = Stag_runtime_eval.Lower.Poly_binding.Kind

  type t =
    { kind : Kind.t
    ; scheme : Stag_runtime_eval.Mono_type.Mono_ty.t
    ; mode : Mode.Const.t
    ; owner : Typed.Allocation.Owner.t option
    ; viewpoint : Module_path.t option
    ; parent_subst : Stag_runtime_eval.Mono_type.Subst.t
    ; sub_idents : Typed.Ident.t list
    }
  [@@deriving sexp_of]
end

(** What [Lower.Jit.add] lowers the items of its run object with. *)
module Jit_run : sig
  type t =
    { owner_cell : Global_id.t
    ; static_bufs : Static_bufs.Lowering.t
    ; poly_captures : int Queue.t
    (** The [poly_id]s added while lowering run-owned code, removed when the run
        object is freed. *)
    }
end

module Prog_ctx : sig
  type t =
    { eval_lower : Eval_lower.t
    ; freestanding : bool
    ; mutable statics : Static_data.t Static_id.Map.t
    ; mutable next_static_id : int
    ; undefined_statics : Static_id.Hash_set.t
    ; bytes_memo : Static_id.t String.Table.t
    ; cstr_memo : Static_id.t String.Table.t
    ; mutable constant_memo : Static_id.t Scanned_constant.Map.t
    ; mutable globals : Global.t Global_id.Map.t
    ; mutable next_global_id : int
    ; eval_global_map : Global_entry.t Compiled.Global_id.Table.t
    ; exn_names : string Queue.t
    ; exn_id_map : int Canonical_name.Table.t
    ; eval_generative_exn_ids : int Int.Table.t
    ; externs : Extern_decl.t Queue.t
    ; extern_memo : Extern_id.t Extern_key.Table.t
    ; mutable fns : Func.t Fn_id.Map.t
    ; mutable next_fn_id : int
    ; undefined_fns : Fn_id.Hash_set.t
    ; eval_fn_map : Fn_info.t Compiled.Fn_id.Table.t
    ; prim_apply_memo : (Fn_id.t array * Static_id.t) Prim.Kind.Table.t
    ; intrinsic_apply_memo :
        (Fn_id.t array * Static_id.t) Intrinsic_apply_key.Table.t
    ; extern_apply_memo : (Fn_id.t array * Static_id.t) Extern_key.Table.t
    ; expect_points : string Located.t Queue.t option
    (** With a test harness, the [[%expect]]s lowered, by the index their
        markers name. *)
    ; runtime_codegen : Runtime_codegen.t option
    ; run_sites : Type.ty Queue.t
    (** The type each [Stag.Code.run] lowered runs at, by the index it passes
        [Runtime_fn.Jit_run]. *)
    ; mutable run_site_memo : int Map.M(Type_key.Moded).t
    ; vp_paths : Module_path.t Queue.t
    (** Deduplicated module viewpoint paths, indexed by [vp_id >= 0]. *)
    ; vp_path_memo : int Module_path.Table.t
    ; sealed_tys : Type.ty Queue.t
    (** Deduplicated sealed types, the one of id [ty_id] at
        [ty_id - Code_wire.Tags.no_sealed_ty - 1]. *)
    ; mutable sealed_ty_memo : int Map.M(Sealed_ty_key).t
    ; mutable pending_seal_tables : (Module_path.t option * Static_id.t) list
    ; seal_table_memo : Static_id.t Caller_vp_key.Table.t
    ; all_caller_vps : Module_path.t option Queue.t
    ; all_caller_vp_seen : Caller_vp_key.Hash_set.t
    ; program_static_bufs : Static_bufs.Site.t Int.Table.t
    (** By [Compiled.Static_buf_site.Program], with its size. *)
    ; poly_captures : Poly_capture.t Int.Table.t
    (** Polymorphic locals captured by quotes, indexed by [poly_id]. *)
    ; mutable next_poly_capture_id : int
    ; mutable jit_run : Jit_run.t option (** While [Lower.Jit.add] lowers. *)
    }

  val create
    :  ?freestanding:bool
    -> ?expect_points:bool
    -> ?runtime_codegen:Runtime_codegen.t
    -> Eval_lower.t
    -> t

  val reserve_static_id : t -> Static_id.t
  val define_static : t -> Static_id.t -> Static_data.Kind.t -> unit
  val add_static : t -> Static_data.Kind.t -> Static_id.t

  (** The buffer of the call of [Unsafe.Raw_ptr.static_buf] at [site], of
      [bytes] bytes: one per site, made the first time it is asked for, or, for
      a run's, by [Lower.Jit.add]'s [Static_bufs]. *)
  val static_buf
    :  t
    -> site:Compiled.Static_buf_site.t
    -> bytes:int
    -> Static_id.t

  val intern_bytes : t -> string -> Static_id.t
  val intern_cstr : t -> string -> Static_id.t

  val add_static_scanned
    :  t
    -> scalar_words:Static_data.Word.t array
    -> ptr_words:Static_data.Ptr_word.t array
    -> Static_id.t

  (** As [add_static_scanned], of a block nothing writes to or compares by
      address: one per content, as [intern_bytes]. *)
  val intern_constant
    :  t
    -> scalar_words:Static_data.Word.t array
    -> ptr_words:Static_data.Ptr_word.t array
    -> Static_id.t

  val add_global
    :  t
    -> name:string
    -> scalar_bytes:int
    -> scalar_align:int
    -> ptr_words:int
    -> mutable_:bool
    -> Global_id.t

  val add_global_with_init
    :  t
    -> init:Global.Init.t
    -> name:string
    -> scalar_bytes:int
    -> scalar_align:int
    -> ptr_words:int
    -> mutable_:bool
    -> Global_id.t

  val intern_exn : t -> Canonical_name.t -> int
  val intern_fresh_exn : t -> eval_id:int -> name:string -> int
  val intern_vp_path : t -> Module_path.t -> int
  val intern_sealed_ty : t -> Type.ty option -> int

  (** The index of a run site at [ty] in [run_sites]: shared with every one at
      an interchangeable type ([Type_key.Moded.is_closed]). *)
  val intern_run_site : t -> Type.ty -> int

  val add_poly_capture : t -> run_owned:bool -> Poly_capture.t -> int
  val remove_poly_capture : t -> int -> unit

  (** Reserves (or reuses within the current module) the static seal decision
      table for [caller_vp], returning [(table_static_id, caller_vp_id)] where
      [caller_vp_id = -1] for [None]. The table's bytes are populated in
      [finalize_program] using [Viewpoint_seal.should_seal] once all viewpoints
      and sealed types of the module are interned. *)
  val reserve_seal_table : t -> Module_path.t option -> Static_id.t * int

  (** Encodes incremental seal entries [(caller_vp_id, code_vp_id, ty_id)]
      needed by previously lowered caller viewpoints for any [vp_paths] or
      [sealed_tys] newly added since [(prev_vps, prev_tys)] (empty string if
      none). *)
  val encode_seal_delta : t -> prev_vps:int -> prev_tys:int -> string

  val viewpoint_seal : t -> Viewpoint_seal.t option

  val intern_extern
    :  t
    -> symbol:string
    -> signature:C_signature.t
    -> Extern_id.t

  val reserve_fn_id : t -> Fn_id.t
  val define_fn : t -> Func.t -> unit

  (** Removes a function or global nothing names anymore (of a freed run
      object). *)
  val remove_fn : t -> Fn_id.t -> unit

  val remove_global : t -> Global_id.t -> unit

  (** Defines the statics only known once the program is complete (seal tables),
      checking every reserved function and static is defined. *)
  val finish_lowering : t -> unit

  val finalize_program
    :  t
    -> init_fns:Fn_id.t list
    -> entry_fn:Fn_id.t option
    -> Program.t
end

module Fn_ctx : sig
  type t =
    { prog : Prog_ctx.t
    ; b : Builder.t
    ; current_eval_fn : Compiled.Fn_id.t option
    ; loop_header : Block_id.t option
    ; frame_scalar_slot : Scalar_slot.t option
    ; frame_shadow_base : Shadow_slot.t
    ; frame_ptr_words : int
    ; env_scalar_slot : Scalar_slot.t option
    ; env_shadow_base : Shadow_slot.t option
    ; env_layout : Layout.t
    ; param_slots : Eval_slot.t array
    ; fn_region_slot : Scalar_slot.t option
    ; inner_regions : Scalar_slot.t list ref
    ; ret_layout : Layout.t
    ; ret_out : (Vreg.t * Vreg.t) option
    ; ret_dst_s_slot : Scalar_slot.t option
    ; ret_dst_p_slot : Shadow_slot.t option
    ; opaque_constants : bool
    ; owner_cell : Global_id.t option
    }

  val slot_s : t -> Eval_slot.t -> Vreg.t
  val slot_p : t -> Eval_slot.t -> Vreg.t
  val env_s : t -> Vreg.t
  val env_p : t -> Vreg.t
  val ret_dst : t -> Vreg.t * Vreg.t

  val alloc_with_header
    :  t
    -> placement:Compiled.Placement.t
    -> Vreg.t
    -> Vreg.t

  val alloc_layout_block
    :  t
    -> placement:Compiled.Placement.t
    -> Layout.t
    -> Vreg.t

  val exit_fn_region : t -> unit
  val clear_dead_region_ptrs : t -> unit
  val raise_exn_unit : t -> exn_id:int -> unit
  val raise_exn_string : t -> exn_id:int -> msg:string -> unit
  val emit_return_from_dst : t -> dst_s:Vreg.t -> dst_p:Vreg.t -> unit

  val read_discriminant
    :  t
    -> Layout.Discriminant.t
    -> src_s:Vreg.t
    -> src_p:Vreg.t
    -> Vreg.t option Or_error.t

  val write_plan_zero_ptrs : t -> Layout.Write_plan.t -> dst_p:Vreg.t -> unit

  val write_plan_tag
    :  t
    -> Layout.Write_plan.t
    -> dst_s:Vreg.t
    -> dst_p:Vreg.t
    -> unit Or_error.t

  val write_discriminant
    :  t
    -> Layout.Write_plan.t
    -> dst_s:Vreg.t
    -> dst_p:Vreg.t
    -> unit Or_error.t

  val emit_arg_values
    :  t
    -> Layout.t
    -> src_s:Vreg.t
    -> src_p:Vreg.t
    -> Vreg.t list

  val store_call_result
    :  t
    -> Layout.t
    -> result:Vreg.t option
    -> dst_s:Vreg.t
    -> dst_p:Vreg.t
    -> unit
end
