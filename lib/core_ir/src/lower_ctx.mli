open! Import

val round_up_word : int -> int
val clear_word0_bit : Bitmap.t -> Bitmap.t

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

module Type_desc_key : sig
  type t =
    { size_words : int
    ; ptr_bitmap : Bitmap.t
    }
  [@@deriving compare, equal, hash, sexp_of]

  include Hashable.S_plain with type t := t
end

module Array_desc_key : sig
  type t =
    { elem_bytes : int
    ; elem_bitmap : Bitmap.t
    }
  [@@deriving compare, equal, hash, sexp_of]

  include Hashable.S_plain with type t := t
end

(** An immutable scanned static, by content. *)
module Scanned_constant : sig
  type t =
    { words : Static_data.Word.t array
    ; ptr_bitmap : Bitmap.t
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
    ; parent_default_poly : bool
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
    ; type_desc_memo : Static_id.t Type_desc_key.Table.t
    ; array_desc_memo : Static_id.t Array_desc_key.Table.t
    ; mutable constant_memo : Static_id.t Scanned_constant.Map.t
    ; mutable globals : Global.t Global_id.Map.t
    ; mutable next_global_id : int
    ; eval_global_map : Global_entry.t Compiled.Global_id.Table.t
    ; exn_names : string Queue.t
    ; exn_id_map : (int * Type.ty array option) Canonical_name.Table.t
    ; eval_generative_exn_ids :
        (int * Canonical_name.t * Type.ty array) Int.Table.t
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
    ; runtime_codegen : Runtime_codegen.t option
    ; run_sites : Type.ty Queue.t
    ; mutable run_site_memo : int Map.M(Type_key.Moded).t
    ; vp_paths : Module_path.t Queue.t
    ; vp_path_memo : int Module_path.Table.t
    ; sealed_tys : Type.ty Queue.t
    ; mutable sealed_ty_memo : int Map.M(Sealed_ty_key).t
    ; mutable pending_seal_tables : (Module_path.t option * Static_id.t) list
    ; seal_table_memo : Static_id.t Caller_vp_key.Table.t
    ; all_caller_vps : Module_path.t option Queue.t
    ; all_caller_vp_seen : Caller_vp_key.Hash_set.t
    ; program_static_bufs : Static_bufs.Site.t Int.Table.t
    ; poly_captures : Poly_capture.t Int.Table.t
    ; mutable next_poly_capture_id : int
    ; mutable jit_run : Jit_run.t option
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

  val static_buf
    :  t
    -> site:Compiled.Static_buf_site.t
    -> bytes:int
    -> Static_id.t

  val intern_bytes : t -> string -> Static_id.t
  val intern_cstr : t -> string -> Static_id.t

  val intern_type_desc
    :  t
    -> size_words:int
    -> ptr_bitmap:Bitmap.t
    -> Static_id.t

  val intern_array_desc
    :  t
    -> elem_bytes:int
    -> elem_bitmap:Bitmap.t
    -> Static_id.t

  val define_static_scanned
    :  t
    -> Static_id.t
    -> words:Static_data.Word.t array
    -> ptr_bitmap:Bitmap.t
    -> unit

  val add_static_scanned
    :  t
    -> words:Static_data.Word.t array
    -> ptr_bitmap:Bitmap.t
    -> Static_id.t

  (** As [add_static_scanned], of a block nothing writes to or compares by
      address: one per content, as [intern_bytes]. *)
  val intern_constant
    :  t
    -> words:Static_data.Word.t array
    -> ptr_bitmap:Bitmap.t
    -> Static_id.t

  val add_global
    :  t
    -> name:string
    -> bytes:int
    -> align:int
    -> ptr_bitmap:Bitmap.t
    -> mutable_:bool
    -> Global_id.t

  val add_global_with_init
    :  t
    -> init:Global.Init.t
    -> name:string
    -> bytes:int
    -> align:int
    -> ptr_bitmap:Bitmap.t
    -> mutable_:bool
    -> Global_id.t

  val intern_exn : ?arg_tys:Type.ty array -> t -> Canonical_name.t -> int

  val intern_fresh_exn
    :  t
    -> eval_id:int
    -> name:Canonical_name.t
    -> arg_tys:Type.ty array
    -> int

  val intern_vp_path : t -> Module_path.t -> int
  val intern_sealed_ty : t -> Type.ty option -> int
  val intern_run_site : t -> Type.ty -> int
  val add_poly_capture : t -> run_owned:bool -> Poly_capture.t -> int
  val remove_poly_capture : t -> int -> unit
  val reserve_seal_table : t -> Module_path.t option -> Static_id.t * int
  val encode_seal_delta : t -> prev_vps:int -> prev_tys:int -> string
  val viewpoint_seal : t -> Viewpoint_seal.t option

  val intern_extern
    :  t
    -> symbol:string
    -> signature:C_signature.t
    -> Extern_id.t

  val reserve_fn_id : t -> Fn_id.t
  val define_fn : t -> Func.t -> unit
  val remove_fn : t -> Fn_id.t -> unit
  val remove_global : t -> Global_id.t -> unit

  val finalize_program
    :  t
    -> init_fns:Fn_id.t list
    -> entry_fn:Fn_id.t option
    -> Program.t
end

(** Emits the 64-bit [Unmarked] header word for a fixed block of [bytes] bytes
    and pointer bitmap [ptr_bitmap]. For [> 50]-word mixed blocks, interns a
    [Type_desc] on [prog] and computes [(ptrtoint desc << 8) | (5 << 2)]. *)
val emit_fixed_header
  :  Prog_ctx.t
  -> Builder.t
  -> bytes:int
  -> ptr_bitmap:Bitmap.t
  -> Vreg.t

val emit_layout_header : Prog_ctx.t -> Builder.t -> Layout.t -> Vreg.t

module Slot_base : sig
  type t =
    | None_
    | Scalar of Scalar_slot.t
    | Frame of int

  val emit : Builder.t -> t -> Vreg.t
end

module Fn_ctx : sig
  type t =
    { prog : Prog_ctx.t
    ; b : Builder.t
    ; current_eval_fn : Compiled.Fn_id.t option
    ; loop_header : Block_id.t option
    ; frame_base : Slot_base.t
    ; frame_has_ptrs : bool
    ; env_base : Slot_base.t
    ; env_layout : Layout.t
    ; param_slots : Eval_slot.t array
    ; fn_region_slot : Scalar_slot.t option
    ; inner_regions : Scalar_slot.t list ref
    ; machine_blocks : Block_id.t array ref
    (** Of the [Compiled.Expr.Machine] being lowered: what its [Goto]s jump to. *)
    ; ret_layout : Layout.t
    ; ret_out : Vreg.t option
    ; ret_dst_base : Slot_base.t
    ; opaque_constants : bool
    ; owner_cell : Global_id.t option
    }

  val slot_addr : t -> Eval_slot.t -> Vreg.t
  val env_addr : t -> Vreg.t
  val ret_dst : t -> Vreg.t

  val alloc_with_header
    :  t
    -> placement:Compiled.Placement.t
    -> Vreg.t
    -> Vreg.t

  val alloc_array_block
    :  t
    -> placement:Compiled.Placement.t
    -> desc:Vreg.t
    -> capacity:Vreg.t
    -> Vreg.t

  val alloc_layout_block
    :  t
    -> placement:Compiled.Placement.t
    -> Layout.t
    -> Vreg.t

  val exit_fn_region : t -> unit
  val detach_regions : t -> unit
  val clear_dead_region_ptrs : t -> unit
  val raise_exn_unit : t -> exn_id:int -> unit
  val raise_exn_string : t -> exn_id:int -> msg:string -> unit
  val emit_return_from_dst : t -> dst:Vreg.t -> unit

  val read_discriminant
    :  t
    -> Layout.Discriminant.t
    -> src:Vreg.t
    -> Vreg.t option Or_error.t

  val write_plan_zero_ptrs : t -> Layout.Write_plan.t -> dst:Vreg.t -> unit
  val write_plan_tag : t -> Layout.Write_plan.t -> dst:Vreg.t -> unit Or_error.t

  val write_discriminant
    :  t
    -> Layout.Write_plan.t
    -> dst:Vreg.t
    -> unit Or_error.t

  val emit_arg_values : t -> Layout.t -> src:Vreg.t -> Vreg.t list

  val store_call_result
    :  t
    -> Layout.t
    -> result:Vreg.t option
    -> dst:Vreg.t
    -> unit
end
