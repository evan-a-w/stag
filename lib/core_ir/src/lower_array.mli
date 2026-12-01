open! Import
open Lower_ctx

val lower_literal
  :  Fn_ctx.t
  -> elem_layout:Layout.t
  -> item_slots:Eval_slot.t array
  -> placement:Compiled.Placement.t
  -> dst_p:Vreg.t
  -> unit

val lower_length : Fn_ctx.t -> arr_p:Vreg.t -> dst_s:Vreg.t -> unit

val lower_get
  :  Fn_ctx.t
  -> elem_layout:Layout.t
  -> arr_p:Vreg.t
  -> idx_s:Vreg.t
  -> dst_s:Vreg.t
  -> dst_p:Vreg.t
  -> unit

val lower_set
  :  Fn_ctx.t
  -> elem_layout:Layout.t
  -> arr_p:Vreg.t
  -> idx_s:Vreg.t
  -> val_s:Vreg.t
  -> val_p:Vreg.t
  -> unit

(** The address of a pointer-free element; the header's if it is zero-size. *)
val lower_element_addr
  :  Fn_ctx.t
  -> elem_layout:Layout.t
  -> arr_p:Vreg.t
  -> idx_s:Vreg.t
  -> dst_p:Vreg.t
  -> unit

val lower_make
  :  Fn_ctx.t
  -> placement:Compiled.Placement.t
  -> elem_layout:Layout.t
  -> len_s:Vreg.t
  -> val_s:Vreg.t
  -> val_p:Vreg.t
  -> dst_p:Vreg.t
  -> unit

val lower_push
  :  Fn_ctx.t
  -> elem_layout:Layout.t
  -> arr_p:Vreg.t
  -> val_s:Vreg.t
  -> val_p:Vreg.t
  -> unit

val lower_pop
  :  Fn_ctx.t
  -> elem_layout:Layout.t
  -> pop_plan:Compiled.Array_pop_plan.t
  -> arr_p:Vreg.t
  -> dst_s:Vreg.t
  -> dst_p:Vreg.t
  -> unit Or_error.t

val lower_clear : Fn_ctx.t -> elem_layout:Layout.t -> arr_p:Vreg.t -> unit

val lower_copy
  :  Fn_ctx.t
  -> placement:Compiled.Placement.t
  -> elem_layout:Layout.t
  -> arr_p:Vreg.t
  -> dst_p:Vreg.t
  -> unit
