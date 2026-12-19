open! Import
open Lower_ctx

val lower_literal
  :  Fn_ctx.t
  -> elem_layout:Layout.t
  -> item_slots:Eval_slot.t array
  -> placement:Compiled.Placement.t
  -> dst:Vreg.t
  -> unit

val lower_length : Fn_ctx.t -> arr:Vreg.t -> dst:Vreg.t -> unit
val lower_capacity : Fn_ctx.t -> arr:Vreg.t -> dst:Vreg.t -> unit

val lower_get
  :  Fn_ctx.t
  -> elem_layout:Layout.t
  -> arr:Vreg.t
  -> idx:Vreg.t
  -> dst:Vreg.t
  -> unit

val lower_set
  :  Fn_ctx.t
  -> elem_layout:Layout.t
  -> arr:Vreg.t
  -> idx:Vreg.t
  -> value:Vreg.t
  -> unit

(** The address of an element; the header's if it is zero-size. *)
val lower_element_addr
  :  Fn_ctx.t
  -> elem_layout:Layout.t
  -> arr:Vreg.t
  -> idx:Vreg.t
  -> dst:Vreg.t
  -> unit

val lower_make
  :  Fn_ctx.t
  -> placement:Compiled.Placement.t
  -> elem_layout:Layout.t
  -> len:Vreg.t
  -> value:Vreg.t
  -> dst:Vreg.t
  -> unit

val lower_push
  :  Fn_ctx.t
  -> elem_layout:Layout.t
  -> arr:Vreg.t
  -> value:Vreg.t
  -> unit

val lower_pop
  :  Fn_ctx.t
  -> elem_layout:Layout.t
  -> pop_plan:Compiled.Array_pop_plan.t
  -> arr:Vreg.t
  -> dst:Vreg.t
  -> unit Or_error.t

val lower_clear : Fn_ctx.t -> elem_layout:Layout.t -> arr:Vreg.t -> unit

val lower_copy
  :  Fn_ctx.t
  -> placement:Compiled.Placement.t
  -> elem_layout:Layout.t
  -> arr:Vreg.t
  -> dst:Vreg.t
  -> unit
