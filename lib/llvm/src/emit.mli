open! Import

(** The symbol of a function's definition. *)
val fn_symbol : Core_ir.Fn.t -> string

module Make (B : Ir_builder_intf.S) : Emit_intf.S with type result := B.result

val emit_text
  :  ?freestanding:bool
  -> ?linking:Linking.t
  -> ?gc_debug:bool
  -> Core_ir.Program.t
  -> string Or_error.t
