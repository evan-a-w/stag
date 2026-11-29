open! Import

(** The runtime-backed monomorphising interpreter: lowers [Typed] programs to
    [Compiled] IR and executes them directly over [Stag_runtime] memory. *)

include module type of struct
  include Runtime_eval
end

val interpreter : (module Interpreter_intf.S)

val interpreter_with_config
  :  ?gc_config:Rt.Gc_config.t
  -> unit
  -> (module Interpreter_intf.S)

val to_interpreter : t -> Interpreter.t

(** Raises if [interpreter] is not a [t]. *)
val of_interpreter : Interpreter.t -> t

module Mono_type = Mono_type
module Slot = Slot
module Frame_layout = Frame_layout
module Compiled = Compiled
module Lower = Lower
module Scalar_stack = Scalar_stack
module Root_table = Root_table
module Layout_mem = Layout_mem
module Array_mem = Array_mem
module Runtime_objects = Runtime_objects
module Runtime_state = Runtime_state
module Value_reencode = Value_reencode
module Syntax_lift = Syntax_lift
module Syntax_decode = Syntax_decode
module Type_layout_util = Type_layout_util
module Budget = Budget
module Runtime_error = Runtime_error
module C_call = C_call
module Prim_eval = Prim_eval
module Quote_eval = Quote_eval
module Pattern_eval = Pattern_eval
module Intrinsic_eval = Intrinsic_eval
module Runtime_eval = Runtime_eval
