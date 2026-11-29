open! Import
include Runtime_eval

let interpreter = (module Runtime_eval : Interpreter_intf.S)

let interpreter_with_config ?gc_config () =
  (module struct
    include Runtime_eval

    let create ~stamps () =
      Runtime_eval.create_with_config ?gc_config ~stamps ()
    ;;
  end : Interpreter_intf.S)
;;

let to_interpreter t = Interpreter.T ((module Runtime_eval), t)

let of_interpreter interpreter =
  match Interpreter.state interpreter type_id with
  | Some t -> t
  | None ->
    raise_s [%message "Stag_runtime_eval.of_interpreter: not a runtime_eval"]
;;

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
