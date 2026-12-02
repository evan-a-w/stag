open! Import

module Value = struct
  type t = T : (module Interpreter_intf.Value with type t = 'a) * 'a -> t

  let sexp_of_t (T ((module V), value)) = V.sexp_of_t value

  let to_string_hum ?max_length (T ((module V), value)) =
    V.to_string_hum ?max_length value
  ;;

  let to_syntax (T ((module V), value)) syntax ~loc =
    V.to_syntax syntax value ~loc
  ;;
end

type t = T : (module Interpreter_intf.S with type t = 'a) * 'a -> t

let create (module I : Interpreter_intf.S) ~stamps =
  T ((module I), I.create ~stamps ())
;;

let set_output (T ((module I), t)) output = I.set_output t output
let set_argv (T ((module I), t)) argv = I.set_argv t argv
let with_output (T ((module I), t)) output ~f = I.with_output t output ~f
let set_limits (T ((module I), t)) limits = I.set_limits t limits
let set_check_code (T ((module I), t)) check = I.set_check_code t check

let add_ident_info (T ((module I), t)) ~ident ~info =
  I.add_ident_info t ~ident ~info
;;

let add_type_decl (T ((module I), t)) ~name ~decl =
  I.add_type_decl t ~name ~decl
;;

let add_scc (T ((module I), t)) scc ~allocations = I.add_scc t scc ~allocations

let splice (T ((module I), t)) ~code ~level ~entry ~reflect =
  I.splice t ~code ~level ~entry ~reflect
;;

let run (T ((module I), t)) expr ~level ~reflect =
  I.run t expr ~level ~reflect
  |> Or_error.map ~f:(fun value -> Value.T ((module I.Value), value))
;;

let global_info (T ((module I), t)) ~ident = I.global_info t ~ident

let run_expect_test (T ((module I), t)) test ~on_expect =
  I.run_expect_test t test ~on_expect
;;

let eval_toplevel (T ((module I), t)) ~ident = I.eval_toplevel t ~ident

let find (T ((module I), t)) ~ident =
  I.find t ~ident
  |> Or_error.map ~f:(fun value -> Value.T ((module I.Value), value))
;;

let state (type a) (T ((module I), t)) (id : a Type_equal.Id.t) : a option =
  match Type_equal.Id.same_witness I.type_id id with
  | Some T -> Some t
  | None -> None
;;

module Inert = struct
  module Value = struct
    type t = Nothing.t [@@deriving sexp_of]

    let to_string_hum ?max_length:_ = Nothing.unreachable_code
    let to_syntax _ t ~loc:_ = Nothing.unreachable_code t
  end

  type t = unit

  let type_id = Type_equal.Id.create ~name:"Interpreter.inert" sexp_of_opaque
  let create ~stamps:_ () = ()
  let set_output () _ = ()
  let set_argv () _ = ()
  let with_output () _ ~f = f ()
  let set_limits () _ = ()
  let set_check_code () _ = ()
  let add_ident_info () ~ident:_ ~info:_ = ()
  let add_type_decl () ~name:_ ~decl:_ = ()
  let add_scc () _ ~allocations:_ = ()

  let cannot what =
    Or_error.error_s [%message "An inert interpreter cannot" what]
  ;;

  let splice () ~code:_ ~level:_ ~entry:_ ~reflect:_ = cannot "splice"
  let run () _ ~level:_ ~reflect:_ = cannot "run"
  let global_info () ~ident:_ = None
  let run_expect_test () _ ~on_expect:_ = cannot "run expect tests"
  let eval_expr ?bindings:_ () _ = cannot "evaluate"
  let eval_toplevel () ~ident:_ = cannot "evaluate"
  let find () ~ident:_ = cannot "evaluate"
end

let inert () = T ((module Inert), ())
