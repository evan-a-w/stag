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

  let same (T ((module A), a)) (T ((module B), b)) ~same_name =
    match Type_equal.Id.same_witness A.type_id B.type_id with
    | Some T -> A.same a b ~same_name
    | None -> false
  ;;
end

type t = T : (module Interpreter_intf.S with type t = 'a) * 'a -> t

let create (module I : Interpreter_intf.S) ~stamps =
  T ((module I), I.create ~stamps ())
;;

let set_output (T ((module I), t)) output = I.set_output t output
let set_argv (T ((module I), t)) argv = I.set_argv t argv
let with_input (T ((module I), t)) input ~f = I.with_input t input ~f
let with_output (T ((module I), t)) output ~f = I.with_output t output ~f
let set_limits (T ((module I), t)) limits = I.set_limits t limits
let set_check_code (T ((module I), t)) check = I.set_check_code t check
let set_viewpoint_seal (T ((module I), t)) seal = I.set_viewpoint_seal t seal
let set_fresh_type_id (T ((module I), t)) fresh = I.set_fresh_type_id t fresh
let set_frames (T ((module I), t)) frames = I.set_frames t frames

let add_type_decl (T ((module I), t)) ~name ~decl =
  I.add_type_decl t ~name ~decl
;;

let add_scc (T ((module I), t)) scc ~allocations = I.add_scc t scc ~allocations

let splice (T ((module I), t)) ~code ~owner ~level ~viewpoint ~entry ~reflect =
  I.splice t ~code ~owner ~level ~viewpoint ~entry ~reflect
;;

let run (T ((module I), t)) ?viewpoint expr ~level ~reflect =
  I.run t ?viewpoint expr ~level ~reflect
  |> Or_error.map ~f:(fun value -> Value.T ((module I.Value), value))
;;

let apply_syntax
  (T ((module I), t))
  ?viewpoint
  (fn : Value.t)
  ~input_kind
  ~input
  ~output_kind
  ~loc
  ~reflect
  =
  let (Value.T ((module V), fn)) = fn in
  match Type_equal.Id.same_witness I.Value.type_id V.type_id with
  | Some T ->
    I.apply_syntax t ?viewpoint fn ~input_kind ~input ~output_kind ~loc ~reflect
  | None ->
    Or_error.error_s
      [%message
        "Interpreter.apply_syntax: function value is from a different \
         interpreter"]
;;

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

let creator (T ((module I), _)) ~stamps = create (module I) ~stamps
let kind (T ((module I), _)) = Type_equal.Id.uid I.type_id
let find_toplevel t ~ident = find t ~ident:(Typed.Toplevel_ident.to_ident ident)
