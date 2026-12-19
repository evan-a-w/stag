open! Import

(* Checks the code of [scope] (see [Uses.code_checked]), settling its splices
   once it is inferred. *)
let checking_code t (scope : Scope.t) f =
  (* Even if [f] raises: the uses it handed on are not left generalized. *)
  Type_env.with_viewpoint scope.program.type_env scope.module_ (fun () ->
    Exn.protect
      ~f:(fun () ->
        let result = f () in
        Scope.settle_pending scope;
        result)
      ~finally:(fun () -> Uses.code_checked t scope))
;;

let toplevel_scope
  ?generated
  ?(check_modes = true)
  t
  program
  module_
  ~level
  ~in_expect_test
  =
  let rank = 1 in
  let scc =
    Scc_frame.create
      (Fresh.id t)
      (Code { within = Stack.top program.Program_env.checking })
  in
  { Scope.program
  ; level
  ; rank
  ; locals = Env.create ()
  ; local_modules = String.Map.empty
  ; local_modules_by_path = Module_path.Map.empty
  ; local_implicits = []
  ; row_args = Int.Map.empty
  ; local_implicit_funs = String.Map.empty
  ; local_spec_memo = Scope.Local_spec_key.Table.create ()
  ; evidence_component = None
  ; local_struct = None
  ; expanding_functors = Module_path.Set.empty
  ; implicit_instance = None
  ; quote = None
  ; module_
  ; scc
  ; annotation_vars =
      Type_env.Annotation_vars.create program.type_env ~module_ ~rank
  ; in_expect_test
  ; in_generic_implicit_body = false
  ; instance_params = []
  ; in_functor_specialization = false
  ; generated
  ; syntax_splice = None
  ; macro_depth = 0
  ; locks = []
  ; params = []
  ; allocations = None
  ; owner = None
  ; uses = Uses.of_code program scc
  ; pending_splices = Pending_splices.create ()
  ; pending_implicits = Pending_implicits.create ()
  ; functor_body_binding = ""
  ; functor_body_sites = None
  ; functor_body_site = None
  ; implicit_choices = None
  ; expansion = false
  ; warnings = Module_scope.warnings module_
  ; yield_target = Outside
  ; chosen_into = []
  ; check_modes
  }
;;
