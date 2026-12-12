open! Import

(* Checks the code of [scope] (see [Uses.code_checked]), settling its splices
   once it is inferred. *)
let checking_code t (scope : Scope.t) f =
  (* Even if [f] raises: the uses it handed on are not left generalized. *)
  Type_env.with_viewpoint scope.program.type_env scope.module_ (fun () ->
    Exn.protect
      ~f:(fun () ->
        let result = f () in
        Pending_splices.settle scope.pending_splices;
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
  ; local_struct = None
  ; quote = None
  ; module_
  ; scc
  ; annotation_vars = Type_env.Annotation_vars.create program.type_env ~rank
  ; in_expect_test
  ; generated
  ; syntax_splice = None
  ; locks = []
  ; params = []
  ; allocations = None
  ; owner = None
  ; uses = Uses.of_code program scc
  ; pending_splices = Pending_splices.create ()
  ; expansion = false
  ; warnings = Module_scope.warnings module_
  ; check_modes
  }
;;
