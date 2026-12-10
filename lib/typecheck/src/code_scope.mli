open! Import

(** Checks the code of [scope] with [f] (see [Uses.code_checked]), settling its
    splices once it is inferred. *)
val checking_code : Fresh.t -> Scope.t -> (unit -> 'a) -> 'a

(** The scope of a toplevel's code in [module_], at [level]. *)
val toplevel_scope
  :  ?generated:Generated.t
  -> ?check_modes:bool
  -> Fresh.t
  -> Program_env.t
  -> Module_scope.t
  -> level:int
  -> in_expect_test:bool
  -> Scope.t
