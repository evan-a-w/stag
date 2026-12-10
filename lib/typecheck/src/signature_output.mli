open! Import

(** Building printed [Signature.t] values from checked modules and seals. *)

(** A toplevel's least stage, and the least provenance and access of what its
    uses see: of a [let mut], what it holds. *)
val value_mode
  :  mode:Binding.t
  -> held:Binding.t option
  -> Mode.Stage.t * Mode.Provenance.t * Mode.Access.t

(** The signature items of the sealed module [sealed], rendered directly from
    its instantiated [Compiled_sig.t], as [outside] sees them. [exceptions_in]:
    the module holding [sealed]'s exceptions, when [sealed] is a sealed alias. *)
val sealed_signature
  :  ?exceptions_in:Module_scope.t
  -> ?functors:bool
  -> Fresh.t
  -> Program_env.t
  -> Module_scope.t
  -> Module_scope.t
  -> Compiled_sig.t
  -> Signature.Item.t list

(** The signature of [module_]. Without [complete], what did not check is left
    out. *)
val signature
  :  Fresh.t
  -> Program_env.t
  -> Module_scope.t
  -> complete:bool
  -> Signature.t
