open! Import

(** Building printed [Signature.t] values from checked modules and seals. *)

(** A toplevel's least stage, and the least provenance and access of what its
    uses see: of a [let mut], what it holds. *)
val value_mode
  :  mode:Binding.t
  -> held:Binding.t option
  -> Mode.Stage.t * Mode.Provenance.t * Mode.Access.t

(** The signature items of the sealed module [sealed], of [items], as [outside]
    sees them. [exceptions_in]: the module holding [sealed]'s exceptions, when
    [sealed] is a sealed alias. An item that [outside] can't see, as its types
    are cyclic seen through the seal, is left out (an abstract type for a type),
    and its error passed to [report] with the item. *)
val sealed_signature
  :  ?exceptions_in:Module_scope.t
  -> report:(Syntax.Module_type.Item.t -> Typecheck_error.t -> unit)
  -> ?functors:bool
  -> Fresh.t
  -> Program_env.t
  -> Module_scope.t
  -> Module_scope.t
  -> items:Syntax.Module_type.Item.t list
  -> Signature.Item.t list

(** The signature of [module_]. Without [complete], what did not check is left
    out. *)
val signature
  :  Fresh.t
  -> Program_env.t
  -> Module_scope.t
  -> complete:bool
  -> Signature.t
