open! Import

(** A module checked against its interface only: its implementation is made of
    the interface's items, a [val] declared of its signature's type and mode,
    bound to code raising [Failure] (an initialization error if run at compile
    time), and it is not matched against the interface. Code using it from
    outside sees only the interface, so it is checked as it would be against the
    real implementation, but can't be run.

    [sealed name mty] is the stub of the module [name] sealed by [mty], or
    [None] if [mty] has items it can't stub: [include] or [module] of module
    types other than [sig ... end] and those declared earlier in it (by a single
    name), and [with module]. *)
val sealed : Syntax.Name.t -> Syntax.Module_type.t -> Syntax.Toplevel.t option

(** Synthetic filename used by stubbed module values. *)
val file : Loc.File.t

(** Whether a sealed module with these attributes is a stub. *)
val is_stub : Syntax.Attribute.t list -> bool

(** [toplevel], a sealed module or functor, marked as a stub: not matched
    against its signature. *)
val mark : Syntax.Toplevel.t -> Syntax.Toplevel.t

(** The stub implementation of elaborated signature items, as [sealed]'s. *)
val of_items : Syntax.Module_type.Item.t list -> Syntax.Toplevel.t list option

(** Whether [error] was raised by compile-time evaluation hitting a stubbed
    module value. *)
val is_error : Typecheck_error.t -> bool
