open! Import

(** Checks that an exception reached through several views of its module can't
    convert between their types where that breaks an abstraction.

    The views of a module are its sealed aliases and the aliases signatures
    describe, aliases of views followed. A view belongs to the module declaring
    it, the module itself to the root. From each module [F] enclosing a view's,
    if [F] sees the module itself through no seal, each view visible from [F]
    not belonging to a module enclosing [F] must take arguments equivalent to
    the module's, the view's own abstract types standing for any type (the
    target's types they abstract, as signature matching made them). Otherwise
    every two of its paths visible from [F] that don't both belong to modules
    enclosing [F] must take equivalent arguments as [F] sees them: the same
    types, or nominal variants and records (and their arguments) visible from
    [F] whose constructors or fields take equivalent types. An abstract type is
    only equivalent to itself, so converting between the two reveals nothing [F]
    can't already write. *)
val check : Program_env.t -> (Module_scope.t * string) list -> unit
