open! Import

(** Checks that an exception reached through several views of its module (and
    through the module itself) can't convert between their types where that
    breaks an abstraction.

    The paths to an exception are its module's and those of every view (sealed
    alias, or alias a signature describes) of that module, aliases of views
    followed. A view belongs to the module declaring it, which wrote its
    signature; the module's own path belongs to the root. From each module [F]
    enclosing a view's, every two paths visible from [F] that don't both belong
    to modules enclosing [F] must take equivalent arguments as [F] sees them:
    the same types, or nominal variants and records (and their arguments)
    visible from [F] whose constructors or fields take equivalent types. An
    abstract type is only equivalent to itself, so converting between the two
    reveals nothing [F] can't already write. *)
val check : Program_env.t -> (Module_scope.t * string) list -> unit
