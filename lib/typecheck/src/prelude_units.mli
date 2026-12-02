open! Import

(** The prelude, in units: each module of [Core] (eg. [Core.Sexp]), and the rest
    ([prelude]). Its names are declared once, and each unit is checked once,
    when a check first uses a name of it, in a [Program_env.t] of its own, with
    ids of its own, then added to each check using a name of it, after the units
    it uses. Units that use each other are checked as one. So what a check gives
    does not depend on the units checked before it, and nothing it does changes
    them: it uses snapshots of their toplevels' modes
    ([Program_env.imported_entry]). *)
type t

(** Of [toplevels], with [const_toplevels]: shared by every call with the same
    [toplevels] (physically) and [const_toplevels], while [toplevels] is alive,
    unless sharing is off. *)
val find : Syntax.Toplevel.t list -> const_toplevels:bool -> t

(** Whether [find] shares: on by default. Off, each call gives a [t] of its own,
    so a check checks the units it uses itself. *)
val set_sharing : bool -> unit

(** Forgets the [t]s shared so far. *)
val clear_shared : unit -> unit

(** The prelude's root module, outside a program's. *)
val scope : t -> Module_scope.t

val const_toplevels : t -> bool

(** The splices of the prelude, which has none, fail. *)
val no_splices
  :  Module_scope.Splice.t
  -> (Syntax.Toplevel.t list, Module_scope.Force_error.t) Result.t

(** Checks the unit [name], whose declarations are [items], in order, in a
    [Program_env.t] it makes, [prepare]d with [~own:name], whose ids, idents,
    layout and allocation ids start at [first_id]. *)
type check =
  t
  -> name:string
  -> first_id:int
  -> on_type_decl:(name:string -> decl:Signature.Type_decl.t -> unit)
  -> (Module_scope.t * Syntax.Toplevel.t) list
  -> Program_env.t

(** Readies [env] to see the prelude: declares the builtin types, and the
    prelude's externals, reports the errors of declaring its names, and adds the
    units [env] uses as it first looks up a name of each, [check]ing them if not
    yet checked. [own], the unit [env] checks, if any, is not added. Each unit
    checked counts a step of [typecheck.prelude_units] ([Work]). *)
val prepare : t -> Program_env.t -> ?own:string -> check:check -> unit -> unit
