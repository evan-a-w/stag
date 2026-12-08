open! Import

(** The prelude, in units: each module of [Core] (eg. [Core.Sexp]), and the rest
    ([prelude]). Its names are declared once, and each unit is checked when a
    check first uses a name of it, in a [Program_env.t] of its own, with ids of
    its own and an interpreter of its own, then added to the check, after the
    units it uses. Units that use each other are checked as one. A unit is
    checked once for all checks unless a check may change it: one with [let mut]
    toplevels or toplevels whose types are not generalized, or using such a
    unit, is checked once per check ([Session]). So what a check gives does not
    depend on the units checked before it, and nothing it does changes a shared
    unit: it uses snapshots of their toplevels' modes ([Imports.entry]).

    The prelude's compile-time code (its splices) runs once per unit checked:
    once per process for a shared unit, whichever check first uses it, as
    compile-time code is taken to be pure. What it prints is dropped, and what
    it observes of the world (the time, files, C calls) is that of its first
    run, frozen for every later check. It runs within fixed limits ([limits] in
    prelude_units.ml), not the check's ([Interpreter.set_limits]), so that what
    a unit gives doesn't depend on the check that first used it. *)
type t

module Settings : sig
  type t =
    { shared : bool
    (** Whether [find] shares. If not, each call gives a [t] of its own, so a
        check checks the units it uses itself. *)
    ; id_block : int option
    (** For tests of running out of ids: makes the blocks of ids of the units,
        and of a program, of this many ids, if smaller than they would be. *)
    }
  [@@deriving sexp_of]

  (** Shared, with blocks as large as they can be. *)
  val default : t
end

(** Of [toplevels], with [const_toplevels], whose compile-time code runs in
    interpreters of [interpreter]'s kind: if [settings] say so, shared by every
    call with the same [toplevels] (physically), [const_toplevels], kind of
    interpreter and [id_block], while [toplevels] is reachable. *)
val find
  :  Syntax.Toplevel.t list
  -> const_toplevels:bool
  -> interpreter:Interpreter.t
  -> settings:Settings.t
  -> t

(** Forgets the [t]s shared so far. *)
val clear_shared : unit -> unit

(** The prelude's root module, outside a program's. *)
val scope : t -> Module_scope.t

(** Whether the module at [path] is checked by the unit (group) [name]. *)
val owns : t -> name:string -> Module_path.t -> bool

val const_toplevels : t -> bool

(** The splices of the prelude, which has none, fail. *)
val no_splices
  :  Module_scope.Splice.t
  -> (Syntax.Toplevel.t list, Module_scope.Force_error.t) Result.t

(** The units not shared that one check uses. *)
module Session : sig
  type t

  val create : unit -> t
end

(** Checks the unit [name], whose declarations are [items], in order, in a
    [Program_env.t] it makes, [prepare]d with [~own:name], [session] and [made],
    whose ids, idents, layout and allocation ids start at [first_id], with
    [interpreter], made with [stamps], and [on_type_decl] told of each type
    declaration checked. What it makes in the prelude's modules is kept in
    [made]. Gives the [Fresh.t] it checked with. *)
type check =
  t
  -> session:Session.t
  -> name:string
  -> made:Module_scope.Made.t
  -> first_id:int
  -> stamps:Stamp_counter.t
  -> interpreter:Interpreter.t
  -> on_type_decl:(name:Canonical_name.t -> decl:Signature.Type_decl.t -> unit)
  -> (Module_scope.t * Syntax.Toplevel.t) list
  -> Program_env.t * Fresh.t

(** Readies [env] to see the prelude: declares the builtin types, and the
    prelude's externals, reports the errors of declaring its names, and adds the
    units [env] uses as it first looks up a name of each, [check]ing them if not
    yet checked for all checks or [session], and adding to [made], what [env]'s
    check makes in the prelude's modules, what each unit's check made in its
    own. [own], the unit [env] checks, if any, is not added. Each unit checked
    counts a step of [typecheck.prelude_units] ([Work]). *)
val prepare
  :  t
  -> Program_env.t
  -> session:Session.t
  -> ?own:string
  -> made:Module_scope.Made.t
  -> check:check
  -> unit
  -> unit

(** Raises unless the ids [env], checked with [fresh], took are below those of
    the units. *)
val check_program_ids : t -> Program_env.t -> fresh:Fresh.t -> unit

module Private : sig
  (** How many expansions of named module types the prelude keeps. *)
  val expansion_count : t -> int
end
