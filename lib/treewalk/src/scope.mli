open! Import

(** What is known of the binders of the trees evaluated: the program's, in the
    root, and those of each code value's and each run copy's tree, in a scope of
    its own whose parent is where it was made. Each is kept by the values made
    in it (closures through their [Env.t], code values), so what a run makes is
    dropped with them. *)

type t

module Generic_let : sig
  (** A generalised local [let]. *)
  type t =
    { args : Typed.Ident.t list
    ; body : Typed.Expr.t
    ; owns : Typed.Allocation.Id.t option
    }
end

val root : unit -> t
val child : t -> t

(** Indexes the generalised [let]s of [expr], a tree whose binders are [t]'s. *)
val index_generic_lets : t -> Typed.Expr.t -> unit

(** Indexes a coroutine plan's binding, if generalised, and those of its body. *)
val index_generic_binding : t -> Suspension_plan.Stmt.Binding.t -> unit

val generic_let : t -> Typed.Ident.t -> Generic_let.t option

(** Records a persistent local embedded into [t] (by a toplevel splice or
    [Stag.Code.run]), so re-capturing it in another quote preserves its
    [Captures.Entry.t]. *)
val add_embedded : t -> ident:Typed.Ident.t -> entry:Captures.Entry.t -> unit

val find_embedded : t -> Typed.Ident.t -> Captures.Entry.t option

(** The idents a closure of [body] whose first parameter is [param] captures,
    found by [find] once per body: code values of one quote share its binders,
    but each embeds its own locals. *)
val closure_captures
  :  t
  -> param:Typed.Ident.t
  -> body:Typed.Expr.t
  -> find:(unit -> Typed.Ident.Hash_set.t)
  -> Typed.Ident.Hash_set.t

(** The sizes of [t]'s own tables, by name. *)
val table_sizes : t -> (string * int) list
