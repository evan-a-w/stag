open! Import

(** The binders of the trees evaluated, and what is known of them: the
    program's, in the root, and those of each code value's and each run copy's
    tree, in a scope of its own whose parent is where it was made. Each is kept
    by the values made in it (closures through their [Env.t], code values), so
    what a run makes is dropped with them. A binder's entries are in the scope
    that has its info: one that a scope refers to is in it or its ancestors. *)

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
val info : t -> Typed.Ident.t -> Typed.Ident_info.t option
val find_info : t -> Typed.Ident.t -> Typed.Ident_info.t Or_error.t
val info_exn : t -> Typed.Ident.t -> Typed.Ident_info.t
val add_info : t -> ident:Typed.Ident.t -> info:Typed.Ident_info.t -> unit

(** Indexes the generalised [let]s of [expr], a tree whose binders are [t]'s. *)
val index_generic_lets : t -> Typed.Expr.t -> unit

val generic_let : t -> Typed.Ident.t -> Generic_let.t option

(** The idents a closure of [body] whose first parameter is [param] captures,
    found by [find] once per body: code values of one quote share its binders,
    but each embeds its own locals. *)
val closure_captures
  :  t
  -> param:Typed.Ident.t
  -> body:Typed.Expr.t
  -> find:(unit -> Typed.Ident.Hash_set.t)
  -> Typed.Ident.Hash_set.t

(** The memo of [Observes_modes] for [ident]. *)
val observes_memo : t -> Typed.Ident.t -> Observes_modes.t

(** The sizes of [t]'s own tables, by name. *)
val table_sizes : t -> (string * int) list
