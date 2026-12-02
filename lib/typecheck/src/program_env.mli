open! Import

(** What one call of [typecheck] checks. *)

module Report : sig
  type t
end

type t = private
  { type_env : Type_env.t
  ; toplevels : Toplevel_binding.t Lazy.t String.Table.t
  (** By canonical name. Those of a unit of the prelude are added with it. *)
  ; stamps : Stamp_counter.t
  ; interpreter : Interpreter.t
  ; mutable ident_info : Typed.Ident_info.t Typed.Ident.Map.t
  ; sccs : (Typed.Scc.t * Typed.Allocation.t list) Queue.t
  (** With the allocations of each. *)
  ; declaration_splices : Typed.Expr.t Queue.t
  ; unfinished : Type.ty Stack.t
  (** The types of the toplevels and binders of components not yet finished.
      Code checked later can reach them, so once their component is finished,
      the variables not generalized are lowered to rank 0, so that later
      components don't generalize them. *)
  ; mutable reports : Report.t list (** Latest first. *)
  ; mutable warnings : Report.t list
  (** Latest first. Not counted by [reported]. *)
  ; mutable reported : int
  (** How many errors were reported, [Already_reported] and forgotten ones
      included. *)
  ; mutable syntax_errors : bool
  (** Whether the program has code that did not parse, reported by the parser. *)
  ; splice_starts : int Stack.t
  (** The index each declaration splice being generated began at, innermost
      first. *)
  ; mutable_idents : Typed.Ident.Hash_set.t
  (** Of the [let mut]s, local and toplevel. *)
  ; modes : Mode.Id_source.t
  ; const_toplevels : bool
  ; compile_time_c_calls : Compile_time_c_calls.t
  ; parameter_modes : Mode.Var.t Int.Table.t
  (** Of every function, by id, until their stage is fixed: each use of a
      function not generalized raises them, also once it is checked. *)
  ; checking : Scc_frame.t Stack.t
  (** The frames of the toplevels being checked, innermost first. *)
  ; allocations : Typed.Allocation.t Queue.t
  ; mutable allocation_ids : int
  ; exports : Loc.t String.Table.t
  ; externals : Loc.t String.Table.t
  ; units : String.Hash_set.t (** Those of the prelude added. *)
  ; imported : Typed.Ident.Hash_set.t (** The toplevels of [units]. *)
  ; imported_entries : Env.Entry.t Typed.Ident.Table.t
  (** Of the toplevels of [units] used, as [imported_entry] gives them. *)
  ; added :
      (Typed.Ident_info.t Typed.Ident.Map.t * Typecheck_error.t list) Queue.t
  (** The infos and errors of [units], in order, which [isolated] keeps. *)
  ; mutable import : string -> bool (** As [Type_env.set_import]. *)
  ; mutable within : Typed.Ident.t list (** The toplevels being checked. *)
  ; uses_of : Typed.Ident.Hash_set.t Typed.Ident.Table.t
  ; imported_errors : Typecheck_error.t list Typed.Ident.Table.t
  (** The errors of checking each toplevel of [units]. *)
  ; imported_uses : Typed.Ident.t list Typed.Ident.Table.t
  (** The toplevels each toplevel of [units] used while checked. *)
  ; mutable reported_imports : Typed.Ident.Set.t
  (** Those whose [imported_errors] are reported. *)
  }

(** [type_env] is given the [t] it is in, not to be forced before it is made. *)
val create
  :  ?first_allocation_id:int
  -> type_env:(t Lazy.t -> Type_env.t)
  -> stamps:Stamp_counter.t
  -> modes:Mode.Id_source.t
  -> const_toplevels:bool
  -> compile_time_c_calls:Compile_time_c_calls.t
  -> Interpreter.t
  -> t

val mark_syntax_errors : t -> unit
val allocation_id : t -> Typed.Allocation.Id.t

val report
  :  ?component:Component.t
  -> ?once:string
  -> ?fallback:bool
  -> t
  -> Typecheck_error.t
  -> unit

(** Drops the errors [f] holds of among those reported since [t.reported] was
    [since]: consequences of an error reported instead. *)
val retract : t -> since:int -> f:(Typecheck_error.t -> bool) -> unit

(** A [fallback] error is shown only if no other of the component is. *)
val report_by
  :  ?fallback:bool
  -> t
  -> Reporter.t
  -> ?once:string
  -> Typecheck_error.t
  -> unit

(** A use of a toplevel being checked, in a quote: its error is shown once,
    however many instances of the quoting code have it, and in an expansion,
    only as a fallback (see [Reporter.expansion]). The code using it did not
    check. *)
val report_use : t -> Quoted_use.t -> Unification_error.t -> unit

val errors : t -> Typecheck_error.t list

(** Runs [f], then forgets the errors and warnings it reported, returning the
    errors, and the infos it added to [ident_info]. *)
val isolated : t -> f:(unit -> 'a) -> 'a * Typecheck_error.t list

(** Reports a warning, shown by [warnings] as [report_by]'s errors are by
    [errors]. *)
val warn : t -> Reporter.t -> ?once:string -> Typecheck_error.t -> unit

val warnings : t -> Typecheck_error.t list
val fresh_ident : t -> string -> Typed.Ident.t
val find_toplevel : t -> string -> Toplevel_binding.t option
val toplevel : t -> string -> Toplevel_binding.t
val add_info : t -> Typed.Ident.t -> ty:Type.ty -> level:int -> unit

(** Generated code's binders keep their idents, but get their info anew. *)
val bind : t -> Source.Binder.t -> Type.ty -> level:int -> Typed.Ident.t

(** Values a toplevel splice's code embedded in its code. *)
val embedded : t -> Typed.Ident.t -> Typed.Ident_info.t option

val is_mutable : t -> Typed.Ident.t -> bool

(** Raised where code run at compile time by a declaration splice uses a
    toplevel whose checking was underway before the splice began, directly or
    through toplevels in its component, so it is left to be forced again. *)
exception Uses_unfinished

(** Evaluates at compile time, reflecting on the program's types. Why reflection
    failed, eg. a cycle, is the error of the evaluation. *)
val at_compile_time
  :  t
  -> (reflect:(string -> (Reflected_decl.Reflection.t, Error.t) Result.t)
      -> ('a, Error.t) Result.t)
  -> loc:Loc.t
  -> error:(Error.t -> Typecheck_error.t)
  -> ('a, Typecheck_error.t) Result.t

(** Sets [import] here and in [type_env]. *)
val set_import : t -> (string -> bool) -> unit

(** Adds a unit of the prelude, as checked in a [t] of its own: its toplevels,
    finished, its declarations, the infos of its idents, its components, and its
    errors, and tells [interpreter] of its types, idents and components. *)
val add_unit
  :  t
  -> name:string
  -> toplevels:(string * Toplevel_binding.t) list
  -> types:Type_env.Slice.t
  -> type_decls:(string * Signature.Type_decl.t) list
  -> ident_info:Typed.Ident_info.t Typed.Ident.Map.t
  -> sccs:(Typed.Scc.t * Typed.Allocation.t list) list
  -> mutable_idents:Typed.Ident.t list
  -> errors:(Typecheck_error.t * Typed.Ident.t option) list
  -> uses:(Typed.Ident.t * Typed.Ident.t list) list
  -> unit

(** [entry], of [toplevel], finished: for one of [imported], reporting the
    errors of checking it and what it used if not yet reported, with its modes
    [Mode_rules.Binding.snapshot]s, the same for each use, so that this check
    changes nothing of the check that finished it. *)
val imported_entry : t -> Toplevel_binding.t -> Env.Entry.t -> Env.Entry.t

(** [errors], each with the innermost toplevel being checked when reported. *)
val attributed_errors : t -> (Typecheck_error.t * Typed.Ident.t option) list

(** Runs [f] while checking the toplevel [ident]. *)
val within : t -> Typed.Ident.t -> f:(unit -> 'a) -> 'a

(** Records that the innermost toplevel being checked, if any, uses [ident]. *)
val record_use : t -> Typed.Ident.t -> unit

(** What [record_use] recorded, by user. *)
val uses : t -> (Typed.Ident.t * Typed.Ident.t list) list
