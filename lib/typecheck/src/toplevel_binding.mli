open! Import

(** A toplevel [let], [let mut] or [external] binding, checked on demand. *)

(** [external name : ty = "symbol"], whose [expr] is a placeholder. *)
module External : sig
  module Abi : sig
    type t =
      | C of { at_compile_time : Compile_time_c_calls.Policy.t }
      | Js
    [@@deriving sexp_of]
  end

  type t =
    { ty : Syntax.Type_expr.t
    ; symbol : string Located.t
    ; abi : Abi.t
    }
  [@@deriving sexp_of]
end

module Kind : sig
  type t =
    | Value
    | Mut
    | Function of Syntax.Binding.t Nonempty_list.t
    | External of External.t
  [@@deriving sexp_of]
end

(** Why a toplevel can't be run at compile time: it may use, when run, the
    mutable toplevel [Mutable] (mutable toplevels have only a runtime instance),
    or a value of the parameter [Param] of the functor whose body it is in (the
    argument is only known per application), or a value of the module
    [Interface_stub] known by its interface only (its code is left out). *)
module Runtime_only : sig
  type t =
    | Mutable of Canonical_name.t
    | Param of Module_path.t
    | Interface_stub of Module_path.t
  [@@deriving sexp_of]
end

module State : sig
  type t =
    | Unchecked
    | In_progress of
        { index : int
        ; ty : Type.ty
        ; args : Typed.Ident.t list
        ; mode : Binding.t
        ; init_mode : Mode.Var.t
        (** Of its initializer: its [mode], but for a mutable one, whose
            variable is referred to by symbol. *)
        ; held : Binding.t option (** Of the values a mutable one holds. *)
        ; mutable body : Typed.Expr.t option
        ; pending_implicits : (Pending_implicits.t[@sexp.opaque])
        ; mutable partials : Typed.Allocation.Id.t list
        (** As [Typed.Toplevel.partials]. *)
        ; mutable recursive : bool
        ; sites : Allocation_sites.t
        ; export_c_ints : (C_int.t option list * C_int.t option) option
        }
    | Done of
        { entry : Env.Entry.t
        ; typed : Typed.Toplevel.t
        ; component : Component.t
        (** If it failed (an error in it, or in a toplevel it uses), it is not
            run at compile time. *)
        ; runtime_only : Runtime_only.t option
        ; awaiting : Awaiting.t option
        }
  [@@deriving sexp_of]
end

type t = private
  { ident : Typed.Toplevel_ident.t
  ; module_ : Module_scope.t
  ; implicit_params : Syntax.Implicit_param.t list
  ; bound_implicits :
      (Syntax.Implicit_param.t list * (Module_path.t * Module_scope.t) list)
        option
  ; bound_row_scheme : Module_path.t Row_argument.t option
  ; specialises : Canonical_name.t option
  (** Of a specialisation: the toplevel whose code it is, whose generic check's
      choices of implicits it replays. *)
  ; mutable row_implicits : (int * Canonical_name.t list) list
  ; whole_annot : bool
  ; annot : Syntax.Type_expr.t option
  ; mode : Syntax.Mode_expr.t option
  ; declared : bool
  (** Declared by a signature (of a functor's parameter, or of a module known by
      its interface only): its code is a placeholder. *)
  ; loc : Loc.t
  ; name_loc : Loc.t
  ; expr : Syntax.Expr.t
  ; kind : Kind.t
  ; export : string Located.t option
  ; generated : Generated.t option
  ; of_module_code : bool
  (** Whether its code is of its module's (not made by the checker, as a
      [Frame_template]): only then does a functor's instance's replay the
      implicits its body resolved. *)
  ; declared_value : bool
  (** One its module declares, counted until inferred
      ([Module_scope.values_inferred]). *)
  ; quoted_splice : bool Lazy.t
  ; mutable state : State.t
  ; mutable pending_uses : Quoted_use.t list
  (** Of code finished without generalizing them, or not of a toplevel, to unify
      with an instance of its scheme. They outlive an abandoned check of it, as
      the code quoting it may have been finished. *)
  ; mutable awaited_by : Awaiting.t list (** Those with uses of it. *)
  }
[@@deriving sexp_of]

val create
  :  ?implicit_params:Syntax.Implicit_param.t list
  -> ?bound_implicits:
       Syntax.Implicit_param.t list * (Module_path.t * Module_scope.t) list
  -> ?bound_row_scheme:Module_path.t Row_argument.t
  -> ?specialises:Canonical_name.t
  -> ?whole_annot:bool
  -> ?of_module_code:bool
  -> ?declared_value:bool
  -> ident:Typed.Toplevel_ident.t
  -> module_:Module_scope.t
  -> kind:Kind.t
  -> annot:Syntax.Type_expr.t option
  -> mode:Syntax.Mode_expr.t option
  -> declared:bool
  -> loc:Loc.t
  -> name_loc:Loc.t
  -> expr:Syntax.Expr.t
  -> export:string Located.t option
  -> generated:Generated.t option
  -> unit
  -> t

val set_state : t -> State.t -> unit

(** Whether it is a member whose syntax, including the expansions known when its
    group is checked, contains a splice inside a quote: only then may it have
    splices that settle before it is generalized ([Typecheck.pending_splice]).
    Decided from syntax, as it is asked at a sibling's first use, before the
    member's splices are checked. *)
val has_quoted_splice : t -> bool

val add_pending_use : t -> Quoted_use.t -> unit

(** Its [pending_uses], which it no longer has. *)
val take_pending_uses : t -> Quoted_use.t list

(** Adds to its [awaited_by], if not there yet. *)
val await : t -> Awaiting.t -> unit

(** Its [awaited_by], which it no longer has. *)
val take_awaited_by : t -> Awaiting.t list

val is_function : t -> bool
val is_mut : t -> bool
val has_implicit_params : t -> bool
val has_row_implicits : t -> bool
val set_row_implicits : t -> (int * Canonical_name.t list) list -> unit
val is_specialization : t -> bool
val args : t -> Syntax.Binding.t list

(** Location for diagnostics on [t]: its declaration's when [declared] (so a
    declared [val] is reported at its declaration), else its [expr]'s. *)
val error_loc : t -> Loc.t

(** Its canonical name, for messages. *)
val shown_name : t -> string
