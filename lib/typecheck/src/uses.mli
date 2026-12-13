open! Import

(** An instance of [scheme], [toplevel]'s, made by [instantiate]; with the
    instances of the uses its scheme awaits, passed to [on_use]. *)
val instance
  :  Toplevel_binding.t
  -> scheme:Type.ty
  -> instantiate:(Type.ty -> 'a)
  -> on_use:(Quoted_use.t -> ty:'a -> unit)
  -> 'a

(** The uses of the code of [scc] outside any [let]: a toplevel's are
    generalized with its component, if it is; other code's are left to
    [Scc_finish.settle]. *)
val of_code : Program_env.t -> Scc_frame.t -> Local_uses.t

(** The code of [scope] is checked: the schemes of its locals that generalized
    uses are reopened, so the uses and the code sharing their variables are
    refined as they are, once the toplevels used are known. *)
val code_checked : Fresh.t -> Scope.t -> unit

val quoted_use
  :  Fresh.t
  -> Scope.t
  -> Toplevel_binding.t
  -> loc:Loc.t
  -> Type.ty

(** An instance of [entry]'s scheme, at [loc]. A toplevel's may await others
    (see [Awaiting]), and a local's be generalized with uses of them (see
    [Local_uses]): the instance's uses of them are uses by this code. *)
val instantiate_entry
  :  Fresh.t
  -> Scope.t
  -> Env.Entry.t
  -> loc:Loc.t
  -> Type.ty

val use_entry
  :  ?by_symbol:bool
  -> ?embedding:((unit -> unit) -> unit)
  -> Scope.t
  -> at:Mode_rules.Expected.t
  -> Env.Entry.t
  -> name:string
  -> loc:Loc.t
  -> unit

(** For a local of an earlier level whose embeddability isn't known yet: given
    the requirement of it, to run once it is embeddable. [spliced]: whether
    spliced code uses it, rather than the quote. *)
val embedding
  :  ?spliced:bool
  -> Scope.t
  -> Env.Entry.t
  -> name:string
  -> loc:Loc.t
  -> ((unit -> unit) -> unit) option

val field_modality
  :  Scope.t
  -> Typed.Field_ref.t
  -> record:Type.ty
  -> Modality.t

val use_free
  :  Scope.t
  -> at:Mode_rules.Expected.t
  -> why:string
  -> loc:Loc.t
  -> unit

val use_free_entry
  :  Scope.t
  -> at:Mode_rules.Expected.t
  -> entry_mode:Mode.Var.t
  -> ty:Type.ty
  -> name:string
  -> loc:Loc.t
  -> unit

(** A closure computes nothing, so is generalized whatever it captures; other
    values only when [const], which is then required of them. *)
val generalizes : Scope.t -> Mode.Var.t -> is_function:bool -> loc:Loc.t -> bool

(** [name] is the variable as shown in errors. *)
val resolution_type
  :  Fresh.t
  -> Scope.t
  -> at:Mode_rules.Expected.t
  -> name:string
  -> loc:Loc.t
  -> Resolution.t
  -> (Type.ty * Typed.Var_ref.t, Typecheck_error.t) Result.t

val crosses_stage_lock : Scope.t -> Env.Entry.t -> bool

(** Address a local binding [entry] (mutable or immutable), checking toplevel,
    defining, and stage-lock restrictions. *)
val address_local_entry
  :  ?sealed_held:Mode_arg.Const.t
  -> ?access:Mode.Access.t
  -> Fresh.t
  -> Scope.t
  -> at:Mode_rules.Expected.t
  -> loc:Loc.t
  -> root_loc:Loc.t
  -> name:string
  -> Env.Entry.t
  -> address:(Typed.Expr.t -> held:Mode_arg.t option -> Typed.Expr.t)
  -> not_addressable:(string -> Typed.Expr.t)
  -> Typed.Expr.t
