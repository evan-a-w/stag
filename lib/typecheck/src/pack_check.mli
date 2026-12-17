open! Import

(** Typechecking for local modules, first-class module packing/unpacking,
    dynamic exceptions, and local-module value/mutable operations. *)

module Callbacks : sig
  type t =
    { expr_type :
        ?expected:Type.ty
        -> Fresh.t
        -> Scope.t
        -> at:Mode_rules.Expected.t
        -> expr:Source.Expr.t
        -> Typed.Expr.t
    ; check_expr :
        Fresh.t
        -> Scope.t
        -> at:Mode_rules.Expected.t
        -> expr:Source.Expr.t
        -> ty:Type.ty
        -> Typed.Expr.t
    ; let_type_k :
        Fresh.t
        -> Scope.t
        -> at:Mode_rules.Expected.t
        -> loc:Loc.t
        -> nonrec_:bool
        -> binder:Source.Binder.t
        -> args:(Source.Binder.t * Syntax.Annot.t) list
        -> annot:Syntax.Type_expr.t option
        -> mode_annot:Syntax.Mode_expr.t option
        -> body:Source.Expr.t
        -> k:(Env.Entry.t option -> Typed.Expr.t)
        -> Typed.Expr.t
    ; let_mut_type_k :
        Fresh.t
        -> Scope.t
        -> at:Mode_rules.Expected.t
        -> loc:Loc.t
        -> binder:Source.Binder.t
        -> annot:Syntax.Type_expr.t option
        -> held_annot:Syntax.Mode_expr.t option
        -> body:Source.Expr.t
        -> k:(Env.Entry.t option -> Typed.Expr.t)
        -> Typed.Expr.t
    ; seen_toplevel_entry :
        Fresh.t
        -> Scope.t
        -> Toplevel_binding.t
        -> seals:Module_scope.Seal.t list
        -> loc:Loc.t
        -> (Env.Entry.t, Typecheck_error.t) Result.t
    ; toplevel_entry :
        Fresh.t
        -> Scope.t
        -> Toplevel_binding.t
        -> loc:Loc.t
        -> (Env.Entry.t, Typecheck_error.t) Result.t
    }
end

val find_local_value
  :  Scope.t
  -> Syntax.Decl_path.t
  -> (Local_module.Value_binding.t, Typecheck_error.t) Result.t option

val local_value_expr
  :  Callbacks.t
  -> Fresh.t
  -> Scope.t
  -> at:Mode_rules.Expected.t
  -> loc:Loc.t
  -> name:string
  -> Local_module.Value_binding.t
  -> (Typed.Expr.t, Typecheck_error.t) Result.t

val dynamic_exn_construct
  :  Callbacks.t
  -> Fresh.t
  -> Scope.t
  -> at:Mode_rules.Expected.t
  -> loc:Loc.t
  -> Local_module.Exn_binding.t
  -> Source.Expr.t list
  -> Typed.Expr.t

val local_assign
  :  Callbacks.t
  -> Fresh.t
  -> Scope.t
  -> at:Mode_rules.Expected.t
  -> loc:Loc.t
  -> name:string
  -> Local_module.Value_binding.t
  -> value:Source.Expr.t
  -> Typed.Expr.t

val local_address
  :  Fresh.t
  -> Scope.t
  -> at:Mode_rules.Expected.t
  -> loc:Loc.t
  -> root_loc:Loc.t
  -> name:string
  -> fields:bool
  -> Local_module.Value_binding.t
  -> address:(Typed.Expr.t -> held:Mode_arg.t option -> Typed.Expr.t)
  -> not_addressable:(string -> Typed.Expr.t)
  -> Typed.Expr.t

val pack_syntax_type
  :  ?expected:Type.ty
  -> Callbacks.t
  -> Fresh.t
  -> Scope.t
  -> at:Mode_rules.Expected.t
  -> loc:Loc.t
  -> Syntax.Module_expr.t
  -> Syntax.Module_type.t option
  -> Typed.Expr.t

val let_module_type
  :  Callbacks.t
  -> fallback:bool
  -> Fresh.t
  -> Scope.t
  -> at:Mode_rules.Expected.t
  -> loc:Loc.t
  -> implicit_:bool
  -> name:Syntax.Name.t
  -> mty:Syntax.Module_type.t option
  -> mod_expr:Syntax.Module_expr.t
  -> check_body:(Scope.t -> at:Mode_rules.Expected.t -> Typed.Expr.t)
  -> Typed.Expr.t

(** Checks a [struct ... end] locally inside [scope], binding its items as local
    lets and passing the resulting [Local_module.t] to [k]. Used to materialise
    an implicit functor applied to a local struct argument. *)
val check_local_struct
  :  Callbacks.t
  -> Fresh.t
  -> Scope.t
  -> at:Mode_rules.Expected.t
  -> name:string
  -> Syntax.Toplevel.t list
  -> k:(Scope.t -> Local_module.t -> Typed.Expr.t)
  -> Typed.Expr.t

(** Checks whether [source] satisfies [compiled_sig], reporting any mismatches
    through [Scope.report] at [loc] (the module's definition is a note) and
    returning whether it succeeded. *)
val check_local_matches_sig
  :  Callbacks.t
  -> Fresh.t
  -> Scope.t
  -> loc:Loc.t
  -> name:string
  -> source:Local_module.t
  -> Compiled_sig.t
  -> bool
