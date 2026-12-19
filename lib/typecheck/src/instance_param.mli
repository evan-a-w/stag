open! Import

(** An implicit parameter of a function whose code is being checked (its generic
    check, or a specialisation to an argument), whose values a coroutine literal
    in the code holds ([Typed.Expr.Desc.Coroutine]'s [instances]) in every check
    of the code, so that its frame is laid out alike whatever the argument. *)
type t =
  { name : string
  ; loc : Loc.t (** Of [name], where it is bound. *)
  ; argument : Local_module.t (** As the code sees the parameter. *)
  ; members : string list list
  (** The paths of the [val]s of the parameter's signature that have no type
      variables of their own, in its order, those of its modules after its own:
      the same in every check. *)
  ; apart : string list list
  (** Those of the other [val]s: a coroutine holds what those of a local
      argument refer to, apart. *)
  }

val create
  :  name:string
  -> loc:Loc.t
  -> sig_:Compiled_sig.t
  -> argument:Local_module.t
  -> t

val key : t -> Held_members.Param.t
