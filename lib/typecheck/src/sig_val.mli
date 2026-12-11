open! Import

(** A [val] item of a signature: its type, and the mode values used from outside
    the seal have. *)
type t =
  { mut_ : bool
  ; ty : Syntax.Type_expr.t (** Without its modality. *)
  ; mode : Syntax.Mode_expr.t
  (** The modality's atoms, and [nonportable gc global writable] on the axes it
      doesn't name ([static] with [const]): what values computed at run time
      have. *)
  }

(** Of a [val]'s type, an error if its modality isn't one. *)
val create : mut_:bool -> Syntax.Type_expr.t -> (t, Typecheck_error.t) Result.t

(** Why a mode is not a [val]'s modality ([val x : t @@ m], or [default @@ m]):
    a modality is atoms, not a variable. *)
val modality_error : Syntax.Mode_expr.t -> Typecheck_error.t option

(** The items of one signature without their [default @@ m]s, each [val] after
    one and written without a modality given [m]. Only the signature's own
    items: a nested or included signature has its own defaults. An invalid
    default is reported and ignored. *)
val apply_defaults
  :  Syntax.Module_type.Item.t list
  -> report:(Typecheck_error.t -> unit)
  -> Syntax.Module_type.Item.t list

val stage : t -> Mode.Stage.t
val provenance : t -> Mode.Provenance.t
val access : t -> Mode.Access.t
