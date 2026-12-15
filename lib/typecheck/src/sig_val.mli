open! Import

(** A [val] item of a signature: its type, and the mode values used from outside
    the seal have. *)
type t =
  { mut_ : bool
  ; ty : Syntax.Type_expr.t (** Without its modality. *)
  ; modality : Value_modality.t
  ; modality_loc : Loc.t
  (** Of the modality, or of the type if it is written without one. *)
  }

(** Of a [val]'s type, an error if its modality isn't one. *)
val create : mut_:bool -> Syntax.Type_expr.t -> (t, Typecheck_error.t) Result.t

(** The modality a [val] written with [@@ m] (or after [default @@ m]) has:
    [m]'s atoms, and [Value_modality.default]'s on the axes they don't name
    ([static] with [const]). An error if [m] isn't a modality: a modality is
    atoms, not a variable. *)
val modality
  :  Syntax.Mode_expr.t
  -> (Value_modality.t, Typecheck_error.t) Result.t

(** The items of one signature without their [default @@ m]s, each [val] after
    one and written without a modality given [m]. Only the signature's own
    items: a nested or included signature has its own defaults. An invalid
    default is reported and ignored. *)
val apply_defaults
  :  (Syntax.Module_type.Item.t * 'a) list
  -> report:(Syntax.Module_type.Item.t -> 'a -> Typecheck_error.t -> unit)
  -> (Syntax.Module_type.Item.t * 'a) list

(** The modality the [default @@ m]s among [items] leave [val]s after them
    written without one, starting from [active]: as [apply_defaults] reads them,
    invalid ones ignored. *)
val default_after
  :  Syntax.Module_type.Item.t list
  -> active:Value_modality.t
  -> Value_modality.t
