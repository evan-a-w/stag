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

(** The modality a [val] written with [@@ m] has: [m]'s atoms, and
    [Value_modality.default]'s on the axes they don't name ([static] with
    [const]). An error if [m] isn't a modality: a modality is atoms, not a
    variable. *)
val modality
  :  Syntax.Mode_expr.t
  -> (Value_modality.t, Typecheck_error.t) Result.t
