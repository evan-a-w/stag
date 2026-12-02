open! Import

(** A [val] item of a signature: its type, and the mode values used from outside
    the seal have. *)
type t =
  { mut_ : bool
  ; ty : Syntax.Type_expr.t (** Without its modality. *)
  ; mode : Syntax.Mode_expr.t
  (** The modality's atoms, and on the axes it doesn't name
      [const static global] for a [val], [nonportable gc global] for a [val mut]
      ([static] with [const], else [gc]). *)
  }

val create : mut_:bool -> Syntax.Type_expr.t -> t
val stage : t -> Mode.Stage.t
val provenance : t -> Mode.Provenance.t
