open! Import

(** Why a type has no shape. *)
type t =
  | Unresolved_ty of Type.Id.t
  (** A type variable that no declaration expansion binds: the type is not
      concrete. *)
  | Unresolved_row of Type.Id.t
  (** An open row, so a structural record or variant that may have more entries. *)
  | Unresolved_presence of Type.Id.t
  | Recursive_row of Type.Id.t (** A row variable that expands to itself. *)
  | Unknown_type of Canonical_name.t
  (** A [TCon] no [Resolver] declares, by canonical name. *)
  | Abstract_type of Canonical_name.t
  | Wrong_arity of
      { name : Canonical_name.t
      ; expected : int
      ; got : int
      }
  | Recursive_ty of Type.Id.t
  (** A type variable whose instantiation reaches itself, so is not concrete. *)
  | Row_expected of Type.Id.t
  (** A row variable used as a type, or the reverse. *)
  | Recursive of string list
  (** The by-value cycle: the expansions enclosing it, outermost first.
      Declarations by canonical name, structural types as [record 12] or
      [variant 12]. *)
  | Error_type (** [<error>], of what did not check. *)
  | Unknown_frame of Frame_id.t
  (** A literal's frame its check did not record, or a sealed frame whose
      implementation was not checked against its signature. *)
  | Frame_arity of
      { expected : int
      ; got : int
      } (** A literal's frame at other arguments than its own. *)
  | Not_a_coroutine (** Of [frame_parts], given another type. *)
  | Too_deep of int (** More expansions than this enclose the type. *)
  | Too_large of int
  (** Mapping the type took more steps than this, as under nested polymorphic
      recursion, where each expansion doubles the shape. *)
  | Layout of Sexp.t (** Raised by [Layout.of_shape]. *)
[@@deriving sexp_of]
