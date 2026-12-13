open! Import

(** A compiled implicit module entry, whether declared by an [implicit module]
    toplevel or exported as an [implicit module] item in a compiled signature. *)

type t =
  { path : Module_path.t
  (** Canonical path of the implicit module (e.g. [Int_copy], [Array.Copy]). *)
  ; name : string
  ; type_params : (string * Type.arg) list
  (** [Generic] type parameters from [['a, ...]], shared with [implicit_params]
      and [sig_]. *)
  ; implicit_params : Compiled_sig.Param.t list
  (** [{E1 : S1} {E2 : S2} ...] parameters, left-to-right. *)
  ; sig_ : Compiled_sig.t
  (** Compiled result signature (carrying [named_sigs], [sig_origin], and all
      elaborated type/value items). *)
  ; named_sigs : Canonical_name.Set.t
  (** Named signatures this entry registers under (mirror of
      [Compiled_sig.named_sigs sig_]). *)
  ; direct_sigs : Canonical_name.Set.t
  (** Named signatures directly named by this entry or its top-level [include]
      bundle (mirror of [Compiled_sig.direct_sigs sig_]). *)
  ; loc : Loc.t
  }
[@@deriving sexp_of]

val of_compiled_item
  :  parent:Module_path.t
  -> Compiled_sig.Implicit_module.t
  -> t

val to_signature_item : t -> Signature.Item.t
val is_ground : t -> bool
val matches_sig : t -> Canonical_name.t -> bool
val matches_sig_direct : t -> Canonical_name.t -> bool

(** Immutable slice of implicit module registrations owned by a prelude unit,
    for caching across shared [Prelude_units] checks. *)
module Slice : sig
  type entry := t
  type t

  val empty : t
  val entries : t -> (Module_path.t * entry list) list
end

(** Mutable per-check store of declared implicit modules, keyed both by
    enclosing module path (preserving declaration order) and by the implicit
    module's own canonical path. *)
module Store : sig
  type entry := t
  type t

  val create : unit -> t

  (** Registers [entry] under enclosing module [parent]. Replaces any previous
      registration for the same [entry.path]. *)
  val register : t -> parent:Module_path.t -> entry -> unit

  (** All implicit modules declared directly in [parent], in declaration order. *)
  val in_module : t -> Module_path.t -> entry list

  (** Looks up an implicit module by its own canonical path. *)
  val find : t -> Module_path.t -> entry option

  (** Extracts the entries whose enclosing module satisfies [own]. *)
  val slice : t -> own:(Module_path.t -> bool) -> Slice.t

  (** Imports all entries from a prelude unit's [Slice.t]. *)
  val add_slice : t -> Slice.t -> unit
end
