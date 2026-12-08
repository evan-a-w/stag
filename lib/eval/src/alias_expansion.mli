open! Import

(** [name args], expanded once if [find name] is an alias with as many
    parameters as [args]: its body with each type, row and mode parameter
    replaced by its argument, as the checker elaborates it. A fixed mode
    argument fixes stage and provenance where its parameter is used: in a mode
    argument, or on an arrow at the locality written there, writable. *)
val expand_once
  :  find:(Canonical_name.t -> Signature.Type_decl.t option)
  -> fresh_id:(unit -> int)
  -> Canonical_name.t
  -> Type.arg list
  -> Type.ty option
