open! Import

(** The parameters whose values an abstract type of canonical [name] stores by
    value: none for builtin types whose values hold their parameters only behind
    a pointer or not at all ([ptr], [box], [array], [offset], [Stag.Type.t]),
    and all ([None]) for the others, whose layouts are unknown. *)
val stored_parameters : Canonical_name.t -> Int.Set.t option
