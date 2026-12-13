open! Import

(** Functions that may participate in a call cycle, for recursive input widening
    only. Indirect calls may reach any function of matching signature. *)
val recursive_functions : Program.t -> Fn_id.Set.t

(** Functions within [subset] that may participate in a call cycle contained in
    [subset]. *)
val recursive_functions_subset : Program.t -> Fn_id.Set.t -> Fn_id.Set.t
