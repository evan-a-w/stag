open! Import

(** Runs [f] on a fresh directory holding [files] (paths and contents), then
    removes it. *)
val with_dir : (string * string) list -> f:(string -> 'a) -> 'a

(** [diagnostics] as [stag-build] prints them, quoting the files in [root]. *)
val diagnostics_to_string : root:string -> Diagnostic.t list -> string

(** Prints [diagnostics] as [stag-build] does, quoting the files in [root]. *)
val print_diagnostics : root:string -> Diagnostic.t list -> unit
