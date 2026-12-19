open! Import

module Run_result : sig
  type t =
    { exit_code : int
    ; stdout : string
    ; stderr : string
    }
  [@@deriving sexp_of, equal]
end

val with_temp_dir : f:(string -> 'a) -> 'a

val run_node
  :  ?stdin:string
  -> ?args:string list
  -> ?extra_files:(string * string) list
  -> string
  -> Run_result.t

val check_source : ?output:(string -> unit) -> string -> Driver.t
val compile_source : ?extern_imports:string list -> string -> string Or_error.t

(** Returns the generated JS program statements excluding the runtime preamble,
    useful for inspecting readability of emitted code. *)
val compile_body_only : string -> string

val run_js
  :  ?stdin:string
  -> ?args:string list
  -> ?extern_imports:string list
  -> ?extra_files:(string * string) list
  -> string
  -> Run_result.t

val run_treewalk : ?argv:string list -> string -> string Or_error.t

(** Differential test: evaluates [source] with both [Treewalk] and compiled JS
    under [node], verifies identical stdout (and exit code 0 / empty stderr on
    Node), and prints the output for [%expect]. *)
val check_same : ?argv:string list -> string -> unit

(** As [check_same], for a program whose output may differ by backend (sizes
    from [Stag.Layout.size_of]): prints each's. *)
val check_each : ?argv:string list -> string -> unit
