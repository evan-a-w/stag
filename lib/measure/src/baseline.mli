open! Import

(** How benches were run: only runs of the same mode can be compared. *)
module Mode : sig
  type t =
    | Interpreted
    | Compiled of
        { runtime : string
        ; opt_level : int
        }
  [@@deriving sexp, equal]

  (** [interpreted], or [compiled] with its options. *)
  val to_string : t -> string
end

(** The per-iteration times of the samples of benches, by name, saved to compare
    later runs with, and the mode of the runs that made them. *)
type t [@@deriving sexp]

val empty : mode:Mode.t -> t
val mode : t -> Mode.t
val find : t -> string -> float array option

(** [t] with the times of [results], replacing those of the same names. *)
val update : t -> Bench_result.t list -> t

(** Names are letters, digits, [-], [_] and [.], not starting with [.]. *)
val validate_name : string -> unit Or_error.t

(** [dir/NAME.sexp]. *)
val path : dir:string -> name:string -> string

(** [None] if the file does not exist, an error if it is malformed. *)
val load : path:string -> t option Or_error.t

(** Creates [path]'s directory if needed, and replaces [path] atomically, by
    renaming a file of a unique name to it. *)
val save : t -> path:string -> unit Or_error.t
