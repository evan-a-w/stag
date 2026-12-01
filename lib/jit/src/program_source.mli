open! Import

(** The sources of a program compiled with run-time code generation, embedded in
    it so that the code it runs is compiled against the program checked again
    from them, deterministically, as it was when it was compiled. *)

module File : sig
  type t =
    { path : string
    ; contents : string
    }
  [@@deriving sexp]
end

module Prelude_sources : sig
  (** As [Prelude.Sources.t]. *)
  type t =
    { prelude : File.t
    ; core : File.t list
    }
  [@@deriving sexp]
end

type t =
  { prelude : Prelude_sources.t option (** [None]: the embedded prelude. *)
  ; files : File.t list (** In the order they were checked in. *)
  }
[@@deriving sexp]

val create : ?prelude:Prelude.Sources.t -> Source_file.t list -> t
val to_string : t -> string
val of_string : string -> t

(** Checks the program as [stag compile] did, with no limits and no output. *)
val check : t -> Driver.t Or_error.t
