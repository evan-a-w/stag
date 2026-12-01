open! Import

(** What a program compiled with run-time code generation needs to compile code
    [Stag.Code.run] runs: the library that compiles it, and a description of the
    program for it to rebuild the compiler's state from. Both are opaque here. *)
type t =
  { program : string
  ; lib : string (** The path of the library. *)
  }
[@@deriving sexp_of]
