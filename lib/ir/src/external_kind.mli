open! Import

type t =
  | C of
      { signature : C_signature.t
      ; at_compile_time : Compile_time_c_calls.Policy.t
      }
  | Js of Js_signature.t
[@@deriving sexp_of, equal, compare, hash]

val arity : t -> int
