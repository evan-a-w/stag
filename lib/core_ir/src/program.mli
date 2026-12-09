open! Import

(** A complete Core IR program ready for verification and native codegen.

    {2 LLVM backend contracts (Branch 10)}

    - {b Symbol mangling}: [Func.name] and [Global.name] are human-readable
      display names and are NOT unique across polymorphic specialisations or
      local functions. LLVM symbol names MUST be mangled with [Fn_id.t] /
      [Global_id.t] (e.g. [stag_fn_<id>_<name>], [stag_g_<id>_<name>]).
    - {b Narrow C ABI attributes}: [Extern_c_call] must attach [signext] /
      [zeroext] parameter and return attributes derived from
      [Extern_decl.signature] for narrow C integer types ([i8], [i16], signed vs
      unsigned) to satisfy Darwin ARM64 / AAPCS64 ABI rules.
    - See {!Func} for per-function exception-handling ([setjmp]/[volatile]) and
      [Tail_call] emission contracts. *)

type t =
  { statics : Static_data.t Static_id.Map.t
  ; globals : Global.t Global_id.Map.t
  ; exn_names : string array
  ; externs : Extern_decl.t array
  ; functions : Func.t Fn_id.Map.t
  ; init_fns : Fn_id.t list
  ; entry_fn : Fn_id.t option
  }
[@@deriving sexp_of, compare, equal]

(** Each keyed by its id. *)
val of_arrays
  :  statics:Static_data.t array
  -> globals:Global.t array
  -> exn_names:string array
  -> externs:Extern_decl.t array
  -> functions:Func.t array
  -> init_fns:Fn_id.t list
  -> entry_fn:Fn_id.t option
  -> t
