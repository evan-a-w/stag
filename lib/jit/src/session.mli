open! Import

(** Compiles the code a program compiled with run-time code generation runs, in
    that program's process. *)

type t

(** Set [env_var] to a file path to append one machine-readable S-expression
    after each successful run-object load, finalizer call and dlclose.
    [module_id] identifies a particular load within the session, not a site. *)
module Lifecycle : sig
  type t =
    | Loaded of
        { site : int
        ; module_id : int
        }
    | Finalized of int
    | Unloaded of int
  [@@deriving sexp]

  val env_var : string
end

(** Of the program [program] ([Program_source.to_string]) describes, which must
    be the one running: errs if it lowers differently. [lib] is as
    [Core_ir.Runtime_codegen.t]'s. *)
val create : program:string -> lib:string -> t Or_error.t

(** Compiles the serialized typed AST [ast_bytes] that [Stag.Code.run] at run
    site [site] produced, into a module loaded into the process, and returns the
    address of its entry, which writes the code's result to its first two
    arguments, given [captures] (of [stag_code_erase_run]) as its third, as
    [Core_ir.Lower.Jit.Module.t]'s [entry], and the [stag_jit_owner_t] of its
    run object, which the caller gives an owner handle if it has none. Code
    [compile]d before at the same site, with captures of the same types, reuses
    its module while it is loaded: modules are unloaded, at a later [compile],
    once their owner handle is swept, beyond the most recently used few; the
    code's static buffers stay, and are its again if it is compiled again. With
    [$STAG_JIT_DEBUG] set, each module compiled or unloaded is reported on
    stderr. *)
val compile
  :  t
  -> site:int
  -> ast_bytes:string
  -> captures:Nativeint.t
  -> (Nativeint.t * Nativeint.t) Or_error.t
