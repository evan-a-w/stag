open! Import

(** Compiles the code a program compiled with run-time code generation runs, in
    that program's process. *)

type t

(** Of the program [program] ([Program_source.to_string]) describes, which must
    be the one running: errs if it lowers differently. [lib] is as
    [Core_ir.Runtime_codegen.t]'s. *)
val create : program:string -> lib:string -> t Or_error.t

(** Compiles the code at [expr_s] and [expr_p], a [Stag.Expr.t] that
    [Stag.Code.run] at run site [site] erased, into a module loaded into the
    process, and returns the address of its entry, which writes the code's
    result to its first two arguments, given [captures] (of
    [stag_code_erase_run]) as its third, as [Core_ir.Lower.Jit.Module.t]'s
    [entry]. Code [compile]d before at the same site, with captures of the same
    types, reuses its module; with [$STAG_JIT_DEBUG] set, each new module is
    reported on stderr. *)
val compile
  :  t
  -> site:int
  -> expr_s:Nativeint.t
  -> expr_p:Nativeint.t
  -> captures:Nativeint.t
  -> Nativeint.t Or_error.t
