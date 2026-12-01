open! Import

(** How an emitted module links with others. *)
type t =
  | Program (** A whole program: its definitions are internal. *)
  | Exported_program
  (** A whole program whose definitions [Jit_module]s link against. *)
  | Jit_module of Core_ir.Lower.Jit.Module.t
  (** A module loaded into a running [Exported_program], defining what is new in
      it, and [entry_symbol] for its entry. *)

(** The symbol of a [Jit_module]'s entry:
    [void entry(void *dst_s, void *dst_p)]. Unique to the module, as its first
    function is. *)
val entry_symbol : Core_ir.Lower.Jit.Module.t -> string

(** An [Exported_program] defines this symbol, a C string of its
    [program_digest], so that a module is only loaded into the program it was
    lowered with. *)
val digest_symbol : string

val program_digest : Core_ir.Program.t -> string

(** Of a static block. Its address is the symbol's, past the header of a block
    with one. *)
val static_symbol : Core_ir.Static_id.t -> string
