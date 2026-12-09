open! Import

(** How an emitted module links with others. *)
type t =
  | Program (** A whole program: its definitions are internal. *)
  | Exported_program
  (** A whole program whose definitions [Jit_module]s link against. *)
  | Jit_program_object of Core_ir.Lower.Jit.Module.t
  (** The program object of a JIT compilation, loaded into a running
      [Exported_program] for good: defines [program_object], and
      [program_init_symbol], which registers its exceptions, statics and global
      roots and must be called once, after loading it and before loading the run
      object. *)
  | Jit_run_object of Core_ir.Lower.Jit.Module.t
  (** The run object of a JIT compilation, linked against the program and
      earlier program objects: defines [run_object], [entry_symbol] and
      [run_fini_symbol]. *)

(** The symbol of a run object's entry:
    [void entry(void *dst_s, void *dst_p, void *captures)]. Unique to the
    module. *)
val entry_symbol : Core_ir.Lower.Jit.Module.t -> string

(** [void init(void)] of a program object. *)
val program_init_symbol : Core_ir.Lower.Jit.Module.t -> string

(** [void fini(void)] of a run object: unregisters the global roots its entry
    registered, to be called before unloading it. *)
val run_fini_symbol : Core_ir.Lower.Jit.Module.t -> string

(** The run object's owner cell ([Core_ir.Lower.Jit.Module.t]'s [owner_cell]): a
    word, the address of the owner handle its code holds. *)
val owner_cell_symbol : Core_ir.Lower.Jit.Module.t -> string

(** An [Exported_program] defines this symbol, a C string of its
    [program_digest], so that a module is only loaded into the program it was
    lowered with. *)
val digest_symbol : string

val program_digest : Core_ir.Program.t -> string

(** Of a static block. Its address is the symbol's, past the header of a block
    with one. *)
val static_symbol : Core_ir.Static_id.t -> string

(** Of a global's scalar words. *)
val global_scalar_symbol : Core_ir.Global_id.t -> string
