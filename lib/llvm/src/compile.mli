open! Import

(** Backend-agnostic native compilation entry points. Callsites depend only on
    this module, never on textual `.ll` or `clang` directly. *)

(** Renders [program] as textual LLVM IR (for [--emit-llvm] and diagnostics). *)
val emit_llvm_ir : ?freestanding:bool -> Core_ir.Program.t -> string Or_error.t

(** Compiles [program] to a native relocatable object file at [output]. *)
val compile_to_object
  :  ?opt_level:Opt_level.t
  -> ?freestanding:bool
  -> ?emit_llvm:string
  -> Core_ir.Program.t
  -> output:string
  -> unit Or_error.t

(** Compiles and links [program] with the Stag runtime archive into a standalone
    native executable at [output]. [rt_lib] selects an archive file on disk;
    otherwise [rt_archive] supplies the raw `.a` bytes (defaulting to the
    embedded C runtime). When [emit_llvm] is given, also writes the emitted LLVM
    IR to that path without re-running IR emission. *)
val compile_to_exe
  :  ?opt_level:Opt_level.t
  -> ?rt_lib:string
  -> ?rt_archive:string
  -> ?extra_objects:string list
  -> ?emit_llvm:string
  -> Core_ir.Program.t
  -> output:string
  -> unit Or_error.t
