open! Import

(** Backend-agnostic native compilation entry points. Callsites depend only on
    this module, never on textual `.ll` or `clang` directly. *)

(** Renders [program] as textual LLVM IR (for [--emit-llvm] and diagnostics). *)
val emit_llvm_ir
  :  ?freestanding:bool
  -> ?runtime_codegen:bool
  -> ?gc_debug:bool
  -> Core_ir.Program.t
  -> string Or_error.t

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
    IR to that path without re-running IR emission. With [runtime_codegen]
    (default false), the program exports its definitions for
    [compile_jit_module]s to link against. *)
val compile_to_exe
  :  ?opt_level:Opt_level.t
  -> ?runtime_codegen:bool
  -> ?rt_lib:string
  -> ?rt_archive:string
  -> ?extra_objects:string list
  -> ?emit_llvm:string
  -> Core_ir.Program.t
  -> output:string
  -> unit Or_error.t

(** As [compile_to_exe], from the LLVM IR of [emit_llvm_ir]. *)
val ir_to_exe
  :  ?opt_level:Opt_level.t
  -> ?runtime_codegen:bool
  -> ?rt_lib:string
  -> ?rt_archive:string
  -> ?extra_objects:string list
  -> string
  -> output:string
  -> unit Or_error.t

(** Identifies the clang (its version and target) and the flags [ir_to_exe]
    builds with at [opt_level], for caching its output. *)
val exe_toolchain_key : opt_level:Opt_level.t -> string Or_error.t

(** The bytes of the C runtime's archive, linked by default. *)
val embedded_rt_archive : unit -> string

(** Compiles the program or run object ([Linking.Jit_program_object],
    [Linking.Jit_run_object]) of a module of code run by a program compiled with
    [runtime_codegen] to a shared library at [output], to load into it. *)
val compile_jit_object
  :  ?opt_level:Opt_level.t
  -> Core_ir.Lower.Jit.Module.t
  -> object_:[ `Program | `Run ]
  -> output:string
  -> unit Or_error.t
