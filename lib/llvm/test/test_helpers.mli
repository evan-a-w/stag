open! Import

module Run_result : sig
  type t =
    { exit_code : int
    ; stdout : string
    ; stderr : string
    }
  [@@deriving sexp_of, equal]
end

val with_temp_dir : f:(string -> 'a) -> 'a

(** Typecheck [source], printing its errors (or [checks]). *)
val print_check_errors : string -> unit

val lower_source_exn : string -> Core_ir.Program.t
val run_process : dir:string -> prog:string -> args:string list -> Run_result.t
val run_exe : ?argv:string list -> string -> Run_result.t

val compile_and_run_program
  :  ?opt_level:Llvm.Opt_level.t
  -> ?runtime_codegen:bool
  -> ?rt_archive:string
  -> ?extra_objects:string list
  -> ?argv:string list
  -> ?env:(string * string) list
  -> Core_ir.Program.t
  -> Run_result.t

val compile_and_run_source
  :  ?opt_level:Llvm.Opt_level.t
  -> ?rt_archive:string
  -> ?argv:string list
  -> ?env:(string * string) list
  -> string
  -> Run_result.t

val run_treewalk_source : ?argv:string list -> string -> string * Error.t option

val run_runtime_eval_source
  :  ?argv:string list
  -> string
  -> string * Error.t option

(** Compiles [program] with clang [-Werror] to verify the emitted LLVM IR
    produces zero warnings at [opt_level]. *)
val check_zero_clang_warnings
  :  opt_level:Llvm.Opt_level.t
  -> Core_ir.Program.t
  -> unit Or_error.t

(** Runs [source] on Treewalk, [Runtime_eval] and natively (O0, and O2 with
    [test_o2], each on the C and the Stag runtime; with [runtime_codegen], with
    [Stag.Code.run] linked in), and with [js] compiled to JavaScript under
    [node], raising unless all print the same; then prints what they print. *)
val diff_source
  :  ?runtime_codegen:bool
  -> ?test_o2:bool
  -> ?js:bool
  -> string
  -> unit

(** The function definitions of LLVM IR text, by symbol. *)
val ir_definitions : string -> string String.Map.t
