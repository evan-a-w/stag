open! Import

(** The program of a target: the libraries it depends on, then the target. A
    library [foo] is the module [Foo] of its files' modules, so they refer to
    each other as siblings, and to the libraries as [Bar]. The files of an
    executable or test are modules of the program themselves. Each library is a
    [Driver.Module_group.Group], so its files are evaluated in dependency order
    as a program's are. *)

(** The program as far as it parses ([Source_file.parse_recovering]), unless a
    file's name is invalid, and the errors of all its files. *)
val parse_recovering
  :  Project.t
  -> Project.Target.t
  -> Driver.Module_group.t list option * Diagnostic.t list

(** As [parse_recovering], but with the libraries [target] depends on as their
    dependents see them, by their interfaces only
    ([Driver.Module_group.against_interfaces]), and the (absolute) paths of the
    implementations so left out. The program can be checked, but not run. *)
val against_interfaces
  :  Project.t
  -> Project.Target.t
  -> (Driver.Module_group.t list option * Diagnostic.t list) * String.Set.t

(** Which externals of [target]'s program may be called at compile time: those
    of the libraries (and executable or test) whose stanza has
    [(compile_time_c_calls)]. *)
val compile_time_c_calls
  :  Project.t
  -> Project.Target.t
  -> Compile_time_c_calls.t

(** [parse_recovering], if without errors. *)
val parse
  :  Project.t
  -> Project.Target.t
  -> (Driver.Module_group.t list, Diagnostic.t list) Result.t

(** The absolute paths of the files of [target]'s program. *)
val paths : Project.t -> Project.Target.t -> string list

(** The prelude [target]'s program sees, as
    [Pipeline_config.Prelude_choice.of_paths] of its [paths]. *)
val prelude_choice
  :  Project.t
  -> Project.Target.t
  -> Pipeline_config.Prelude_choice.t

(** [Pipeline.check] of [parsed], by default [parse_recovering], with the
    [compile_time_c_calls] and [prelude_choice] of [target] and [limits].
    [interpreter] defaults to [Stag_runtime_eval.interpreter]. *)
val check
  :  ?interpreter:(module Interpreter_intf.S)
  -> ?load_prelude:
       (Pipeline_config.Prelude_choice.t
        -> (Pipeline_config.Loaded_prelude.t, Diagnostic.t) Result.t)
  -> ?record_references:bool
  -> ?output:(string -> unit)
  -> ?parsed:Driver.Module_group.t list option * Diagnostic.t list
  -> limits:Limits.t
  -> Project.t
  -> Project.Target.t
  -> ( Pipeline_config.Loaded_prelude.t * Pipeline.Checked.t
       , Diagnostic.t )
       Result.t

(** The [(js_externals ...)] of the libraries [target] depends on (in dependency
    order) followed by [target]'s own, each paired with the directory of the
    stanza that declared it. *)
val js_externals : Project.t -> Project.Target.t -> (string * string) list

(** With [(runtime_codegen)], the sources of [target]'s program for
    [Compiled_binary.build]. *)
val program_source
  :  Project.t
  -> Project.Target.t
  -> Stag_jit.Program_source.t Or_error.t option
