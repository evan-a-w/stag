open! Import

(** Checking a program's sources, as [stag], [stag-build] and the language
    server do. *)

module Checked : sig
  type t =
    { groups : Driver.Module_group.t list option
    (** The program's modules, if it parsed (as far as it did). *)
    ; checked : Typecheck.Checked.t option
    (** What checked of [groups], which with errors is
        [Typecheck.Failed.partial]. *)
    ; driver : Driver.t option (** If there are no [diagnostics]. *)
    ; diagnostics : Diagnostic.t list (** Parse and type errors, by location. *)
    ; warnings : Diagnostic.t list (** By location. *)
    ; hit_interface_stub : bool
    (** Whether compile-time evaluation hit a stubbed dependency interface
        ([Interface_stub.is_error]). *)
    }

  val to_result : t -> (Driver.t, Diagnostic.t list) Result.t

  (** With the [[%%generated]] blocks of the interfaces among [files] checked
      ([Interface_file.corrections]), unless there are errors outside
      interfaces: each stale one an error, and the errors within it dropped, as
      they follow from it. *)
  val with_interfaces
    :  t
    -> files:Source_file.t list
    -> t * Interface_file.Correction.t list
end

(** The files as the modules of a program, as far as they parse
    ([Source_file.parse_all_recovering]: each [.stag] sealed by its [.stagi]),
    and their errors, including an interface without an implementation. *)
val parse_files
  :  Source_file.t list
  -> Driver.Module_group.t list option * Diagnostic.t list

(** As [parse_files], as the library module [name], sealed by the interface of
    its name without an implementation (eg. [math.stagi] for [Math]), if any. *)
val parse_library
  :  name:Syntax.Name.t
  -> Source_file.t list
  -> Driver.Module_group.t list option * Diagnostic.t list

(** Checks the program [groups], if it parsed, with [errors] (its parse errors),
    seeing [prelude] within [limits]. [output] is as for [Driver.check],
    [record_references] and [warnings] as for [Typecheck.create]. *)
val check_sources
  :  ?interpreter:(module Interpreter_intf.S)
  -> ?compile_time_c_calls:Compile_time_c_calls.t
  -> ?record_references:bool
  -> ?warnings:Warning.Settings.t
  -> ?output:(string -> unit)
  -> prelude:Pipeline_config.Loaded_prelude.t
  -> limits:Limits.t
  -> Driver.Module_group.t list option * Diagnostic.t list
  -> Checked.t

(** [check_sources] with the prelude of [config], loaded by [load_prelude]
    ([Pipeline_config.Loaded_prelude.load] by default), erring if it fails, and
    that prelude. *)
val check
  :  ?interpreter:(module Interpreter_intf.S)
  -> ?compile_time_c_calls:Compile_time_c_calls.t
  -> ?record_references:bool
  -> ?output:(string -> unit)
  -> ?load_prelude:
       (Pipeline_config.Prelude_choice.t
        -> (Pipeline_config.Loaded_prelude.t, Diagnostic.t) Result.t)
  -> Pipeline_config.t
  -> Driver.Module_group.t list option * Diagnostic.t list
  -> (Pipeline_config.Loaded_prelude.t * Checked.t, Diagnostic.t) Result.t

(** Checks [prelude] itself ([Driver.check_prelude]), as the module
    [Prelude_path.root] of its toplevels. *)
val check_prelude
  :  ?record_references:bool
  -> ?warnings:Warning.Settings.t
  -> ?output:(string -> unit)
  -> limits:Limits.t
  -> Syntax.Toplevel.t list
  -> Checked.t
