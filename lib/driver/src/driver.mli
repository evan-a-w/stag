open! Import

module Error : sig
  type t =
    | Source of Source_file.Error.t
    | Typecheck of Typecheck_error.t
  [@@deriving sexp_of]

  val loc : t -> Loc.t
end

(** A program checked, with the interpreter that ran its toplevel splices and
    the toplevels they used, ready to evaluate the rest. *)
type t

(** Typechecks [program], running its toplevel splices as they are reached. All
    evaluation at compile time shares [limits], unlimited by default. Prims
    print to [output], stdout by default, at compile time and when evaluated.
    The program sees [prelude], by default the embedded one
    ([Prelude.toplevels]). It is run by [interpreter], by default
    [Stag_runtime_eval], the interpreter over the real runtime's memory.
    Externals may be called at compile time as [compile_time_c_calls] says, by
    default only the prelude's (see [Typecheck.create]). The prelude is checked
    as [prelude_checking] says (see [Typecheck.create]). *)
val check
  :  ?interpreter:(module Interpreter_intf.S)
  -> ?compile_time_c_calls:Compile_time_c_calls.t
  -> ?warnings:Warning.Settings.t
  -> ?limits:Limits.t
  -> ?output:(string -> unit)
  -> ?prelude:Syntax.Toplevel.t list
  -> ?prelude_checking:Typecheck.Prelude_checking.t
  -> Syntax.Program.t
  -> (t, Typecheck.Failed.t) Result.t

(** As [check], for the program of [files], each the module named after it (see
    [Source_file]). Toplevels of different files may refer to each other in any
    order. Files with syntax errors are checked as far as they parse; the errors
    are of all files, by location. *)
val check_files
  :  ?interpreter:(module Interpreter_intf.S)
  -> ?compile_time_c_calls:Compile_time_c_calls.t
  -> ?warnings:Warning.Settings.t
  -> ?limits:Limits.t
  -> ?output:(string -> unit)
  -> ?prelude:Syntax.Toplevel.t list
  -> ?prelude_checking:Typecheck.Prelude_checking.t
  -> Source_file.t list
  -> (t, Error.t list) Result.t

(** The modules of a program, for [check_modules]. *)
module Module_group : sig
  type t =
    | File of Syntax.Toplevel.t
    (** A [Toplevel.Module], as [Source_file.parse] makes, or a [Sealed_module]
        by its interface. *)
    | Group of Syntax.Name.t * Syntax.Module_type.t option * t list
    (** The module of these, eg. a library of files, sealed by the interface, if
        any. They are checked and run after the members their paths start with
        (as a module type, a signature or an alias of a later one can't be), and
        otherwise, and within a cycle, in order. *)

  (** [t] (a library) for checking its dependents against its interfaces only:
      sealed by an interface, its [Interface_stub], else each of its files
      sealed by one, and the names of the modules stubbed ([t]'s, or its
      members'). A program with stubs can't be run. *)
  val against_interfaces : t -> t * string list

  (** The module path of each interface file sealing a module in [t], keyed by
      the interface file's path. *)
  val interface_paths : t list -> string list String.Map.t
end

(** As [check_files], for modules already parsed. With [record_references], as
    [Typecheck.create]. *)
val check_modules
  :  ?interpreter:(module Interpreter_intf.S)
  -> ?compile_time_c_calls:Compile_time_c_calls.t
  -> ?record_references:bool
  -> ?warnings:Warning.Settings.t
  -> ?limits:Limits.t
  -> ?output:(string -> unit)
  -> ?prelude:Syntax.Toplevel.t list
  -> ?prelude_checking:Typecheck.Prelude_checking.t
  -> Module_group.t list
  -> (t, Typecheck.Failed.t) Result.t

(** Checks [prelude] (eg. [Prelude.parse] of sources being edited) as
    [Typecheck.check_prelude] does. Its toplevels are not evaluated. *)
val check_prelude
  :  ?interpreter:(module Interpreter_intf.S)
  -> ?record_references:bool
  -> ?warnings:Warning.Settings.t
  -> ?limits:Limits.t
  -> ?output:(string -> unit)
  -> Syntax.Toplevel.t list
  -> (t, Typecheck.Failed.t) Result.t

val checked : t -> Typecheck.Checked.t
val interpreter : t -> Interpreter.t
val eval_order : t -> Typed.Toplevel_ident.t list

(** Evaluates the toplevels not yet evaluated at compile time, within [limits]
    of its own, unlimited by default. Those evaluated at compile time keep their
    values, charged to the limits of [check].

    Toplevels are evaluated top to bottom: those of [check]'s program in order,
    and the files of [check_files] (and the members of each [Module_group]) in
    dependency order, each top to bottom. A file depends on those its toplevels
    refer to, and each strongly connected component of files comes after those
    it depends on, else in the order given, with its files in the order given. A
    toplevel used before its turn, eg. by one earlier, is evaluated then, on
    demand, and not again. Those used at compile time were evaluated then. The
    prelude's toplevels are evaluated on demand only, but for [check_prelude]'s,
    which are its program. Nothing else is evaluated. [argv ()] is [argv]. *)
val eval : ?limits:Limits.t -> ?argv:string list -> t -> unit Or_error.t
