open! Import

(** The time and allocation of the compiler's phases, for [-timings]. Recording
    does nothing until [enable]d. *)

module Phase : sig
  type t =
    | Parse
    | Module_scope (** Declaring names, before checking. *)
    | Typecheck
    | Generalize (** Mode solving at generalization. *)
    | Compile_time (** Running splices and toplevels at compile time. *)
    | Signature (** Printing it, with its modes. *)
    | Eval
    | Tests (** Running expect tests, interpreted. *)
    | Lower (** To Core IR. *)
    | Core_ir (** Verifying it. *)
    | Llvm (** Emitting LLVM IR. *)
    | Clang (** Optimizing, compiling and linking. *)
  [@@deriving sexp_of, enumerate]
end

val enable : unit -> unit

(** [-timings]: if given, [enable]s, and prints [Report.current] to stderr at
    exit. *)
val param : unit Command.Param.t

(** [f ()], its time and allocation counted to [phase], less those of phases
    recorded within it, which are counted to theirs. A phase recorded within
    itself (eg. typechecking a quote while typechecking) counts its time once
    but its entries each time. *)
val record : Phase.t -> (unit -> 'a) -> 'a

module Report : sig
  type t

  (** Since [enable]: of each phase that ran, and of the rest ([Other]). *)
  val current : unit -> t

  (** A table of each phase's seconds, share of the total, allocated words and
      times it was entered. *)
  val to_string_hum : t -> string

  (** Without times, which vary between runs. *)
  val sexp_of_counts : t -> Sexp.t
end
