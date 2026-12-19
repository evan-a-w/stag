open! Import

(** The portable part of an exception. [diagnostic] is for display only.
    [Unreported] means the runner could not recover the payload. *)
module Uncaught : sig
  module Payload : sig
    type t =
      | Empty
      | Text of string
      | Integer of int64
      | Unreported
    [@@deriving bin_io, compare, equal, sexp_of]
  end

  type t =
    { name : Canonical_name.t option
    ; payload : Payload.t
    ; diagnostic : string
    }
  [@@deriving bin_io, compare, equal, sexp_of]

  (** Compare known identities and the payload when both runners reported it.
      Missing payloads make this relation non-transitive. *)
  val compatible : t -> t -> bool
end

(** An exception value that only its interpreter can inspect. *)
module Raised : sig
  type t [@@deriving sexp_of]

  (** An interpreter's type of values, made once per interpreter. *)
  module Kind : sig
    type 'value t

    val create
      :  name:string
      -> sexp_of:('value -> Sexp.t)
      -> describe:('value -> Uncaught.t)
      -> 'value t
  end

  val create : 'value Kind.t -> 'value -> t

  (** The exception, if it is a value of [kind]. *)
  val value : t -> 'value Kind.t -> 'value option

  val to_string_for_message : t -> string
end

(** A limit on evaluation, as configured. *)
module Limit : sig
  type t =
    | Fuel of int
    | Depth of int
    | Time of Time_ns.Span.t
  [@@deriving bin_io, compare, equal, sexp_of]
end

module Kind : sig
  type t =
    | Message of string
    | Raised of Raised.t
    (** An exception, of type [exn], which a [match] may handle. Other errors
        can't be handled. *)
    | Reached_error
    (** Code that did not check ([Typed.Expr.Desc.Error]), whose error was
        reported when checking it. *)
    | Exited of int (** [exit], with its code. *)
    | Abstract_type of
        { name : Canonical_name.t
        ; detail : Sexp.t
        }
    (** Lowering or evaluating a type without a concrete definition, eg. from a
        stubbed interface. *)
    | Exceeded of Limit.t
  [@@deriving sexp_of]
end

(** An error raised by the program being evaluated, eg. an exception it does not
    handle or an exceeded limit, at the expression that raised it. *)
type t =
  { loc : Loc.t
  ; kind : Kind.t
  }
[@@deriving sexp_of]

val create : loc:Loc.t -> string -> t
val raise_exn : loc:Loc.t -> Raised.t -> t

(** What an error stopping a test was, without the interpreter's values, so that
    it can be sent to another process, and compared with what a compiled program
    reports. *)
module Report : sig
  (** How a process ended. *)
  module Status : sig
    type t =
      | Exit_code of int
      | Signal of Signal.t
    [@@deriving bin_io, compare, equal, sexp_of]
  end

  module Kind : sig
    type t =
      | Message of string
      | Uncaught of Uncaught.t
      | Reached_error
      | Exited of int
      | Abstract_type of Sexp.t (** [Kind.Abstract_type]'s detail. *)
      | Exceeded of Limit.t
      | Crashed of
          { status : Status.t
          ; stderr : string
          (** What it wrote to stderr since the test started. *)
          }
      (** The process running the test ended in it, other than by the program's
          [exit], eg. killed by a signal. *)
    [@@deriving bin_io, compare, equal, sexp_of]

    val message : t -> string
  end

  type t =
    { loc : Loc.t
    ; kind : Kind.t
    }
  [@@deriving bin_io, compare, equal, sexp_of]

  val message : t -> string
end

(** Built when shown, so raising a big value is cheap. *)
val report : t -> Report.t

(** [Report.message (report t)]: for [Raised exn], [Uncaught exception E args]. *)
val message : t -> string

(** Sexps as [(message @ loc)]. *)
val to_error : t -> Error.t

(** The [t] an error was made from by [to_error], if any. *)
val of_error : Error.t -> t option

(** The [report] of the [t] an error was made from, or else the error as a
    [Message], at [Loc.none]. *)
val report_of_error : Error.t -> Report.t

(** The exception an error raises, if it is one. *)
val raised : Error.t -> Raised.t option

(** The code the program exited with, if [error] is its [exit]. *)
val exit_code : Error.t -> int option
