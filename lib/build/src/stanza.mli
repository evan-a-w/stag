open! Import

(** The stanza of a [stag] file, eg. [(library (name foo) (libraries bar))]. *)

module Kind : sig
  type t =
    | Library
    | Executable
    | Test
  [@@deriving sexp_of, equal]

  (** As written in a stanza: [library], [executable] or [test]. *)
  val to_string : t -> string

  (** [a library], [an executable] or [a test]. *)
  val to_string_with_article : t -> string
end

type t =
  { kind : Kind.t
  ; name : string Located.t
  ; libraries : string Located.t list
  ; compile_time_c_calls : bool
  (** [(compile_time_c_calls)]: whether its externals may be called at compile
      time (see [Compile_time_c_calls]). *)
  ; runtime_codegen : bool
  (** [(runtime_codegen)]: whether its compiled tests and benches may
      [Stag.Code.run] code, compiling it at run time. *)
  ; compiled_only : bool
  (** [(compiled_only)]: its tests run only compiled ([test -compiled]): [test]
      and [test -differential] check it but skip running them. It concerns
      only expect tests, which no JavaScript build runs. *)
  ; js_externals : string Located.t list
  (** [(js_externals PATH ...)]: JS external module paths (relative to the
      stanza's directory) or ESM specifiers to import when compiling to JS. *)
  ; loc : Loc.t
  }
[@@deriving sexp_of]

(** The module of library [foo] is [Foo]. *)
val module_name : t -> string

(** The stanza of the [stag] file at [path], if it has one, or every error in
    it. *)
val parse : path:string -> string -> (t option, Diagnostic.t list) Result.t
