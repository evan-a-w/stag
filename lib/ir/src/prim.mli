open! Import

(** Built-in functions, implemented in OCaml. They are in scope in every
    program, outside its root module, so any definition of the same name shadows
    them: [print_int] at the root, and modules such as [Int], whose members are
    named by paths ([Int.add]). *)

module Kind : sig
  type t =
    | Print_string
    | Print_endline
    | Print_int
    | Print_char
    | Prerr_string
    | Prerr_endline
    | Flush
    | Read_line
    | Read_all_stdin
    | Read_file
    | Write_file
    | Argv
    | Int_add
    | Int_sub
    | Int_mul
    | Int_div
    | Int_rem
    | Int_neg
    | Int_equal
    | Int_compare
    | Int_lt
    | Int_le
    | Int_gt
    | Int_ge
    | Int_band
    | Int_bor
    | Int_bxor
    | Int_bnot
    | Int_ult
    | Int_ule
    | Int_ugt
    | Int_uge
    | Int_to_string
    | Int_of_string_exn
    | String_concat
    | String_append
    | String_length
    | String_get
    | String_sub
    | String_equal
    | String_compare
    | Char_equal
    | Char_code
    | Char_of_code
    | Char_to_string
    | Bool_not
    | Bool_equal
  [@@deriving compare, equal, hash, sexp_of, enumerate]

  include Comparable.S_plain with type t := t
  include Hashable.S_plain with type t := t
end

module Base_type : sig
  type t =
    | Int
    | Bool
    | String
    | Char
    | Unit
    | String_list
    | String_option
  [@@deriving compare, equal, sexp_of]

  val ty : t -> Type.ty
end

(** The values prims take and return. *)
module Value : sig
  type t =
    | Int of int64
    | Bool of bool
    | String of string
    | Char of char
    | Unit
    | String_list of string list (** The prelude's [list[string]]. *)
    | String_option of string option (** The prelude's [option[string]]. *)
  [@@deriving sexp_of]
end

(** The exceptions prims raise, declared by the prelude. *)
module Exception : sig
  type t =
    | Division_by_zero
    | Invalid_argument of string
    | Failure of string
    | Sys_error of string (** A failed system call, eg. opening a file. *)
  [@@deriving sexp_of]
end

module Io : sig
  type t =
    { output : string -> unit (** Where printing to stdout goes. *)
    ; input : In_channel.t
    ; argv : string list (** The program's arguments, without its name. *)
    }
end

(** A prim only reads its arguments, and returns a new value, sharing nothing
    with them: so it may take arguments of any mode, and its result is [gc] and
    [global] (see [Mode_rules.prim]). Implementations copy where a library
    function may return an argument itself. *)
type t [@@deriving sexp_of, equal]

val all : t list
val kind : t -> Kind.t
val of_kind : Kind.t -> t

(** As written, eg. [print_string] or [String.length]. *)
val name : t -> string

(** The base types of its arguments, in order. *)
val arg_types : t -> Base_type.t list

val result_type : t -> Base_type.t

(** The types of its arguments, in order. *)
val args : t -> Type.ty list

val result : t -> Type.ty

(** The number of arguments, at least one. *)
val arity : t -> int

(** Whether [t] acts on the world outside the compiler, beyond printing (eg.
    reading or writing files, reading stdin), so can't be called at compile
    time. Reading files is denied too, as nothing would rebuild the program when
    they change. *)
val run_time_only : t -> bool

(** Applies [t] to [arity t] arguments, of the types of [ty]. *)
val apply : t -> io:Io.t -> Value.t list -> (Value.t, Exception.t) Result.t

(** By full path. *)
val find : Syntax.Path.t -> t option

(** The name of [t] as a resolved value ([Syntax.Decl_path.Resolved]):
    [Prim.<prim>] in the prelude, as the prelude itself writes it. *)
val canonical_name : t -> Canonical_name.t

val of_canonical_name : Canonical_name.t -> t option

(** Whether [name] is a built-in module, eg. [Int]. *)
val is_module : string -> bool
