open! Core

(** The tags of the code wire format (see [docs/plans.md], "Code wire format"):
    the one definition both sides use. [Code_wire] reads and writes them in
    OCaml; [c_runtime/stag_code_wire.h], generated from this module
    ([C_header.to_string]), gives them to [stag_quote.c]. A tag's value is its
    position in [all]. *)

module type Enum = sig
  type t [@@deriving sexp_of, equal, enumerate]

  val to_int : t -> int
  val of_int : int -> t option
end

module Lit : sig
  type t =
    | Int (** [i64] *)
    | Bool (** [u8] *)
    | String (** [string] *)
    | Char (** [u8] *)
    | Unit

  include Enum with type t := t
end

module Var_ref : sig
  type t =
    | Bound_local (** [ident] *)
    | Persistent_local (** [ident]: a capture's, if the code's table has it. *)
    | Toplevel (** [ref] *)
    | Free (** [string] *)
    | Resolved (** [ref]: a prim or an intrinsic with a name. *)
    | Inexpressible_intrinsic (** [string]: its sexp. *)

  include Enum with type t := t
end

module Marker : sig
  type t =
    | Stack
    | Exclave
    | Region
    | Nontail

  include Enum with type t := t
end

module Pat_rest : sig
  type t =
    | Closed
    | Open
    | Bind (** [ident] *)

  include Enum with type t := t
end

module Pat : sig
  type t =
    | Any
    | Var (** [ident] *)
    | Lit (** [lit] *)
    | Tuple (** [u32 n, pattern*] *)
    | Array (** [u8 open, u32 n, pattern*] *)
    | Deref (** [pattern] *)
    | Construct (** [ref, u32 n, pattern*] *)
    | Record (** [u32 n, (ref, pattern)*] *)
    | Poly_variant (** [string, u8 has_arg, pattern?] *)
    | Poly_record (** [u32 n, (string, pattern)*, pat_rest] *)
    | Or (** [pattern, pattern] *)
    | Error (** [u32 n, pattern*] *)

  include Enum with type t := t
end

module Provider : sig
  type t =
    | Toplevel (** [ref] *)
    | Local (** [ident] *)
    | Outside_quote
    | Sealed

  include Enum with type t := t
end

module Subs : sig
  type t =
    | Explicit (** [u32 n, (string, expr)*] *)
    | Implicit (** [u32 n, (string, provider)*], sorted by name. *)

  include Enum with type t := t
end

module Offset_step : sig
  type t =
    | Field (** [ref] *)
    | Poly_field (** [string] *)

  include Enum with type t := t
end

module Expr : sig
  type t =
    | Lit (** [lit] *)
    | Var (** [var_ref] *)
    | App (** [expr, expr] *)
    | Let
    (** [ident, u32 n, ident*, u32 n, (ident, annot)*, annot, expr, expr] *)
    | Seq (** [expr, expr] *)
    | Let_mut (** [ident, annot, expr, expr] *)
    | Assign (** [var_ref, expr] *)
    | Fun (** [u32 n (> 0), ident*, u32 n, (ident, annot)*, expr] *)
    | Annotated (** [expr, annot] *)
    | Marked (** [marker, expr] *)
    | Splice
    (** [u8 has_code; 0: u32 hole, u32 sealed type id; 1: expr; then subs]. A
        hole is filled with the code given when the template is built. *)
    | Quote (** [u32 viewpoint id, expr] *)
    | Tuple (** [u32 n, expr*] *)
    | Array (** [u32 n, expr*] *)
    | Index (** [expr, expr] *)
    | Index_set (** [expr, expr, expr] *)
    | Deref (** [expr] *)
    | Construct (** [ref, u32 n, expr*] *)
    | Record (** [u32 n, (ref, expr)*] *)
    | Field (** [expr, ref] *)
    | Record_update (** [expr, u32 n, (ref, expr)*] *)
    | Store (** [expr, expr] *)
    | Match (** [expr, u32 n, (pattern, expr)*, u32 n, (pattern, expr)*] *)
    | Poly_record (** [u32 n, (string, expr)*] *)
    | Poly_field (** [expr, string] *)
    | Poly_extend (** [u32 n, (string, expr)*, expr] *)
    | Poly_restrict (** [expr, string] *)
    | Poly_update (** [expr, u32 n, (string, expr)*] *)
    | Poly_variant (** [string, u8 has_arg, expr?] *)
    | Expect (** [string] *)
    | External (** [string] *)
    | Type (** [ref] *)
    | Error (** [u32 n, expr*] *)
    | Addr (** [expr] *)
    | Offset (** [u32 n, offset_step*] *)
    | Place_at_offset (** [expr, expr] *)
    | Viewpoint (** [u32 viewpoint id, u32 sealed type id (0: none), expr] *)
    | At_offset (** [expr, expr] *)

  include Enum with type t := t
end

(** ["STGC"]. *)
val magic : string

val version : int

(** [Static_lift]'s template stamps are below it, the C runtime's from it. *)
val initial_quote_stamp : int

(** [u32] of an annotation that is [Stag.Annot.none], where a [ref] is. *)
val no_ref : int

module C_header : sig
  val to_string : unit -> string
end
