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
    | Persistent_local
    (** [ident]: a local from outside the code that it has no capture for, or
        one bound by the code at an earlier level of it. *)
    | Capture (** [u32]: the index of a capture in the code's table. *)
    | Toplevel (** [ref] *)
    | Free (** [string] *)
    | Prim (** [ref]: of its canonical name. *)
    | Resolved (** [ref]: an intrinsic with a name, by it. *)
    | Inexpressible_intrinsic (** [u32]: its index in [Intrinsic.all]. *)

  include Enum with type t := t
end

module Capture_kind : sig
  type t =
    | Plain
    (** [string name, i32 level, ty_ref, mode_const, u32 bytes, u32 bitmap_len, i64 ptr_bitmap*] *)
    | Poly (** [string name, i32 level, u32 poly_id, u32 n, u32 sub*] *)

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

module Exn_tag_ref : sig
  type t =
    | Local (** [var_ref] *)
    | Package_slot (** [var_ref pkg, u32 index, package_slot_kinds] *)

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
    | Dynamic_exception
    (** [exn_tag_ref, u32 n_arg_tys, ty_ref*, u32 n_modalities, member_modality*, u32 n_args, pattern*] *)

  include Enum with type t := t
end

(** [Val], [Unsized_val], [Mut], [Unsized_mut]: [ty_ref]; [Exn]: nothing. Each
    slot entry is [u32 n, string* path, tag, payload]. *)
module Package_slot_kind : sig
  type t =
    | Val
    | Unsized_val
    | Mut
    | Unsized_mut
    | Exn

  include Enum with type t := t
end

module Exn_source : sig
  type t =
    | Static (** [ref] *)
    | Local (** [var_ref] *)
    | Package_slot (** [expr pkg, u32 index, package_slot_kinds] *)

  include Enum with type t := t
end

module Pack_slot : sig
  type t =
    | Val (** [expr] *)
    | Mut_local (** [ident] *)
    | Mut_toplevel (** [ref] *)
    | Mut_package_slot
    (** [expr pkg, u32 index, package_slot_kinds, ty_ref content_ty] *)
    | Exn_static (** [ref] *)
    | Exn_local (** [var_ref] *)
    | Exn_package_slot (** [expr pkg, u32 index, package_slot_kinds] *)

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
    | Viewpoint
    (** [u32 viewpoint id, u32 sealed type id ([no_sealed_ty]: none), expr]: its
        type is as seen from outside the viewpoint. *)
    | At_offset (** [expr, expr] *)
    | Pack (** [u32 n, pack_slot*, package_slot_kinds] *)
    | Package_get (** [expr pkg, u32 index, package_slot_kinds] *)
    | Package_get_mut
    (** [expr pkg, u32 index, package_slot_kinds, ty_ref content_ty] *)
    | Package_set_mut
    (** [expr pkg, u32 index, package_slot_kinds, ty_ref content_ty, expr value] *)
    | Package_addr
    (** [expr pkg, u32 index, package_slot_kinds, ty_ref content_ty] *)
    | Package_addr_mut
    (** [expr pkg, u32 index, package_slot_kinds, ty_ref content_ty] *)
    | Fresh_exn (** [ref] *)
    | Dynamic_exn_construct
    (** [exn_source, u32 n_modalities, member_modality*, u32 n_args, expr*] *)
    | Coroutine
    (** [i64 literal, loc literal (its [Coroutine_id]), pattern arg, annot arg, u8 has_ret, ref ret?, u8 unboxed_closure, expr body] *)
    | Yield (** [expr] *)
    | Yield_from (** [expr child, expr arg] *)

  include Enum with type t := t
end

(** The entries of a code's type tables ([Type_table]): only OCaml reads them,
    the C runtime copying each table as it is. Each entry is its tag then:
    - [Con]: canonical name, [u32 n], ty_arg*
    - [Arrow]: [u32 arg, u32 res], mode_side (arg, res, curry)
    - [Tuple]: [u32 n, u32*]
    - [Code]: [u32 inner, u32 context], mode_side
    - [Record], [Variant]: [u32 row]
    - [Ty_var], [Row_var], [Presence_var]: [u32 number]
    - [Row_extend]:
      [string label, u32 presence, u32 assigned, u8 has_modes, (mode_side read, mode_side write)?, u32 ty, u32 rest]
    - [Row_empty], [Present], [Absent]: nothing.
    - [Coroutine]: [u32 arg, u32 yield, u32 ret, u32 frame], mode_side (arg,
      yield, ret)
    - [Frame]: [i64 id, loc, u32 n, u32*]

    A canonical name is [module path, string]; a module path is
    [u8 root (prelude 0, program 1), u32 n, path_segment*]. A mode constant is a
    [u8] per axis (stage, provenance, locality, access), its index in the axis. *)
module Ty_entry : sig
  type t =
    | Con
    | Arrow
    | Tuple
    | Code
    | Record
    | Variant
    | Ty_var
    | Row_empty
    | Row_extend
    | Row_var
    | Present
    | Absent
    | Presence_var
    | Package
    | Coroutine
    | Frame

  include Enum with type t := t
end

module Package_item : sig
  type t =
    | Type
    | Val
    | Exception
    | Module
    | Module_alias
    | Module_type

  include Enum with type t := t
end

module Package_type_kind : sig
  type t =
    | Abstract
    | Alias
    | Variant
    | Record

  include Enum with type t := t
end

module Member_modality : sig
  type t =
    | Id
    | Meet
    | Param

  include Enum with type t := t
end

module Path_root : sig
  type t =
    | Prelude
    | Program
    | Self
    | Local

  include Enum with type t := t
end

(** [Fixed]: mode constant; [Var]: [u32 number]; [Var_at]:
    [u32 number, u8 locality]. *)
module Mode_side : sig
  type t =
    | Fixed
    | Var
    | Var_at

  include Enum with type t := t
end

(** [Ty], [Row]: [u32 entry]; [Mode_fixed]: [u8 stage, u8 provenance];
    [Mode_var]: [u32 number]. *)
module Ty_arg : sig
  type t =
    | Ty
    | Row
    | Mode_fixed
    | Mode_var

  include Enum with type t := t
end

(** [Name]: [string]; [Apply]: path_segment, [u32 n], module path*;
    [Struct_arg]: [string, u32]. *)
module Path_segment : sig
  type t =
    | Name
    | Apply
    | Struct_arg

  include Enum with type t := t
end

(** ["STGC"]. *)
val magic : string

val version : int

(** The points of a mode on the wire, one byte per axis. *)
val mode_axes : int

(** [Static_lift]'s template stamps are below it, the C runtime's from it. *)
val initial_quote_stamp : int

(** The reference of an annotation that is [Stag.Annot.none]: no other reference
    may be it. *)
val no_ref : int

(** The sealed type id of a [Viewpoint] that has none. *)
val no_sealed_ty : int

(** The viewpoint id of a code built in none. *)
val no_viewpoint : int

module C_header : sig
  (** With [intrinsics], the names of [Intrinsic.all] in order, for messages. *)
  val to_string : intrinsics:string list -> string
end
