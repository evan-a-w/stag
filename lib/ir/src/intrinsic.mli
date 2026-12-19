open! Import

(** Built-in polymorphic functions of the prelude, mostly of its [Stag] module,
    for reflection. They are named [Intrinsic.x], found only from within the
    prelude, which binds them to their public names, eg. [Stag.Type.expr]. Only
    [Type_decl] queries the typechecker, so is only available at compile time. *)

type t =
  | Type_expr (** [Stag.Type.t['a] -> Stag.Type_expr.t] *)
  | Layout_size_of (** [Stag.Type.t['a] -> int] *)
  | Type_ref_name (** [Stag.Type_ref.t -> string] *)
  | Type_ref_path (** [Stag.Type_ref.t -> Stag.Type_ref.Path.t] *)
  | Constructor_ref_name (** [Stag.Constructor_ref.t -> string] *)
  | Field_ref_name (** [Stag.Field_ref.t -> string] *)
  | Type_decl (** [Stag.Type_ref.t -> option[Stag.Type.Decl.t]] *)
  | Value_ref_name (** [Stag.Value_ref.t -> string] *)
  | Erase (** [<'a @ 'm>{..'r} -> Stag.Expr.t] *)
  | Run
  (** [<'a @ global 'm>{} -> 'a @ 'n with 'm <= 'n and nonportable <= 'n]:
      evaluates closed code, at run time or, in a toplevel splice, at compile
      time. *)
  | Raise (** [exn -> 'a] *)
  | Exit (** [int -> 'a], ending the program with that exit code *)
  | Ptr_make (** ['a -> ptr['a]] *)
  | Box_make (** ['a -> box['a]] *)
  | Assume_global (** ['a @ local -> 'a] *)
  | Transmute
  (** ['a -> 'b] of the same layout, the result at the argument's modes *)
  | Opaque_identity
  (** ['a -> 'a], which compiled code computes and the optimiser can't see
      through *)
  | Array_length (** [array['a] @ local -> int] *)
  | Array_capacity
  (** [array['a] @ local -> int]: how many elements it holds before a push grows
      it. *)
  | Array_get (** [array['a] @ local -> int -> 'a] *)
  | Array_set (** [array['a] @ local -> int -> 'a -> unit] *)
  | Array_make (** [int -> 'a -> array['a]] *)
  | Array_push (** [array['a] @ local -> 'a -> unit] *)
  | Array_pop (** [array['a] @ local -> option['a]] *)
  | Array_clear (** [array['a] @ local -> unit] *)
  | Array_copy (** [array['a] @ local -> array['a]] *)
  | Int_lsl (** [int -> int -> int] *)
  | Int_lsr (** [int -> int -> int] *)
  | Int_asr (** [int -> int -> int] *)
  | Int_udiv (** [int -> int -> int] *)
  | Int_urem (** [int -> int -> int] *)
  | Int_sdiv (** [int -> int -> int] *)
  | Int_srem (** [int -> int -> int] *)
  | Raw_ptr_of_int (** [int -> Unsafe.Raw_ptr.t] *)
  | Raw_ptr_to_int (** [Unsafe.Raw_ptr.t -> int] *)
  | Raw_ptr_is_null (** [Unsafe.Raw_ptr.t -> bool] *)
  | Raw_ptr_equal (** [Unsafe.Raw_ptr.t -> Unsafe.Raw_ptr.t -> bool] *)
  | Raw_ptr_lt (** [Unsafe.Raw_ptr.t -> Unsafe.Raw_ptr.t -> bool] *)
  | Raw_ptr_le (** [Unsafe.Raw_ptr.t -> Unsafe.Raw_ptr.t -> bool] *)
  | Raw_ptr_add (** [Unsafe.Raw_ptr.t -> int -> Unsafe.Raw_ptr.t] *)
  | Raw_ptr_sub (** [Unsafe.Raw_ptr.t -> Unsafe.Raw_ptr.t -> int] *)
  | Offset_compose (** [offset['s, 'a] -> offset['a, 'b] -> offset['s, 'b]] *)
  | Raw_ptr_load_u8 (** [Unsafe.Raw_ptr.t -> int -> int] *)
  | Raw_ptr_store_u8 (** [Unsafe.Raw_ptr.t -> int -> int -> unit] *)
  | Raw_ptr_load_u16 (** [Unsafe.Raw_ptr.t -> int -> int] *)
  | Raw_ptr_store_u16 (** [Unsafe.Raw_ptr.t -> int -> int -> unit] *)
  | Raw_ptr_load_u32 (** [Unsafe.Raw_ptr.t -> int -> int] *)
  | Raw_ptr_store_u32 (** [Unsafe.Raw_ptr.t -> int -> int -> unit] *)
  | Raw_ptr_load_i64 (** [Unsafe.Raw_ptr.t -> int -> int] *)
  | Raw_ptr_store_i64 (** [Unsafe.Raw_ptr.t -> int -> int -> unit] *)
  | Raw_ptr_load_ptr (** [Unsafe.Raw_ptr.t -> int -> Unsafe.Raw_ptr.t] *)
  | Raw_ptr_store_ptr
  (** [Unsafe.Raw_ptr.t -> int -> Unsafe.Raw_ptr.t -> unit] *)
  | Raw_ptr_memcpy (** [Unsafe.Raw_ptr.t -> Unsafe.Raw_ptr.t -> int -> unit] *)
  | Raw_ptr_memzero (** [Unsafe.Raw_ptr.t -> int -> unit] *)
  | Raw_ptr_static_buf
  (** [int -> Unsafe.Raw_ptr.t]: zeroed storage of that many bytes, one per call
      site of each instance of the compiled code by its types (as a C [static]
      in a function: a generic local used at two types has two, while instances
      that differ only in their modes share one), living as long as the program.
      Code [Stag.Code.run] compiles is no different: each distinct piece of code
      gets its own buffer, kept after the code is unloaded, and equal code
      shares it, reused through the JIT's cache or compiled again once unloaded. *)
  | Coroutine_resume
  (** [ptr[(a =[y]=> r)['k]] @ local -> a -> step[y, r]]: runs a coroutine frame
      to its next suspension or its end. *)
[@@deriving sexp, equal, compare, hash, enumerate]

val arity : t -> int

(** Its name in the prelude, eg. [Stag.Type.expr]. *)
val public_name : t -> string

(** The canonical name of its prelude binding when erasing or lifting may emit a
    reference to it (eg. [Ptr.make]), or [None] for intrinsics that only appear
    inside the prelude. *)
val erasable_name : t -> Canonical_name.t option

(** [var], [row] and [mode] make each type, row and mode variable, so [ty] is an
    instance. *)
val ty
  :  t
  -> var:(unit -> Type.ty)
  -> row:(unit -> Type.row)
  -> mode:(unit -> Mode.Var.t)
  -> Type.ty

(** [Intrinsic.x] by its full path. *)
val find : Syntax.Path.t -> t option
