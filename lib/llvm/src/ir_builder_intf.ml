open! Import

module Param_attr = struct
  type t =
    | Signext
    | Zeroext
  [@@deriving sexp_of, compare, equal]
end

module Fn_attr = struct
  type t =
    | Noreturn
    | Returns_twice
    | Cold
  [@@deriving sexp_of, compare, equal]
end

module Call_conv = struct
  type t =
    | C
    | Tail
    (** LLVM [tailcc]: a [must_tail] call to it is always a tail call, whatever
        its arguments, at every optimisation level. *)
  [@@deriving sexp_of, compare, equal]
end

module Linkage = struct
  type t =
    | External
    | Internal
    | Private
    | Extern_decl
    (** Of a global defined elsewhere: its initializer is ignored. *)
  [@@deriving sexp_of, compare, equal]
end

module Binop = struct
  type t =
    | Add
    | Sub
    | Mul
    | Sdiv
    | Srem
    | Udiv
    | Urem
    | And
    | Or
    | Xor
    | Shl
    | Lshr
    | Ashr
  [@@deriving sexp_of, compare, equal]
end

module Icmp_pred = struct
  type t =
    | Eq
    | Ne
    | Slt
    | Sle
    | Sgt
    | Sge
    | Ult
    | Ule
    | Ugt
    | Uge
  [@@deriving sexp_of, compare, equal]
end

(** LLVM-C-API-shaped IR builder interface. Implement this module type to target
    either textual LLVM IR ([Text_builder]) or LLVM's C/OCaml bindings and ORC
    JIT without modifying [Emit]. *)
module type S = sig
  type t
  type ty
  type value
  type const
  type block
  type fn
  type global
  type phi
  type result

  val create : unit -> t
  val finish : t -> result

  (* Types *)
  val void : t -> ty
  val i1 : t -> ty
  val i8 : t -> ty
  val i16 : t -> ty
  val i32 : t -> ty
  val i64 : t -> ty
  val f64 : t -> ty
  val ptr : t -> addr_space:int -> ty
  val array_ty : t -> ty -> int -> ty
  val struct_ty : t -> packed:bool -> ty list -> ty

  (* Constants *)
  val const_int : t -> ty -> int64 -> const
  val const_f64 : t -> float -> const
  val const_null : t -> ty -> const
  val const_zero : t -> ty -> const
  val const_bytes : t -> string -> const
  val const_array : t -> ty -> const list -> const
  val const_struct : t -> packed:bool -> const list -> const
  val const_fn_ptr : t -> fn -> const
  val const_global_ptr : t -> global -> const
  val const_gep_bytes : t -> const -> int -> const
  val const_addrspace_cast : t -> const -> from_ty:ty -> to_ty:ty -> const
  val const_value : const -> value

  (* Globals *)
  val declare_global
    :  t
    -> name:string
    -> linkage:Linkage.t
    -> constant:bool
    -> ty:ty
    -> align:int
    -> global

  val set_initializer : t -> global -> const -> unit
  val global_value : t -> global -> value

  (* Functions *)
  val declare_fn
    :  t
    -> call_conv:Call_conv.t
    -> name:string
    -> linkage:Linkage.t
    -> params:(ty * Param_attr.t option) list
    -> ret:ty * Param_attr.t option
    -> attrs:Fn_attr.t list
    -> fn

  val define_fn : t -> fn -> param_names:string list -> value list
  val add_fn_attr : t -> fn -> Fn_attr.t -> unit
  val fn_value : t -> fn -> value

  (* Basic blocks & positioning *)
  val append_block : t -> fn -> name:string -> block
  val position_at_end : t -> block -> unit

  (* Entry-block allocas *)
  val build_alloca : t -> ty -> align:int -> name:string -> value

  (* Phi nodes *)
  val build_phi : t -> ty -> name:string -> phi
  val add_incoming : t -> phi -> (value * block) list -> unit
  val phi_value : phi -> value

  (* Arithmetic, comparisons, casts *)
  val build_binop : t -> Binop.t -> ty -> value -> value -> name:string -> value

  val build_icmp
    :  t
    -> Icmp_pred.t
    -> ty
    -> value
    -> value
    -> name:string
    -> value

  val build_trunc : t -> value -> from_ty:ty -> to_ty:ty -> name:string -> value
  val build_zext : t -> value -> from_ty:ty -> to_ty:ty -> name:string -> value
  val build_sext : t -> value -> from_ty:ty -> to_ty:ty -> name:string -> value

  val build_ptr_to_int
    :  t
    -> value
    -> from_ty:ty
    -> to_ty:ty
    -> name:string
    -> value

  val build_int_to_ptr
    :  t
    -> value
    -> from_ty:ty
    -> to_ty:ty
    -> name:string
    -> value

  val build_addrspace_cast
    :  t
    -> value
    -> from_ty:ty
    -> to_ty:ty
    -> name:string
    -> value

  (* Pointer arithmetic & memory *)
  val build_gep_bytes
    :  t
    -> addr_space:int
    -> value
    -> value
    -> name:string
    -> value

  val build_gep_bytes_const
    :  t
    -> addr_space:int
    -> value
    -> int
    -> name:string
    -> value

  val build_gep_ptr : t -> value -> int -> name:string -> value

  val build_load
    :  t
    -> volatile:bool
    -> addr_space:int
    -> ty
    -> value
    -> name:string
    -> value

  val build_store
    :  t
    -> volatile:bool
    -> addr_space:int
    -> ty
    -> value:value
    -> ptr:value
    -> unit

  (* Memory intrinsics *)
  val build_memcpy
    :  t
    -> volatile:bool
    -> dst:value
    -> src:value
    -> bytes:value
    -> unit

  val build_memset_zero : t -> volatile:bool -> dst:value -> bytes:value -> unit

  (** Sets [bytes] bytes at [dst] to [byte], a signed 8-bit value. *)
  val build_memset
    :  t
    -> volatile:bool
    -> dst:value
    -> byte:int
    -> bytes:value
    -> unit

  (** An empty inline [asm] using [value], which the optimiser has to compute
      and can't see through, and which may read and write any memory. *)
  val build_opaque : t -> ty -> value -> unit

  (* Calls *)

  (** [must_tail]: LLVM [musttail], which must be followed by a [ret] of its
      result; the callee must be [Tail]. *)
  val build_call
    :  t
    -> must_tail:bool
    -> callee:fn
    -> args:(ty * Param_attr.t option * value) list
    -> ret:ty * Param_attr.t option
    -> attrs:Fn_attr.t list
    -> name:string
    -> value option

  val build_indirect_call
    :  t
    -> must_tail:bool
    -> call_conv:Call_conv.t
    -> fn_ptr:value
    -> args:(ty * value) list
    -> ret:ty
    -> name:string
    -> value option

  (* Terminators *)
  val build_br : t -> block -> unit
  val build_cond_br : t -> cond:value -> then_:block -> else_:block -> unit

  val build_switch
    :  t
    -> ty:ty
    -> value
    -> default:block
    -> cases:(int64 * block) list
    -> unit

  val build_ret : t -> (ty * value) option -> unit
  val build_unreachable : t -> unit
end
