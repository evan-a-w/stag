open! Import

module Binop : sig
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

  val to_string : t -> string
end

module Icmp : sig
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

  val to_string : t -> string
end

module Callee : sig
  type t =
    | Direct of Fn_id.t
    | Indirect of
        { fn_ptr : Vreg.t
        ; ret_ty : Ty.t option
        }
  [@@deriving sexp_of, compare, equal]
end

module Op : sig
  type t =
    | Const_i64 of int64
    | Const_i32 of int32
    | Const_i16 of int
    | Const_i8 of int
    | Const_f64 of float
    | Null_ptr of Addr_space.t
    | Static_addr of Static_id.t
    | Fn_addr of Fn_id.t
    | Global_addr of Global_id.t
    | Scalar_slot_addr of Scalar_slot.t
    | Frame_addr
    | Exn_slot_addr of Exn_slot.t
    | Binop of
        { op : Binop.t
        ; lhs : Vreg.t
        ; rhs : Vreg.t
        }
    | Icmp of
        { pred : Icmp.t
        ; lhs : Vreg.t
        ; rhs : Vreg.t
        }
    | Neg of Vreg.t
    | Not of Vreg.t
    | Trunc of
        { value : Vreg.t
        ; to_ : Ty.t
        }
    | Zext of
        { value : Vreg.t
        ; to_ : Ty.t
        }
    | Sext of
        { value : Vreg.t
        ; to_ : Ty.t
        }
    | Ptr_to_int of Vreg.t
    | Int_to_ptr of
        { value : Vreg.t
        ; addr_space : Addr_space.t
        }
    | Addr_space_cast of
        { value : Vreg.t
        ; to_ : Addr_space.t
        }
    | Ptr_add of
        { ptr : Vreg.t
        ; offset : Vreg.t
        }
    | Load of
        { ptr : Vreg.t
        ; offset : int
        ; ty : Ty.t
        }
    | Store of
        { ptr : Vreg.t
        ; offset : int
        ; value : Vreg.t
        ; ty : Ty.t
        }
    | Memcpy of
        { dst : Vreg.t
        ; src : Vreg.t
        ; bytes : Vreg.t
        }
    | Memzero of
        { dst : Vreg.t
        ; bytes : Vreg.t
        }
    | Clear_region_ptrs of
        { first_word : int
        ; count : int
        }
    | Clear_all_dead_region_ptrs
    (** Clears dead region pointers across all traced pointer words of the
        enclosing function's unified shadow frame (resolved to
        [stag_clear_dead_region_ptrs_frame(frame_base, frame_desc)] during LLVM
        emission when [fn.frame = Some _], or a no-op when [None]). *)
    | Gc_alloc of { header : Vreg.t }
    | Gc_alloc_array of
        { desc : Vreg.t
        ; capacity : Vreg.t
        }
    | Region_alloc of { header : Vreg.t }
    | Region_alloc_array of
        { desc : Vreg.t
        ; capacity : Vreg.t
        }
    | Region_enter
    | Region_exit of Vreg.t
    | Direct_call of
        { callee : Fn_id.t
        ; args : Vreg.t list
        }
    | Indirect_call of
        { fn_ptr : Vreg.t
        ; args : Vreg.t list
        ; ret_ty : Ty.t option
        }
    | Runtime_call of
        { fn : Runtime_fn.t
        ; args : Vreg.t list
        }
    | Extern_c_call of
        { extern : Extern_id.t
        ; args : Vreg.t list
        }
    | Exn_push of Exn_slot.t
    | Exn_pop of Exn_slot.t
    | Exn_setjmp of Exn_slot.t
    | Opaque of Vreg.t
    (** Uses the value, so it is computed, in a way the optimiser can't see
        through, which may read and write any memory. *)
  [@@deriving sexp_of, compare, equal]

  val iter_uses : t -> f:(Vreg.t -> unit) -> unit

  (** Whether the GC can run during it (itself, or code it calls): the GC
      pointers live across it must be in the shadow frame. *)
  val can_collect : t -> bool

  (** The program items it names (runtime functions aren't items). *)
  val iter_names : t -> f:(Name.t -> unit) -> unit
end

type t =
  { dst : (Vreg.t * Ty.t) option
  ; op : Op.t
  }
[@@deriving sexp_of, compare, equal]
