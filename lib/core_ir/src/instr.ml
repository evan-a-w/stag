open! Import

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

  let to_string = function
    | Add -> "add"
    | Sub -> "sub"
    | Mul -> "mul"
    | Sdiv -> "sdiv"
    | Srem -> "srem"
    | Udiv -> "udiv"
    | Urem -> "urem"
    | And -> "and"
    | Or -> "or"
    | Xor -> "xor"
    | Shl -> "shl"
    | Lshr -> "lshr"
    | Ashr -> "ashr"
  ;;
end

module Icmp = struct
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

  let to_string = function
    | Eq -> "eq"
    | Ne -> "ne"
    | Slt -> "slt"
    | Sle -> "sle"
    | Sgt -> "sgt"
    | Sge -> "sge"
    | Ult -> "ult"
    | Ule -> "ule"
    | Ugt -> "ugt"
    | Uge -> "uge"
  ;;
end

module Callee = struct
  type t =
    | Direct of Fn_id.t
    | Indirect of
        { fn_ptr : Vreg.t
        ; ret_ty : Ty.t option
        }
  [@@deriving sexp_of, compare, equal]
end

module Op = struct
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
  [@@deriving sexp_of, compare, equal]

  let iter_uses t ~f =
    match t with
    | Const_i64 _
    | Const_i32 _
    | Const_i16 _
    | Const_i8 _
    | Const_f64 _
    | Null_ptr _
    | Static_addr _
    | Fn_addr _
    | Global_addr _
    | Scalar_slot_addr _
    | Frame_addr
    | Exn_slot_addr _
    | Clear_region_ptrs _
    | Clear_all_dead_region_ptrs
    | Region_enter
    | Exn_push _
    | Exn_pop _
    | Exn_setjmp _ -> ()
    | Binop { op = _; lhs; rhs } | Icmp { pred = _; lhs; rhs } ->
      f lhs;
      f rhs
    | Opaque v
    | Neg v
    | Not v
    | Trunc { value = v; to_ = _ }
    | Zext { value = v; to_ = _ }
    | Sext { value = v; to_ = _ }
    | Ptr_to_int v
    | Int_to_ptr { value = v; addr_space = _ }
    | Addr_space_cast { value = v; to_ = _ }
    | Load { ptr = v; offset = _; ty = _ }
    | Gc_alloc { header = v }
    | Region_alloc { header = v }
    | Region_exit v -> f v
    | Gc_alloc_array { desc; capacity } | Region_alloc_array { desc; capacity }
      ->
      f desc;
      f capacity
    | Ptr_add { ptr; offset } ->
      f ptr;
      f offset
    | Store { ptr; offset = _; value; ty = _ } ->
      f ptr;
      f value
    | Memcpy { dst; src; bytes } ->
      f dst;
      f src;
      f bytes
    | Memzero { dst; bytes } ->
      f dst;
      f bytes
    | Direct_call { callee = _; args }
    | Runtime_call { fn = _; args }
    | Extern_c_call { extern = _; args } -> List.iter args ~f
    | Indirect_call { fn_ptr; args; ret_ty = _ } ->
      f fn_ptr;
      List.iter args ~f
  ;;

  let can_collect = function
    | Gc_alloc _
    | Gc_alloc_array _
    | Direct_call _
    | Indirect_call _
    | Runtime_call _
    | Extern_c_call _ -> true
    | Const_i64 _
    | Const_i32 _
    | Const_i16 _
    | Const_i8 _
    | Const_f64 _
    | Null_ptr _
    | Static_addr _
    | Fn_addr _
    | Global_addr _
    | Scalar_slot_addr _
    | Frame_addr
    | Exn_slot_addr _
    | Binop _
    | Icmp _
    | Neg _
    | Not _
    | Trunc _
    | Zext _
    | Sext _
    | Ptr_to_int _
    | Int_to_ptr _
    | Addr_space_cast _
    | Ptr_add _
    | Load _
    | Store _
    | Memcpy _
    | Memzero _
    | Clear_region_ptrs _
    | Clear_all_dead_region_ptrs
    | Region_alloc _
    | Region_alloc_array _
    | Region_enter
    | Region_exit _
    | Exn_push _
    | Exn_pop _
    | Exn_setjmp _
    | Opaque _ -> false
  ;;

  let iter_names t ~(f : Name.t -> unit) =
    match t with
    | Static_addr sid -> f (Static sid)
    | Fn_addr fid | Direct_call { callee = fid; args = _ } -> f (Fn fid)
    | Global_addr gid -> f (Global gid)
    | Extern_c_call { extern; args = _ } -> f (Extern extern)
    | Const_i64 _
    | Const_i32 _
    | Const_i16 _
    | Const_i8 _
    | Const_f64 _
    | Null_ptr _
    | Scalar_slot_addr _
    | Frame_addr
    | Exn_slot_addr _
    | Binop _
    | Icmp _
    | Neg _
    | Not _
    | Trunc _
    | Zext _
    | Sext _
    | Ptr_to_int _
    | Int_to_ptr _
    | Addr_space_cast _
    | Ptr_add _
    | Load _
    | Store _
    | Memcpy _
    | Memzero _
    | Clear_region_ptrs _
    | Clear_all_dead_region_ptrs
    | Gc_alloc _
    | Gc_alloc_array _
    | Region_alloc _
    | Region_alloc_array _
    | Region_enter
    | Region_exit _
    | Indirect_call _
    | Runtime_call _
    | Exn_push _
    | Exn_pop _
    | Exn_setjmp _
    | Opaque _ -> ()
  ;;
end

type t =
  { dst : (Vreg.t * Ty.t) option
  ; op : Op.t
  }
[@@deriving sexp_of, compare, equal]
