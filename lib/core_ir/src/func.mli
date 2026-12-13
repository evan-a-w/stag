open! Import

(** A single Core IR function in SSA CFG form.

    {2 LLVM backend contracts (Branch 10)}

    - {b [setjmp]/[longjmp] safety}: When [exn_slots > 0], loads and stores
      through [Scalar_slot_addr] and [Frame_addr] pointers MUST be emitted
      [volatile] (or kept in escaping memory with [volatile] accesses) so LLVM
      cannot hoist or elide writes across [Exn_setjmp] / [longjmp] edges, and
      the [setjmp] call emitted for [Exn_setjmp] MUST carry the LLVM
      [returns_twice] attribute.
    - {b Symbol mangling}: [name] is non-unique across polymorphic
      specialisations and local functions; LLVM symbol names MUST include [id].
    - {b Calling convention}: every function is LLVM [tailcc], and so is every
      [Indirect_call] and [Indirect] callee (only functions of the program are
      called through pointers).
    - {b [Tail_call] lowering}: [Tail_call] MUST emit [stag_shadow_pop_frame()]
      (when [frame = Some _]) followed by [musttail call tailcc ...; ret]: the
      popped frame may have held the object the caller's code is in, so the
      caller's machine frame must be gone when the callee runs, whatever the
      callee's arguments.
    - {b [Clear_all_dead_region_ptrs]}: Emits
      [stag_clear_dead_region_ptrs_frame(frame_base, frame_desc)] when
      [frame = Some _], or a no-op when [frame = None]. *)

module Scalar_slot_decl : sig
  type t =
    { bytes : int
    ; align : int
    }
  [@@deriving sexp_of, compare, equal]
end

module Frame_desc : sig
  type t =
    { bytes : int
    ; ptr_bitmap : Bitmap.t
    }
  [@@deriving sexp_of, compare, equal]

  val size_words : t -> int
end

type t =
  { id : Fn_id.t
  ; name : string
  ; params : (Vreg.t * Ty.t) list
  ; ret : Ty.t option
  ; scalar_slots : Scalar_slot_decl.t array
  ; frame : Frame_desc.t option
  ; exn_slots : int
  ; export : (string * C_signature.t) option
  ; entry : Block_id.t
  ; blocks : Block.t array
  }
[@@deriving sexp_of, compare, equal]

(** The program items its body names. *)
val iter_names : t -> f:(Name.t -> unit) -> unit
