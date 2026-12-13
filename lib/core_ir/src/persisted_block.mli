open! Import

(** A heap block that persisted [ptr]s or arrays point into, lifted as one block
    (at its real size, from its header) shared by all of them, so interior
    pointers alias each other and their block.

    The block's pointer words are lifted by the types they are seen at: its
    leaves, found by walking every typed view into it. Words no view reaches
    can't be reached by the program, and are lifted as null. *)

module Leaf : sig
  type t =
    | Value of Type.ty (** A pointer word holding a value of this type. *)
    | Array_buffer (** An array header's buffer pointer. *)
    | Block_ptr
    (** An interior or base pointer into a heap block (for example an inline
        unsized package slot's self-interior pointer). *)
end

type t

val create : unit -> t

(** [word] counts from the block's start. Errs if it has a leaf of another type:
    [Value]s are as [Type_layout_util.expand_ty] gives them. *)
val add_leaf : t -> word:int -> Leaf.t -> unit Or_error.t

(** Records an inline [Exn_tag] word at [byte_offset] from the block's payload
    start (so for [Desc_array], element 0 begins at byte offset 8). *)
val add_exn_tag : t -> byte_offset:int -> unit

(** The leaves added since the last call, by word. *)
val take_pending : t -> (int * Leaf.t) list

(** The [Exn_tag] byte offsets added since the last call, sorted ascending. *)
val take_pending_exn_tags : t -> int list
