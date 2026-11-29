open! Import

(** Layout-guided copy from GC-rooted [(src_s, src_p)] at [src_ty]/[src_layout]
    into GC-rooted [(dst_s, dst_p)] at [dst_ty]/[dst_layout]. Copies directly
    when both types have equal [Mono_type.Key.t]; otherwise walks both types and
    re-encodes active cases, fields, and [box] contents.

    Copies [ptr] directly when element types have equal [Mono_type.Key.t]
    (preserving aliasing) and returns [Error] if a mutable [ptr] has differing
    element types. Function types with differing [Mono_type.Key.t] also return
    [Error].

    On [Error], [(dst_s, dst_p)] may be partially written, though all pointer
    slots remain GC-safe (zeroed or valid addresses). *)
val reencode
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> src_ty:Type.ty
  -> src_layout:Layout.t
  -> src_s:Memory.Addr.t
  -> src_p:Memory.Addr.t
  -> dst_ty:Type.ty
  -> dst_layout:Layout.t
  -> dst_s:Memory.Addr.t
  -> dst_p:Memory.Addr.t
  -> unit Or_error.t
