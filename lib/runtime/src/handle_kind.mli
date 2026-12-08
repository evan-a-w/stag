open! Import

(** The OCaml type of the payloads of a family of handles ([Rt.alloc_handle]),
    and how to find the Stag values a payload refers to.

    A handle's traced pointer words are exactly [refs payload], computed by the
    runtime when it allocates the handle, so a payload's Stag pointers are kept
    alive as long as the handle is. For that to stay true:
    - [refs] must return every Stag pointer the payload holds, directly or
      through other OCaml values (in any order, duplicates allowed), and be a
      pure function of it, which neither allocates on the Stag heap nor collects
      ([Rt.alloc_handle] raises if it collects);
    - the payload's Stag pointers must never change after creation. A mutable
      cell the payload captures must be a Stag heap block, among [refs], whose
      fields are mutated, never an OCaml [ref] (or mutable field) holding a
      [Memory.Addr.t].

    [Rt.check_invariants] recomputes [refs] of every live payload and reports
    those its handle doesn't hold. To name another handle, a payload should hold
    a [Rt.Handle_ref.t], read with [Rt.get_handle_checked], as well as returning
    its address from [refs].

    A payload, and any [Memory.Addr.t] taken from it, is valid only while its
    handle is reachable from the Stag roots: once the handle is swept, the
    blocks its refs name may be freed and their addresses reused, even if the
    OCaml payload is still held. *)

type 'a t

(** [on_free payload] is called once the handle has been swept, when the runtime
    next notices (at an allocation or a collection). It runs inside the runtime,
    so it must not use it: it should only record that the payload is free, for
    its owner to act on later. *)
val create
  :  ?on_free:('a -> unit)
  -> name:string
  -> ('a -> Sexp.t)
  -> refs:('a -> Memory.Addr.t array)
  -> 'a t

val name : _ t -> string
val refs : 'a t -> 'a -> Memory.Addr.t array
val on_free : 'a t -> 'a -> unit
val same_witness : 'a t -> 'b t -> ('a, 'b) Type_equal.t option
