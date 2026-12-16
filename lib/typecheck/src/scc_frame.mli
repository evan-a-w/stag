open! Import

(** Toplevels are checked on demand, so strongly connected components are found
    with Tarjan's algorithm as we go. A frame is of the code of a toplevel,
    whose component [finish_scc] finishes once complete, or of other code, eg.
    run at compile time, maybe [within] the checking of a toplevel. [pending]
    are the visited toplevels whose component is not yet complete. [component]
    is that of the frame's code. *)
module Kind : sig
  type 'frame t =
    | Toplevel of Toplevel_binding.t (** Of this member of its component. *)
    | Code of { within : 'frame option }
end

type t = private
  { id : int
  ; kind : t Kind.t
  ; component : Component.t
  ; mutable lowlink : int
  ; mutable pending : Toplevel_binding.t list
  ; mutable quoting : Quoted_use.t list
  (** The uses a toplevel's code made of toplevels being checked, latest first. *)
  ; mutable own_siblings : Quoted_use.t list (** See [sibling_use]. *)
  ; mutable siblings : Quoted_use.t list (** Of the frames it absorbed. *)
  ; mutable reopened : Local_uses.Generalized.t list
  (** The locals of a toplevel's code whose schemes were reopened (see
      [Uses.code_checked]), generalized with its component, if it is. *)
  ; mutable implicit_mode_vars : (string * Mode.Var.t) list
  (** Per-SCC mode variables instantiated for enclosing
      [implicit module M ['m : mode]] parameters. *)
  ; mutable frame_checks : Frame_recursion.Pending.t list
  (** The coroutine literals of its code, latest first, finished with its
      component. *)
  ; mutable deferred_instances : (unit -> unit) list
  (** Fills the instances of sealed frames its code copies or frees before their
      seals can be matched (in the component that defines them), latest first:
      run once its component is inferred, before it is emitted. *)
  }

val create : int -> t Kind.t -> t
val add_pending : t -> Toplevel_binding.t -> unit
val add_quoting : t -> Quoted_use.t -> unit
val add_reopened : t -> Local_uses.Generalized.t -> unit
val add_implicit_mode_vars : t -> (string * Mode.Var.t) list -> unit
val add_frame_check : t -> Frame_recursion.Pending.t -> unit
val frame_checks : t -> Frame_recursion.Pending.t list
val add_deferred_instance : t -> (unit -> unit) -> unit

(** Its deferred instances, in order, which it no longer has. *)
val take_deferred_instances : t -> (unit -> unit) list

(** Its frame checks, which it no longer has: of code within no toplevel, which
    its checker finishes itself. *)
val take_frame_checks : t -> Frame_recursion.Pending.t list

(** The type of the uses the code of [t], a member of a component being
    inferred, makes of its member [sibling]: one of its own, the same for each
    of them, made by [create] at the first, which [Scc_finish] unifies with
    [sibling]'s once the component is inferred. *)
val sibling_use
  :  t
  -> Toplevel_binding.t
  -> create:(unit -> Quoted_use.t)
  -> Type.ty

(** The uses of members' siblings of [t] and the frames it absorbed. *)
val siblings : t -> Quoted_use.t list

(** Its component is finished or abandoned. *)
val clear : t -> unit

(** The rank a toplevel's code is checked at. *)
val toplevel_rank : int

(** The rank of the types of the uses its code makes of toplevels being checked:
    a toplevel's are generalized with its component, if it is. Other code's are
    left to [settle]. *)
val use_rank : t -> int

val depends_on : t -> lowlink:int -> unit

(** What [child], of code [t] checked a toplevel for, left unfinished is part of
    [t]'s component. A finished [child] is of a component of its own. *)
val absorb : t -> child:t -> unit

(** The code of [t] other than a toplevel's is checked and run: it is part of
    the component of the toplevel it was within, if any. Code within none is
    checked only where no toplevel is being checked, so leaves none unfinished
    (its frame checks taken by [take_frame_checks]). *)
val hand_over : t -> unit
