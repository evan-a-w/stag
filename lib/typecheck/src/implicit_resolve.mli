open! Import

val instantiate_types
  :  Fresh.t
  -> type_env:Type_env.t
  -> rank:Type.Rank.t
  -> (string * Type.arg) list
  -> Compiled_sig.Param.t list
  -> Compiled_sig.t
  -> Compiled_sig.Param.t list * Compiled_sig.t

(** Deferred modular implicit resolution engine.

    Solves implicit module obligations [{M : S}] in precedence order:
    1. Enclosing [{X : S}] parameters and [let implicit module] bindings
       (innermost scope first).
    2. Lexical [implicit module] declarations (current module, enclosing
       modules, prelude root — innermost first).
    3. Companion [implicit module]s on the nominal head types' defining modules
       and the target signature's defining module (deduplicated by canonical
       path, respecting [.stagi] seals and lazy prelude imports).
    4. Explicit fallback declarations, lexical levels then companions.
    5. Structured fallback hook for compiler-synthesised [Free]/[Copy] instances
       ([Access]-crossing, [box[t]], structural tuples/records/ variants, and
       open rows).

    Within a single precedence level, candidates matching the target signature
    directly ([direct_sigs]) take precedence over candidates matching only
    transitively (via [include]). *)

val max_depth : int

module Local_implicit : sig
  type source =
    | Param of
        { name : string
        ; self : int
        ; lm : Local_module.t
        }
    | Local_struct of
        { name : string
        ; lm : Local_module.t
        }
    | Static_alias of
        { name : string
        ; path : Module_path.t
        }

  type t =
    { name : string
    ; source : source
    ; sig_ : Compiled_sig.t
    ; named_sigs : Canonical_name.Set.t
    ; direct_sigs : Canonical_name.Set.t
    ; type_params : (string * Type.arg) list
    ; implicit_params : Compiled_sig.Param.t list
    ; loc : Loc.t
    }
end

module Synth_kind : sig
  type t =
    | Free
    | Copy
  [@@deriving compare, equal, hash, sexp_of]
end

module Synthesized : sig
  type t =
    { sig_name : Canonical_name.t
    ; kind : Synth_kind.t
    ; target_ty : Type.ty
    ; plan : plan
    }

  and plan =
    | Trivial
    | Box_free of
        { elem_ty : Type.ty
        ; elem_resolved : resolved
        }
    | Box_copy of
        { elem_ty : Type.ty
        ; elem_resolved : resolved
        }
    | Tuple of { elems : (Type.ty * resolved option) list }
    | Record of
        { struct_id : int
        ; fields : (string * Type.ty * resolved option) list
        }
    | Variant of
        { struct_id : int
        ; tags : (string * Type.ty * resolved option) list
        }
    | Open_row of
        { is_variant : bool
        ; tail_var : (Type.row, Type.bound) Type.Var.t
        }
    | Recursive_self of int
    | Coroutine_frame of
        { layout : Frame_decl.Layout.t
        ; held : (Type.ty * resolved option) list
        } (** A coroutine frame, by what it holds. *)
    | Sealed_frame of
        { frame : Frame_id.t
        ; args : (Type.ty * resolved option) list
        }
    (** A frame its signature seals [[_ : Copy]] (or [Free]): by the instance
        its implementation's frame has, given those of what it is over ([args]),
        built once the program's seals are all matched
        ([Program_env.frame_instance]). *)
    | Frame_arg of int
    (** In the instance of a sealed frame's implementation, that of what it is
        over, numbered from 0: [subst_frame_args] replaces it. *)

  and resolved =
    | Static of Module_path.t
    | Apply_implicit of
        { functor_path : Module_path.t
        ; args : resolved list
        }
    | Local of
        { name : string
        ; lm : Local_module.t
        ; sig_ : Compiled_sig.t
        }
    | Synthesized of t
  [@@deriving sexp_of]
end

module Resolved : sig
  type t = Synthesized.resolved =
    | Static of Module_path.t
    | Apply_implicit of
        { functor_path : Module_path.t
        ; args : t list
        }
    | Local of
        { name : string
        ; lm : Local_module.t
        ; sig_ : Compiled_sig.t
        }
    | Synthesized of Synthesized.t

  module Key : sig
    type t [@@deriving compare, equal, hash, sexp_of]

    include Hashable.S_plain with type t := t
  end

  val key : t -> Key.t
  val contains_local : t -> bool
  val contains_open_row : t -> bool
  val to_string_hum : t -> string
  val synth_sub_resolved : Synthesized.plan -> t list

  (** Replaces each [Frame_arg i] by the [i]th of [args] ([None]: trivial). *)
  val subst_frame_args : t -> args:t option list -> t
end

type solution = Resolved.t * Implicit_evidence.t

module Obligation : sig
  type t =
    { param_name : string
    ; sig_name : Canonical_name.t option
    ; named_sigs : Canonical_name.Set.t
    ; targets : (string * Type.ty) list
    ; loc : Loc.t
    }
end

module Fallback : sig
  module Sub : sig
    type t =
      { label : string option
      ; where : string
      ; ob : Obligation.t
      }
  end

  type outcome =
    [ `Synthesized of
      Synthesized.t * Implicit_evidence.shape * Implicit_evidence.t list
    | `Refused of string
    | `Not_applicable
    ]

  type t =
    depth:int
    -> resolve:
         (depth:int
          -> shape:Implicit_evidence.shape
          -> Sub.t list
          -> ( solution list
               , [ `Failed of string * Typecheck_error.t | `Invalid ] )
               Result.t)
    -> Fresh.t
    -> Program_env.t
    -> viewpoint:Module_scope.t
    -> Obligation.t
    -> outcome

  val none : t
end

module Context : sig
  type t =
    { fresh : Fresh.t
    ; program : Program_env.t
    ; viewpoint : Module_scope.t
    ; local_implicits : Local_implicit.t list list
    ; find_local_module_by_path : Module_path.t -> Local_module.t option
    ; rank : Type.Rank.t
    ; fallback : Fallback.t
    }
end

(** Resolves a single implicit obligation under [ctx], committing any output
    unifications of the unique winning candidate on [Ok]. *)
val resolve
  :  ?depth:int
  -> Context.t
  -> Obligation.t
  -> (Resolved.t, Typecheck_error.t) Result.t

(** The second component contains only structural choices. It may be retained
    across rollback, whereas the resolved value may not. *)
val resolve_with_evidence
  :  Context.t
  -> Obligation.t
  -> (solution, Typecheck_error.t) Result.t

(** Rebind the proof in an instance. Recheck each head, child and synthesis
    decision atomically, without searching for replacement candidates. *)
val replay
  :  Context.t
  -> Obligation.t
  -> Implicit_evidence.t
  -> Resolved.t option

(** Structural replay for a functor specialisation: preserves [Static],
    [Target_companion] and [Sig_companion] sub-proofs (maintaining functor
    coherence) while re-matching or re-searching only [Binder] sub-trees and
    newly closed open-row tail labels. *)
val replay_specialized
  :  Context.t
  -> Obligation.t
  -> Implicit_evidence.t
  -> (Resolved.t, Typecheck_error.t) Result.t

(** Resolves an explicit parameterised [implicit module] argument (e.g.
    [copy {Ptr.Deep.Copy} p]): matches [entry] against [obligation] and
    recursively solves [entry.implicit_params] under [ctx]. *)
val resolve_explicit_implicit_entry
  :  ?depth:int
  -> Context.t
  -> entry:Implicit_entry.t
  -> Obligation.t
  -> (solution, Typecheck_error.t) Result.t

(** Minimum rank of any free unbound type, row, presence or mode variable in
    [targets], used to decide whether a deferred obligation in a nested [let]
    must bubble to the enclosing scope before settling. *)
val min_unbound_rank : (string * Type.ty) list -> Type.Rank.t option

(** Extracts [(name, target_ty)] pairs for the 0-parameter type members of a
    [Compiled_sig.t] rooted at [mod_path]. *)
val sig_target_types
  :  mod_path:Module_path.t
  -> Compiled_sig.t
  -> (string * Type.ty) list
