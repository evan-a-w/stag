open! Import

(** The typed tree the typechecker produces, shaped like [Syntax] with names
    resolved. Types are those of the typechecker, only final once the whole
    program is checked (so read them through [Type.canonical_ty]), and may be
    cyclic.

    Sexps render types with [Type.Printer], one printer per toplevel (or per
    outermost value converted), so variables are named consistently within it. A
    node is rendered as its constructor followed by [: type]. *)

module Ident_info : sig
  type t =
    { ty : Type.ty
    ; level : int
    ; mode : Mode.Var.t option
    (** What it is bound at, if bound by a local binder: as its type's mode
        variables, generic where it is generalised. *)
    ; polymorphic : bool
    (** Its binder is a [let] generalising variables of its type: its uses are
        instances. Decided as the [let] is generalised, as variables of an
        enclosing [let] generalised later are generic in [ty] too. *)
    }
  [@@deriving sexp_of]
end

module Ident : sig
  (** A check, which alone gives the binders it makes their infos and modes: the
      program's, or a run of code's, whose binders are a copy of the code's (see
      [Code_instantiate.with_run_copy]). *)
  module Owner : sig
    type t [@@deriving sexp_of]

    val create : unit -> t
  end

  (** A binder, local or toplevel. Stamps are unique among the idents made by
      one [Stamp_counter.t]. A tree refers to a binder by the binder's own
      ident, which carries the binder's info, so whatever holds a tree holds its
      binders' infos. *)
  type t = private
    { name : Value_name.t
    ; stamp : int
    ; wildcard : bool
    ; owner : Owner.t option
    (** The check that gives it its info, if one does. *)
    ; mutable info : Ident_info.t option
    }

  (** As [name/stamp], or [name] for those marked by [mark_prelude_toplevel]. *)
  val sexp_of_t : t -> Sexp.t

  (** Marks a toplevel of the prelude, whose name is unique among those of a
      check: its sexp is its name alone. *)
  val mark_prelude_toplevel : t -> unit

  include Comparable.S_plain with type t := t
  include Hashable.S_plain with type t := t

  (** A local. *)
  val create
    :  ?owner:Owner.t
    -> ?info:Ident_info.t
    -> name:string
    -> stamp:int
    -> unit
    -> t

  val create_toplevel
    :  ?owner:Owner.t
    -> ?info:Ident_info.t
    -> name:Canonical_name.t
    -> stamp:int
    -> unit
    -> t

  (** A local. *)
  val fresh
    :  ?owner:Owner.t
    -> ?info:Ident_info.t
    -> Stamp_counter.t
    -> string
    -> t

  (** Of [t]'s name. *)
  val refresh
    :  ?owner:Owner.t
    -> ?info:Ident_info.t
    -> Stamp_counter.t
    -> t
    -> t

  val fresh_wildcard : ?owner:Owner.t -> Stamp_counter.t -> t

  (** Its binder's info: an error for an ident made apart from its binder, by
      name and stamp, which no binder's ident is. *)
  val info : t -> Ident_info.t Or_error.t

  val find_info : t -> Ident_info.t option

  (** The mode its binder binds at: an error for one no check gave a mode, as a
      toplevel or a binder not checked yet. *)
  val mode : t -> Mode.Var.t Or_error.t

  (** By the check that owns it, once. Raises if another check owns it, or its
      info is set: a binder made with its info gets none from a check. *)
  val set_info : t -> owner:Owner.t -> Ident_info.t -> unit

  (** By the check that owns it, as it learns the binder's mode. Raises if
      another check owns it, or it has no info. *)
  val set_mode : t -> owner:Owner.t -> Mode.Var.t -> unit

  (** By the check that owns it, transforms its [info] if present (e.g. when
      generalizing rigid implicit-module type parameters). *)
  val map_info : t -> owner:Owner.t -> f:(Ident_info.t -> Ident_info.t) -> unit

  (** [Value_name.to_string] of its name. *)
  val to_string : t -> string
end

(** A toplevel's binder: an [Ident.t] whose name is canonical. Stamps are shared
    with [Ident]s, and [to_ident] keeps them. *)
module Toplevel_ident : sig
  (** An ident of a toplevel's name. *)
  type t = private Ident.t

  val name : t -> Canonical_name.t
  val stamp : t -> int

  (** As [Ident.sexp_of_t] of [to_ident]. *)
  val sexp_of_t : t -> Sexp.t

  include Comparable.S_plain with type t := t
  include Hashable.S_plain with type t := t

  (** Marks a toplevel of the prelude, whose name is unique among those of a
      check: its sexp is its name alone. *)
  val mark_prelude_toplevel : t -> unit

  val create
    :  ?owner:Ident.Owner.t
    -> ?info:Ident_info.t
    -> name:Canonical_name.t
    -> stamp:int
    -> unit
    -> t

  val fresh
    :  ?owner:Ident.Owner.t
    -> ?info:Ident_info.t
    -> Stamp_counter.t
    -> Canonical_name.t
    -> t

  val to_ident : t -> Ident.t

  (** Of an ident of a toplevel's name. *)
  val of_ident : Ident.t -> t option

  (** [Canonical_name.to_string] of its name. *)
  val to_string : t -> string
end

module Binder : sig
  type t =
    | Local of Ident.t
    | Toplevel of Toplevel_ident.t
  [@@deriving sexp_of, equal]

  (** A toplevel's as [Toplevel_ident.to_ident]. *)
  val ident : t -> Ident.t
end

(** Static resolution of a variable or splice provider recorded when code is
    first checked, reused when re-elaborating with modes off. *)
module Static_resolution : sig
  type t =
    | Local
    | Embedded
    | By_symbol
    | Outside_quote
  [@@deriving sexp_of, equal]
end

(** How an implicit splice resolves a name from its enclosing scope. *)
module Provider : sig
  type t =
    | Local of Binder.t
    | Outside_quote
    | Sealed
    (** Of a name a local at the splice binds that wasn't in the code's context
        when the splice was settled: it passes through, as [Outside_quote], as
        the splice's seal keeps it free ([Splice_seal]). Code checked again
        rejects it if it reaches the splice ([Captured_late]). *)
  [@@deriving sexp_of, equal]

  val binder : t -> Binder.t option
  val map_binder : t -> f:(Binder.t -> Binder.t) -> t
end

(** What a variable refers to. *)
module Var_ref : sig
  type t =
    | Bound of Binder.t
    (** Bound in the same quote, or outside any quote and usable at this level
        (so a persistent toplevel used at level 0 is [Bound]). *)
    | Persistent of Binder.t
    (** A persistent binder from outside the enclosing quote: its value is
        embedded in the code. *)
    | By_symbol of Toplevel_ident.t
    (** A toplevel from outside the enclosing quote whose value is not embedded:
        the code refers to the toplevel itself, by symbol. *)
    | Free of string
    (** A free variable of the enclosing quote: its context entry of this name. *)
    | Prim of Prim.t (** Usable at any level, like a persistent toplevel. *)
    | Intrinsic of Intrinsic.t (** As [Prim]. *)
  [@@deriving sexp_of]

  val static_resolution : t -> Static_resolution.t option
end

(** A constructor or field of a declared type, with its index in the
    declaration. Names are canonical. *)
module Constructor_ref : sig
  type t =
    { type_name : Canonical_name.t
    ; name : Canonical_name.t
    ; index : int
    ; views : Syntax.Decl_name.View.t list
    (** The views it was named through, as [Expr.t]'s [views]. *)
    }
  [@@deriving sexp_of]

  (** The exception [name], a canonical name. Exceptions are of type [exn] and
      share an index, so are told apart by name. *)
  val exception_ : Canonical_name.t -> t

  val is_exception : t -> bool
end

(** A nominal record type: its canonical name, and its fields' canonical names
    by index. One per declaration, shared by its fields' refs and its values. *)
module Record_type : sig
  type t =
    { name : Canonical_name.t
    ; fields : Canonical_name.t array
    }

  (** As its name. *)
  val sexp_of_t : t -> Sexp.t
end

module Field_ref : sig
  type t =
    { record : Record_type.t
    ; index : int
    }

  val name : t -> Canonical_name.t

  (** As [((type_name T) (name f) (index i))]. *)
  val sexp_of_t : t -> Sexp.t
end

(** Reference to a dynamically allocated exception tag, either from a local
    [Fresh_exn] binding or a first-class module package slot. *)
module Exn_tag_ref : sig
  type t =
    | Local of Var_ref.t
    | Package_slot of
        { pkg : Var_ref.t
        ; index : int
        ; slot_kinds : Type.Package_slot.t list
        }
  [@@deriving sexp_of]
end

(** [ty] is the type of the values the node matches. *)
module Pattern : sig
  module Rest : sig
    type t =
      | Closed
      | Open
      | Bind of Ident.t
    [@@deriving sexp_of]
  end

  module Desc : sig
    type 'p t =
      | Any
      | Var of Ident.t
      | Lit of Syntax.Lit.t
      | Tuple of 'p list
      | Array of
          { items : 'p list
          ; open_ : bool
          }
      | Deref of 'p
      | Construct of Constructor_ref.t * 'p list
      | Record of (Field_ref.t * 'p) list
      | Poly_variant of string * 'p option
      | Poly_record of
          { fields : (string * 'p) list
          ; rest : Rest.t
          }
      | Dynamic_exception of
          { tag : Exn_tag_ref.t
          ; arg_tys : Type.ty list
          ; modalities : Member_modality.t list
          ; args : 'p list
          }
      | Or of 'p * 'p (** Both bind the same idents. *)
      | Error of 'p list
      (** What failed to check, of its parts that did. Matching it is a
          [Reached_error] runtime error. *)
    [@@deriving sexp_of]
  end

  type t =
    { desc : t Desc.t
    ; ty : Type.ty
    ; loc : Loc.t (** Of the syntax it was inferred from. *)
    }
  [@@deriving sexp_of]

  (** Nominal records and constructors are refutable, even when their type has
      only one constructor. *)
  val is_irrefutable : t -> bool

  (** The variables it binds, in order. *)
  val idents : t -> Ident.t list

  (** Of [Type.error]. *)
  val error : t list -> loc:Loc.t -> t

  (** Maps [f] over every [Type.ty] stored in the pattern tree (and updates
      bound [Ident.t] infos owned by [owner]). *)
  val map_types : t -> owner:Ident.Owner.t -> f:(Type.ty -> Type.ty) -> t
end

(** What is done to a coroutine frame by [Expr.Desc.Coroutine_frame]. *)
module Frame_op : sig
  type t =
    | Copy
    | Free
  [@@deriving sexp_of]
end

(** The locality markers of expressions: [stack_ e], [exclave_ e], [region_ e]
    and [e [@nontail]]. *)
module Marker : sig
  type t =
    | Stack
    | Exclave
    | Region
    | Nontail
  [@@deriving sexp_of, equal]
end

(** An allocation in run time code, and where a compiler makes it. The modes of
    a function's type are chosen by each instance of it; a function whose
    allocations are made differently in some instances than in others is
    compiled once for each way. *)
module Allocation : sig
  (** Names an allocation site, or a [let] owning some: unique in the program,
      so each copy of spliced code has its own. *)
  module Id : sig
    type t [@@deriving sexp_of, compare, equal, hash]

    include Hashable.S_plain with type t := t

    val of_int : int -> t
  end

  module Kind : sig
    type t =
      | Closure
      | Partial_application
      (** The closure of a function given some of its arguments: made by the
          caller, as the result of its call. *)
      | Code
      | Pointer (** [Ptr.make] *)
      | Box (** [Box.make] *)
      | Array (** [[| ... |]], [Array.make], [Array.copy] *)
      | Cell (** Of a [let mut]. *)
      | Package (** A first-class module package value. *)
    [@@deriving sexp_of, compare, equal]
  end

  module Placement : sig
    type t =
      | Heap
      | Region (** The function's (or [region_]'s) own. *)
      | Caller_region
      (** The one around it: under [exclave_]. Of a partial application, its
          caller's own. *)
    [@@deriving sexp_of, compare, equal]
  end

  (** A side of an arrow in a type: the path down to the arrow, then which side. *)
  module Side : sig
    module Step : sig
      type t =
        | Arg
        | Res
        | Component of int (** Of a tuple, from 0, as printed. *)
        | Type_arg of int (** Of a type constructor, from 0, as printed. *)
        | Field of string (** Of a structural record, or a variant's tag. *)
        | Code (** What the code computes. *)
      [@@deriving sexp_of, compare, equal, hash]
    end

    type t =
      { steps : Step.t list
      ; side : [ `Arg | `Res ]
      }
    [@@deriving sexp_of, compare, equal, hash]

    (** As [res], [arg.res], [component 0.res]: the steps, then the side. *)
    val to_string : t -> string
  end

  (** The function whose instances decide where it is made: a toplevel, or a
      function bound by a [let] in it (generalized, so with instances of its
      own), by each [let] down to it. *)
  module Owner : sig
    module Let : sig
      type t =
        { id : Id.t (** As the [let]'s [Expr.Made.owns]. *)
        ; name : string
        ; loc : Loc.t
        }
      [@@deriving sexp_of]
    end

    type t =
      { toplevel : Toplevel_ident.t
      ; lets : Let.t list (** Outermost first. *)
      }
    [@@deriving sexp_of]

    (** By the toplevel and the ids of the lets. *)
    val equal : t -> t -> bool

    (** As [f.g]. *)
    val to_string : t -> string
  end

  (** An allocation made more locally in the instances of an owner (its own, or
      one around it) where a side of that owner's type is [local]. *)
  module Follows : sig
    type t =
      { owner : Owner.t
      ; side : Side.t
      (** In [owner]'s type: of the site's owner, or one around it. *)
      ; if_local : Placement.t
      }
    [@@deriving sexp_of]
  end

  type t =
    { id : Id.t (** As the [Expr.Made] of the expression that makes it. *)
    ; owner : Owner.t
    ; loc : Loc.t
    ; kind : Kind.t
    ; placement : Placement.t
    (** Where it is made in every instance of its owner: as locally as its least
        instance, with every mode of its owners' types as low as it may be,
        allows, or on the heap where anything it is bounded by may yet be
        constrained by code outside its component. *)
    ; follows : Follows.t option
    (** Where it is made instead in the instances where that side is [local]
        (with every other side, for all it relies on, at its least). A site that
        needs several sides [local] to be made more locally is made at
        [placement]. *)
    }
  [@@deriving sexp_of]
end

(** [ty] is the type of the node, instantiated where it is a variable. *)
module Expr : sig
  module Mut_target : sig
    type 'e t =
      | Local of Ident.t
      | Toplevel of Toplevel_ident.t
      | Package_slot of
          { pkg : 'e
          ; index : int
          ; slot_kinds : Type.Package_slot.t list
          ; content_ty : Type.ty
          }
    [@@deriving sexp_of]
  end

  module Exn_source : sig
    type 'e t =
      | Static of Canonical_name.t
      | Local of Var_ref.t
      | Package_slot of
          { pkg : 'e
          ; index : int
          ; slot_kinds : Type.Package_slot.t list
          }
    [@@deriving sexp_of]
  end

  module Pack_slot : sig
    type 'e t =
      | Val of 'e
      | Mut of 'e Mut_target.t
      | Exn of 'e Exn_source.t
    [@@deriving sexp_of]
  end

  module Subs : sig
    type 'e t =
      | Explicit of (string * 'e) list
      (** Each entry, by name, is the code it is bound to, at the splice's
          level. A substitution without an expression is a [Var]. *)
      | Implicit of Provider.t String.Map.t
      (** The static resolutions of names at the splice: [Local binder] for
          binders that may provide the code's entries of their name, and
          [Outside_quote] for entries that stayed free of the enclosing quote,
          and [Sealed] for the locals at the splice that its seal keeps free. *)
    [@@deriving sexp_of]
  end

  (** A splice within a quote whose code's context was not all known where it
      was checked, settled once the definition it is in is inferred: to the
      [Splice] within [Let]s binding the values it embeds. Written once. *)
  module Settled_splice : sig
    type 'e t [@@deriving sexp_of]

    (** Of the splice of [code], not settled yet. *)
    val create : code:'e -> 'e t

    val of_settled : 'e -> 'e t

    (** Raises if [t] is settled. *)
    val settle : 'e t -> 'e -> unit

    (** What [t] is settled to, else the code it splices. *)
    val get : 'e t -> [ `Settled of 'e | `Unsettled of 'e ]

    (** Raises if [t] is not settled: after checking, every one is. *)
    val settled_exn : 'e t -> 'e
  end

  (** A value of an implicit argument of the functions around a coroutine
      literal that its frame may hold ([Desc.Coroutine]'s [instances]): the
      local [ident], bound by the literal to [value] where that is [Some] (made
      where the literal is), else a local of its context. *)
  module Instance_slot : sig
    type 'e t =
      { member : Held_members.Member.t
      ; ident : Ident.t
      ; value : 'e option
      }
    [@@deriving sexp_of]

    (** Those of [slots] the frame may hold: every one until [held] is decided
        ([Held_instances.may_hold]). What walks a literal's children sees these,
        so over-approximates what it refers to until then. *)
    val may_hold : 'e t list -> Held_instances.t -> 'e t list

    (** Those of [slots] the frame holds: raises if [held] is not decided, as
        every literal an engine runs is. *)
    val held_exn : 'e t list -> Held_instances.t -> 'e t list

    (** The idents of [held_exn]. *)
    val held_idents_exn : 'e t list -> Held_instances.t -> Ident.t list

    (** The idents of those of [slots] the literal binds. *)
    val bound : 'e t list -> Ident.t list
  end

  module Desc : sig
    type 'e t =
      | Lit of Syntax.Lit.t
      | Var of Var_ref.t * Syntax.Decl_name.View.t list
      | App of 'e * 'e
      | Let of
          { ident : Ident.t
          ; args : Ident.t list
          ; annots : (Ident.t * Syntax.Annot.t) list
          (** The annotated [args], their annotations as written but for type
              names, which are canonical ([Resolved]). Likewise [result_annot]
              and [Fun]'s and [Annotated]'s. *)
          ; result_annot : Syntax.Type_expr.t option
          ; mode : Syntax.Mode_expr.t option
          (** As written: of the result of a function, else of the value. *)
          ; generalized : bool
          ; yielding : bool
          (** A local function whose body yields (or calls one that does),
              within a coroutine: not a closure but control flow of the
              coroutine. Every use is a saturated direct call from the same
              coroutine, and those within its recursive group are tail calls. *)
          ; body : 'e (** [ident] is bound in [body]. *)
          ; in_ : 'e
          }
      | Seq of 'e * 'e (** [a; b]: [a]'s value, of any type, is dropped. *)
      | Let_mut of
          { ident : Ident.t
          ; annot : Syntax.Type_expr.t option
          ; mode : Syntax.Mode_expr.t option (** Of the values it holds. *)
          ; body : 'e (** [ident] is not bound in [body]. *)
          ; in_ : 'e
          }
      | Assign of Var_ref.t * Syntax.Decl_name.View.t list * 'e
      (** Of a [let mut] bound in the same quote, or a mutable toplevel. *)
      | Fun of
          { args : Ident.t Nonempty_list.t
          ; annots : (Ident.t * Syntax.Annot.t) list
          ; body : 'e
          }
      | Annotated of 'e * Syntax.Annot.t
      | Marked of Marker.t * 'e
      (** [(x : t @ m)], of a [Var], its type resolved as [Let]'s. *)
      | Splice of
          { code : 'e (** At the level outside the splice. *)
          ; subs : 'e Subs.t
          } (** Within a quote. *)
      | Settled_splice of 'e Settled_splice.t
      (** Transparent, as [Marked], once settled. *)
      | Toplevel_splice of
          { code : 'e (** At the level below, evaluated while checking. *)
          ; expansion : 'e
          (** The code [code] evaluated to, instantiated and inferred here,
              within lets binding its explicit substitutions. *)
          } (** A splice outside any quote. *)
      | Quote of
          { body : 'e
          ; viewpoint : Module_path.t
          }
      | In_viewpoint of
          { viewpoint : Module_path.t
          ; sealed_ty : Type.ty option
          ; expr : 'e
          }
      | Tuple of 'e list
      | Array of 'e list
      | Index of 'e * 'e
      | Index_set of 'e * 'e * 'e
      | Deref of 'e
      | Addr of 'e
      (** [&e], [e] a place: a local variable, pointee, array element, or field
          of one. *)
      | Offset_base
      (** Within an [Offset] only: the record its path starts from. *)
      | Offset of 'e
      (** [(.a.`b)]: [Field]s and [Poly_field]s of an [Offset_base]. *)
      | At_offset of 'e * 'e
      (** A [ptr] or [box] moved by an offset, to a part of what it points to:
          [Ptr.at p o], and how [p.*.] is a place. *)
      | Construct of Constructor_ref.t * 'e list
      | Record of
          { record : Record_type.t
          ; fields : (Field_ref.t * 'e) list
          }
      | Field of 'e * Field_ref.t
      | Record_update of
          { record : Record_type.t
          ; expr : 'e
          ; fields : (Field_ref.t * 'e) list
          }
      (** [{e with f = v; ...}], of [e]'s type but for the parameters only the
          updated fields' types contain. *)
      | Store of 'e * 'e
      (** [e <- v], [e] a place: a [Deref], or a field of one. *)
      | Match of
          { scrutinee : 'e
          ; cases : (Pattern.t * 'e) list
          ; exception_cases : (Pattern.t * 'e) list
          (** The cases [exception p], as [p]: they match what the scrutinee
              raises. *)
          }
      | Poly_record of (string * 'e) list
      | Poly_field of 'e * string
      | Poly_extend of (string * 'e) list * 'e
      | Poly_restrict of 'e * string
      | Poly_update of 'e * (string * 'e) list
      | Poly_variant of string * 'e option
      | Pack of
          { slots : 'e Pack_slot.t list
          ; slot_kinds : Type.Package_slot.t list
          }
      | Package_get of
          { pkg : 'e
          ; index : int
          ; slot_kinds : Type.Package_slot.t list
          }
      | Package_get_mut of
          { pkg : 'e
          ; index : int
          ; slot_kinds : Type.Package_slot.t list
          ; content_ty : Type.ty
          }
      | Package_set_mut of
          { pkg : 'e
          ; index : int
          ; slot_kinds : Type.Package_slot.t list
          ; content_ty : Type.ty
          ; value : 'e
          }
      | Package_addr of
          { pkg : 'e
          ; index : int
          ; slot_kinds : Type.Package_slot.t list
          ; content_ty : Type.ty
          }
      | Package_addr_mut of
          { pkg : 'e
          ; index : int
          ; slot_kinds : Type.Package_slot.t list
          ; content_ty : Type.ty
          }
      | Fresh_exn of { name : Canonical_name.t }
      (** Allocates a fresh runtime exception tag (of type [Type.exn_tag]) for a
          generative local [exception] declaration. *)
      | Dynamic_exn_construct of
          { source : 'e Exn_source.t
          ; modalities : Member_modality.t list
          ; args : 'e list
          }
      | Coroutine of
          { id : Coroutine_id.t
          ; arg : Pattern.t
          (** Bound by the first resume's argument; irrefutable. *)
          ; arg_annot : Syntax.Annot.t
          ; ret_annot : Syntax.Type_expr.t option
          ; unboxed_closure : bool
          (** [fun p =>> e]: [body] is the value each resume yields. *)
          ; body : 'e
          ; reached : Ident.t list
          (** The locals of its context it refers to only through the
              polymorphic locals it captures (as their bodies do, at any depth):
              its frame holds them, as their instances in it are made apart from
              where it is. *)
          ; instances : 'e Instance_slot.t list
          (** The values of the implicit arguments of the functions around it
              (members without type variables of their own) its frame may hold:
              those [held] decides it does, first, by reference, alike in every
              check of the functions (generic or specialised), so that its
              frame's layout does not depend on the arguments. Its children are
              the [value]s of those it may hold, then [body], in which those
              values' idents are bound. *)
          ; held : Held_instances.t
          }
      (** [fun p => e], of type [TCoroutine], its frame [TFrame (Literal id)]:
          an unboxed value holding what [body] captures. *)
      | Yield of 'e
      (** Of the innermost enclosing [Coroutine] (through yielding [Let]s): its
          value is the next resume's argument. *)
      | Coroutine_frame of
          { op : Frame_op.t
          ; frame : 'e (** Copied, or freed in place. *)
          ; captures : 'e option list
          ; live : 'e option list list
          (** The [Copy.copy] or [Free.free] of each value the frame holds, as
              [Coroutine_frame_info.Layout]: [None] where it is trivial. *)
          }
      (** The [Copy] or [Free] of a coroutine frame: of [frame]'s captures, and
          of what is live at its suspension if it is suspended. *)
      | Yield_from of
          { child : 'e (** A [TCoroutine] place, or a [ptr] to one. *)
          ; child_is_ptr : bool
          ; arg : 'e (** The child's first argument. *)
          ; resume : 'e
          (** [C.resume] of the child's [Coroutine] instance [C]: of type
              [ptr[C.t] @ local -> C.arg -> step[C.yield, C.ret]]. *)
          ; local_instance : bool
          (** Whether [C] is a local module (of a user coroutine, not a
              [TCoroutine]): [resume] is then made once, before the first
              resume, and held by reference, shared by the frame's copies. *)
          ; yield_ty : Type.ty (** [C.yield]. *)
          }
      (** Runs [child] to completion, yielding what it yields and resuming it
          with what the enclosing coroutine is resumed with: its value is the
          child's return value. *)
      | Expect of string Located.t
      (** Checks the output so far against the string, see [Expect_test_runner]. *)
      | External of
          { symbol : string
          ; kind : External_kind.t
          }
      (** The body of [external f : t = "symbol"]: the external [symbol] (C or
          JS), called once given [External_kind.arity kind] arguments (or
          evaluated directly when [arity = 0]). *)
      | Type of Syntax.Type_expr.t
      (** [type t], its types named by canonical names ([Resolved]). *)
      | Error of 'e list
      (** In place of what did not parse or check, with the parts of it that
          did. *)
    [@@deriving sexp_of]
  end

  (** The allocation sites an expression in run time code makes, by
      [Allocation.Id]. *)
  module Made : sig
    type t =
      { made : Allocation.Id.t option
      (** What evaluating it allocates: a closure, code, a [Box.make] or
          [Ptr.make] block, a cell, or a partial application of a prim (where it
          is applied, or what applying it makes where it is named as a value). *)
      ; partials : Allocation.Id.t list
      (** Of a function, the partial applications given 1, 2, ... of its
          arguments. *)
      ; owns : Allocation.Id.t option
      (** Of a [let], naming it in the [Allocation.Owner]s it is in. *)
      ; static_buf : Allocation.Id.t option [@sexp.option]
      (** Of a call of [Unsafe.Raw_ptr.static_buf]: names it, unique in the
          program as an allocation site is, so that each instance of the code
          around it, by its types, has one buffer for it. *)
      ; at : Mode.Var.t option [@sexp.option]
      (** Within a coroutine's body, the mode it was checked at: what a value
          live across a suspension is constrained by. *)
      }
    [@@deriving sexp_of]

    val none : t
  end

  type t =
    { desc : t Desc.t
    ; ty : Type.ty
    ; loc : Loc.t (** Of the syntax it was inferred from. *)
    ; made : Made.t
    }
  [@@deriving sexp_of]

  (** How a child's scope differs from its parent's. *)
  module Child : sig
    type t =
      { depth : int
      (** Quotes in, relative to its parent: [1] in a quote, [-1] in a splice's
          code. *)
      ; binds : Ident.t list (** The locals its parent binds in it. *)
      }
    [@@deriving sexp_of]
  end

  (** The one enumeration of an expression's children, which every walker over
      expressions shares. The children are what the expression evaluates, in the
      order it does: not a [Toplevel_splice]'s [code], which ran while checking,
      so is no part of what it means. A [Settled_splice]'s is what it is settled
      to: mapping one not settled yet raises, as what it maps would be lost once
      it settles. *)
  module Traverse (M : Local_monad.S) : sig
    (** [t] with [f] applied to each of its children, in order. *)
    val map_children : t -> f:(Child.t -> t -> t M.t) @ local -> t M.t
  end

  val map_children : t -> f:(Child.t -> t -> t) @ local -> t

  (** Maps [f] over every [Type.ty] stored in the expression tree, its patterns,
      package slot kinds, and bound [Ident.t] infos owned by [owner]. *)
  val map_types : t -> owner:Ident.Owner.t -> f:(Type.ty -> Type.ty) -> t

  (** Of a [Settled_splice] not settled yet, the child is its code. *)
  val iter_children : t -> f:(Child.t -> t -> unit) @ local -> unit

  val fold_children : t -> init:'a -> f:('a -> Child.t -> t -> 'a) @ local -> 'a

  (** Strips transparent expression wrappers ([Annotated], [Marked],
      [In_viewpoint], a settled [Settled_splice]). *)
  val unwrap : t -> t

  (** The children of [t], in order. *)
  val sub_exprs : t -> t list

  (** Of a [Coroutine] binding values of instances ([Instance_slot]'s [value]):
      the [Let]s binding those its frame holds around the literal binding none,
      which is what an engine runs; [None] of any other expression. Raises if
      what the frame holds is not decided. *)
  val bind_held_instances : t -> t option

  (** Whether [t] has an [Error] node or pattern: what failed to check. *)
  val has_error : t -> bool

  module Ref : sig
    type t =
      | Binder of Binder.t
      | Free of string
  end

  (** What [t] itself, not its children, refers to: the variable it reads or
      assigns, or the providers of its [Implicit] substitution. *)
  val iter_own_refs : t -> f:(Ref.t -> unit) @ local -> unit

  (** The local binders [t] binds or refers to. *)
  val locals : t -> Ident.Hash_set.t

  (** Whether [t] refers to a binder satisfying [f], by a [Bound] or
      [Persistent] variable, an [Assign] or an [Implicit] substitution. *)
  val refers_to : t -> f:(Binder.t -> bool) @ local -> bool

  (** Whether [body] of a value [let] of [ident] refers to [ident], as the
      closures it makes may: [ident] is then bound before [body] is evaluated,
      to the value it evaluates to. *)
  val refers_to_itself : ident:Ident.t -> t -> bool
end

module Toplevel : sig
  module Kind : sig
    type t =
      | Value
      | Mut (** [let mut]. *)
      | Function of Ident.t Nonempty_list.t (** Of these arguments. *)
    [@@deriving sexp_of]
  end

  type t =
    { ident : Toplevel_ident.t
    ; kind : Kind.t
    ; scheme : Type.ty
    ; body : Expr.t
    ; partials : Allocation.Id.t list (** As [Expr.Made.partials]. *)
    ; export : (string * C_signature.t) option
    ; viewpoint : Module_path.t
    ; name_loc : Loc.t (** Of the declared binder name. *)
    }
  [@@deriving sexp_of]
end

(** A strongly connected component of toplevels, in the order they were reached.
    Components may be larger than needed, as references to functions from within
    quotes count. *)
module Scc : sig
  type t = { members : Toplevel.t list } [@@deriving sexp_of]
end

module Expect_test : sig
  type t =
    { name : string Located.t
    ; body : Expr.t
    ; loc : Loc.t
    ; generated : bool (** By a declaration splice, so located at the splice. *)
    }
  [@@deriving sexp_of]
end

(** [let%bench "name" = body], or [let%bench "name" x in [a; b] = body]. *)
module Bench : sig
  type t =
    { name : string Located.t
    ; param : (Ident.t * Expr.t list) option
    (** The parameter bound in [body], and its arguments, at level 0. *)
    ; body : Expr.t (** At level 0, of any type. *)
    ; loc : Loc.t
    ; generated : bool (** By a declaration splice, so located at the splice. *)
    }
  [@@deriving sexp_of]
end

module Program : sig
  module Item : sig
    type t =
      | Toplevel of Toplevel_ident.t
      | Module of string * t list
    [@@deriving sexp_of]

    (** In order. *)
    val toplevels : t -> Toplevel_ident.t list
  end

  type t =
    { sccs : Scc.t list (** Each component after the ones it refers to. *)
    ; implicit_templates : Toplevel.t list
    (** Checked implicit-parameterised and row-implicit toplevel templates
        (specialised at call sites rather than emitted in [sccs]). *)
    ; items : Item.t list
    (** The toplevel bindings and modules of the program, in program order, with
        what a splice or include generated in its place: the order toplevels are
        evaluated in, but for [Driver] ordering files by dependency. *)
    ; expect_tests : Expect_test.t list (** In program order. *)
    ; benches : Bench.t list (** In program order. *)
    ; declaration_splices : Expr.t list
    (** The expression of each declaration splice that ran, at level -1. *)
    ; allocations : Allocation.t list (** In program order. *)
    }
  [@@deriving sexp_of]

  (** Whether any of its expressions [Expr.has_error]. *)
  val has_error : t -> bool
end
