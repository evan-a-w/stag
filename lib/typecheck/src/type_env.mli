open! Import

(** User type declarations, the constructors and fields they define, and the
    elaboration of surface types. Names are canonical. A declaration is checked
    on first use of its constructors, fields or checked declaration. Elaboration
    of nominal references does not check their declarations; layout checking
    inspects by-value dependencies without publishing their checked
    declarations. *)
type t

(** The builtin types, as declarations of the root module. *)
val builtins : Syntax.Type_decl.t list

(** The canonical names of [builtins]. *)
val builtin_names : Canonical_name.Set.t

(** With [record_references], [references] are recorded. [evaluate_splice]
    evaluates a type splice [.~e] at [loc], in the scope it is written in, to
    the type it gives (located at [loc]). Types and exceptions are always
    declarations, so evaluate theirs. [on_type_decl] is called whenever a
    declared type is checked, with its canonical [name] and [decl]. Layout ids
    start at [first_layout_id] (default 0). *)
val create
  :  ?record_references:bool
  -> ?first_layout_id:int
  -> Fresh.t
  -> report:(Typecheck_error.t -> Error_sink.Reported.t)
  -> evaluate_splice:
       (Module_scope.t
        -> Syntax.Expr.t
        -> loc:Loc.t
        -> (Syntax.Type_expr.t, Typecheck_error.t) Result.t)
  -> on_type_decl:(name:Canonical_name.t -> decl:Signature.Type_decl.t -> unit)
  -> t

(** Declares [decl], a member of [module_], whose parameters are distinct. Types
    may refer to each other in any order, once declared. With [lazily], its
    parameters' ids are taken when first needed rather than now. Errors checking
    it are passed through [wrap_error]. *)
val declare
  :  ?lazily:bool
  -> ?wrap_error:(Typecheck_error.t -> Typecheck_error.t)
  -> t
  -> Module_scope.t
  -> Syntax.Type_decl.t
  -> unit

(** An application of an implicit module [owner] with type parameters, whose
    body is checked for it: the instance of each of its parameters, by the
    parameter's own type ([TCon] of its canonical name) or mode variable. *)
module Implicit_instance : sig
  type t =
    { owner : Module_path.t
    ; tys : Type.ty Canonical_name.Map.t
    ; modes : Mode.Var.t Int.Map.t (** By [Mode.Var.id]. *)
    }
end

(** Local module resolution hooks active while elaborating types inside a
    lexical scope with [let module] bindings. *)
module Local_lookup : sig
  (** Outcome of a local lookup. [Shadowed] indicates that a local module
      binding (or failed local module) shadows the leading module segment of the
      path, so the caller must NOT fall through to enclosing scopes. *)
  module Result : sig
    type 'a t =
      | Found of 'a
      | Shadowed
      | Not_found
  end

  (** A handle to a resolved lexical local module (from [let module M = ...]),
      allowing submodule descent and type lookup while preserving submodule
      aliases, [include] re-exports, and wrapped static modules. *)
  module Module : sig
    type t =
      { path : Module_path.t
      ; real_scope : Module_scope.t option
      ; find_submodule : string -> t option
      ; find_type : string -> Canonical_name.t option
      }
  end

  type t =
    { find_type : Syntax.Decl_path.t -> Canonical_name.t Result.t
    ; find_module_type : Syntax.Decl_path.t -> Compiled_sig.t Result.t
    ; find_module : Syntax.Decl_path.t -> Module.t Result.t
    ; implicit_instance : Implicit_instance.t option
    }

  val empty : t
end

(** Declares a signature-local syntax type under a [Self]-mentioning canonical
    [name] for checking in [Type_env] without publishing it to the program's
    constructors, fields, references, or [on_type_decl]. *)
val declare_sig
  :  ?report:(Typecheck_error.t -> Error_sink.Reported.t)
  -> ?wrap_error:(Typecheck_error.t -> Typecheck_error.t)
  -> ?failed:Error_sink.Reported.t
  -> ?local_lookup:Local_lookup.t
  -> t
  -> Module_scope.t
  -> Canonical_name.t
  -> Syntax.Type_decl.t
  -> unit

(** Declares an already-compiled [Signature.Type_decl.t] under a
    [Self]-mentioning canonical [name]. *)
val declare_compiled
  :  t
  -> Module_scope.t
  -> Canonical_name.t
  -> Signature.Type_decl.t
  -> unit

(** Declares an already-elaborated [Signature.Type_decl.t] at a canonical path
    of [module_], populating its constructors, fields, declared members, and
    reflection info without re-elaborating surface syntax. *)
val declare_compiled_type
  :  ?reflected:Reflected_decl.t
  -> t
  -> Module_scope.t
  -> loc:Loc.t
  -> Signature.Type_decl.t
  -> unit

(** Declares an already-elaborated [Signature.Constructor.t] as an exception of
    [module_]. *)
val declare_compiled_exception
  :  t
  -> Module_scope.t
  -> loc:Loc.t
  -> Signature.Constructor.t
  -> unit

(** Declares an already-elaborated [Signature.Type_decl.t] for a local module
    (rooted at [Module_path.Root.Local]), registering its constructors, fields,
    and notifying [on_type_decl] (with [runtime_decl] if given, e.g. for sealed
    concrete local modules whose runtime layout is concrete). *)
val declare_local_type
  :  ?unsized_abstract:bool
  -> ?runtime_decl:Signature.Type_decl.t
  -> t
  -> Module_scope.t
  -> Canonical_name.t
  -> Signature.Type_decl.t
  -> unit

(** Whether [name] is an unsized abstract type (from an unpacked first-class
    module package, sealed over one, or declared [type t : unsized] in a
    signature / interface stub / functor parameter as seen from the current
    viewpoint). *)
val is_unsized_abstract : t -> Canonical_name.t -> bool

(** Records that an [Abstract_unsized] type exists in the program (e.g. in a
    compiled signature seal), so sizedness checks do not assume all top-level
    types are sized. *)
val note_unsized_type : t -> unit

(** Whether any unsized abstract type or [type t : unsized] seal has been
    declared in [t]. *)
val has_unsized_types : t -> bool

(** Returns [name]'s already-checked declaration if available, without forcing
    unchecked or splice declarations. *)
val checked_decl : t -> Canonical_name.t -> Signature.Type_decl.t option

(** Returns [name]'s declaration if already checked or compiled, or checks it on
    demand when safe (not currently being checked, not failed, and does not
    reach any splice). Returns [None] if unknown, in a cycle, splice-reaching,
    or failed. *)
val check_decl_if_safe : t -> Canonical_name.t -> Signature.Type_decl.t option

(** For an already-checked top-level type constructor [name], returns the cached
    set of 0-based parameter indices that must be sized (i.e. appear outside
    [box]/[ptr]/[Stag.Type.t]/[raw_ptr]/[offset]). Returns [None] if [name] has
    not been checked yet (without forcing it). *)
val sized_params : t -> Canonical_name.t -> Int.Set.t option

(** Declares and checks a surface [Syntax.Type_decl.t] for a local module
    (rooted at [Module_path.Root.Local]), registering its constructors, fields,
    and notifying [on_type_decl]. *)
val declare_local_syntax_type
  :  ?report:(Typecheck_error.t -> Error_sink.Reported.t)
  -> ?local_lookup:Local_lookup.t
  -> t
  -> Module_scope.t
  -> Canonical_name.t
  -> Syntax.Type_decl.t
  -> (Signature.Type_decl.t, Typecheck_error.t) Result.t

(** Declares an already-elaborated [Signature.Constructor.t] as a local static
    exception under a canonical name. *)
val declare_local_exception
  :  t
  -> Module_scope.t
  -> Canonical_name.t
  -> Signature.Constructor.t
  -> unit

(** Whether a type of canonical name [name] is declared in [t]. *)
val has_type : t -> Canonical_name.t -> bool

(** The cached [Reflected_decl.t] of a checked type declaration, if any. *)
val reflected : t -> Canonical_name.t -> Reflected_decl.t option

(** Sets how [t] looks up a seal's compiled signature when viewing sealed types
    and exceptions. *)
val set_seal_lookup
  :  t
  -> (viewpoint:Module_scope.t -> Module_scope.Seal.t -> Compiled_sig.t option)
  -> unit

(** Enclosing type variable scope (either an annotation's variables or a type
    declaration's parameters) threaded into [(module S with type t = 'a)]. *)
module Enclosing_vars : sig
  type t
end

(** Wraps an optional outer [Enclosing_vars.t] with additional rigid type
    parameters [params] (shadowing any same-named outer variables). *)
val enclosing_with_params
  :  t
  -> outer:Enclosing_vars.t option
  -> params:Type.arg String.Map.t
  -> Enclosing_vars.t

(** Sets how [t] attaches the default sizedness watcher to newly created type
    and row variables in annotations, and checks sizedness of exception payload
    types. *)
val set_attach_sized
  :  t
  -> ty:((Type.ty, Nothing.t) Type.Var.t -> unit)
  -> row:((Type.row, Type.bound) Type.Var.t -> unit)
  -> require_sized:(Type.ty -> (unit, Type.unification_error) Result.t)
  -> unit

(** Sets how [t] elaborates a package type [(module S)] into a
    [Type.package_sig]. *)
val set_package_elaborate
  :  t
  -> (module_:Module_scope.t
      -> viewpoint:Module_scope.t
      -> enclosing:Enclosing_vars.t option
      -> local_lookup:Local_lookup.t
      -> Syntax.Module_type.t
      -> loc:Loc.t
      -> (Type.package_sig, Typecheck_error.t) Result.t)
  -> unit

(** Registers the callback used by [Type_env] to elaborate [{M : S}] in
    [Implicit_arrow] type expressions and implicit function parameters into a
    [Type.Implicit_sig.t], its [Compiled_sig.t], and a [Local_lookup.Module.t]
    binding [M] in the codomain. *)
val set_implicit_sig_elaborate
  :  t
  -> (module_:Module_scope.t
      -> viewpoint:Module_scope.t
      -> enclosing:Enclosing_vars.t option
      -> local_lookup:Local_lookup.t
      -> param_name:string
      -> Syntax.Module_type.t
      -> loc:Loc.t
      -> ( Type.Implicit_sig.t * Compiled_sig.t * Local_lookup.Module.t
           , Typecheck_error.t )
           Result.t)
  -> unit

module Implicit_param : sig
  type t =
    | Ty of string * Canonical_name.t * Type.ty
    | Mode of string * Mode.Var.t
end

(** Records rigid type/mode parameters [['a, 'm : mode, ...]] in scope inside
    the [implicit module] at [path] while its signature and body are checked. *)
val set_implicit_type_params
  :  t
  -> Module_path.t
  -> Implicit_param.t list
  -> unit

val find_implicit_type_params
  :  t
  -> Module_path.t
  -> Implicit_param.t list option

(** All rigid type/mode parameters of enclosing [implicit module]s in scope at
    [module_], innermost first. *)
val enclosing_implicit_type_params
  :  t
  -> Module_scope.t
  -> Implicit_param.t list

(** Instantiates enclosing [Implicit_param.Mode] placeholders with per-SCC mode
    variables while checking a toplevel body, without mutating the shared
    module-level generic placeholder. *)
val with_active_implicit_modes
  :  t
  -> (Mode.Var.t * Mode.Var.t) list
  -> f:(unit -> 'a)
  -> 'a

(** Suspends active implicit mode substitution while elaborating persistent type
    declarations or module signatures. *)
val without_active_implicit_modes : t -> f:(unit -> 'a) -> 'a

(** Elaborates a type expression using [params] (bound locally, shadowing
    [enclosing]) and [enclosing] for outer type/row/mode variables (e.g.
    [with type t['x] = 'x * 'a] inside a package type). *)
val elaborate_with_enclosing
  :  ?local_lookup:Local_lookup.t
  -> t
  -> Module_scope.t
  -> viewpoint:Module_scope.t
  -> enclosing:Enclosing_vars.t
  -> params:Type.arg String.Map.t
  -> Syntax.Type_expr.t
  -> (Type.ty, Typecheck_error.t) Result.t

(** Declares the exception [name], a constructor of [exn], a member of
    [module_]. Its constructor's [index] is [0]: exceptions are told apart by
    canonical name. A [malformed] one, whose syntax error is the parser's, is
    [Already_reported] when checked. *)
val declare_exception
  :  ?wrap_error:(Typecheck_error.t -> Typecheck_error.t)
  -> t
  -> Module_scope.t
  -> Syntax.Name.t
  -> Syntax.Type_expr.t list
  -> malformed:bool
  -> unit

(** The checked declaration of the type of canonical name [name]. Its error, the
    first time, is given to [create]'s [report], and [Already_reported]
    returned. *)
val check
  :  t
  -> Canonical_name.t
  -> (Signature.Type_decl.t, Typecheck_error.t) Result.t

(** The parameters of the declaring type are [Generic] in [args] and [result],
    to be instantiated together on each use. *)
module Constructor : sig
  type t =
    { name : Canonical_name.t
    ; type_name : Canonical_name.t
    ; index : int
    ; args : Type.ty list
    ; result : Type.ty
    ; modalities : Member_modality.t list
    }
  [@@deriving sexp_of]
end

(** Like [Constructor], with the record type's parameters [Generic] in [record]
    and [ty]. *)
module Field : sig
  type t =
    { record_type : Typed.Record_type.t
    ; record : Type.ty
    ; index : int
    ; ty : Type.ty
    ; modality : Member_modality.t
    }
  [@@deriving sexp_of]

  val name : t -> Canonical_name.t
end

(** As seen from the module (see [view_constructor]); an exception's arguments
    are those of the outermost signature the path sees it through. *)
val find_constructor
  :  t
  -> Module_scope.t
  -> Syntax.Decl_path.t Located.t
  -> (Constructor.t, Typecheck_error.t) Result.t

(** As [find_constructor], with the views it is named through (see
    [Module_scope.find_seen_named]). *)
val find_named_constructor
  :  t
  -> Module_scope.t
  -> Syntax.Decl_path.t Located.t
  -> (Constructor.t * Syntax.Decl_name.View.t list, Typecheck_error.t) Result.t

val find_field
  :  t
  -> Module_scope.t
  -> Syntax.Decl_path.t Located.t
  -> (Field.t, Typecheck_error.t) Result.t

(** The exception of canonical name [name], checking it. *)
val has_exception : t -> Canonical_name.t -> bool

val check_exception
  :  t
  -> Canonical_name.t
  -> (Constructor.t, Typecheck_error.t) Result.t

(** By canonical name, erring at [loc]. *)
val constructor
  :  t
  -> Canonical_name.t
  -> loc:Loc.t
  -> (Constructor.t, Typecheck_error.t) Result.t

val field
  :  t
  -> Canonical_name.t
  -> loc:Loc.t
  -> (Field.t, Typecheck_error.t) Result.t

(** A member as seen from a module through [views] (none by default): unbound if
    a seal hides it, its types keeping the abstract types of the seals crossed
    opaque. *)
val view_constructor
  :  ?views:Syntax.Decl_name.View.t list
  -> t
  -> Module_scope.t
  -> Constructor.t
  -> loc:Loc.t
  -> (Constructor.t, Typecheck_error.t) Result.t

val view_field
  :  ?views:Syntax.Decl_name.View.t list
  -> t
  -> Module_scope.t
  -> Field.t
  -> loc:Loc.t
  -> (Field.t, Typecheck_error.t) Result.t

(** The fields of the type of canonical name [name], in order, if it is a
    nominal record, checking its declaration. *)
val record_fields
  :  t
  -> Canonical_name.t
  -> (Field.t list option, Typecheck_error.t) Result.t

(** The record type of canonical name [name], which must be a nominal record. *)
val record_type
  :  t
  -> Canonical_name.t
  -> (Typed.Record_type.t, Typecheck_error.t) Result.t

(** Likewise, its constructors if it is a variant. *)
val variant_constructors
  :  t
  -> Canonical_name.t
  -> (Constructor.t list option, Typecheck_error.t) Result.t

(** The declaration of [name] as seen from [viewpoint], respecting module seals:
    [None] if [name] is abstract/opaque from [viewpoint] or not declared. *)
val viewed_type_decl
  :  t
  -> viewpoint:Module_scope.t
  -> Canonical_name.t
  -> Signature.Type_decl.t option

(** The type and row variables of the annotations of one toplevel definition:
    each name stands for the same variable throughout. *)
type env := t

module Annotation_vars : sig
  type t

  (** Variables are created at [rank] on first use. With [signature], for a
      signature's [val], arrows' [curry] is the default, as in declarations: not
      a variable each use would instantiate. *)
  val create
    :  ?signature:bool
    -> ?implicit_instance:Implicit_instance.t
    -> env
    -> module_:Module_scope.t
    -> rank:Type.Rank.t
    -> t

  (** The mode a mode variable stands for, an error if the name is also a type
      or row variable. *)
  val mode
    :  t
    -> Syntax.Mode_expr.Var_name.t
    -> loc:Loc.t
    -> (Mode.Var.t, Typecheck_error.t) Result.t

  module Param_var : sig
    type t =
      | Ty of Type.ty
      | Row of Type.row
      | Mode of Mode.Var.t
  end

  (** The variable a declaration's parameter names, created if new. *)
  val param
    :  t
    -> Syntax.Type_decl.Param.t
    -> loc:Loc.t
    -> (Param_var.t, Typecheck_error.t) Result.t

  (** Makes [name] stand for the variable, of its kind. *)
  val bind : t -> string -> Param_var.t -> unit

  (** Pre-registers any [: unsized] constraints in [expr] so type/row variables
      introduced in earlier annotations of the same header (e.g. function
      parameters before a constrained return annotation) do not receive the
      default sizedness watcher. *)
  val pre_register_unsized : t -> Syntax.Type_expr.t -> unit

  (** The coroutine frames written [_] or not at all, in the order elaborated. *)
  val frame_wildcards : t -> Frame_wildcard.t list

  (** Verifies that no variable explicitly marked [: unsized] has since acquired
      a sizedness watcher (e.g. from being used in a by-value parameter or
      return position of the same function header). *)
  val verify_unsized : t -> (unit, Typecheck_error.t) Result.t
end

(** The type, and the syntax with each type it names by its canonical name
    ([Resolved]), so that it names the same types wherever it is. With
    [splices], each type splice [.~e] is the type [e] evaluates to (once per
    splice), which may not itself contain a splice; without, it is an error, as
    in quotes and compile-time code. *)
val elaborate
  :  ?local_lookup:Local_lookup.t
  -> ?allow_implicit:bool
  -> t
  -> Module_scope.t
  -> Annotation_vars.t
  -> Syntax.Type_expr.t
  -> splices:bool
  -> (Type.ty * Syntax.Type_expr.t, Typecheck_error.t) Result.t

(** Elaborates a function implicit parameter [{param_name : mty}] sharing
    [Annotation_vars.t] with subsequent implicit parameters, value parameters,
    and return annotations. *)
val elaborate_implicit_param
  :  ?local_lookup:Local_lookup.t
  -> t
  -> Module_scope.t
  -> Annotation_vars.t
  -> param_name:string
  -> Syntax.Module_type.t
  -> loc:Loc.t
  -> ( Type.Implicit_sig.t * Compiled_sig.t * Local_lookup.Module.t
       , Typecheck_error.t )
       Result.t

(** Evaluates (or retrieves the cached result of) the type splice [.~expr] at
    [loc] in [module_]. *)
val evaluate_splice
  :  t
  -> Module_scope.t
  -> Syntax.Expr.t
  -> loc:Loc.t
  -> (Syntax.Type_expr.t, Typecheck_error.t) Result.t

(** As a declaration's type, [expr] having no type variables and its arrows
    fixed modes, unwritten ones the default. *)
val elaborate_declared
  :  t
  -> Module_scope.t
  -> Syntax.Type_expr.t
  -> (Type.ty, Typecheck_error.t) Result.t

(** Gives the type [name], declared as [type t = .~e], the definition [e]
    evaluated to at [loc]. Errs (reported to [create]'s [report], the type then
    failed) if it contains a type splice, or is an alias while the type was used
    while computing it. Errors checking it are then passed through [wrap_error],
    then as before. *)
val set_definition
  :  t
  -> Canonical_name.t
  -> Syntax.Type_decl.Kind.t
  -> wrap_error:(Typecheck_error.t -> Typecheck_error.t)
  -> loc:Loc.t
  -> unit

(** The declaration of the type [decl] as [viewpoint] sees it through its views,
    checking it, its types [Resolved] where it is declared. [None] if a seal it
    is seen through declares it abstract or hides it, as for the builtin types. *)
val reflect
  :  t
  -> Syntax.Decl_name.t
  -> viewpoint:Module_scope.t
  -> (Reflected_decl.t option, Typecheck_error.t) Result.t

(** Of the field of canonical name [name], in a record of type [record]. *)
val field_modality : t -> Canonical_name.t -> record:Type.ty -> Modality.t

(** A member's modality, in a value of type [of_]. *)
val modality : Member_modality.t -> of_:Type.ty -> Modality.t

(** Records that the name at [loc] is the constructor or field [name], declared
    in [t] (else nothing is recorded). Declared types, types named in type
    expressions and constructors and fields found by path are recorded by [t]
    itself. *)
val record_member_reference
  :  t
  -> module_:Module_scope.t
  -> Canonical_name.t
  -> loc:Loc.t
  -> unit

(** Records a reference to type [name] at [loc] to be resolved against
    [declared_types] when [references] is read (for signature items compiled
    before their implementation declarations exist). *)
val record_pending_type_reference
  :  t
  -> module_:Module_scope.t
  -> Canonical_name.t
  -> loc:Loc.t
  -> unit

(** Records that the name at [loc] is the module type [name], declared at
    [declaration]. *)
val record_module_type_reference
  :  t
  -> module_:Module_scope.t
  -> declaration:Loc.t
  -> Canonical_name.t
  -> loc:Loc.t
  -> unit

(** By location of the name, if [create]d to record them. *)
val references : t -> (Loc.t * Name_reference.t) list option

(** Runs [f] with [viewpoint] as the active module viewpoint for type
    visibility, layout, cell-reachability, variance, and alias expansion. *)
val with_viewpoint : t -> Module_scope.t -> (unit -> 'a) -> 'a

(** Registers [viewpoint] so deferred constraints carrying its path can resolve
    it later, and returns its [Module_path.t]. *)
val viewpoint_path : t -> Module_scope.t -> Module_path.t

(** Whether values of [ty] hold no pointers by value (immediates, and tuples,
    records and variants of such types), don't whatever its unknown variables
    become, or that depends on whether theirs have pointers. An entry of unknown
    presence with pointers depends on whether it is present, and a type a splice
    is still computing on its definition. Types abstract or hidden from
    [viewpoint] (default: the active viewpoint, or outside every seal) are
    treated as having pointers, except hidden types satisfied by [generated]. *)
val layout_of
  :  ?viewpoint:Module_scope.t
  -> ?generated:(Canonical_name.t -> bool)
  -> t
  -> Type.ty
  -> Var_layout.Layout_of.t

(** Whether no [ptr] or [array] can be reached from a value of [ty], other than
    through a closure or code: such a value crosses the access axis. False of
    unknown variables and types abstract or hidden from [viewpoint]. *)
val reaches_no_cell
  :  ?viewpoint:Module_scope.t
  -> ?generated:(Canonical_name.t -> bool)
  -> t
  -> Type.ty
  -> bool

(** Mode crossing of [ty]: plain data crosses locality, provenance, access, and
    stage up to [portable]; values reaching no cell cross access. *)
val mode_crossing : ?viewpoint:Module_scope.t -> t -> Type.ty -> Mode.Crossing.t

(** Whether every value of [ty] crosses the access axis: it is pointer-free or
    [reaches_no_cell]. *)
val crosses_access
  :  ?viewpoint:Module_scope.t
  -> ?generated:(Canonical_name.t -> bool)
  -> t
  -> Type.ty
  -> bool

(** Whether every value of [ty] crosses the access axis AND reaches no closures
    ([TArrow]), code values ([TCode]), or implicit functions ([TImplicit]), so
    [Copy] can be synthesised trivially as an identity function. *)
val crosses_copy_trivial
  :  ?viewpoint:Module_scope.t
  -> ?generated:(Canonical_name.t -> bool)
  -> t
  -> Type.ty
  -> bool

(** The variances of the parameters of [name] (as seen from [viewpoint], if
    given). *)
val variances
  :  ?viewpoint:Module_scope.t
  -> t
  -> Canonical_name.t
  -> Variance.t list option

(** The layouts of the variables of its types. *)
val layouts : t -> Var_layout.t

(** Checks the declared type of canonical [name] (and transitively the
    declarations reachable from its definition) if it is not currently being
    checked and does not require evaluating a splice, so [on_type_decl] has been
    called for all of them. *)
val ensure_decl : t -> Canonical_name.t -> unit

(** The type [name] applied to [args], as [viewpoint] sees it: an alias expanded
    unless a seal it is outside of makes it abstract. *)
val con
  :  t
  -> viewpoint:Module_scope.t
  -> Canonical_name.t
  -> Type.arg list
  -> Type.ty

(** As [ensure_decl] for every declared type reachable from [ty]. *)
val ensure_types : t -> Type.ty -> unit

(** As [ensure_types] for every type in [expr], its sub-expressions and match
    patterns. *)
val ensure_expr_types : t -> Typed.Expr.t -> unit

(** What a specialisation made at [viewpoint] for implicit arguments [args] (the
    paths of their modules) sees of their types: the types they mention, as
    [viewpoint] sees them. *)
val argument_view
  :  t
  -> viewpoint:Module_scope.t
  -> inside:Module_scope.t
  -> Module_path.t list
  -> Module_scope.Argument_view.t

(** Opens abstract type aliases and view types visible from [viewpoint] within
    [ty], preserving all unification and mode variables. *)
val open_type_for_viewpoint
  :  Fresh.t
  -> t
  -> viewpoint:Module_scope.t
  -> Type.ty
  -> Type.ty

(** Expands all transparent type aliases (including across unsealed modules and
    inside [Generic] bounds) visible from [viewpoint] within [ty], preserving
    abbreviations. *)
val expand_aliases_for_viewpoint
  :  Fresh.t
  -> t
  -> viewpoint:Module_scope.t
  -> Type.ty
  -> Type.ty

(** As [elaborate] without splices, resolved at [module_] but seen from
    [viewpoint]: abstract types of sealed modules it is outside of are opaque. *)
val elaborate_viewed
  :  ?local_lookup:Local_lookup.t
  -> ?allow_implicit:bool
  -> t
  -> Module_scope.t
  -> Annotation_vars.t
  -> Syntax.Type_expr.t
  -> viewpoint:Module_scope.t
  -> (Type.ty * Syntax.Type_expr.t, Typecheck_error.t) Result.t

(** As [elaborate_declared] without splices, seen from [viewpoint] as
    [elaborate_viewed]: a signature's exception arguments, or a declaration's
    member types, its parameters being [params]. *)
val elaborate_viewed_declared
  :  ?local_lookup:Local_lookup.t
  -> ?params:Type.arg String.Map.t
  -> t
  -> Module_scope.t
  -> Syntax.Type_expr.t
  -> viewpoint:Module_scope.t
  -> (Type.ty, Typecheck_error.t) Result.t

(** The parameters of the declaration of canonical [name], [Generic], shared
    with the kind of every view of it. *)
val params : t -> Canonical_name.t -> Type.arg list option

(** [import module_] adds what declares the module [module_] and its members, if
    of a unit of the prelude not added yet (see [Prelude_units]), telling
    whether it added anything: names not found are looked up again after it. By
    default, nothing. *)
val set_import : t -> (Module_path.t -> bool) -> unit

(** Runs [f] with [declare] declaring what is declared in the module [module_]
    but not yet: a name of it not found calls [declare], then is looked up
    again. Nested for the same module (as an [include] of a signature is), the
    outer [declare] runs first. *)
val declaring_on_demand
  :  t
  -> Module_path.t
  -> declare:(unit -> unit)
  -> f:(unit -> 'a)
  -> 'a

(** Of the declarations, constructors and fields of some names. *)
module Slice : sig
  type t
end

(** Of the names [own] holds. *)
val slice : t -> own:(Canonical_name.t -> bool) -> Slice.t

(** Declares what [slice] has, as checked in the [t] it is of. *)
val add_slice : t -> Slice.t -> unit

(** Called with each name found by a lookup of a declaration, constructor, field
    or exception. *)
val set_found : t -> (Canonical_name.t -> unit) -> unit

val fresh : t -> Fresh.t

(** [declare_later t name declare]: the first lookup of [name] that misses runs
    [declare] first, which declares it. *)
val declare_later : t -> Canonical_name.t -> (unit -> unit) -> unit

module Attribute : sig
  (** [within name f] runs [f], checking the declaration of type [name]. *)
  type t = { within : 'a. Canonical_name.t -> (unit -> 'a) -> 'a }
end

(** Runs the checking of each type declaration under it. *)
val set_attribute : t -> Attribute.t -> unit

(** The type declaring [name], a type, constructor or field, or [name]. *)
val owner_decl : t -> Canonical_name.t -> Canonical_name.t

(** Fills what checking [slice]'s declarations leaves to compute on demand, so
    that nothing using them later changes them. *)
val freeze : t -> Slice.t -> unit

(** [f], forgetting afterwards what it caches of type variables, which may refer
    to what it makes: for a check whose types are not checked again, as
    [Stag.Code.run]'s. *)
val forgetting_new_variables : t -> f:(unit -> 'a) -> 'a
