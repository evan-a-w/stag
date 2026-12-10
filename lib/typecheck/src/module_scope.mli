open! Import

(** The scope names are resolved in at a position in a module of a program, or
    at its end (as seen from outside it).

    A module's members are those of its declarations, and those its declaration
    splices generate, once forced. An include's declarations are visible only
    after it: from a position, the members visible are those declared other than
    by includes, and those of the includes before it. Those not found there are
    looked for in the enclosing module, at the position of the module's
    declaration. *)
type t [@@deriving sexp_of]

(** A declaration splice: [module M = .~e], or [include .~e]. *)
module Splice : sig
  type scope := t
  type t

  (** [e], which generates the declarations, or for the definition of a type
      [type t = .~e], the definition, a [Stag.Type_decl.Kind.t]. *)
  val expr : t -> Syntax.Expr.t

  (** The [Module_splice], [Include] or [Type] it is. *)
  val toplevel : t -> Syntax.Toplevel.t

  (** That of [toplevel], up to the end of [expr] if it has an expansion; for a
      type's definition, of [.~e]. *)
  val loc : t -> Loc.t

  (** Of a type's definition: it generates that type, defined. *)
  val defines_type : t -> bool

  (** Where the splice is written, where [expr] is checked: for an include, just
      before it. *)
  val module_ : t -> scope

  (** What it generated, once it has. *)
  val generated : t -> Syntax.Toplevel.t list option
end

(** Why a splice generated no declarations. [Uses_unfinished]: its expression
    uses a toplevel whose checking was underway when it was forced, so it is
    left to be forced again. *)
module Force_error : sig
  type t =
    | Failed of Typecheck_error.t
    (** Reported by [force] unless [Already_reported]. *)
    | Uses_unfinished
end

(** What a check made in modules of a root it doesn't own (the prelude's, which
    several checks share): instances, and the views of instances that seals'
    functors give, by the module they are in. *)
module Made : sig
  type t

  val create : unit -> t

  (** Those of [t] whose paths [own] holds. *)
  val owned : t -> own:(Module_path.t -> bool) -> t

  (** Adds [made]'s to [t], made by a check whose declarations [t]'s check adds:
      none is in [t] already. *)
  val adopt : t -> t -> unit
end

(** The end of a root module, of canonical names under [path] (none by default),
    whose only members are the types [types]. Names not found in it are looked
    up in [enclosing].

    [declare] is called on each declaration added to it or its modules, with the
    scope at its position and the splice that generated it, if any, before its
    names become visible. [force] generates a splice's declarations, once, the
    first time they are needed: when a path goes through a spliced module, when
    a name is not found among a module's members known so far, from a position
    after includes that may define it, and by [iter_declarations]. Needing a
    splice's declarations while forcing it is an error.

    Errors not returned are passed to [report]: a splice's error, once, after
    which it generates nothing, and those of declarations whose names are not
    unique, which are dropped. Names not found where a failed splice may have
    generated them are [Typecheck_error.Already_reported], with the witness of
    its error.

    An instance that code of the root makes of a functor outside it (of the
    prelude) is the root's own: only the root sees it, through the functor's
    paths, and its declarations are [declare]d. Before making one, [import] is
    told the functor's path, to add what may already have made it. Unless
    [shared] (by default), by the roots within it, they are seen from it too, as
    checked with them. They are kept in [made] if given. *)
module Compiled_hooks : sig
  type scope := t

  type t =
    { compile_seal : scope -> Compiled_sig.t option
    ; declare_item : scope -> Compiled_sig.Item.t -> unit
    ; instantiate_functor_result :
        viewpoint:scope
        -> Compiled_sig.Param.t list
        -> Compiled_sig.t
        -> args:Module_path.t list
        -> target:Module_path.t
        -> Compiled_sig.t
    ; strengthen_param :
        viewpoint:scope
        -> target:scope
        -> Compiled_sig.Param.t list
        -> param_index:int
        -> args:Module_path.t list
        -> param_path:Module_path.t
        -> Compiled_sig.t
    }
end

val create_root
  :  ?enclosing:t
  -> ?path:Module_path.t
  -> ?warnings:Warning.Settings.t
  -> types:string list
  -> declare:(t -> Syntax.Toplevel.t -> generated_by:Splice.t option -> unit)
  -> force:(Splice.t -> (Syntax.Toplevel.t list, Force_error.t) Result.t)
  -> report:(Typecheck_error.t -> Error_sink.Reported.t)
  -> ?report_always:(Typecheck_error.t -> Error_sink.Reported.t)
  -> ?import:(Module_path.t -> unit)
  -> ?shared:bool
  -> ?made:Made.t
  -> ?compiled:Compiled_hooks.t
  -> unit
  -> t

(** Adds the members of [toplevels], declared in the root module [t], once,
    creating their modules. Those whose names are not unique (a member per
    module, a parameter per type) are reported instead. *)
val add : t -> Syntax.Toplevel.t list -> unit

(** The declarations of [t]'s module, in order, an include's in its place, once
    generated. *)
val declarations : t -> Syntax.Toplevel.t list

(** Calls [f] on each declaration of [t]'s module and its modules, depth first
    in order, with the scope at its position and the splice that generated it,
    if any. Splices are forced when reached, and what they generate is visited
    in their place: a spliced module's declarations as those of a module, an
    include's as if written instead of it. *)
val iter_declarations
  :  t
  -> f:(t -> Syntax.Toplevel.t -> generated_by:Splice.t option -> unit)
  -> unit

(** As [iter_declarations], the functor instances made since, if any. *)
val iter_new_instances
  :  t
  -> f:(t -> Syntax.Toplevel.t -> generated_by:Splice.t option -> unit)
  -> bool

(** Whether [t] is a functor instance first asked this, so its items are
    evaluated where it is asked, from [from]: one the root of [from] made, not
    the prelude's, whose items are evaluated as the prelude's are. *)
val first_emitted : t -> from:t -> bool

(** Whether [t] is an instance made in an unbounded recursion of applications,
    whose body is not checked: its types are usable, its values not. *)
val is_cut : t -> bool

(** Whether the canonical name [name] is in an instance [is_cut]. *)
val in_cut_instance : t -> Canonical_name.t -> bool

(** Whether [t], aliases followed, is in an instance [is_cut]. *)
val in_cut : t -> bool

(** Where [t]'s module is declared. *)
val loc : t -> Loc.t

(** Whether [t] is in an instance applied to a module [in_cut]: the application
    reports it, not the uses of its values in the instance. *)
val has_cut_argument : t -> bool

(** Whether code of [t] may run: it is in no functor, nor in an instance of code
    in one. *)
val runs : t -> bool

(** The warnings' settings at [t]: those of the root's [create_root], changed by
    the [warning] attributes of the declarations enclosing [t] and the floating
    ones before it, in order. *)
val warnings : t -> Warning.Settings.t

(** The canonical name of member [name] of [t]'s module. *)
val canonical_name : t -> string -> Canonical_name.t

(** The canonical path of [t]'s module. *)
val path : t -> Module_path.t

(** How many expansions of named module types [t]'s program keeps. *)
val expansion_count : t -> int

(** Whether the canonical [name] is of a member of [t]'s module, or of a module
    in it. *)
val encloses : t -> Canonical_name.t -> bool

(** The end of the member module [name] of [t]'s module, which must exist, or
    one [viewer]'s program made in it. *)
val enter : ?viewer:t -> t -> string -> t

(** As [enter], of the module of segment [segment]: a [struct] argument's or a
    signature's functor's hidden module. *)
val enter_segment : ?viewer:t -> t -> Module_path.segment -> t

(** The end of the module at [path], found structurally from [t]'s roots. *)
val at_path : t -> Module_path.t -> t option

module Namespace : sig
  type t =
    | Value
    | Type
    | Constructor
    | Field
    | Module_type
end

(** The canonical name the written path [path] refers to from [t], or from the
    program's root module for a root path, forcing the splices it needs, the
    need located at [loc]. Errs with [unbound path] if the last name of [path]
    is not a member, [Unbound_module] if a module on the way is not, noting an
    include after [t] that generates its first name. Needing what a running
    splice generates is an error: not found, noting the include that may define
    it, or, found past (or as a prim outside) a running include that may shadow
    it, [Declaration_splice_cycle]. *)
val find
  :  t
  -> Namespace.t
  -> Syntax.Decl_path.t
  -> loc:Loc.t
  -> unbound:(Syntax.Decl_path.t -> Typecheck_error.Kind.t)
  -> (Canonical_name.t, Typecheck_error.t) Result.t

module Peek : sig
  type t =
    | Found of Canonical_name.t
    | Needs_splice
    | Not_found
end

(** Like [find], without forcing any unforced splices or reporting errors.
    Returns [Needs_splice] if resolving [path] would need an unforced include or
    spliced module. *)
val peek : t -> Namespace.t -> Syntax.Decl_path.t -> Peek.t

(** [error] with the types and modules in scope at [t] that shadow the
    prelude's, unless it has them: those of the modules enclosing [t] in the
    program not generated by includes, so that whether checking reached an
    include does not change messages. *)
val within : t -> Typecheck_error.t -> Typecheck_error.t

(** Computes the definition of the type [name] of [t]'s module, declared as
    [type name = .~e], unless done: [force] generates the type, defined, which
    is declared as generated by the splice, and its constructors or fields are
    members of the module. They are also computed when a constructor or field is
    not found in the module. Errs at [loc] if it is being computed. *)
val force_definition
  :  t
  -> string
  -> loc:Loc.t
  -> (unit, Typecheck_error.t) Result.t

(** Whether the definition of [name] is being computed. *)
val defining : t -> string -> bool

(** The declaration splices of [t]'s module and its modules, those generated
    included. *)
val splices : t -> Splice.t list

(** A shortest path naming what [path] names (a [Decl_path.Resolved] its
    canonical name) where it is used in [toplevels], which [splice] generated,
    within their modules [modules] (outermost first) where the values [locals]
    are bound, as if [toplevels] were written in place of [splice] and their
    declarations added there: a suffix of its full path naming it there, else
    its root path if that does, if any. *)
val path_from_splice
  :  Splice.t
  -> Syntax.Toplevel.t list
  -> Namespace.t
  -> modules:string list
  -> locals:String.Set.t
  -> Syntax.Decl_path.t
  -> Syntax.Decl_path.t option

(** [t], but where the plain name [name] does not find [t]'s module's member of
    it in [namespace], only one outside the module: the scope of the definition
    of a [let nonrec] or [type nonrec]. Paths through the module still do. *)
val without : t -> Namespace.t -> string -> t

(** The scope the member module type [name] of [t]'s module is written at: later
    module types and modules, and itself, are not visible from it. *)
val module_type_scope : t -> string -> t

module Elaborated_signature : sig
  type t =
    { mty : Syntax.Module_type.t
    ; module_types : Canonical_name.t list
    (** The canonical names of the named module types expanded, in order. *)
    ; complete : bool (** No item was left out. *)
    }

  (** [mty]'s items, if a signature. *)
  val items : t -> Syntax.Module_type.Item.t list
end

(** The module type [mty] written at [t], elaborated as [Sig] items or a functor
    type of them, describing the module of canonical path [self] (a functor's
    parameters, its modules): includes spliced, constraints applied, nested
    signatures elaborated, and type paths [Resolved] but for single names of the
    types declared alongside, which name the described module's. With
    [is_module], [self]'s own module name is also in scope for type paths naming
    its declared types and earlier submodules. Paths that don't resolve are
    [report]ed and their items left out. *)
val elaborate_signature
  :  ?is_module:bool
  -> t
  -> Syntax.Module_type.t
  -> self:Module_path.t
  -> report:(Typecheck_error.t -> unit)
  -> Elaborated_signature.t

(** Whether every type path of [decl] is [Resolved] to a module that exists as
    seen from [t]: in an elaborated signature, whether it names none of the
    described module's own types or bound functor parameters. *)
val all_paths_resolved : t -> Syntax.Type_decl.t -> bool

(** Whether elaborating the signature of a sealed module [t] is in, or [t]'s
    own, left out items of what describes the module (or module type) [self] or
    what it contains. *)
val dropped_within : t -> Module_path.t -> bool

(** The elaborated signature of a sealed module, by its scope at its end. *)
val sealed_items : t -> Syntax.Module_type.Item.t list option

module Seal : sig
  type nonrec t =
    { module_ : t
    (** The module of a seal's signature describing the member's module, at its
        end. *)
    ; sealed : t (** The sealed module owning this seal, at its end. *)
    ; items : Syntax.Module_type.Item.t list (** Of [module_]. *)
    ; self : Module_path.t
    (** The path [items] name [module_] by: its path in the signature. *)
    ; name : string (** The member's. *)
    }
end

(** How a sealed module's signature is compiled into a [Compiled_sig.t]. *)
module Seal_info : sig
  type scope := t

  type t =
    | Sealed of
        { mty : Syntax.Module_type.t
        ; scope : scope
        }
    | Functor_param of
        { mty : Syntax.Module_type.t
        ; scope : scope
        ; earlier_params : (string * scope) list
        }
    | Functor_result of
        { mty : Syntax.Module_type.t
        ; scope : scope
        ; params : (string * scope) list
        }
    | Instance_param of
        { mty : Syntax.Module_type.t
        ; scope : scope
        ; earlier_params : (string * scope) list
        ; target : scope option
        }
    | Instance_result of
        { mty : Syntax.Module_type.t
        ; scope : scope
        ; functor_ : scope
        ; params : (string * scope) list
        }
    | Compiled of Compiled_sig.t
    | View_instance of
        { view : scope
        ; args : Module_path.t list
        ; items : Syntax.Module_type.Item.t list
        ; scope : scope
        }
end

(** Returns how to compile the seal of [t]'s module, if it is sealed. *)
val seal_info : t -> Seal_info.t option

(** If [t] is a functor module declared by a [Compiled_sig.Functor], returns its
    compiled functor signature. *)
val compiled_functor_sig : t -> Compiled_sig.t option

(** Ensures a functor parameter module [t] has been populated into scope and the
    current check's environments. *)
val ensure_param_populated : t -> unit

(** Whether [t]'s module directly declares a member [name] in [namespace]. *)
val has_member : t -> Namespace.t -> string -> bool

(** Whether [t]'s module directly declares a submodule [name]. *)
val has_submodule : t -> string -> bool

(** The modules of signatures describing the module of the member of canonical
    [name], for each seal crossed to reach it from [t] (enclosing it but not
    [t]), outermost first. *)
val crossed_seals : t -> Canonical_name.t -> Seal.t list

(** As [crossed_seals], for the member [name] of [module_]. *)
val member_seals : t -> t -> string -> Seal.t list

(** The sealed module whose signature hides the member of canonical [name] from
    [t], if one does, and whether it declares the member but its declaration
    failed to elaborate. *)
val hiding_seal
  :  t
  -> Canonical_name.t
  -> Namespace.t
  -> (Module_path.t * bool) option

(** As [find], with the seals [path] sees the member through, outermost first
    (as [Value.Toplevel]'s). *)
val find_seen
  :  t
  -> Namespace.t
  -> Syntax.Decl_path.t
  -> loc:Loc.t
  -> unbound:(Syntax.Decl_path.t -> Typecheck_error.Kind.t)
  -> (Canonical_name.t * Seal.t list, Typecheck_error.t) Result.t

(** As [find_seen], with the views [path] crosses, outermost first: those of the
    sealed aliases and aliases a signature describes it crosses as views from
    [t] (not those [t] is inside the seal of, where they are their targets). *)
val find_seen_named
  :  t
  -> Namespace.t
  -> Syntax.Decl_path.t
  -> loc:Loc.t
  -> unbound:(Syntax.Decl_path.t -> Typecheck_error.Kind.t)
  -> ( Canonical_name.t * Seal.t list * Syntax.Decl_name.View.t list
       , Typecheck_error.t )
       Result.t

(** As [find_seen] of a path naming [decl] (a [Resolved] path's) through its
    views from [t], found structurally: each view by its canonical path,
    followed down to the declaration through the views within it, gated by the
    seals between [t] and them. A declaration without views that a seal hides is
    seen through the view exposing it, if one does, or the views if several do
    through the same seals, else an [Ambiguous_view] error: code checked inside
    a module a signature hides names its members canonically. *)
val resolved_seen
  :  t
  -> Syntax.Decl_name.t
  -> Namespace.t
  -> loc:Loc.t
  -> unbound:(Syntax.Decl_path.t -> Typecheck_error.Kind.t)
  -> (Canonical_name.t * Seal.t list, Typecheck_error.t) Result.t

val sig_val : Seal.t -> Sig_val.t option
val sig_type : Seal.t -> Syntax.Type_decl.t option

module Type_visibility : sig
  type t =
    | Transparent
    | Abstract
    | Hidden
  [@@deriving sexp_of, compare, equal]
end

(** Visibility of the type [name] as seen from [t]: [Abstract] if a crossed seal
    declares it only abstract, [Hidden] if a crossed seal omits it entirely, or
    [Transparent] if no crossed seal abstracts or hides it. *)
val type_visibility : t -> Canonical_name.t -> Type_visibility.t

(** If [name] refers to a type through a view that is seen as its target from
    [t] or whose target encloses [t], returns the corresponding canonical name
    in the target module. *)
val unview_for_viewpoint : t -> Canonical_name.t -> Canonical_name.t option

(** Whether [t] is inside a sealed module that also encloses [name]'s module (so
    a type abstract from outside that seal may be transparent from [t]). *)
val seen_through_own_seal : t -> Canonical_name.t -> bool

(** The declaration a signature crossed to reach the type of canonical [name]
    from [t] gives it, if manifest (the outermost), and the scope it is written
    in. *)
val sig_manifest : t -> Canonical_name.t -> (t * Syntax.Type_decl.t) option

(** The end of the module that the member module [name] of [t]'s module is an
    alias of, aliases followed, if it is an alias. If it fails to resolve, the
    error, which only its declaration's check reports: elsewhere, a path through
    it fails as [Alias_unresolvable]. *)
val resolve_alias : t -> string -> (t option, Typecheck_error.t) Result.t

(** As [resolve_alias], but only when [name] is exposed from [viewpoint] as a
    transparent (unsealed, non-view) alias, following only transparent aliases. *)
val transparent_alias
  :  viewpoint:t
  -> t
  -> string
  -> (t option, Typecheck_error.t) Result.t

(** The module [path] names as seen from [t], following only transparent
    (unsealed, non-view) aliases (and stripping strengthened instance-parameter
    views). *)
val transparent_path : t -> Module_path.t -> Module_path.t option

(** The end of the module that the member module [name] of [t]'s module is an
    alias of, aliases and views followed to a module that is not an alias. *)
val underlying : t -> string -> (t, Typecheck_error.t) Result.t

(** Whether the member module [name] of [t]'s module is a view of its target
    with its own types: a sealed alias, or an alias a signature describes. *)
val is_view : t -> string -> bool

(** Whether it is a view as an alias a signature describes, not a sealed alias. *)
val is_described_view : t -> string -> bool

(** The exceptions the signature of the member module [name] of [t]'s module
    declares, if it is a view. *)
val view_exceptions : t -> string -> Syntax.Name.t list

(** The end of the root module of [t]: the program's or the prelude's. *)
val root : t -> t

(** [t], then the modules enclosing it, each at its end, to the root. *)
val scopes_out : t -> t list

(** Whether a signature describing the member module [name] of [t]'s module, an
    unsealed alias, is matched, from [viewpoint], against its target: inside the
    seal its view gets its declarations from. *)
val checked_as_target : t -> string -> viewpoint:t -> bool

module Value : sig
  type t =
    | Toplevel of
        { name : Canonical_name.t
        ; seals : Seal.t list
        (** As [crossed_seals], with the seals of the aliases its path crosses. *)
        ; views : Syntax.Decl_name.View.t list (** As [find_seen_named]'s. *)
        }
    | Prim of Prim.t
    | Intrinsic of Intrinsic.t (** Found only from within the prelude. *)
    | Unbound (** A name, not a path or a root path. *)
end

(** As [find] for a value, then a prim, found only where the program has nothing
    of its name: no value, or no module for a path. *)
val find_value
  :  t
  -> Syntax.Decl_path.t
  -> loc:Loc.t
  -> (Value.t, Typecheck_error.t) Result.t

(** The error for the name [path] that [find_value] finds [Unbound]. *)
val unbound_value : t -> Syntax.Decl_path.t -> loc:Loc.t -> Typecheck_error.t

(** Whether an include after [t] in its module or one enclosing it generates the
    value [name] (or may, but fails): forces those includes. *)
val generated_after_value : t -> string -> bool

(** An elaborated module type describing the module [self] (under [t]'s module),
    with its resolved paths written as found from where they are in it, for
    printing: relative to the innermost enclosing signature, functor type (whose
    parameters it declares) or module that names them unshadowed by the
    signatures within it. *)
val printable
  :  t
  -> self:Module_path.t
  -> Syntax.Module_type.t
  -> Syntax.Module_type.t

(** How a module is seen from a position. *)
module View : sig
  type nonrec t =
    | Hidden (** A seal hides it, or it is not found. *)
    | Members of t (** All its members, at its end. *)
    | Signature of Seal.t
    (** Through the outermost seal crossed: the items of its signature for the
        module. *)
end

(** The module of canonical path [path] as seen from [t], unsealed aliases
    followed. *)
val view : t -> Module_path.t -> View.t

(** The root path naming the module or member of full canonical path [path] from
    [t], if one does. *)
val root_path : t -> Module_path.t -> Syntax.Decl_path.t option

(** [path] followed by the member [name]. *)
val member_path : Syntax.Decl_path.t -> string -> Syntax.Decl_path.t

(** Where the module alias [name] of [t]'s module is written, and its target's
    path from there, if it is an alias. *)
val alias_source : t -> string -> (t * Syntax.Decl_path.t) option

(** The abstract [decl] of canonical [name] as an alias of the type itself, as
    [type t = M.t] for [M]'s [type t]. *)
val strengthened
  :  Syntax.Type_decl.t
  -> name:Canonical_name.t
  -> Syntax.Type_decl.t

(** The path of the module of canonical [name], aliases followed. *)
val followed_path : t -> Module_path.t -> Module_path.t option

(** The names of the parameters of the functor [name] of [t], if it is one. *)
val functor_params : ?viewer:t -> t -> Module_path.segment -> string list option

(** Whether [path] names a functor (or a view of one) from [t]. *)
val names_functor : t -> Syntax.Decl_path.t -> bool

(** Reports the errors of the signatures of the functor [name] declared at [t],
    returning the canonical names of the named module types referenced. *)
val check_functor_signature
  :  t
  -> string
  -> params:(Syntax.Name.t * Syntax.Module_type.t) list
  -> result:Syntax.Module_type.t option
  -> report:(Typecheck_error.t -> unit)
  -> Canonical_name.t list

(** Passes each argument of the functor applications made since last called to
    [f], with the items of its parameter's signature, as they describe it: the
    earlier parameters' paths are the earlier arguments'. Applied through a seal
    declaring the functor, the parameters are the outermost such seal's. With
    [cut_only], the application is made by an instance's code, so not checked
    but for arguments in instances cut short. *)
val check_applications
  :  t
  -> f:
       (viewpoint:t
        -> applied:Module_path.t
        -> path:Syntax.Decl_path.t
        -> loc:Loc.t
        -> cut_only:bool
        -> param:string
        -> functor_:string
        -> t
        -> items:Syntax.Module_type.Item.t list
        -> unit)
  -> bool

(** How a functor application's parameter signatures are obtained for checking
    against compiled signatures. *)
module Application_functor : sig
  type scope := t

  type t =
    | Functor of scope (** The functor module itself. *)
    | View of scope (** A functor view (through a seal). *)
    | Sealed of Seal.t * string
    (** Seen through an outermost seal declaring the functor [name]. *)
end

(** Like [check_applications], providing the functor/seal source and arguments
    so each parameter can be checked directly against its [Compiled_sig.t]. *)
val check_applications_compiled
  :  t
  -> f:
       (viewpoint:t
        -> applied:Module_path.t
        -> loc:Loc.t
        -> cut_only:bool
        -> functor_name:string
        -> source:Application_functor.t
        -> args:(t * Syntax.Decl_path.t) list
        -> unit)
  -> bool

(** Checks the manifest types of [with module M = P] constraints elaborated in
    [t]'s program (and enclosing non-shared roots) since the last call. Returns
    whether any were checked. *)
val check_with_modules
  :  t
  -> f:
       (viewpoint:t
        -> target:
             [ `Module of t
             | `Items of Module_path.t * Syntax.Module_type.Item.t list
             ]
        -> decl:Syntax.Type_decl.t
        -> loc:Loc.t
        -> unit)
  -> bool

(** The module of the outermost seal [t] sees [module_] through, describing it,
    if any. *)
val outer_view : t -> t -> Seal.t option

(** The module holding the hidden functor that the signature's functor item
    [mty] (elaborated with [self] its module's path) declares as the member
    [name] of [t]'s module (of its target's module, if a view), made once, its
    name, and the items of its result; [None] if [mty] isn't a functor of
    signatures. *)
val declared_functor
  :  viewer:t
  -> t
  -> string
  -> Syntax.Module_type.t
  -> self:Module_path.t
  -> (t * Module_path.segment * Syntax.Module_type.Item.t list) option

(** How the functor a signature's functor item declares is matched against the
    implementation's. *)
module Functor_match : sig
  type nonrec t =
    { stub : Module_path.t
    (** The hidden functor's canonical path, which errors leave out. *)
    ; params : (string * string * t * Syntax.Module_type.Item.t list) list
    (** For each parameter of the signature, its name, the implementation's
        parameter's, the signature's as a module, and the items of the
        implementation's parameter's signature describing that module. *)
    ; result : t * Syntax.Module_type.Item.t list
    (** The implementation applied to those modules, and the items of the
        signature's result describing it. *)
    }
end

(** The functor [name] of [t]'s module matched against the signature's
    elaborated functor type [mty], [self] the path of [t]'s module in the
    signature, if it is a functor of as many parameters. The signature's
    parameters are made a hidden functor of [t]'s module, whose result is stubs
    of the signature's. *)
val functor_match
  :  viewer:t
  -> t
  -> string
  -> Syntax.Module_type.t
  -> self:Module_path.t
  -> Functor_match.t option

module Compiled_functor_match : sig
  type scope := t

  type t =
    { stub_params : (string * scope) list
    ; impl_source : Application_functor.t
    ; impl_param_names : string list
    ; instance : scope
    }
end

(** Creates stub parameter modules for a signature's [Compiled_sig.Functor] item
    and instantiates the implementation functor on them, for matching against
    [Compiled_sig.t]. *)
val functor_match_compiled
  :  viewer:t
  -> t
  -> string
  -> params:Compiled_sig.Param.t list
  -> Compiled_functor_match.t option

(** Whether [t] is in a functor's instance, whose errors are its body's,
    reported once checked with its parameters abstract, or its arguments'. *)
val in_instance : t -> bool

(** Of the canonical name of a member of a functor's instance (the innermost one
    it is in): the name of the functor's member it is an instance of, and the
    renaming of the functor's types (its parameters', its body's) to the
    instance's. *)
val instance_origin
  :  t
  -> Canonical_name.t
  -> (Canonical_name.t * (Canonical_name.t -> Canonical_name.t option)) option

(** Whether [name] is a parameter of the functor [t]. *)
val is_param : t -> string -> bool

(** Whether [t] is in a functor's body (not an instance's), or an instance of a
    module in one: no path names it. *)
val in_functor_body : t -> bool

module Layer : sig
  type t
end

(** A layer of [t]'s root, which is shared by several checks (a prelude unit's):
    what the checker makes in the root's modules through scopes in this layer
    (instances, the functors of signatures' functor items) is the layer's own,
    as a program's is, declared by [declare], and kept in [made]. [import] adds
    what declares a functor, before an instance of it is made. The applications
    made in the root before that are of the layer if [owns] their viewpoint's
    path: the layer's too, checked as its own are. *)
val create_layer
  :  ?compiled:Compiled_hooks.t
  -> t
  -> declare:(t -> Syntax.Toplevel.t -> generated_by:Splice.t option -> unit)
  -> owns:(Module_path.t -> bool)
  -> made:Made.t
  -> import:(Module_path.t -> unit)
  -> Layer.t

(** [t] checked within [layer]: operations on it and scopes derived from it use
    [layer] instead of [t]'s shared root. *)
val in_layer : t -> Layer.t -> t

(** The canonical name of the parameter of a functor that [t] is (or is in), in
    the functor's body: [F.O]. *)
val param_of : t -> Module_path.t option

(** If [t] is a strengthened view (an instance's parameter or a submodule of
    one), the path of the argument module it views; otherwise [path t]. *)
val instance_arg_path : t -> Module_path.t

(** Whether [t] is an instance's parameter (a view of its argument, e.g.
    [F(A).O]). *)
val is_instance_param : t -> bool

(** If [path] names an instance's parameter as seen from [t], its path. *)
val instance_param_at : t -> Module_path.t -> Module_path.t option

(** If [path] names an instance's parameter as seen from [t], the path of its
    enclosing instance ([F(A)] for [F(A).O]); [None] for a functor parameter
    ([F.O]) or any other module. *)
val instance_of_param : t -> Module_path.t -> Module_path.t option

(** Forces the corresponding splice in the enclosing functor body of [splice],
    if any and still pending. *)
val force_body_splice : Splice.t -> unit

val map_type_paths
  :  Syntax.Type_expr.t
  -> f:(Syntax.Decl_path.t Located.t -> Syntax.Decl_path.t Located.t)
  -> Syntax.Type_expr.t

(** As [find] for a type, with the name reflection sees it by: through the
    parameter of a functor's instance (its alias of the argument), the
    parameter's ([F(A).O.t]), which [through_param] resolves; else the canonical
    name. *)
val find_type
  :  t
  -> Syntax.Decl_path.t
  -> loc:Loc.t
  -> unbound:(Syntax.Decl_path.t -> Typecheck_error.Kind.t)
  -> (Canonical_name.t * Canonical_name.t, Typecheck_error.t) Result.t

(** Whether [t] is [outer] or in it. *)
val is_within : t -> outer:t -> bool

module Param_type : sig
  type nonrec t =
    { canonical : Canonical_name.t (** The type it stands for. *)
    ; generic : Canonical_name.t
    (** The same type of the functor's body's parameter. *)
    ; instance : t
    ; functor_ : t (** Of [instance]. *)
    }
end

(** Of a type's name as [find_type] gives it through an instance's parameter. *)
val through_param : t -> Canonical_name.t -> Param_type.t option

(** The canonical name, in [namespace], of what [name], in the body of
    [functor_], is in its instance [instance], if [name] is in the body. *)
val rename_in_instance
  :  functor_:t
  -> instance:t
  -> Namespace.t
  -> Canonical_name.t
  -> Canonical_name.t option

(** [name] as the code of the functor's body that the code at [t] is an instance
    of would name it, its instances' members by their functors', and their
    arguments by their parameters, innermost first: [F(A).G(A).x] as [F.G.x]
    within [F(A).G(A)], and as [F.G(F.O).x] within [F(A)] only, [O] being [F]'s
    parameter. Code within no instance names it [name]. An argument is named by
    its parameter only within an application, by the innermost parameter it is
    the argument of. *)
val body_relative : t -> Canonical_name.t -> Canonical_name.t

(** Every full path the body may have written for what [path] names at [t]: as
    [body_relative], but each argument both as itself and as each parameter it
    is the argument of (an instance can't tell which the body wrote). *)
val body_paths : t -> Module_path.t -> Module_path.Set.t

(** [path] as [body_relative] gives names. *)
val body_relative_path : t -> Module_path.t -> Module_path.t

(** [t]'s module's path as [body_relative] gives names. *)
val body_relative_module : t -> Module_path.t

(** The canonical paths of the innermost functor instance [t] is in, and of its
    functor. *)
val innermost_instance : t -> (Module_path.t * Module_path.t) option

(** Of code at [t] in a functor's instance: [name] as [body_relative] gives it,
    the module of the functor's body [t]'s is the instance of, and the renaming
    of names of the body to the instance's, which undoes [body_relative]. *)
val in_body
  :  t
  -> Canonical_name.t
  -> (Canonical_name.t * t * (Canonical_name.t -> Canonical_name.t)) option

(** Of code at [t] in a functor's instance: the corresponding scope in the
    functor's body, at the matching position. *)
val body_scope : t -> t option

val module_type_work : Work.t

(** Resolves a named module type [path] from [t], returning its canonical name,
    definition syntax, and the scope where it was defined. *)
val find_module_type
  :  t
  -> Syntax.Decl_path.t
  -> loc:Loc.t
  -> (Canonical_name.t * Syntax.Module_type.t * t, Typecheck_error.t) Result.t

(** Resolves a module [path] from [t] respecting module declaration order
    (aliases followed). *)
val find_module_ordered
  :  ?functor_ok:bool
  -> t
  -> Syntax.Decl_path.t
  -> loc:Loc.t
  -> (t * Syntax.Decl_name.View.t list, Typecheck_error.t) Result.t

(** Resolves a type [path] from [t] respecting module declaration order. *)
val find_type_ordered
  :  t
  -> Syntax.Decl_path.t
  -> loc:Loc.t
  -> unbound:(Syntax.Decl_path.t -> Typecheck_error.Kind.t)
  -> (Canonical_name.t, Typecheck_error.t) Result.t

(** If [t] is a functor module, returns its declaring scope, parameter
    signatures, and optional result signature. *)
val functor_definition
  :  t
  -> (t
     * (Syntax.Name.t * Syntax.Module_type.t) list
     * Syntax.Module_type.t option)
       option

(** Finds a type member [name] of module [target] as seen from [viewpoint],
    returning its canonical name and definition location. *)
val type_in_module
  :  viewpoint:t
  -> target:t
  -> string
  -> (Canonical_name.t * Loc.t) option

(** Whether [target] has a submodule [name] as seen from [viewpoint], returning
    it if so. *)
val submodule_in_module : viewpoint:t -> target:t -> string -> t option
