open! Import

module Lit = struct
  type t =
    | Int of int64
    | Bool of bool
    | String of string
    | Char of char
    | Unit
  [@@deriving sexp, compare, equal, variants]

  let ty = function
    | Int _ -> Type.int
    | Bool _ -> Type.bool
    | String _ -> Type.string
    | Char _ -> Type.char
    | Unit -> Type.unit
  ;;
end

(** What names a declared type, constructor, field or toplevel value: a path as
    written, resolved where it is, or from the root scope ([.M.x], which nothing
    local shadows), or a canonical name, which reflection and [Stag.Code.erase]
    give (see [Stag.Type_ref] in the prelude) and the parser never makes, naming
    the same declaration wherever it is. *)
module Decl_name = Decl_name

module Path_types = struct
  type path = segment list

  and segment =
    | Name of string
    | Apply of string * decl_path list
    (** The functor of this name applied to the modules the paths name:
        [F(A)(.B)]. *)
    | Struct_arg of string * int
    (** The module of the [i]th (from 0) [struct] argument of
        [module name = F (struct ... end)], [name#(i + 1)]: only generated code
        ([Stag.Path.Name]) names it, as an application's argument. *)

  and decl_path =
    | Path of path
    | Root of path
    | Resolved of Decl_name.t
    | Resolved_module of Module_path.t
    (** A module by its canonical path, which the checker makes. *)
  [@@deriving compare, equal, hash]

  let rec path_to_string path =
    String.concat ~sep:"." (List.map path ~f:segment_to_string)

  and segment_to_string = function
    | Name name -> name
    | Struct_arg (name, i) -> sprintf "%s#%d" name (i + 1)
    | Apply (functor_, args) ->
      functor_
      ^ String.concat
          (List.map args ~f:(fun arg -> "(" ^ decl_path_to_string arg ^ ")"))

  and decl_path_to_string = function
    | Path path -> path_to_string path
    | Root path -> "." ^ path_to_string path
    | Resolved name -> sprintf "<%s>" (Decl_name.to_string_hum name)
    | Resolved_module path ->
      sprintf "<%s>" (Module_path.to_string_hum ~kind:`Module path)
  ;;
end

module Path = struct
  module Segment = struct
    type t = Path_types.segment =
      | Name of string
      | Apply of string * Path_types.decl_path list
      | Struct_arg of string * int
    [@@deriving compare, equal, hash]

    let to_string = Path_types.segment_to_string
    let sexp_of_t t = Sexp.Atom (to_string t)

    (* The name of what it names, or of the functor it applies. *)
    let name = function
      | Name name | Apply (name, _) | Struct_arg (name, _) -> name
    ;;
  end

  (** Non-empty. Rendered as its segments joined with [.]. *)
  type t = Segment.t list [@@deriving compare, equal, hash]

  let of_segments_exn = function
    | [] -> raise_s [%message "Path.of_segments_exn: empty path"]
    | segments -> segments
  ;;

  let of_list_exn names =
    of_segments_exn (List.map names ~f:(fun name -> Segment.Name name))
  ;;

  let name name = [ Segment.Name name ]
  let to_string = Path_types.path_to_string
  let sexp_of_t t = Sexp.Atom (to_string t)

  (** Its names, if it applies no functor. *)
  let names t =
    List.map t ~f:(function
      | Segment.Name name -> Some name
      | Apply _ | Struct_arg _ -> None)
    |> Option.all
  ;;

  let last t = Segment.name (List.last_exn t)

  (** The segments naming the modules of [path], its applications' arguments by
      [arg]. *)
  let rec written_segments (path : Module_path.t) ~arg =
    List.map path.segments ~f:(written_segment ~arg) |> Option.all

  and written_segment ~arg : Module_path.segment -> Segment.t option = function
    | Name name -> Some (Name name)
    | Struct_arg (name, i) -> Some (Struct_arg (name, i))
    | Apply (Name functor_, args) ->
      Some (Apply (functor_, List.map args ~f:arg))
    | Apply ((Apply _ | Struct_arg _), _) -> None
  ;;
end

module Decl_path = struct
  type t = Path_types.decl_path =
    | Path of Path.t
    | Root of Path.t
    | Resolved of Decl_name.t
    | Resolved_module of Module_path.t
  [@@deriving compare, equal, hash]

  let resolved name = Resolved (Decl_name.of_canonical name)

  (** A path naming the module of canonical path [path] from anywhere: its root
      path, if the program's and written, else [Resolved_module]. *)
  let rec of_module_path (path : Module_path.t) =
    match path.root, Path.written_segments path ~arg:of_module_path with
    | Program, Some (_ :: _ as segments) -> Root segments
    | Program, (Some [] | None) | Prelude, _ | Self _, _ | Local _, _ ->
      Resolved_module path
  ;;

  (** A path naming the member of canonical name [name], for messages about
      names that are not found: as written from the root (the prelude's from its
      root module), unless not written. *)
  let of_canonical (name : Canonical_name.t) =
    match
      name.module_.root, Path.written_segments name.module_ ~arg:of_module_path
    with
    | Prelude, Some segments ->
      Path
        ((Path.Segment.Name Prelude_path.root :: segments) @ [ Name name.name ])
    | Program, Some segments -> Path (segments @ [ Name name.name ])
    | (Self _ | Local _), _ | (Prelude | Program), None ->
      Resolved (Decl_name.of_canonical name)
  ;;

  (** As [of_canonical], for a local's name too. *)
  let of_value_name : Value_name.t -> t = function
    | Toplevel name -> of_canonical name
    | Local name -> Path [ Name name ]
  ;;

  (** The path from the root of member [name] of the program's module [path], if
      written. *)
  let program_member (path : Module_path.t) name =
    match path.root, Path.written_segments path ~arg:of_module_path with
    | Program, Some segments ->
      Some (Root (segments @ [ Path.Segment.Name name ]))
    | Program, None | Prelude, _ | Self _, _ | Local _, _ -> None
  ;;

  (** As parsed, and a [Resolved] as [<name>], or [<name via V>] seen through
      the view [V]. *)
  let to_string = Path_types.decl_path_to_string

  let sexp_of_t t = Sexp.Atom (to_string t)

  (** The source naming the declaration of canonical name [name] from anywhere,
      given the program's root modules: its root path, functors' arguments by
      theirs ([.F(.A).t]). Unless nothing names it: where the first module of a
      prelude path in it is a root module, or the prelude's intrinsics (named
      only within the prelude), or a module no source names (a [struct]
      argument's or a signature's stub) is in it. Then it is [<prelude.P>],
      which does not parse, [P] its public path. *)
  let resolved_source ~root_modules name =
    let name = Canonical_name.public name in
    let rec named (path : Module_path.t) =
      (match path with
       | { root = Prelude; segments = first :: _ } ->
         let first = Module_path.Segment.name first in
         not
           (Set.mem root_modules first
            || String.equal first Prelude_path.intrinsic_module)
       | { root = Prelude | Program; segments = _ } -> true
       | { root = Self _ | Local _; segments = _ } -> false)
      && List.for_all path.segments ~f:named_segment
    and named_segment : Module_path.segment -> bool = function
      | Name _ -> true
      | Apply (functor_, args) ->
        named_segment functor_
        && List.for_all args ~f:(fun arg -> named (Module_path.public arg))
      | Struct_arg _ -> false
    in
    let rec source segments =
      String.concat ~sep:"." (List.map segments ~f:segment_source)
    and segment_source : Module_path.segment -> string = function
      | Apply (functor_, args) ->
        segment_source functor_
        ^ String.concat
            (List.map args ~f:(fun arg ->
               "(." ^ source (Module_path.public arg).segments ^ ")"))
      | (Name _ | Struct_arg _) as segment ->
        Module_path.Segment.to_string segment
    in
    if named name.module_
    then "." ^ source (Canonical_name.path name).segments
    else sprintf "<%s>" (Canonical_name.to_string name)
  ;;
end

module Mode_expr = Mode_expr

(** A name as written, eg. a binder or a label. *)
module Name = struct
  type t = string Located.t [@@deriving sexp_of, compare, equal]
end

(** A binder in a [let], [let mut], or parameter list: a name or wildcard [_]. *)
module Binder = struct
  type t =
    | Name of Name.t
    | Wildcard of (Loc.t[@compare.ignore] [@equal.ignore])
  [@@deriving compare, equal]

  let sexp_of_t = function
    | Name name -> Name.sexp_of_t name
    | Wildcard _ -> Sexp.Atom "_"
  ;;

  let loc = function
    | Name name -> name.loc
    | Wildcard loc -> loc
  ;;

  let name = function
    | Name name -> Some name
    | Wildcard _ -> None
  ;;

  let to_string = function
    | Name name -> name.txt
    | Wildcard _ -> "_"
  ;;
end

module Warning = Warning

(** A step of an offset literal [(.a.`b)]. *)
module Offset_step = struct
  type t =
    | Field of Decl_path.t Located.t
    | Poly_field of Name.t
  [@@deriving sexp_of, compare, equal]
end

(** [[@name "payload"]], [[@@name "payload"]] or [[@@@name "payload"]]. *)
module Attribute = struct
  type t =
    { name : Name.t (** Possibly dotted, as [foo.bar]. *)
    ; payload : string Located.t option
    }
  [@@deriving sexp_of, compare, equal]

  module Position = struct
    type t =
      | Expr (** [e [@name]] *)
      | Item (** [item [@@name]] *)
      | Floating (** [[@@@name]] *)
    [@@deriving sexp_of, compare, equal]

    let ats = function
      | Expr -> "@"
      | Item -> "@@"
      | Floating -> "@@@"
    ;;
  end

  (** The spec of a [warning] attribute, if it is one and its spec parses. *)
  let warning_spec { name; payload } =
    match name.txt, payload with
    | "warning", Some payload -> Result.ok (Warning.Spec.of_string payload.txt)
    | _ -> None
  ;;

  (** [settings] as the [warning] attributes among [ts] change them, in order. *)
  let apply_warnings ts settings =
    List.fold ts ~init:settings ~f:(fun settings t ->
      match warning_spec t with
      | Some spec -> Warning.Settings.apply settings spec
      | None -> settings)
  ;;

  (** Errs, at the name or payload, unless the attribute is a known one, in a
      position it is written at, with the payload it takes. *)
  let validate { name; payload } ~(position : Position.t) =
    let ats = Position.ats position in
    let written = sprintf "`[%s%s]`" ats name.txt in
    match name.txt, position, payload with
    | "nontail", Expr, None -> Ok ()
    | "nontail", Expr, Some payload ->
      Error (payload.loc, "`[@nontail]` takes no payload")
    | "nontail", (Item | Floating), _ ->
      Error
        ( name.loc
        , sprintf
            "%s: `nontail` is an expression's attribute, as in `f x [@nontail]`"
            written )
    | "warning", _, None ->
      Error
        ( name.loc
        , sprintf
            "%s takes a warning spec, as in `[%swarning \"-unused-arm\"]`"
            written
            ats )
    | "warning", _, Some payload ->
      (match Warning.Spec.of_string payload.txt with
       | Ok (_ : Warning.Spec.t) -> Ok ()
       | Error message -> Error (payload.loc, message))
    | "export", Item, None ->
      Error
        ( name.loc
        , sprintf "%s takes a C symbol name, as in `[@@export \"sym\"]`" written
        )
    | "export", Item, Some payload ->
      if String.is_empty payload.txt || String.mem payload.txt '\000'
      then
        Error
          ( payload.loc
          , "`[@@export]` requires a non-empty C symbol name without NUL" )
      else Ok ()
    | "export", (Expr | Floating), _ ->
      Error
        ( name.loc
        , sprintf
            "%s: `export` is an item's attribute, as in `let f x = ... \
             [@@export \"sym\"]`"
            written )
    | _ ->
      Error
        ( name.loc
        , sprintf
            "unknown attribute %s: the attributes are `[@nontail]` and \
             `[%swarning \"spec\"]`"
            written
            ats )
  ;;
end

module Sealed_ty = struct
  type t = Type.ty

  let sexp_of_t = Type.sexp_of_ty
  let equal a b = Type.same_ty a b
  let compare = Type.compare_ty
end

(* The syntax's types are mutually recursive, as splices in type positions hold
   expressions and struct quotes hold declarations; each is re-exported by its
   module below. They are in [Defs], so that their constructors (eg. [Error])
   don't shadow others where [Syntax] is opened. *)
module Defs = struct
  [@@@warning "-30"]

  type type_expr = type_expr_desc Located.t

  and type_expr_desc =
    | Var of string
    | Con of Decl_path.t Located.t * type_arg list
    | Arrow of type_expr * type_expr
    | Curried_arrow of type_expr * Mode_expr.t * type_expr
    (** [a -> @(m) b]: a curried arrow whose partial application has mode [m]. *)
    | Tuple of type_expr list
    | Code of
        { inner : type_expr
        ; context : row
        }
    | Record of row
    | Variant of row (** Each entry is a tag and its argument type. *)
    | Mut of type_expr
    (** [mut t]: the type of an entry of a code type's context the code assigns. *)
    | Immut of type_expr
    (** [immut t]: the type of an entry of a code type's context the code
        doesn't assign. Without either, it may or may not. *)
    | Maybe_mut of Name.t * type_expr
    (** [mut?'a t]: the type of an entry of a code type's context the code
        assigns if the presence ['a] is present. *)
    | Maybe_present of Name.t * type_expr
    (** [x?'p : t], as the type of a row's entry [x]: the entry is in the row if
        the presence ['p] is present. *)
    | Splice of expr
    (** [.~e]: the type [e : Stag.Type_expr.t] evaluates to at compile time, or
        an antiquote in a struct quote. *)
    | Moded of type_expr * Mode_expr.t
    (** [t @ m]: on an arrow's argument or result, a code type's value, or a
        context entry. *)
    | Write_mode of type_expr * Mode_expr.t
    (** [t <- m] or [t @ r <- m]: a context entry's write mode. *)
    | Constrained of type_expr * Mode_expr.Constraint.t list
    (** [t with c and ...], non-empty: only as an annotation's type. *)
    | Bounded of type_expr * type_bound list
    (** [t where b, ...], non-empty: only as a [val]'s type, inside its
        [Constrained]. *)
    | Recursive of type_expr * Name.t
    (** [(t as 'a)]: the type ['a] equal to [t], which may contain it. *)
    | Modality of type_expr * Mode_expr.t
    (** [t @@ m]: only as a record field's type, a constructor's argument or a
        pointer's type argument, as in [ptr[string @@ external]]. *)
    | Package of module_type
    (** [(module S)]: the type of a first-class module value. *)

  and row = row_desc Located.t

  and row_desc =
    | Empty
    | Extend of Name.t * type_expr * row
    | Absent of Name.t * row (** [-x]: the row has no entry [x]. *)
    | Var of Name.t

  (** A constraint between the variables of a type, as inference makes them. *)
  and type_bound = type_bound_desc Located.t

  and type_bound_desc =
    | Row_bound of
        { lower : row
        ; upper : row
        ; except : Name.t list
        ; locks : bound_lock Located.t list
        }
    (** [..'r <= {...} except [x; ...] under [lock; ...]]: every entry of [..'r]
        not in [except] is also an entry of [upper], read and assigned through
        [locks]. *)
    | Presence_bound of
        { lower : Name.t
        ; upper : Name.t
        } (** ['p <= 'q]: if ['p] is present so is ['q]. *)
    | Equal of
        { guard : Name.t option
        ; left : type_expr
        ; right : type_expr
        }
    (** ['p => t = u], or [t = u] unguarded: [t] and [u] are equal if ['p] is
        present. *)
    | Assign of
        { guard : Name.t option
        ; name : Name.t
        ; ty : type_expr
        ; inner : Mode_expr.t
        ; outer : Mode_expr.t
        ; locks : bound_lock Located.t list
        }
    (** ['a => assign(x : t @ m <= n under [...])], or [assign(...)] unguarded:
        if ['a] is present, a value of mode [m] assigned to [x] is held at [n],
        through [locks]. *)

  and bound_lock =
    | Closure of Mode_expr.t option
    (** [closure m], or [closure] for the closure of an arrow written without a
        mode *)
    | Region (** [region] *)
    | Exclave (** [exclave] *)

  and type_arg =
    | Ty of type_expr
    | Row of row
    | Mode of Mode_expr.t
    (** A mode argument of more than one atom, as in [cell[t, gc portable]]. One
        of one atom or a variable parses as a type: the declaration's parameters
        say which it is. *)

  and type_decl_param =
    | Ty of string
    | Row of string
    | Mode of string (** ['p : mode] *)

  and type_decl_kind =
    | Variant of (Name.t * type_expr list) list
    | Record of (Name.t * type_expr) list
    | Alias of type_expr
    | Abstract
    | Abstract_unsized
    | Splice of expr Located.t
    (** [type t = .~e], located at [.~e]: the definition
        [e : Stag.Type_decl.Kind.t] evaluates to at compile time, or an
        antiquote in a struct quote. *)
    | Malformed of type_decl_kind
    (** What parsed of a declaration with a syntax error, whose members' types
        may be missing. *)

  and type_decl =
    { name : Name.t
    ; params : type_decl_param Located.t list
    ; kind : type_decl_kind
    ; nonrec_ : bool [@sexp.bool]
    (** [type nonrec t = ...]: [t] is not bound in its definition. *)
    }

  (** [: t @ m] of a binder or a variable, each part optional. *)
  and annot =
    { ty : type_expr option [@sexp.option]
    ; mode : Mode_expr.t option [@sexp.option]
    }

  and binding = Binder.t * annot

  and pattern_rest =
    | Closed (** There are none. *)
    | Open (** There may be some. *)
    | Bind of Name.t (** Binds the record without the listed fields. *)

  and pattern = pattern_desc Located.t

  and pattern_desc =
    | Any
    | Var of string
    | Lit of Lit.t
    | Tuple of pattern list
    | Array of
        { items : pattern list
        ; open_ : bool
        }
    | Deref of pattern
    | Construct of Decl_path.t Located.t * pattern list
    | Record of (Decl_path.t Located.t * pattern) list
    | Poly_variant of Name.t * pattern option
    (** [None] matches a [unit] argument. *)
    | Poly_record of
        { fields : (Name.t * pattern) list
        ; rest : pattern_rest
        }
    | Exception of pattern
    (** [exception p], at the top of a match arm: matches an exception the
        scrutinee raises. *)
    | Or of pattern * pattern
    (** [p | q]: matches what either does, binding the same variables. *)

  and expr = expr_desc Located.t

  and expr_desc =
    | Lit of Lit.t
    | Var of Decl_path.t * annot
    | App of expr * expr
    | Let of Binder.t * binding list * annot * expr * expr
    | Let_nonrec of Binder.t * binding list * annot * expr * expr
    (** [let nonrec x = e in body]: [x] is not bound in [e]. *)
    | Seq of expr * expr (** [e1; e2] *)
    | Let_mut of Binder.t * annot * expr * expr
    (** [let mut x = e in body]: not recursive. *)
    | Assign of Decl_path.t Located.t * expr (** [x <- e] *)
    | Store of expr * expr
    (** [e <- v], where [e] is a place: a dereference [p.*], or a field of one,
        [p.*.f] or [p.*.`f]. *)
    | Fun of binding list * expr (** [fun x (y : t) -> e], of some params. *)
    | Splice of
        { expr : expr
        ; subs : (Name.t * expr option) list option
        (* [None] is all in scope, so is diff to [] *)
        }
    | Quote of expr
    | Tuple of expr list
    | Array of expr list
    | Index of expr * expr (** [a.[i]] *)
    | Index_set of expr * expr * expr (** [a.[i] <- v] *)
    | Deref of expr
    | Addr of expr (** [&e], [e] a place. *)
    | Offset of Offset_step.t list
    (** [(.a.`b)], a path into a record: non-empty. *)
    | At_offset of expr * expr (** [e.@o], [e] a place, [o] an offset. *)
    | Construct of Decl_path.t Located.t * expr list
    | Record of (Decl_path.t Located.t * expr) list
    | Field of expr * Decl_path.t Located.t
    | Record_update of expr * (Decl_path.t Located.t * expr) list
    (** [{e with f = v; ...}] *)
    | Type of type_expr (** [type t]: the type as a value. *)
    | Match of expr * (pattern * expr) list
    | Poly_record of (Name.t * expr) list
    | Poly_field of expr * Name.t
    | Poly_extend of (Name.t * expr) list * expr (** [{x = v; ... | e}] *)
    | Poly_restrict of expr * Name.t (** [e \ x] *)
    | Poly_update of expr * (Name.t * expr) list (** [{e with x = v; ...}] *)
    | Poly_variant of Name.t * expr option (** [None] is a [unit] argument. *)
    | Expect of string Located.t
    (** [[%expect {|...|}]], located at the string, or zero width after
      [[%expect] if there is none. *)
    | Struct_quote of toplevel list
    (** [.< struct ... end >.]: the declarations as a [list[Stag.Toplevel.t]],
        with antiquotes. *)
    | Stack of expr (** [stack_ e] *)
    | Exclave of expr (** [exclave_ e] *)
    | Region of expr (** [region_ e] *)
    | Nontail of expr (** [f x [@nontail]], of an application. *)
    | Attributed of expr * Attribute.t
    (** [e [@name payload]], of an attribute but [[@nontail]]. *)
    | Annotated of expr * annot
    (** [(e : t @ m)], of an expression not a variable, whose annotation is
        [Var]'s. *)
    | Forget of Name.t list * expr
    (** [forget x, y in e]: [e] without the bindings of [x] and [y]. *)
    | Pack of module_expr * module_type option
    (** [(module M : S)] or [(module M)]: packs a module expression as a value. *)
    | Let_module of
        { name : Name.t
        ; mty : module_type option
        ; mod_expr : module_expr
        ; body : expr
        } (** [let module M (: S)? = me in e]: binds a local module in [e]. *)
    | In_viewpoint of sealed_expr
    (** An expression erased across a seal boundary, carrying the quote's
        viewpoint and optional sealed type; opaque in [Stag.Expr.t]. *)
    | Antiquote of int
    (** Placeholder for the [i]th antiquote while expanding a struct quote. *)
    | Error (** In place of what did not parse. *)

  and sealed_expr =
    { viewpoint : Module_path.t
    ; sealed_ty : Sealed_ty.t option [@sexp.option]
    ; expr : expr
    }

  and bench_param =
    { name : Name.t
    ; args : expr list (** Non-empty. *)
    }

  and toplevel = toplevel_desc Located.t

  and toplevel_desc =
    | Let of Name.t * binding list * annot * expr
    | Let_nonrec of Name.t * binding list * annot * expr
    (** [let nonrec x = e]: [x] is not bound in [e]. *)
    | Let_mut of Name.t * annot * expr
    | Type of type_decl
    | Exception of Name.t * type_expr list (** [exception E of t1 * t2]. *)
    | External of
        { name : Name.t
        ; ty : type_expr
        ; symbol : string Located.t
        } (** [external name : ty = "symbol"]. *)
    | Malformed_exception of Name.t * type_expr list
    (** What parsed of an exception declaration with a syntax error, whose
        arguments may be missing. *)
    | Module of Name.t * toplevel list
    | Sealed_module of Name.t * module_type * sealed_body
    (** [module M : S = struct ... end] *)
    | Module_alias of Name.t * module_type option * Decl_path.t Located.t
    (** [module N = M.Sub], or [module N : S = M]. *)
    | Module_type of Name.t * module_type (** [module type S = ...] *)
    | Functor of
        { name : Name.t
        ; params : functor_param list (** Not empty. *)
        ; result : module_type option
        ; body : toplevel list
        }
    (** [module F (X : S) (Y : T) : R = struct ... end], or
        [module F = functor (X : S) -> struct ... end]. *)
    | Module_apply of
        { name : Name.t
        ; mty : module_type option
        ; functor_ : Decl_path.t Located.t
        ; args : module_arg list (** Not empty. *)
        } (** [module M = F (A) (struct ... end)], or [module M : S = F (A)]. *)
    | Module_splice of Name.t * expr * toplevel list Located.t option
    (** [module M = .~e], or with its expansion
        [module%inline M = .~e ... end%inline]. *)
    | Include of expr * toplevel list Located.t option
    (** [include .~e], or with its expansion
        [include%inline .~e ... end%inline]. An expansion is the declarations
        written between the splice and [end%inline], located from the end of the
        splice to the start of [end%inline]. It is only checked against what the
        splice generates, which is what is declared. *)
    | Expect_test of
        { name : string Located.t
        ; body : expr
        }
    | Bench of
        { name : string Located.t
        ; param : bench_param option
        ; body : expr
        }
    | Attributed of toplevel * Attribute.t (** [item [@@name payload]] *)
    | Attribute of Attribute.t
    (** [[@@@name payload]], about the rest of the enclosing module. *)

  (** [(X : S)]. *)
  and functor_param = Name.t * module_type

  (** What a [Sealed_module] is made of. *)
  and sealed_body =
    | Struct of toplevel list (** [struct ... end] *)
    | Interface_stub
    (** Unknown: the module is known by its interface only. Not written in
        source: [Driver.Module_group.against_interfaces] makes these. *)

  and module_arg =
    | Arg_path of Decl_path.t Located.t
    | Arg_struct of toplevel list Located.t
    (** [struct ... end]: the application is generative. *)

  and module_expr = module_expr_desc Located.t

  and module_expr_desc =
    | Struct of toplevel list
    | Path of Decl_path.t Located.t
    | Apply of module_expr * module_expr
    | Unpack of expr * module_type option
    | Constrained of module_expr * module_type

  and module_type = module_type_desc Located.t

  and module_type_desc =
    | Path of Decl_path.t (** [S], [A.S] *)
    | Sig of sig_item list (** [sig ... end] *)
    | With of module_type * module_constraint (** [S with ...] *)
    | Functor of functor_param * module_type
    (** [functor (X : S) -> T]; as a signature item [module F (X : S) : T]. *)

  and module_constraint =
    | With_type of Name.t list * type_decl
    (** [with type M.t['a] = ty]: the modules [M], and an [Alias] declaration. *)
    | With_module of Name.t * Decl_path.t Located.t (** [with module M = P] *)

  and sig_item = sig_item_desc Located.t

  and sig_item_desc =
    | Type of type_decl
    | Val of
        { name : Name.t
        ; mut_ : bool [@sexp.bool]
        ; ty : type_expr
        } (** [val x : t], [val mut x : t]; [t @@ m] gives modalities. *)
    | Exception of Name.t * type_expr list
    | Module of Name.t * module_type (** [module M : S] *)
    | Module_alias of Name.t * Decl_path.t Located.t (** [module N = M] *)
    | Module_type of Name.t * module_type (** [module type S = ...] *)
    | Include of module_type
    | Default_modality of Mode_expr.t
    (** [default @@ m]: the modality of the [val]s after it in its signature
        written without one. *)
  [@@deriving sexp_of, compare, equal]
end

open Defs

module Type_expr = struct
  type nonrec row = row

  type arg = type_arg =
    | Ty of type_expr
    | Row of row
    | Mode of Mode_expr.t

  type t = type_expr

  type desc = type_expr_desc =
    | Var of string
    | Con of Decl_path.t Located.t * arg list
    | Arrow of t * t
    | Curried_arrow of t * Mode_expr.t * t
    | Tuple of t list
    | Code of
        { inner : t
        ; context : row
        }
    | Record of row
    | Variant of row
    | Mut of t
    | Immut of t
    | Maybe_mut of Name.t * t
    | Maybe_present of Name.t * t
    | Splice of expr
    | Moded of t * Mode_expr.t
    | Write_mode of t * Mode_expr.t
    | Constrained of t * Mode_expr.Constraint.t list
    | Bounded of t * type_bound list
    | Recursive of t * Name.t
    | Modality of t * Mode_expr.t
    | Package of module_type

  type nonrec row_desc = row_desc =
    | Empty
    | Extend of Name.t * t * row
    | Absent of Name.t * row
    | Var of Name.t

  module Bound = struct
    module Lock = struct
      type t = bound_lock =
        | Closure of Mode_expr.t option
        | Region
        | Exclave

      let sexp_of_t = sexp_of_bound_lock
      let compare = compare_bound_lock
      let equal = equal_bound_lock
    end

    type t = type_bound

    type desc = type_bound_desc =
      | Row_bound of
          { lower : row
          ; upper : row
          ; except : Name.t list
          ; locks : Lock.t Located.t list
          }
      | Presence_bound of
          { lower : Name.t
          ; upper : Name.t
          }
      | Equal of
          { guard : Name.t option
          ; left : type_expr
          ; right : type_expr
          }
      | Assign of
          { guard : Name.t option
          ; name : Name.t
          ; ty : type_expr
          ; inner : Mode_expr.t
          ; outer : Mode_expr.t
          ; locks : Lock.t Located.t list
          }

    let sexp_of_t = sexp_of_type_bound
    let compare = compare_type_bound
    let equal = equal_type_bound
  end

  let sexp_of_t = sexp_of_type_expr
  let compare = compare_type_expr
  let equal = equal_type_expr
end

module Type_decl = struct
  module Param = struct
    type t = type_decl_param =
      | Ty of string
      | Row of string
      | Mode of string

    let sexp_of_t = sexp_of_type_decl_param
    let compare = compare_type_decl_param
    let equal = equal_type_decl_param
    let name (Ty name | Row name | Mode name) = name

    let same_kind a b =
      match a, b with
      | Ty _, Ty _ | Row _, Row _ | Mode _, Mode _ -> true
      | (Ty _ | Row _ | Mode _), _ -> false
    ;;
  end

  module Kind = struct
    type t = type_decl_kind =
      | Variant of (Name.t * Type_expr.t list) list
      | Record of (Name.t * Type_expr.t) list
      | Alias of Type_expr.t
      | Abstract
      | Abstract_unsized
      | Splice of expr Located.t
      | Malformed of t

    let sexp_of_t = sexp_of_type_decl_kind
    let compare = compare_type_decl_kind
    let equal = equal_type_decl_kind
  end

  type t = type_decl =
    { name : Name.t
    ; params : Param.t Located.t list
    ; kind : Kind.t
    ; nonrec_ : bool
    }

  let sexp_of_t = sexp_of_type_decl
  let compare = compare_type_decl
  let equal = equal_type_decl

  let same_param_kinds a b =
    List.equal
      (fun (p : Param.t Located.t) (q : Param.t Located.t) ->
        Param.same_kind p.txt q.txt)
      a.params
      b.params
  ;;
end

module Annot = struct
  type t = annot =
    { ty : Type_expr.t option
    ; mode : Mode_expr.t option
    }

  let none = { ty = None; mode = None }

  let is_none = function
    | { ty = None; mode = None } -> true
    | _ -> false
  ;;

  let map { ty; mode } ~f = { ty = Option.map ty ~f; mode }
  let sexp_of_t = sexp_of_annot
  let compare = compare_annot
  let equal = equal_annot
end

module Binding = struct
  type t = binding

  let sexp_of_t = sexp_of_binding
  let compare = compare_binding
  let equal = equal_binding
end

module Pattern = struct
  (** What a polymorphic record pattern says about the fields it does not list. *)
  module Rest = struct
    type t = pattern_rest =
      | Closed
      | Open
      | Bind of Name.t

    let sexp_of_t = sexp_of_pattern_rest
    let compare = compare_pattern_rest
    let equal = equal_pattern_rest
  end

  type t = pattern

  type desc = pattern_desc =
    | Any
    | Var of string
    | Lit of Lit.t
    | Tuple of t list
    | Array of
        { items : t list
        ; open_ : bool
        }
    | Deref of t
    | Construct of Decl_path.t Located.t * t list
    | Record of (Decl_path.t Located.t * t) list
    | Poly_variant of Name.t * t option
    | Poly_record of
        { fields : (Name.t * t) list
        ; rest : Rest.t
        }
    | Exception of t
    | Or of t * t

  let sexp_of_t = sexp_of_pattern
  let compare = compare_pattern
  let equal = equal_pattern
end

module Expr = struct
  type t = expr

  type desc = expr_desc =
    | Lit of Lit.t
    | Var of Decl_path.t * Annot.t
    | App of t * t
    | Let of Binder.t * Binding.t list * Annot.t * t * t
    | Let_nonrec of Binder.t * Binding.t list * Annot.t * t * t
    | Seq of t * t
    | Let_mut of Binder.t * Annot.t * t * t
    | Assign of Decl_path.t Located.t * t
    | Store of t * t
    | Fun of Binding.t list * t
    | Splice of
        { expr : t
        ; subs : (Name.t * t option) list option
        }
    | Quote of t
    | Tuple of t list
    | Array of t list
    | Index of t * t
    | Index_set of t * t * t
    | Deref of t
    | Addr of t
    | Offset of Offset_step.t list
    | At_offset of t * t
    | Construct of Decl_path.t Located.t * t list
    | Record of (Decl_path.t Located.t * t) list
    | Field of t * Decl_path.t Located.t
    | Record_update of t * (Decl_path.t Located.t * t) list
    | Type of Type_expr.t
    | Match of t * (Pattern.t * t) list
    | Poly_record of (Name.t * t) list
    | Poly_field of t * Name.t
    | Poly_extend of (Name.t * t) list * t
    | Poly_restrict of t * Name.t
    | Poly_update of t * (Name.t * t) list
    | Poly_variant of Name.t * t option
    | Expect of string Located.t
    | Struct_quote of toplevel list
    | Stack of t
    | Exclave of t
    | Region of t
    | Nontail of t
    | Attributed of t * Attribute.t
    | Annotated of t * Annot.t
    | Forget of Name.t list * t
    | Pack of module_expr * module_type option
    | Let_module of
        { name : Name.t
        ; mty : module_type option
        ; mod_expr : module_expr
        ; body : t
        }
    | In_viewpoint of sealed_expr
    | Antiquote of int
    | Error

  (** [(e : annot)], with an annotation of a plain variable kept as the
      variable's, so each annotated expression has one representation. *)
  let annotated (e : t) annot =
    match e.txt with
    | Var (path, existing) when Annot.is_none existing -> Var (path, annot)
    | _ -> Annotated (e, annot)
  ;;

  let sexp_of_t = sexp_of_expr
  let compare = compare_expr
  let equal = equal_expr
end

module Sealed_expr = struct
  type t = sealed_expr =
    { viewpoint : Module_path.t
    ; sealed_ty : Sealed_ty.t option
    ; expr : Expr.t
    }

  let sexp_of_t = sexp_of_sealed_expr
  let compare = compare_sealed_expr
  let equal = equal_sealed_expr
end

module Module_expr = struct
  type t = module_expr

  type desc = module_expr_desc =
    | Struct of toplevel list
    | Path of Decl_path.t Located.t
    | Apply of t * t
    | Unpack of Expr.t * module_type option
    | Constrained of t * module_type

  let sexp_of_t = sexp_of_module_expr
  let compare = compare_module_expr
  let equal = equal_module_expr
end

module Module_type = struct
  module Constraint = struct
    type t = module_constraint =
      | With_type of Name.t list * Type_decl.t
      | With_module of Name.t * Decl_path.t Located.t

    let sexp_of_t = sexp_of_module_constraint
  end

  module Item = struct
    type t = sig_item

    type desc = sig_item_desc =
      | Type of Type_decl.t
      | Val of
          { name : Name.t
          ; mut_ : bool
          ; ty : Type_expr.t
          }
      | Exception of Name.t * Type_expr.t list
      | Module of Name.t * module_type
      | Module_alias of Name.t * Decl_path.t Located.t
      | Module_type of Name.t * module_type
      | Include of module_type
      | Default_modality of Mode_expr.t

    let sexp_of_t = sexp_of_sig_item
  end

  type t = module_type

  type desc = module_type_desc =
    | Path of Decl_path.t
    | Sig of Item.t list
    | With of t * Constraint.t
    | Functor of functor_param * t

  let sexp_of_t = sexp_of_module_type
  let compare = compare_module_type
  let equal = equal_module_type
end

(** An argument of a functor application. *)
module Module_arg = struct
  type t = module_arg =
    | Arg_path of Decl_path.t Located.t
    | Arg_struct of toplevel list Located.t

  let sexp_of_t = sexp_of_module_arg
end

module Sealed_body = struct
  type t = sealed_body =
    | Struct of toplevel list
    | Interface_stub

  let sexp_of_t = sexp_of_sealed_body

  (** The declarations of a [Struct]; none of an [Interface_stub]. *)
  let toplevels = function
    | Struct toplevels -> toplevels
    | Interface_stub -> []
  ;;
end

(** [n in [a; b]] of [let%bench "name" n in [a; b] = e]. *)
module Bench_param = struct
  type t = bench_param =
    { name : Name.t
    ; args : Expr.t list
    }

  let sexp_of_t = sexp_of_bench_param
  let compare = compare_bench_param
  let equal = equal_bench_param
end

module Toplevel = struct
  type t = toplevel

  type desc = toplevel_desc =
    | Let of Name.t * Binding.t list * Annot.t * Expr.t
    | Let_nonrec of Name.t * Binding.t list * Annot.t * Expr.t
    | Let_mut of Name.t * Annot.t * Expr.t
    | Type of Type_decl.t
    | Exception of Name.t * Type_expr.t list
    | External of
        { name : Name.t
        ; ty : Type_expr.t
        ; symbol : string Located.t
        }
    | Malformed_exception of Name.t * Type_expr.t list
    | Module of Name.t * t list
    | Sealed_module of Name.t * module_type * sealed_body
    | Module_alias of Name.t * module_type option * Decl_path.t Located.t
    | Module_type of Name.t * module_type
    | Functor of
        { name : Name.t
        ; params : functor_param list
        ; result : module_type option
        ; body : t list
        }
    | Module_apply of
        { name : Name.t
        ; mty : module_type option
        ; functor_ : Decl_path.t Located.t
        ; args : module_arg list
        }
    | Module_splice of Name.t * Expr.t * t list Located.t option
    | Include of Expr.t * t list Located.t option
    | Expect_test of
        { name : string Located.t
        ; body : Expr.t
        }
    | Bench of
        { name : string Located.t
        ; param : Bench_param.t option
        ; body : Expr.t
        }
    | Attributed of t * Attribute.t
    | Attribute of Attribute.t

  (** [t] without the attributes [[@@name]] written on it, and those, innermost
      first. *)
  let rec unattributed (t : t) =
    match t.txt with
    | Attributed (t, attribute) ->
      let t, attributes = unattributed t in
      t, attributes @ [ attribute ]
    | _ -> t, []
  ;;

  (** [t] with [f] of it [unattributed], under the same attributes. *)
  let rec map_unattributed (t : t) ~f =
    match t.txt with
    | Attributed (inner, attribute) ->
      { t with txt = Attributed (map_unattributed inner ~f, attribute) }
    | _ -> f t
  ;;

  let sexp_of_t = sexp_of_toplevel
  let sexp_of_desc = sexp_of_toplevel_desc
  let compare = compare_toplevel
  let equal = equal_toplevel
end

module Program = struct
  type t = Toplevel.t list [@@deriving sexp_of, compare, equal]
end
