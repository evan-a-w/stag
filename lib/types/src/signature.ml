open! Import

module Value = struct
  type t =
    { name : string
    ; mut_ : bool [@sexp.bool]
    ; scheme : Type.ty
    ; stage : Stag_mode.Stage.t
    (** Its least, so whether it may be used in quotes. *)
    ; provenance : Stag_mode.Provenance.t
    (** The least provenance of what its uses see: of a [let mut], what it
        holds. *)
    ; access : Stag_mode.Access.t (** Likewise. *)
    }
  [@@deriving sexp_of]
end

module Constructor = struct
  type t =
    { name : string
    ; args : Type.ty list
    ; modalities : Member_modality.t list (** Per argument. *)
    }
  [@@deriving sexp_of]
end

module Field = struct
  type t =
    { name : string
    ; ty : Type.ty
    ; modality : Member_modality.t
    }
  [@@deriving sexp_of]
end

let with_modality printer printed modality ~params =
  match
    Member_modality.to_string modality ~param:(fun index ->
      match List.nth params index with
      | Some (Type.AMode mode) -> Type.Printer.mode_arg printer mode
      | Some (ATy _ | ARow _) | None -> "?")
  with
  | None -> printed
  | Some mode -> printed ^ " @@ " ^ mode
;;

(* A tuple parenthesizes its components as constructor arguments need. *)
let constructor_args printer name args ~modalities ~params =
  if List.exists modalities ~f:(fun modality ->
       not (Member_modality.equal modality Id))
  then
    List.map2_exn args modalities ~f:(fun arg modality ->
      let printed = Type.Printer.ty printer arg in
      let printed =
        match Type.canonical_ty arg with
        | TTuple _ | TArrow _ -> "(" ^ printed ^ ")"
        | _ -> printed
      in
      with_modality printer printed modality ~params)
    |> String.concat ~sep:" * "
    |> sprintf "%s of %s" name
  else sprintf "%s of %s" name (Type.Printer.ty printer (TTuple args))
;;

module Type_decl = struct
  module Kind = struct
    type t =
      | Variant of Constructor.t list
      | Record of Field.t list
      | Alias of Type.ty
      | Abstract
      | Abstract_unsized
    [@@deriving sexp_of]

    let of_package_kind : Type.package_type_kind -> t = function
      | PAbstract -> Abstract_unsized
      | PAlias ty -> Alias ty
      | PVariant ctors ->
        Variant
          (List.map ctors ~f:(fun (name, args, modalities) ->
             { Constructor.name; args; modalities }))
      | PRecord fields ->
        Record
          (List.map fields ~f:(fun (name, ty, modality) ->
             { Field.name; ty; modality }))
    ;;

    let to_package_kind : t -> Type.package_type_kind = function
      | Abstract | Abstract_unsized -> PAbstract
      | Alias ty -> PAlias ty
      | Variant ctors ->
        PVariant
          (List.map ctors ~f:(fun (c : Constructor.t) ->
             c.name, c.args, c.modalities))
      | Record fields ->
        PRecord
          (List.map fields ~f:(fun (f : Field.t) -> f.name, f.ty, f.modality))
    ;;
  end

  type t =
    { name : string
    ; params : Type.arg list
    ; kind : Kind.t
    }
  [@@deriving sexp_of]

  let to_string_hum printer t ~canonical_name =
    let ty = Type.Printer.ty printer in
    let head = Type.Printer.declaration printer canonical_name t.params in
    let body =
      match t.kind with
      | Abstract -> `Abstract
      | Abstract_unsized -> `Abstract_unsized
      | Variant [] -> `Def "|"
      | Variant constructors ->
        `Def
          (List.map constructors ~f:(fun { name; args; modalities } ->
             match args with
             | [] -> name
             | args ->
               constructor_args printer name args ~modalities ~params:t.params)
           |> String.concat ~sep:" | ")
      | Record fields ->
        `Def
          (List.map fields ~f:(fun { name; ty = field; modality } ->
             let printed =
               match modality, Type.canonical_ty field with
               | (Meet _ | Param _), TArrow _ -> "(" ^ ty field ^ ")"
               | _ -> ty field
             in
             sprintf
               "%s : %s"
               name
               (with_modality printer printed modality ~params:t.params))
           |> String.concat ~sep:"; "
           |> sprintf "{ %s }")
      | Alias body ->
        `Def
          (Type.Printer.recursive
             printer
             body
             ~name:(ty (TCon (canonical_name, t.params))))
    in
    match body with
    | `Abstract -> sprintf "type %s" head
    | `Abstract_unsized -> sprintf "type %s : unsized" head
    | `Def body -> sprintf "type %s = %s" head body
  ;;
end

module Item = struct
  type t =
    | Value of Value.t
    | Type of Type_decl.t
    | Exception of Constructor.t
    | Module of
        { name : string
        ; implementation : Module_path.t option [@sexp.option]
        ; items : t list
        }
    | Module_alias of
        { name : string
        ; target : Module_path.t
        }
    | Module_type of
        { name : string
        ; body : module_type
        }
    | Module_functor of
        { name : string
        ; params : (string * Module_path.t * module_type) list
        ; result : module_type
        }
    | Functor of
        { name : string
        ; implementation : Module_path.t option [@sexp.option]
        ; params : (string * t list) list
        ; items : t list (** Of its result. *)
        }
    | Implicit_module of
        { name : string
        ; type_params : Type.arg list
        ; implicit_params : (string * Module_path.t * implicit_module_type) list
        ; body : implicit_module_type
        ; fallback : bool
        }

  and implicit_module_type =
    | Named of
        { name : Canonical_name.t
        ; with_types : Type.Implicit_with_type.t list
        }
    | Include_bundle of (Canonical_name.t * Type.Implicit_with_type.t list) list
    | Anonymous of module_type

  and module_type =
    | Sig of
        { self : Module_path.t
        ; items : t list
        }
    | Functor of
        { params : (string * Module_path.t * module_type) list
        ; result : module_type
        }
  [@@deriving sexp_of]
end

module Implicit_module_type = struct
  type t = Item.implicit_module_type =
    | Named of
        { name : Canonical_name.t
        ; with_types : Type.Implicit_with_type.t list
        }
    | Include_bundle of (Canonical_name.t * Type.Implicit_with_type.t list) list
    | Anonymous of Item.module_type
  [@@deriving sexp_of]
end

module Module_type = struct
  type t = Item.module_type =
    | Sig of
        { self : Module_path.t
        ; items : Item.t list
        }
    | Functor of
        { params : (string * Module_path.t * t) list
        ; result : t
        }
  [@@deriving sexp_of]
end

module Scope = struct
  module Module_entry = struct
    type t =
      | Alias of Module_path.t
      | Declared of
          { path : Module_path.t
          ; items : Item.t list option
          }

    let path = function
      | Alias path | Declared { path; _ } -> path
    ;;

    (* [None] for an alias, which may have any of its target's. *)
    let items = function
      | Alias _ -> None
      | Declared { items; _ } -> items
    ;;
  end

  type t =
    { path : Module_path.t option
    ; types : String.Set.t
    ; modules : Module_entry.t String.Map.t (** To their canonical paths. *)
    ; functors : Module_path.Set.t
    (** The paths of [modules] that are functors, whose members no path
        projects. *)
    ; binder : Module_path.segment list option
    (** Of the scope of a signature whose [path] is a [Self]: how what it
        describes is written (its module type's name, its functor parameter's,
        its functor's application), naming its members nothing in scope names. *)
    }

  let sig_items : Module_type.t -> Item.t list option = function
    | Sig { items; _ } -> Some items
    | Functor _ -> None
  ;;

  let create ?binder path (items : Item.t list) =
    let child name = Module_path.child path (Name name) in
    { path = Some path
    ; binder
    ; functors =
        List.filter_map items ~f:(function
          | Module_functor { name; _ } -> Some (child name)
          | Functor { name; implementation; _ } ->
            Some (Option.value implementation ~default:(child name))
          | Value _
          | Type _
          | Exception _
          | Module _
          | Module_alias _
          | Module_type _
          | Implicit_module _ -> None)
        |> Module_path.Set.of_list
    ; types =
        List.filter_map items ~f:(function
          | Type { name; _ } -> Some name
          | Value _
          | Exception _
          | Module _
          | Module_alias _
          | Module_type _
          | Module_functor _
          | Functor _
          | Implicit_module _ -> None)
        |> String.Set.of_list
    ; modules =
        List.filter_map items ~f:(function
          | Module { name; implementation; items } ->
            Some
              ( name
              , Module_entry.Declared
                  { path = Option.value implementation ~default:(child name)
                  ; items = Some items
                  } )
          | Module_alias { name; target } -> Some (name, Alias target)
          | Module_functor { name; result; _ } ->
            Some (name, Declared { path = child name; items = sig_items result })
          | Functor { name; implementation; _ } ->
            Some
              ( name
              , Declared
                  { path = Option.value implementation ~default:(child name)
                  ; items = None
                  } )
          | Implicit_module { name; body; _ } ->
            let items =
              match body with
              | Anonymous mty -> sig_items mty
              | Named _ | Include_bundle _ -> None
            in
            Some (name, Declared { path = child name; items })
          | Value _ | Type _ | Exception _ | Module_type _ -> None)
        |> String.Map.of_alist_reduce ~f:(fun _ last -> last)
    }
  ;;

  let of_params params =
    { path = None
    ; binder = None
    ; functors =
        List.filter_map params ~f:(fun (_, path, (body : Module_type.t)) ->
          match body with
          | Functor _ -> Some path
          | Sig _ -> None)
        |> Module_path.Set.of_list
    ; types = String.Set.empty
    ; modules =
        List.map params ~f:(fun (name, param_path, body) ->
          ( name
          , Module_entry.Declared { path = param_path; items = sig_items body }
          ))
        |> String.Map.of_alist_reduce ~f:(fun _ last -> last)
    }
  ;;

  (* [t] naming modules by their declarations only, as an alias's target is
     named: one alias named through another could name it through itself. *)
  let without_aliases t =
    { t with
      modules =
        Map.filter t.modules ~f:(function
          | Alias _ -> false
          | Declared _ -> true)
    }
  ;;

  (* The module [first], the first segment of a written path, names from the
     innermost of [enclosing] that has it, and the module path [rest] from it
     reaches, unless it projects from a functor, which has no members to. *)
  let is_functor enclosing path =
    List.exists enclosing ~f:(fun t -> Set.mem t.functors path)
  ;;

  let find_projected enclosing (first : Module_path.segment) rest =
    let%bind.Option path =
      List.find_map enclosing ~f:(fun t ->
        Map.find t.modules (Module_path.Segment.name first))
      |> Option.map ~f:Module_entry.path
    in
    let path =
      match first, Module_path.split_last path with
      | Apply (_, args), Some (enclosing, last) ->
        Module_path.child enclosing (Apply (last, args))
      | (Name _ | Struct_arg _ | Apply _), _ -> path
    in
    List.fold_until
      rest
      ~init:path
      ~f:(fun path segment ->
        if is_functor enclosing path
        then Stop None
        else Continue (Module_path.child path segment))
      ~finish:Option.some
  ;;

  let path_exn t = Option.value_exn t.path
  let canonical_name t name = Canonical_name.create (path_exn t) name

  (* Whether [written], resolved lexically from the innermost of [enclosing],
     names the type declared in module [target]. The type exists, so a walk
     reaching [target] succeeds, even for the builtins, which are not items. *)
  let resolves enclosing (written : Module_path.segment list) ~target =
    let is_target t = Option.equal Module_path.equal t.path (Some target) in
    match written with
    | [] -> false
    | [ last ] ->
      List.find enclosing ~f:(fun t ->
        is_target t || Set.mem t.types (Module_path.Segment.name last))
      |> Option.exists ~f:is_target
    | first :: rest ->
      find_projected enclosing first (List.drop_last_exn rest)
      |> Option.exists ~f:(fun path ->
        Module_path.equal path target && not (is_functor enclosing path))
  ;;

  (* The program's scopes are within the prelude, never inside its modules, so a
     prelude type is named by its full path within it, unless the program
     shadows the path's first name, then from the root, unless a root module (of
     the outermost scope) does. *)
  let prelude_name enclosing ~kind path =
    Module_path.to_string_hum
      path
      ~shadowed:(fun kind name ->
        List.exists enclosing ~f:(fun t ->
          match kind with
          | `Type -> Set.mem t.types name
          | `Module -> Map.mem t.modules name))
      ~root_modules:(Map.key_set (List.last_exn enclosing).modules)
      ~kind
  ;;

  (* Whether [items] (all of an alias's, if [None]) have the type of path
     [rest]. *)
  let rec declares
    (items : Item.t list option)
    (rest : Module_path.segment list)
    =
    match items, rest with
    | None, _ -> true
    | Some _, [] -> false
    | Some items, [ Name name ] ->
      List.exists items ~f:(function
        | Type decl -> String.equal decl.name name
        | _ -> false)
    | Some _, [ (Apply _ | Struct_arg _) ] -> false
    | Some items, sub :: rest ->
      List.exists items ~f:(fun (item : Item.t) ->
        match item, sub with
        | Module { name; items = sub_items; _ }, Name sub ->
          String.equal name sub && declares (Some sub_items) rest
        | Module_alias { name; _ }, Name sub -> String.equal name sub
        | Module_functor { name; result; _ }, Apply (functor_, _) ->
          String.equal name (Module_path.Segment.name functor_)
          && declares (sig_items result) rest
        | Functor { name; items = result; _ }, Apply (functor_, _) ->
          String.equal name (Module_path.Segment.name functor_)
          && declares (Some result) rest
        | _ -> false)
  ;;

  let rec is_bound_self enclosing (path : Module_path.t) =
    List.exists enclosing ~f:(fun t ->
      Option.exists t.path ~f:(fun scope_path ->
        Module_path.is_prefix path ~prefix:scope_path)
      || Map.exists t.modules ~f:(fun entry ->
        Module_path.is_prefix path ~prefix:(Module_entry.path entry)))

  and is_nameable enclosing (path : Module_path.t) =
    let via_enclosing =
      List.exists enclosing ~f:(fun t ->
        Option.exists t.path ~f:(fun scope_path ->
          match Module_path.chop_prefix path ~prefix:scope_path with
          | Some rest -> List.for_all rest ~f:(segment_is_nameable enclosing)
          | None -> false)
        || Map.exists t.modules ~f:(fun entry ->
          match
            Module_path.chop_prefix path ~prefix:(Module_entry.path entry)
          with
          | Some rest -> List.for_all rest ~f:(segment_is_nameable enclosing)
          | None -> false))
    in
    via_enclosing
    || ((match path.root with
         | Prelude | Program -> true
         | Self _ -> is_bound_self enclosing path
         | Local _ -> false)
        && List.for_all path.segments ~f:(segment_is_nameable enclosing))

  and segment_is_nameable enclosing = function
    | Module_path.Segment.Name _ -> true
    | Apply (functor_, args) ->
      segment_is_nameable enclosing functor_
      && List.for_all args ~f:(is_nameable enclosing)
    | Struct_arg _ -> false
  ;;

  let declares_in_enclosing enclosing ({ Canonical_name.module_; name } as _cn) =
    is_nameable enclosing module_
    && List.exists enclosing ~f:(fun t ->
      (Option.equal Module_path.equal t.path (Some module_)
       && Set.mem t.types name)
      || Map.exists t.modules ~f:(fun entry ->
        let module_path = Module_entry.path entry in
        let items = Module_entry.items entry in
        (match Module_path.chop_prefix module_ ~prefix:module_path with
         | Some rest -> declares items (rest @ [ Name name ])
         | None -> false)
        ||
        match Module_path.split_last module_path with
        | Some (parent, mod_seg) ->
          (match Module_path.chop_prefix module_ ~prefix:parent with
           | Some (Apply (f_seg, _) :: rest)
             when Module_path.Segment.equal f_seg mod_seg ->
             declares items (rest @ [ Name name ])
           | _ -> false)
        | None -> false))
  ;;

  (* [path], a [Self]'s or in a functor's result, written through the binder of
     the innermost signature around it. *)
  let through_binder enclosing (path : Module_path.t) =
    List.find_map enclosing ~f:(fun t ->
      let%bind.Option binder = t.binder in
      let%bind.Option scope_path = t.path in
      let%map.Option rest = Module_path.chop_prefix path ~prefix:scope_path in
      binder @ rest)
  ;;

  let rec segments_name enclosing segments =
    String.concat ~sep:"." (List.map segments ~f:(segment_name enclosing))

  and segment_name enclosing : Module_path.segment -> string = function
    | Name name -> name
    | Struct_arg (name, i) -> sprintf "%s#%d" name (i + 1)
    | Apply (functor_, args) ->
      segment_name enclosing functor_
      ^ String.concat
          (List.map args ~f:(fun arg ->
             "(" ^ module_arg_name enclosing arg ^ ")"))

  and names_target enclosing target (written : Module_path.segment list) =
    match written with
    | [] -> false
    | first :: rest ->
      find_projected enclosing first rest
      |> Option.exists ~f:(Module_path.equal target)

  (* The shortest suffix of the canonical module path [target] naming it from
     the innermost of [enclosing], else its root path. *)
  and module_name enclosing (target : Module_path.t) =
    match
      List.findi target.segments ~f:(fun _ segment ->
        match segment with
        | Apply _ -> true
        | Name _ | Struct_arg _ -> false)
    with
    | Some (i, Apply (functor_, args)) ->
      String.concat
        ~sep:"."
        ((module_name
            enclosing
            { target with
              segments = List.take target.segments i @ [ functor_ ]
            }
          ^ String.concat
              (List.map args ~f:(fun arg ->
                 "(" ^ module_arg_name enclosing arg ^ ")")))
         :: List.map
              (List.drop target.segments (i + 1))
              ~f:(segment_name enclosing))
    | Some (_, (Name _ | Struct_arg _)) | None ->
      let length = List.length target.segments in
      List.init length ~f:(fun dropped ->
        List.drop target.segments (length - 1 - dropped))
      |> List.find ~f:(names_target enclosing target)
      |> (fun written ->
           Option.first_some written (through_binder enclosing target))
      |> Option.value_map
           ~default:("." ^ segments_name enclosing target.segments)
           ~f:(segments_name enclosing)

  and self_module_name enclosing (target : Module_path.t) =
    match
      List.findi target.segments ~f:(fun _ segment ->
        match segment with
        | Apply _ -> true
        | Name _ | Struct_arg _ -> false)
    with
    | Some (i, Apply (functor_, args)) ->
      String.concat
        ~sep:"."
        ((self_module_name
            enclosing
            { target with
              segments = List.take target.segments i @ [ functor_ ]
            }
          ^ String.concat
              (List.map args ~f:(fun arg ->
                 "(" ^ module_arg_name enclosing arg ^ ")")))
         :: List.map
              (List.drop target.segments (i + 1))
              ~f:(segment_name enclosing))
    | Some (_, (Name _ | Struct_arg _)) | None ->
      let candidates =
        List.concat_map enclosing ~f:(fun t ->
          Map.to_alist t.modules
          |> List.filter_map ~f:(fun (name, entry) ->
            Module_path.chop_prefix target ~prefix:(Module_entry.path entry)
            |> Option.map ~f:(fun rest -> Module_path.Segment.Name name :: rest)))
        |> List.stable_sort
             ~compare:(Comparable.lift Int.compare ~f:List.length)
      in
      (match List.find candidates ~f:(names_target enclosing target) with
       | Some written -> segments_name enclosing written
       | None -> unbound_self_name enclosing ~kind:`Module target)

  and unbound_self_name enclosing ~kind (path : Module_path.t) =
    match through_binder enclosing path with
    | Some written -> segments_name enclosing written
    | None -> Module_path.to_string_hum ~kind path

  (* A functor application's argument, named where the application is. *)
  and module_arg_name enclosing (arg : Module_path.t) =
    match arg.root with
    | Prelude -> prelude_name enclosing ~kind:`Module arg
    | Program -> module_name enclosing arg
    | Self _ -> self_module_name enclosing arg
    | Local _ -> Module_path.to_string_hum ~kind:`Module arg
  ;;

  let count_applications segments =
    List.count segments ~f:(function
      | Module_path.Segment.Apply _ -> true
      | Name _ | Struct_arg _ -> false)
  ;;

  let through_modules enclosing (path : Module_path.t) ~target =
    List.concat_map enclosing ~f:(fun t ->
      Map.to_alist t.modules
      |> List.concat_map ~f:(fun (name, entry) ->
        let module_path = Module_entry.path entry in
        let items = Module_entry.items entry in
        let direct =
          match Module_path.chop_prefix path ~prefix:module_path with
          | Some rest
            when Module_path.is_prefix target ~prefix:module_path
                 && declares items rest ->
            [ Module_path.Segment.Name name :: rest ]
          | Some _ | None -> []
        in
        let applied =
          match Module_path.split_last module_path with
          | Some (parent, mod_seg) ->
            (match Module_path.chop_prefix path ~prefix:parent with
             | Some (Apply (f_seg, args) :: rest)
               when Module_path.Segment.equal f_seg mod_seg
                    && declares items rest ->
               [ Module_path.Segment.Apply (Name name, args) :: rest ]
             | _ -> [])
          | None -> []
        in
        direct @ applied))
  ;;

  (* The shortest written path naming the type of full path [path]: a suffix of
     it, or through a module whose path is a prefix of it, eg. an alias, which
     is preferred to a functor application. *)
  let program_name enclosing (path : Module_path.t) =
    let target =
      Option.value_map (Module_path.split_last path) ~default:path ~f:fst
    in
    let through = through_modules enclosing path ~target in
    let length = List.length path.segments in
    List.init length ~f:(fun dropped ->
      List.drop path.segments (length - 1 - dropped))
    @ through
    |> List.stable_sort
         ~compare:
           (Comparable.lexicographic
              [ Comparable.lift Int.compare ~f:List.length
              ; Comparable.lift Int.compare ~f:count_applications
              ])
    |> List.find ~f:(resolves enclosing ~target)
    |> (fun written ->
         Option.first_some written (through_binder enclosing path))
    |> Option.value_map
         ~default:("." ^ segments_name enclosing path.segments)
         ~f:(segments_name enclosing)
  ;;

  let self_name enclosing (path : Module_path.t) =
    let target =
      Option.value_map (Module_path.split_last path) ~default:path ~f:fst
    in
    let length = List.length path.segments in
    let suffixes =
      List.init length ~f:(fun dropped ->
        List.drop path.segments (length - 1 - dropped))
    in
    let through = through_modules enclosing path ~target in
    suffixes @ through
    |> List.stable_sort
         ~compare:
           (Comparable.lexicographic
              [ Comparable.lift Int.compare ~f:List.length
              ; Comparable.lift Int.compare ~f:count_applications
              ])
    |> List.find ~f:(resolves enclosing ~target)
    |> Option.value_map
         ~default:(unbound_self_name enclosing ~kind:`Type path)
         ~f:(segments_name enclosing)
  ;;

  (* As written within the prelude, whose root its functor applications'
     arguments don't name. *)
  let rec within_prelude (path : Module_path.t) : Module_path.t =
    { root = Program
    ; segments = List.map path.segments ~f:within_prelude_segment
    }

  and within_prelude_segment : Module_path.segment -> Module_path.segment
    = function
    | Apply (functor_, args) -> Apply (functor_, List.map args ~f:within_prelude)
    | (Name _ | Struct_arg _) as segment -> segment
  ;;

  (* Whether [path] is in a prelude module whose items are printed. *)
  let in_printed_prelude enclosing (path : Module_path.t) =
    List.exists enclosing ~f:(fun t ->
      Option.exists t.path ~f:(fun scope_path ->
        Module_path.Root.equal scope_path.root Prelude
        && Module_path.is_prefix path ~prefix:scope_path))
  ;;

  let relative_name ~of_prelude enclosing canonical_name =
    let path = Canonical_name.path canonical_name in
    match path.root with
    | Prelude when of_prelude -> program_name enclosing (within_prelude path)
    | Prelude when in_printed_prelude enclosing path ->
      program_name enclosing path
    | Prelude -> prelude_name enclosing ~kind:`Type path
    | Program -> program_name enclosing path
    | Self _ -> self_name enclosing path
    | Local _ -> Module_path.to_string_hum ~kind:`Type path
  ;;

  let relative_module_name ~of_prelude enclosing (target : Module_path.t) =
    match target.root with
    | Prelude when of_prelude -> module_name enclosing (within_prelude target)
    | Prelude -> prelude_name enclosing ~kind:`Module target
    | Program -> module_name enclosing target
    | Self _ -> self_module_name enclosing target
    | Local _ -> Module_path.to_string_hum ~kind:`Module target
  ;;
end

let append_chunk lines chunk =
  match List.rev lines, chunk with
  | last :: before, first :: rest ->
    List.rev before @ ((last ^ " " ^ first) :: rest)
  | _ -> lines @ chunk
;;

(* A value's modality as written: access is the default's if its type crosses
   it, as no use observes it. *)
let value_modality
  { Value.stage; provenance; access; scheme; _ }
  ~crosses_access
  : Value_modality.Of_val.t
  =
  let crosses_access = crosses_access scheme in
  { modality =
      { stage
      ; provenance
      ; access =
          (if crosses_access then Value_modality.default.access else access)
      }
  ; crosses_access
  }
;;

(* The lines of a signature's [items]. Its [val]s written without a modality
   read back as [active]'s, if given (a [default %apply] before them, not
   written here), else as the language default's or, in an interface, as a
   [default %apply] written first if that saves writing modalities. *)
let rec block
  ?active
  ~of_prelude
  ~modes
  ?(interface = false)
  ?(polar = false)
  ?(in_module_type = false)
  ?crosses
  ?frame_ability
  ~crosses_access
  ~abbreviations
  enclosing
  items
  =
  let emitted =
    match active with
    | Some _ -> None
    | None when not interface -> None
    | None ->
      Value_modality.block_default
        (List.filter_map items ~f:(function
          | Item.Value value -> Some (value_modality value ~crosses_access)
          | _ -> None))
        ~base:Value_modality.default
  in
  let default =
    Option.first_some emitted active
    |> Option.value ~default:Value_modality.default
  in
  (match emitted with
   | None -> []
   | Some emitted ->
     if Value_modality.equal emitted Value_modality.const
     then [ "default %apply.Stag.Sig.const_vals" ]
     else (
       let atoms =
         Value_modality.atoms emitted
         |> List.map ~f:(sprintf "%S")
         |> String.concat ~sep:"; "
       in
       [ sprintf "default %%apply.(Stag.Sig.modality [%s])" atoms ]))
  @ List.concat_map
      items
      ~f:
        (lines
           ~default
           ~of_prelude
           ~modes
           ~interface
           ~polar
           ~in_module_type
           ?crosses
           ?frame_ability
           ~crosses_access
           ~abbreviations
           enclosing)

and lines
  ~default
  ~of_prelude
  ~modes
  ~interface
  ~polar
  ~in_module_type
  ?crosses
  ?frame_ability
  ~crosses_access
  ~abbreviations
  enclosing
  : Item.t -> _
  =
  let scope = List.hd_exn enclosing in
  let effective_abbreviations (name : Canonical_name.t) =
    if in_module_type
    then
      Scope.is_nameable enclosing name.module_
      && (abbreviations name || Scope.declares_in_enclosing enclosing name)
    else abbreviations name
  in
  let printed ?(declaration = false) ?(polar = false) ?(exact = false) f =
    let printer =
      Type.Printer.create
        ~polar
        ~exact
        ~type_name:(Scope.relative_name ~of_prelude enclosing)
        ~modes
        ~signature:(interface || in_module_type)
        ~unsized:(not declaration)
        ~declaration
        ~abbreviations:effective_abbreviations
        ?crosses
        ?frame_ability
        ~crosses_access
        ()
    in
    let line = f printer in
    let line = line ^ Type.Printer.where printer in
    line, Type.Printer.weak printer
  in
  let line ?declaration f =
    let line, _ = printed ?declaration f in
    [ line ]
  in
  let indented ?(in_module_type = in_module_type) enclosing items =
    List.map
      (block
         ~of_prelude
         ~modes
         ~interface
         ~polar
         ~in_module_type
         ?crosses
         ?frame_ability
         ~crosses_access
         ~abbreviations
         enclosing
         items)
      ~f:(fun line -> "  " ^ line)
  in
  (* [binder] is how what [body] describes is written: its [Self]'s members
     nothing in scope names are named through it. *)
  let rec module_type_body ~binder enclosing (body : Module_type.t) =
    match body with
    | Sig { self = _; items = [] } -> [ "sig end" ]
    | Sig { self; items } ->
      ("sig"
       :: indented
            ~in_module_type:true
            (Scope.create ~binder self items :: enclosing)
            items)
      @ [ "end" ]
    | Functor { params; result } ->
      functor_lines
        ~binder
        ~init:[ "functor" ]
        ~arrow:"->"
        enclosing
        params
        result
  (* A functor's parameters then its result, of the application of [binder]. *)
  and functor_lines ~binder ~init ~arrow enclosing params result =
    let param_chunks =
      List.mapi params ~f:(fun i (param, _param_self, param_body) ->
        let before = Scope.of_params (List.take params i) in
        let body_lines =
          module_type_body
            ~binder:[ Module_path.Segment.Name param ]
            (before :: enclosing)
            param_body
        in
        match body_lines with
        | [ single ] -> [ sprintf "(%s : %s)" param single ]
        | first :: rest ->
          let rest =
            match List.rev rest with
            | last :: middle -> List.rev ((last ^ ")") :: middle)
            | [] -> [ ")" ]
          in
          sprintf "(%s : %s" param first :: rest
        | [] -> [ sprintf "(%s : sig end)" param ])
    in
    let applied =
      let args = List.map params ~f:(fun (_, param_self, _) -> param_self) in
      match List.rev binder with
      | Module_path.Segment.Apply (functor_, before) :: outer ->
        List.rev (Module_path.Segment.Apply (functor_, before @ args) :: outer)
      | last :: outer ->
        List.rev (Module_path.Segment.Apply (last, args) :: outer)
      | [] -> []
    in
    let result_enclosing = Scope.of_params params :: enclosing in
    let result_lines =
      match module_type_body ~binder:applied result_enclosing result with
      | first :: rest -> (arrow ^ " " ^ first) :: rest
      | [] -> [ arrow ^ " sig end" ]
    in
    List.fold (param_chunks @ [ result_lines ]) ~init ~f:append_chunk
  in
  function
  | Value ({ name; mut_; scheme; _ } as value) when interface || in_module_type
    ->
    let exact = in_module_type || mut_ in
    let line, weak =
      (* An interface's [val] is matched by submoding, a module type's by
         equivalence, and a [mut] one is assigned too. *)
      printed ~polar:(polar && not exact) ~exact (fun printer ->
        let ty = Type.Printer.ty printer scheme in
        sprintf
          "val %s%s : %s%s"
          (if mut_ then "mut " else "")
          name
          ty
          (match
             Value_modality.written
               (value_modality value ~crosses_access)
               ~default
           with
           | [] -> ""
           | atoms -> " @@ " ^ String.concat ~sep:" " atoms))
    in
    (* A weak variable has no syntax: no interface gives its type. One fixed to
       a point prints as that constant, which reads back as it. *)
    [ (if interface && weak
       then sprintf "(* %s: weakly polymorphic, so annotate %s *)" line name
       else line)
    ]
  | Value { name; mut_; scheme; stage = _; provenance; access = _ } ->
    line (fun printer ->
      let external_ =
        match provenance with
        | External -> modes
        | Static | Gc -> false
      in
      let ty = Type.Printer.ty printer scheme ~atomic:external_ in
      sprintf
        "val %s%s : %s%s"
        (if mut_ then "mut " else "")
        name
        ty
        (if external_ then " @ external" else ""))
  | Type decl ->
    line ~declaration:true (fun printer ->
      Type_decl.to_string_hum
        printer
        decl
        ~canonical_name:(Scope.canonical_name scope decl.name))
  | Exception { name; args = [] } -> [ "exception " ^ name ]
  | Exception { name; args; modalities } ->
    line ~declaration:true (fun printer ->
      "exception " ^ constructor_args printer name args ~modalities ~params:[])
  | Module_alias { name; target } ->
    let alias_enclosing =
      match enclosing with
      | inner :: rest -> Scope.without_aliases inner :: rest
      | [] -> []
    in
    [ sprintf
        "module %s = %s"
        name
        (Scope.relative_module_name ~of_prelude alias_enclosing target)
    ]
  | Module_type { name; body } ->
    append_chunk
      [ sprintf "module type %s =" name ]
      (module_type_body ~binder:[ Name name ] enclosing body)
  | Module_functor { name; params; result } ->
    functor_lines
      ~binder:[ Name name ]
      ~init:[ "module " ^ name ]
      ~arrow:":"
      enclosing
      params
      result
  | Functor { name; implementation; params; items } ->
    let path =
      Option.value
        implementation
        ~default:(Module_path.child (Scope.path_exn scope) (Name name))
    in
    (* The parameters are named in the functor's scope, from those after them. *)
    let functor_scope ?binder ~before items =
      Scope.create
        ?binder
        path
        (List.map (List.take params before) ~f:(fun (name, items) ->
           Item.Module { name; implementation = None; items })
         @ items)
    in
    let result_scope =
      functor_scope
        ~binder:
          [ Apply
              ( Name name
              , List.map params ~f:(fun (param, _) ->
                  Module_path.child path (Name param)) )
          ]
        ~before:(List.length params)
        items
    in
    let params =
      List.mapi params ~f:(fun i (param, items) ->
        let enclosing =
          Scope.create (Module_path.child path (Name param)) items
          :: functor_scope ~before:i []
          :: enclosing
        in
        match items with
        | [] -> [ sprintf "(%s : sig end)" param ]
        | items ->
          (sprintf "(%s : sig" param :: indented enclosing items) @ [ "end)" ])
    in
    let result =
      match items with
      | [] -> [ ": sig end" ]
      | items ->
        (": sig" :: indented (result_scope :: enclosing) items) @ [ "end" ]
    in
    List.fold (params @ [ result ]) ~init:[ "module " ^ name ] ~f:append_chunk
  | Implicit_module { name; type_params; implicit_params; body; fallback } ->
    let printer =
      Type.Printer.create
        ~type_name:(Scope.relative_name ~of_prelude enclosing)
        ~modes
        ~signature:(interface || in_module_type)
        ~unsized:false
        ~abbreviations:effective_abbreviations
        ?crosses
        ?frame_ability
        ~crosses_access
        ()
    in
    let rel_name cn = Scope.relative_name ~of_prelude enclosing cn in
    let tparams_str =
      match type_params with
      | [] -> ""
      | params ->
        List.map params ~f:(Type.Printer.register_param printer)
        |> String.concat ~sep:", "
        |> sprintf " [%s]"
    in
    let render_imty ~binder imty =
      match (imty : Implicit_module_type.t) with
      | Named { name = cn; with_types } ->
        [ rel_name cn ^ Type.Printer.with_types printer with_types ]
      | Include_bundle [] -> [ "sig end" ]
      | Include_bundle includes ->
        ("sig"
         :: List.map includes ~f:(fun (cn, with_types) ->
           "  include "
           ^ rel_name cn
           ^ Type.Printer.with_types printer with_types))
        @ [ "end" ]
      | Anonymous mty -> module_type_body ~binder enclosing mty
    in
    let rec render_params acc = function
      | [] ->
        let body_lines =
          match render_imty ~binder:[ Name name ] body with
          | first :: rest -> (": " ^ first) :: rest
          | [] -> [ ": sig end" ]
        in
        let chunks = List.rev acc @ [ body_lines ] in
        List.fold
          chunks
          ~init:[ sprintf "implicit module %s%s" name tparams_str ]
          ~f:append_chunk
      | (param_name, param_self, param_imty) :: rest ->
        let param_lines =
          match render_imty ~binder:[ Name param_name ] param_imty with
          | [ single ] -> [ sprintf "{%s : %s}" param_name single ]
          | first :: rest_lines ->
            let rest_lines =
              match List.rev rest_lines with
              | last :: middle -> List.rev ((last ^ "}") :: middle)
              | [] -> [ "}" ]
            in
            sprintf "{%s : %s" param_name first :: rest_lines
          | [] -> [ sprintf "{%s : sig end}" param_name ]
        in
        Type.Printer.with_self_prefix
          printer
          ~prefix:param_self
          ~param:(Some param_name)
          ~f:(fun () -> render_params (param_lines :: acc) rest)
    in
    let lines = render_params [] implicit_params in
    if fallback then append_chunk lines [ "[@@implicit.fallback]" ] else lines
  | Module { name; implementation = _; items = [] } ->
    [ sprintf "module %s : sig end" name ]
  | Module { name; implementation; items } ->
    let path =
      Option.value
        implementation
        ~default:(Module_path.child (Scope.path_exn scope) (Name name))
    in
    let enclosing = Scope.create path items :: enclosing in
    (sprintf "module %s : sig" name :: indented enclosing items) @ [ "end" ]
;;

type t = Item.t list [@@deriving sexp_of]

(* Whether the type of canonical name [name] is declared by [t], so can be named
   where [t] is. *)
let declares_type t name =
  let rec declares
    (items : Item.t list)
    (module_ : Module_path.segment list)
    name
    =
    match module_ with
    | [] ->
      List.exists items ~f:(function
        | Type decl -> String.equal decl.name name
        | _ -> false)
    | Name sub :: rest ->
      List.exists items ~f:(function
        | Module { name = name'; implementation = None; items } ->
          String.equal name' sub && declares items rest name
        | _ -> false)
    | (Apply _ | Struct_arg _) :: _ -> false
  in
  let { Canonical_name.module_; name } = name in
  match module_.root with
  | Prelude -> true
  | Program -> declares t module_.segments name
  | Self _ | Local _ -> false
;;

let to_string_hum
  ?(of_prelude = false)
  ?(modes = false)
  ?(crosses_access = fun _ -> false)
  t
  =
  Timings.record Signature (fun () ->
    block
      ~of_prelude
      ~modes
      ~crosses_access
      ~abbreviations:(declares_type t)
      [ Scope.create (Module_path.program []) t ]
      t
    |> List.map ~f:(fun line -> line ^ "\n")
    |> String.concat)
;;

let declared_name : Item.t -> Item_namespace.Name.t = function
  | Value { name; _ } -> Value, name
  | Type decl -> Type, decl.name
  | Exception { name; _ } -> Exception, name
  | Module { name; _ }
  | Module_alias { name; _ }
  | Module_functor { name; _ }
  | Functor { name; _ }
  | Implicit_module { name; _ } -> Module, name
  | Module_type { name; _ } -> Module_type, name
;;

let interface_lines
  ?(only = Fn.const true)
  ?(abbreviation = Fn.const true)
  ?(of_prelude = false)
  ?active_default
  ?(polar = true)
  ?crosses
  ?frame_ability
  ?(crosses_access = fun _ -> false)
  t
  ~path
  =
  let rec find items ~enclosing ~prefix = function
    | [] -> Some (items, enclosing)
    | name :: rest ->
      List.find_map items ~f:(function
        | Item.Module { name = name'; implementation = None; items }
          when String.equal name name' ->
          let prefix = Module_path.child prefix (Name name) in
          find
            items
            ~enclosing:(Scope.create prefix items :: enclosing)
            ~prefix
            rest
        | _ -> None)
  in
  match path with
  | [] -> None
  | _ :: _ ->
    let root = Module_path.program [] in
    find t ~enclosing:[ Scope.create root t ] ~prefix:root path
    |> Option.map ~f:(fun (items, enclosing) ->
      block
        ?active:active_default
        ~of_prelude
        ~modes:true
        ~interface:true
        ~polar
        ?crosses
        ?frame_ability
        ~crosses_access
        ~abbreviations:(fun type_name ->
          declares_type t type_name && abbreviation type_name)
        enclosing
        (List.filter items ~f:only))
;;

let interface_to_string_hum
  ?of_prelude
  ?polar
  ?crosses
  ?frame_ability
  ?crosses_access
  t
  ~path
  =
  interface_lines
    ?of_prelude
    ?polar
    ?crosses
    ?frame_ability
    ?crosses_access
    t
    ~path
  |> Option.map ~f:(fun lines ->
    List.map lines ~f:(fun line -> line ^ "\n") |> String.concat)
;;
