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
    [@@deriving sexp_of]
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
      | Abstract -> None
      | Variant [] -> Some "|"
      | Variant constructors ->
        List.map constructors ~f:(fun { name; args; modalities } ->
          match args with
          | [] -> name
          | args ->
            constructor_args printer name args ~modalities ~params:t.params)
        |> String.concat ~sep:" | "
        |> Some
      | Record fields ->
        List.map fields ~f:(fun { name; ty = field; modality } ->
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
        |> sprintf "{ %s }"
        |> Some
      | Alias body ->
        Some
          (Type.Printer.recursive
             printer
             body
             ~name:(ty (TCon (canonical_name, t.params))))
    in
    match body with
    | None -> sprintf "type %s" head
    | Some body -> sprintf "type %s = %s" head body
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
        ; lines : string list (** Of [module type name = ...], printed. *)
        }
    | Functor of
        { name : string
        ; implementation : Module_path.t option [@sexp.option]
        ; params : (string * t list) list
        ; items : t list (** Of its result. *)
        }
  [@@deriving sexp_of]
end

module Scope = struct
  type t =
    { path : Module_path.t
    ; types : String.Set.t
    ; modules : (Module_path.t * Item.t list option) String.Map.t
    (** To their canonical paths, and their items, unless aliases. *)
    }

  let create path (items : Item.t list) =
    let child name = Module_path.child path (Name name) in
    { path
    ; types =
        List.filter_map items ~f:(function
          | Type { name; _ } -> Some name
          | Value _
          | Exception _
          | Module _
          | Module_alias _
          | Module_type _
          | Functor _ -> None)
        |> String.Set.of_list
    ; modules =
        List.filter_map items ~f:(function
          | Module { name; implementation; items } ->
            Some
              ( name
              , (Option.value implementation ~default:(child name), Some items)
              )
          | Module_alias { name; target } -> Some (name, (target, None))
          | Functor { name; implementation; _ } ->
            Some
              (name, (Option.value implementation ~default:(child name), None))
          | Value _ | Type _ | Exception _ | Module_type _ -> None)
        |> String.Map.of_alist_reduce ~f:(fun _ last -> last)
    }
  ;;

  let canonical_name t name =
    Canonical_name.to_string (Canonical_name.create t.path name)
  ;;

  (* Whether [written], resolved lexically from the innermost of [enclosing],
     names the type declared in module [target]. The type exists, so a walk
     reaching [target] succeeds, even for the builtins, which are not items. *)
  let resolves enclosing (written : Module_path.segment list) ~target =
    let is_target t = Module_path.equal t.path target in
    match written with
    | [] -> false
    | [ last ] ->
      List.find enclosing ~f:(fun t ->
        is_target t || Set.mem t.types (Module_path.Segment.name last))
      |> Option.exists ~f:is_target
    | first :: rest ->
      List.find_map enclosing ~f:(fun t ->
        Map.find t.modules (Module_path.Segment.name first))
      |> Option.exists ~f:(fun (path, _) ->
        let path =
          match first, Module_path.split_last path with
          | Apply (_, args), Some (enclosing, last) ->
            Module_path.child enclosing (Apply (last, args))
          | (Name _ | Struct_arg _ | Sig_stub _ | Apply _), _ -> path
        in
        Module_path.equal
          (Module_path.append path (List.drop_last_exn rest))
          target)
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
    | Some _, [ (Apply _ | Struct_arg _ | Sig_stub _) ] -> false
    | Some items, sub :: rest ->
      List.exists items ~f:(fun (item : Item.t) ->
        match item, sub with
        | Module { name; items = sub_items; _ }, Name sub ->
          String.equal name sub && declares (Some sub_items) rest
        | Module_alias { name; _ }, Name sub -> String.equal name sub
        | Functor { name; items = result; _ }, Apply (functor_, _) ->
          String.equal name (Module_path.Segment.name functor_)
          && declares (Some result) rest
        | _ -> false)
  ;;

  let rec segments_name enclosing segments =
    String.concat ~sep:"." (List.map segments ~f:(segment_name enclosing))

  and segment_name enclosing : Module_path.segment -> string = function
    | Name name | Sig_stub (name, _) -> name
    | Struct_arg (name, i) -> sprintf "%s#%d" name (i + 1)
    | Apply (functor_, args) ->
      segment_name enclosing functor_
      ^ String.concat
          (List.map args ~f:(fun arg ->
             "(" ^ module_arg_name enclosing arg ^ ")"))

  (* The shortest suffix of the canonical module path [target] naming it from
     the innermost of [enclosing], else its root path. *)
  and module_name enclosing (target : Module_path.t) =
    match
      List.findi target.segments ~f:(fun _ segment ->
        match segment with
        | Apply _ -> true
        | Name _ | Struct_arg _ | Sig_stub _ -> false)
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
    | Some (_, (Name _ | Struct_arg _ | Sig_stub _)) | None ->
      let names_target (written : Module_path.segment list) =
        match written with
        | [] -> false
        | first :: rest ->
          List.find_map enclosing ~f:(fun t ->
            Map.find t.modules (Module_path.Segment.name first))
          |> Option.exists ~f:(fun (module_path, _) ->
            Module_path.equal (Module_path.append module_path rest) target)
      in
      let length = List.length target.segments in
      List.init length ~f:(fun dropped ->
        List.drop target.segments (length - 1 - dropped))
      |> List.find ~f:names_target
      |> Option.value_map
           ~default:("." ^ segments_name enclosing target.segments)
           ~f:(segments_name enclosing)

  (* A functor application's argument, named where the application is. *)
  and module_arg_name enclosing (arg : Module_path.t) =
    match arg.root with
    | Prelude -> prelude_name enclosing ~kind:`Module arg
    | Program -> module_name enclosing arg
  ;;

  let count_applications segments =
    List.count segments ~f:(function
      | Module_path.Segment.Apply _ -> true
      | Name _ | Struct_arg _ | Sig_stub _ -> false)
  ;;

  (* The shortest written path naming the type of full path [path]: a suffix of
     it, or through a module whose path is a prefix of it, eg. an alias, which
     is preferred to a functor application. *)
  let program_name enclosing (path : Module_path.t) =
    let target =
      Option.value_map (Module_path.split_last path) ~default:path ~f:fst
    in
    let through_modules =
      List.concat_map enclosing ~f:(fun t ->
        Map.to_alist t.modules
        |> List.filter_map ~f:(fun (name, (module_path, items)) ->
          match Module_path.chop_prefix path ~prefix:module_path with
          | Some rest
            when Module_path.is_prefix target ~prefix:module_path
                 && declares items rest ->
            Some (Module_path.Segment.Name name :: rest)
          | Some _ | None -> None))
    in
    let length = List.length path.segments in
    List.init length ~f:(fun dropped ->
      List.drop path.segments (length - 1 - dropped))
    @ through_modules
    |> List.stable_sort
         ~compare:
           (Comparable.lexicographic
              [ Comparable.lift Int.compare ~f:List.length
              ; Comparable.lift Int.compare ~f:count_applications
              ])
    |> List.find ~f:(resolves enclosing ~target)
    |> Option.value_map
         ~default:("." ^ segments_name enclosing path.segments)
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
    | (Name _ | Struct_arg _ | Sig_stub _) as segment -> segment
  ;;

  (* Whether [path] is in a prelude module whose items are printed. *)
  let in_printed_prelude enclosing (path : Module_path.t) =
    List.exists enclosing ~f:(fun t ->
      Module_path.Root.equal t.path.root Prelude
      && Module_path.is_prefix path ~prefix:t.path)
  ;;

  let relative_name ~of_prelude enclosing canonical_name =
    let path = Canonical_name.path (Canonical_name.of_string canonical_name) in
    match path.root with
    | Prelude when of_prelude -> program_name enclosing (within_prelude path)
    | Prelude when in_printed_prelude enclosing path ->
      program_name enclosing path
    | Prelude -> prelude_name enclosing ~kind:`Type path
    | Program -> program_name enclosing path
  ;;

  let relative_module_name ~of_prelude enclosing (target : Module_path.t) =
    match target.root with
    | Prelude when of_prelude -> module_name enclosing (within_prelude target)
    | Prelude -> prelude_name enclosing ~kind:`Module target
    | Program -> module_name enclosing target
  ;;
end

let value_modality_atoms
  ~(stage : Stag_mode.Stage.t)
  ~(provenance : Stag_mode.Provenance.t)
  ~(access : Stag_mode.Access.t)
  =
  let stage_atom =
    match stage with
    | Const -> [ "const" ]
    | Portable -> [ "portable" ]
    | Nonportable -> []
  in
  let default_provenance : Stag_mode.Provenance.t =
    match stage with
    | Const -> Static
    | Portable | Nonportable -> Gc
  in
  let provenance_atom =
    if Stag_mode.Provenance.equal provenance default_provenance
    then []
    else (
      match provenance with
      | Static -> [ "static" ]
      | Gc -> [ "gc" ]
      | External -> [ "external" ])
  in
  let access_atom =
    match access with
    | Writable -> []
    | Read_only -> [ "read_only" ]
  in
  stage_atom @ provenance_atom @ access_atom
;;

let value_modality ~stage ~provenance ~access =
  match value_modality_atoms ~stage ~provenance ~access with
  | [] -> ""
  | atoms -> " @@ " ^ String.concat ~sep:" " atoms
;;

let rec lines
  ~of_prelude
  ~modes
  ?(interface = false)
  ?unprintable
  ?crosses
  ~crosses_access
  ~abbreviations
  enclosing
  : Item.t -> _
  =
  let scope = List.hd_exn enclosing in
  let printed ?(declaration = false) f =
    let printer =
      Type.Printer.create
        ~type_name:(Scope.relative_name ~of_prelude enclosing)
        ~modes
        ~declaration
        ~abbreviations
        ?crosses
        ~crosses_access
        ()
    in
    let line = f printer in
    let line = line ^ Type.Printer.where printer in
    line, Type.Printer.weak printer, Type.Printer.unprintable_interface printer
  in
  let line ?declaration f =
    let line, _, _ = printed ?declaration f in
    [ line ]
  in
  function
  | Value { name; mut_; scheme; stage; provenance; access } when interface ->
    let line, weak, unprintable_item =
      printed (fun printer ->
        let ty = Type.Printer.ty printer scheme in
        sprintf
          "val %s%s : %s%s"
          (if mut_ then "mut " else "")
          name
          ty
          (value_modality
             ~stage
             ~provenance
             ~access:(if crosses_access scheme then Writable else access)))
    in
    if unprintable_item
    then
      Option.iter unprintable ~f:(fun errors ->
        Queue.enqueue
          errors
          (sprintf
             "cannot print interface for %s: its type has presence-guarded or \
              row-bound constraints with no .stagi syntax yet (%s)"
             name
             line));
    (* A weak variable has no syntax: no interface gives its type. One fixed to
       a point prints as that constant, which reads back as it. *)
    [ (if weak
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
    [ sprintf
        "module %s = %s"
        name
        (Scope.relative_module_name ~of_prelude enclosing target)
    ]
  | Module_type { name = _; lines } -> lines
  | Functor { name; implementation; params; items } ->
    let path =
      Option.value
        implementation
        ~default:(Module_path.child scope.path (Name name))
    in
    let indented enclosing items =
      List.concat_map items ~f:(fun item ->
        List.map
          (lines
             ~of_prelude
             ~modes
             ~interface
             ?crosses
             ~crosses_access
             ~abbreviations
             enclosing
             item)
          ~f:(fun line -> "  " ^ line))
    in
    (* The parameters are named in the functor's scope, from those after them. *)
    let functor_scope ~before items =
      Scope.create
        path
        (List.map (List.take params before) ~f:(fun (name, items) ->
           Item.Module { name; implementation = None; items })
         @ items)
    in
    let result_scope = functor_scope ~before:(List.length params) items in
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
    let append lines chunk =
      match List.rev lines, chunk with
      | last :: before, first :: rest ->
        List.rev before @ ((last ^ " " ^ first) :: rest)
      | _ -> lines @ chunk
    in
    let result =
      match items with
      | [] -> [ ": sig end" ]
      | items ->
        (": sig" :: indented (result_scope :: enclosing) items) @ [ "end" ]
    in
    List.fold (params @ [ result ]) ~init:[ "module " ^ name ] ~f:append
  | Module { name; implementation = _; items = [] } ->
    [ sprintf "module %s : sig end" name ]
  | Module { name; implementation; items } ->
    let path =
      Option.value
        implementation
        ~default:(Module_path.child scope.path (Name name))
    in
    let enclosing = Scope.create path items :: enclosing in
    (sprintf "module %s : sig" name
     :: List.concat_map items ~f:(fun item ->
       List.map
         (lines
            ~of_prelude
            ~modes
            ~interface
            ?unprintable
            ?crosses
            ~crosses_access
            ~abbreviations
            enclosing
            item)
         ~f:(fun line -> "  " ^ line)))
    @ [ "end" ]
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
    | (Apply _ | Struct_arg _ | Sig_stub _) :: _ -> false
  in
  let { Canonical_name.module_; name } = Canonical_name.of_string name in
  match module_.root with
  | Prelude -> true
  | Program -> declares t module_.segments name
;;

let to_string_hum
  ?(of_prelude = false)
  ?(modes = false)
  ?(crosses_access = fun _ -> false)
  t
  =
  Timings.record Signature (fun () ->
    List.concat_map
      t
      ~f:
        (lines
           ~of_prelude
           ~modes
           ~crosses_access
           ~abbreviations:(declares_type t)
           [ Scope.create (Module_path.program []) t ])
    |> List.map ~f:(fun line -> line ^ "\n")
    |> String.concat)
;;

let declared_name : Item.t -> Item_namespace.Name.t = function
  | Value { name; _ } -> Value, name
  | Type decl -> Type, decl.name
  | Exception { name; _ } -> Exception, name
  | Module { name; _ } | Module_alias { name; _ } | Functor { name; _ } ->
    Module, name
  | Module_type { name; _ } -> Module_type, name
;;

let interface_lines
  ?(only = Fn.const true)
  ?(abbreviation = Fn.const true)
  ?crosses
  ?(crosses_access = fun _ -> false)
  t
  ~name
  =
  List.find_map t ~f:(function
    | Item.Module { name = name'; implementation = None; items }
      when String.equal name name' ->
      let enclosing =
        [ Scope.create (Module_path.program [ Name name ]) items
        ; Scope.create (Module_path.program []) t
        ]
      in
      let unprintable = Queue.create () in
      let printed =
        List.filter items ~f:only
        |> List.concat_map
             ~f:
               (lines
                  ~of_prelude:false
                  ~modes:true
                  ~interface:true
                  ~unprintable
                  ?crosses
                  ~crosses_access
                  ~abbreviations:(fun type_name ->
                    declares_type t type_name && abbreviation type_name)
                  enclosing)
      in
      Some
        (if Queue.is_empty unprintable
         then Ok printed
         else Error (Queue.to_list unprintable))
    | _ -> None)
;;

let interface_to_string_hum ?crosses ?crosses_access t ~name =
  interface_lines ?crosses ?crosses_access t ~name
  |> Option.map
       ~f:
         (Result.map ~f:(fun lines ->
            List.map lines ~f:(fun line -> line ^ "\n") |> String.concat))
;;
