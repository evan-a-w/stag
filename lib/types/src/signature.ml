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
        ; implementation : string option [@sexp.option]
        ; items : t list
        }
    | Module_alias of
        { name : string
        ; target : string (** Canonical. *)
        }
    | Module_type of
        { name : string
        ; lines : string list (** Of [module type name = ...], printed. *)
        }
    | Functor of
        { name : string
        ; implementation : string option [@sexp.option]
        ; params : (string * t list) list
        ; items : t list (** Of its result. *)
        }
  [@@deriving sexp_of]
end

module Scope = struct
  type t =
    { path : string list (** Canonical. *)
    ; types : String.Set.t
    ; modules : (string list * Item.t list option) String.Map.t
    (** To their canonical paths, and their items, unless aliases. *)
    }

  let create path (items : Item.t list) =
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
          | Module { name; implementation = None; items } ->
            Some (name, (path @ [ name ], Some items))
          | Module { name; implementation = Some target; items } ->
            Some (name, (Dotted.split target, Some items))
          | Module_alias { name; target } ->
            Some (name, (Dotted.split target, None))
          | Functor { name; implementation; _ } ->
            Some
              ( name
              , ( Option.value_map
                    implementation
                    ~f:Dotted.split
                    ~default:(path @ [ name ])
                , None ) )
          | Value _ | Type _ | Exception _ | Module_type _ -> None)
        |> String.Map.of_alist_reduce ~f:(fun _ last -> last)
    }
  ;;

  let canonical_name t name = String.concat (t.path @ [ name ]) ~sep:"."

  (* Whether [written], resolved lexically from the innermost of [enclosing],
     names the type declared in module [target]. The type exists, so a walk
     reaching [target] succeeds, even for the builtins, which are not items. *)
  let resolves enclosing written ~target =
    let is_target t = [%equal: string list] t.path target in
    match written with
    | [] -> false
    | [ name ] ->
      List.find enclosing ~f:(fun t -> is_target t || Set.mem t.types name)
      |> Option.exists ~f:is_target
    | first :: rest ->
      List.find_map enclosing ~f:(fun t ->
        Map.find t.modules (Dotted.unapplied first))
      |> Option.exists ~f:(fun (path, _) ->
        let path =
          match Dotted.application first with
          | None -> path
          | Some (_, args) ->
            List.drop_last_exn path @ [ Dotted.apply (List.last_exn path) args ]
        in
        [%equal: string list] (path @ List.drop_last_exn rest) target)
  ;;

  (* The program's scopes are within the prelude, never inside its modules, so a
     prelude type is named by its full path within it, unless the program
     shadows the path's first name, then from the root, unless a root module (of
     the outermost scope) does. *)
  let prelude_name enclosing ~kind relative =
    Prelude_path.to_string_hum
      (Prelude_path.canonical relative)
      ~shadowed:(fun kind relative ->
        Prelude_path.shadowed kind relative ~has:(fun kind name ->
          List.exists enclosing ~f:(fun t ->
            match kind with
            | `Type -> Set.mem t.types name
            | `Module -> Map.mem t.modules name)))
      ~root_modules:(Map.key_set (List.last_exn enclosing).modules)
      ~kind
  ;;

  (* Whether [items] (all of an alias's, if [None]) have the type of path
     [rest]. *)
  let rec declares (items : Item.t list option) rest =
    match items, rest with
    | None, _ -> true
    | Some _, [] -> false
    | Some items, [ name ] ->
      List.exists items ~f:(function
        | Type decl -> String.equal decl.name name
        | _ -> false)
    | Some items, sub :: rest ->
      List.exists items ~f:(function
        | Module { name; items = sub_items; _ } when String.equal name sub ->
          declares (Some sub_items) rest
        | Module_alias { name; _ } -> String.equal name sub
        | Functor { name; items = result; _ } ->
          String.equal name (Dotted.unapplied sub)
          && Option.is_some (Dotted.application sub)
          && declares (Some result) rest
        | _ -> false)
  ;;

  (* The shortest suffix of the canonical module path [target] naming it from
     the innermost of [enclosing], else its root path. *)
  let rec module_name enclosing target =
    let path = Dotted.split target in
    match
      List.find_mapi path ~f:(fun i name ->
        Option.map (Dotted.application name) ~f:(fun application ->
          i, application))
    with
    | Some (i, (base, args)) ->
      String.concat
        ~sep:"."
        (Dotted.apply
           (module_name
              enclosing
              (String.concat ~sep:"." (List.take path i @ [ base ])))
           args
         :: List.drop path (i + 1))
      |> Dotted.map_args ~f:(module_arg_name enclosing)
    | None ->
      let names_target written =
        match written with
        | [] -> false
        | first :: rest ->
          List.find_map enclosing ~f:(fun t ->
            if Map.mem t.modules first
            then Some (t, Map.find_exn t.modules first)
            else None)
          |> Option.exists ~f:(fun (_, (module_path, _)) ->
            [%equal: string list] (module_path @ rest) path)
      in
      List.init (List.length path) ~f:(fun dropped ->
        List.drop path (List.length path - 1 - dropped))
      |> List.find ~f:names_target
      |> Option.value_map ~default:("." ^ target) ~f:(String.concat ~sep:".")

  (* A functor application's argument, named where the application is. *)
  and module_arg_name enclosing arg =
    match Prelude_path.relative arg with
    | Some relative -> prelude_name enclosing ~kind:`Module relative
    | None -> module_name enclosing arg
  ;;

  (* The shortest written path naming it: a suffix of its path, or through a
     module whose path is a prefix of it, eg. an alias, which is preferred to a
     functor application. *)
  let program_name enclosing canonical_name =
    let path = Dotted.split canonical_name in
    let target = List.drop_last_exn path in
    let through_modules =
      List.concat_map enclosing ~f:(fun t ->
        Map.to_alist t.modules
        |> List.filter_map ~f:(fun (name, (module_path, items)) ->
          let rest = List.drop path (List.length module_path) in
          if List.is_prefix target ~prefix:module_path ~equal:String.equal
             && declares items rest
          then Some (name :: rest)
          else None))
    in
    List.init (List.length path) ~f:(fun dropped ->
      List.drop path (List.length path - 1 - dropped))
    @ through_modules
    |> List.stable_sort
         ~compare:
           (Comparable.lexicographic
              [ Comparable.lift Int.compare ~f:List.length
              ; Comparable.lift
                  Int.compare
                  ~f:
                    (List.count ~f:(fun name ->
                       Option.is_some (Dotted.application name)))
              ])
    |> List.find ~f:(resolves enclosing ~target)
    |> Option.value_map
         ~default:("." ^ canonical_name)
         ~f:(String.concat ~sep:".")
    |> Dotted.map_args ~f:(module_arg_name enclosing)
  ;;

  (* As written within the prelude, whose root its functor applications'
     arguments don't name. *)
  let within_prelude name =
    Dotted.map_args name ~f:(fun arg ->
      Option.value (Prelude_path.relative arg) ~default:arg)
  ;;

  (* Whether [canonical_name] is in a prelude module whose items are printed. *)
  let in_printed_prelude enclosing canonical_name =
    let path = Dotted.split canonical_name in
    List.exists enclosing ~f:(fun t ->
      Option.is_some (Prelude_path.relative (String.concat t.path ~sep:"."))
      && List.is_prefix path ~prefix:t.path ~equal:String.equal)
  ;;

  let relative_name ~of_prelude enclosing canonical_name =
    match Prelude_path.relative canonical_name with
    | Some relative when of_prelude ->
      program_name enclosing (within_prelude relative)
    | Some _ when in_printed_prelude enclosing canonical_name ->
      program_name enclosing canonical_name
    | Some relative -> prelude_name enclosing ~kind:`Type relative
    | None -> program_name enclosing canonical_name
  ;;

  let relative_module_name ~of_prelude enclosing target =
    match Prelude_path.relative target with
    | Some relative when of_prelude ->
      module_name enclosing (within_prelude relative)
    | Some relative -> prelude_name enclosing ~kind:`Module relative
    | None -> module_name enclosing target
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
      match implementation with
      | Some path -> Dotted.split path
      | None -> scope.path @ [ name ]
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
          Scope.create (path @ [ param ]) items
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
      match implementation with
      | Some path -> Dotted.split path
      | None -> scope.path @ [ name ]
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
  let rec declares (items : Item.t list) = function
    | [] -> false
    | [ name ] ->
      List.exists items ~f:(function
        | Type decl -> String.equal decl.name name
        | _ -> false)
    | sub :: rest ->
      List.exists items ~f:(function
        | Module { name; implementation = None; items } ->
          String.equal name sub && declares items rest
        | _ -> false)
  in
  Option.is_some (Prelude_path.relative name) || declares t (Dotted.split name)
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
           [ Scope.create [] t ])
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
      let enclosing = [ Scope.create [ name ] items; Scope.create [] t ] in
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
