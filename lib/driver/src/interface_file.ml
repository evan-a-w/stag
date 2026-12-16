open! Import
module Interface = Stag_syntax.Interface

module Correction = struct
  type t =
    { file : Source_file.t
    ; corrected : string
    ; stale : Loc.t list
    }
end

(* The text of [loc] in [contents], with CRLF line ends read as LF. *)
let block_text contents (loc : Loc.t) =
  let start = loc.start.#offset in
  String.sub contents ~pos:start ~len:(loc.stop.#offset - start)
  |> String.substr_replace_all ~pattern:"\r\n" ~with_:"\n"
;;

let written interface =
  List.filter_map interface ~f:(function
    | Interface.Part.Item item -> Interface.declared_name item
    | Generated _ -> None)
  |> Item_namespace.Name.Set.of_list
;;

module Block = struct
  (* [active_default] is the modality of the [val]s written without one at its
     start, as its lines are to be printed: the [default %apply]s before it set
     it, and the blocks, whose lines start with none, keep it. *)
  type t =
    { block : Interface.Generated.t
    ; items : (Signature.Item.t list, Diagnostic.t) Result.t
    ; active_default : Value_modality.t
    }
end

let decl_path_names (path : Syntax.Decl_path.t) =
  match path with
  | Path p | Root p -> Syntax.Decl_path.Path.names p
  | Resolved _ | Resolved_module _ -> None
;;

let mode_atom_of_ctor_expr (expr : Syntax.Expr.t) =
  match expr.txt with
  | Construct ({ txt = path; _ }, []) ->
    (match decl_path_names path with
     | Some [ "Stag"; "Mode_expr"; "Atom"; ctor ]
     | Some [ "Mode_expr"; "Atom"; ctor ]
     | Some [ "Atom"; ctor ]
     | Some [ ctor ] -> Syntax.Mode_expr.Atom.of_constructor_name ctor
     | _ -> None)
  | _ -> None
;;

let modality_of_atoms ~loc atoms =
  if Syntax.Mode_expr.Atom.has_duplicate_axis atoms
  then None
  else
    Sig_val.modality (Located.create ~loc (Syntax.Mode_expr.Atoms atoms))
    |> Result.ok
;;

let modality_of_default_macro (macro : Syntax.Macro.t) =
  let of_var_path path =
    match decl_path_names path with
    | Some [ "Stag"; "Sig"; "const_vals" ] -> Some Value_modality.const
    | Some [ "Stag"; "Sig"; "id" ] -> Some Value_modality.default
    | _ -> None
  in
  match macro.txt with
  | Path { txt = path; _ } -> of_var_path path
  | Expr { txt = Var (path, annot); _ } when Syntax.Annot.is_none annot ->
    of_var_path path
  | Expr { txt = App ({ txt = Var (fn_path, annot); _ }, arg); loc }
    when Syntax.Annot.is_none annot ->
    (match decl_path_names fn_path with
     | Some [ "Stag"; "Sig"; "modality" ] ->
       let%bind.Option items = Stag_syntax.List_literal.expr_items arg in
       let%bind.Option atoms =
         List.map items ~f:(fun (item : Syntax.Expr.t) ->
           match item.txt with
           | Lit (String s) -> Syntax.Mode_expr.Atom.of_string s
           | _ -> None)
         |> Option.all
       in
       modality_of_atoms ~loc atoms
     | Some [ "Stag"; "Sig"; "default_modality" ] ->
       (match arg.txt with
        | Construct ({ txt = ctor_path; _ }, [ list_expr ]) ->
          (match decl_path_names ctor_path with
           | Some [ "Stag"; "Mode_expr"; "Atoms" ]
           | Some [ "Mode_expr"; "Atoms" ] ->
             let%bind.Option items =
               Stag_syntax.List_literal.expr_items list_expr
             in
             let%bind.Option atoms =
               List.map items ~f:mode_atom_of_ctor_expr |> Option.all
             in
             modality_of_atoms ~loc atoms
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | Expr _ -> None
;;

let default_after_item (item : Syntax.Module_type.Item.t) ~active =
  match item.txt with
  | Default_apply macro ->
    Option.value
      (modality_of_default_macro macro)
      ~default:Value_modality.default
  | Val _
  | Type _
  | Exception _
  | Module _
  | Module_alias _
  | Implicit_module _
  | Module_type _
  | Include _
  | Include_splice _
  | Apply _
  | Include_apply _
  | Apply_rest _ -> active
;;

(* For each block, the items of the module [items] it is to hold, or why it
   can't. *)
let blocks items interface ~written =
  let block_names =
    List.filter_map (Interface.generated interface) ~f:(fun block ->
      Option.map block.name ~f:(fun name -> name.txt))
  in
  let undeclared item = not (Set.mem written (Signature.declared_name item)) in
  let named name item =
    String.equal (snd (Signature.declared_name item)) name
  in
  let unnamed_seen = ref false in
  let block_items (block : Interface.Generated.t) =
    let error message = Error (Diagnostic.create ~loc:block.loc message) in
    match block.name with
    | None when !unnamed_seen ->
      error "An interface can have only one unnamed [%%generated] block"
    | None ->
      unnamed_seen := true;
      Ok
        (List.filter items ~f:(fun item ->
           undeclared item
           && not (List.exists block_names ~f:(fun name -> named name item))))
    | Some name ->
      if List.count block_names ~f:(String.equal name.txt) > 1
      then error (sprintf "Several [%%%%generated %s] blocks" name.txt)
      else if not (List.exists items ~f:(named name.txt))
      then
        error
          (sprintf
             "The implementation has no item named %s to generate"
             name.txt)
      else (
        match
          List.filter items ~f:(fun item ->
            named name.txt item && undeclared item)
        with
        | [] ->
          error
            (sprintf
               "Every item named %s is declared elsewhere in the interface"
               name.txt)
        | items -> Ok items)
  in
  List.folding_map
    interface
    ~init:Value_modality.default
    ~f:(fun active (part : Interface.Part.t) ->
      match part with
      | Item item -> default_after_item item ~active, None
      | Generated block ->
        ( active
        , Some
            { Block.block; items = block_items block; active_default = active }
        ))
  |> List.filter_opt
;;

let generated_concrete_types ~path items =
  let rec go ~module_path =
    List.concat_map ~f:(function
      | Signature.Item.Type { name; kind = Alias _ | Record _ | Variant _; _ }
        -> [ Canonical_name.create module_path name ]
      | Module { name; implementation; items = inner } ->
        let sub =
          Option.value
            implementation
            ~default:(Module_path.child module_path (Name name))
        in
        go ~module_path:sub inner
      | Functor { name; implementation; params; items = inner } ->
        let sub =
          Option.value
            implementation
            ~default:(Module_path.child module_path (Name name))
        in
        List.concat_map params ~f:(fun (param, param_items) ->
          go ~module_path:(Module_path.child sub (Name param)) param_items)
        @ go ~module_path:sub inner
      | Type { kind = Abstract | Abstract_unsized; _ }
      | Value _
      | Exception _
      | Module_alias _
      | Module_type _
      | Module_functor _
      | Implicit_module _ -> [])
  in
  Canonical_name.Set.of_list
    (go ~module_path:(Module_path.of_names Program path) items)
;;

let correction
  ~frame_ability
  ~(interface_crossing :
      ?generated:(Canonical_name.t -> bool)
      -> path:string list
      -> unit
      -> (Type.ty -> bool) * (Type.ty -> bool))
  implementation
  (file : Source_file.t)
  ~path
  =
  let rec module_items items = function
    | [] -> Some items
    | segment :: rest ->
      List.find_map items ~f:(function
        | Signature.Item.Module { name; implementation = None; items }
          when String.equal name segment -> module_items items rest
        | _ -> None)
  in
  match Source_file.parse_interface file, path with
  | Error _, _ | _, [] -> None, []
  | Ok interface, _ :: _ ->
    (match module_items implementation path with
     | None -> None, []
     | Some items ->
       let written = written interface in
       let blocks = blocks items interface ~written in
       let errors =
         List.filter_map blocks ~f:(fun block -> Result.error block.items)
       in
       let generated =
         List.concat_map blocks ~f:(fun block ->
           Result.ok block.items |> Option.value ~default:[])
       in
       let generated_types = generated_concrete_types ~path generated in
       let crosses, crosses_access =
         interface_crossing ~generated:(Set.mem generated_types) ~path ()
       in
       (* An alias is kept if the interface declares it, else expanded. *)
       let declared =
         Set.union
           written
           (Item_namespace.Name.Set.of_list
              (List.map generated ~f:Signature.declared_name))
       in
       let prefix = Module_path.of_names Program path in
       let abbreviation { Canonical_name.module_; name } =
         match Module_path.chop_prefix module_ ~prefix with
         | Some [] -> Set.mem declared (Type, name)
         | Some (Name sub :: _) -> Set.mem declared (Module, sub)
         | Some ((Apply _ | Struct_arg _) :: _) -> false
         | None -> true
       in
       let stale =
         List.filter_map
           blocks
           ~f:(fun { Block.block; items; active_default } ->
             let%bind.Option items = Result.ok items in
             let%bind.Option lines =
               Signature.interface_lines
                 implementation
                 ~path
                 ~only:(List.mem items ~equal:phys_equal)
                 ~active_default
                 ~abbreviation
                 ~crosses
                 ~frame_ability
                 ~crosses_access
             in
             let text =
               Interface.print_generated
                 ~name:(Option.map block.name ~f:(fun name -> name.txt))
                 ~lines
             in
             Option.some_if
               (not (String.equal (block_text file.contents block.loc) text))
               (block, text))
       in
       let correction =
         if List.is_empty stale || not (List.is_empty errors)
         then None
         else (
           let crlf = String.is_substring file.contents ~substring:"\r\n" in
           let buffer = Buffer.create (String.length file.contents) in
           let pos =
             List.fold
               stale
               ~init:0
               ~f:(fun pos ((block : Interface.Generated.t), text) ->
                 let start = block.loc.start.#offset in
                 Buffer.add_string
                   buffer
                   (String.sub file.contents ~pos ~len:(start - pos));
                 Buffer.add_string
                   buffer
                   (if crlf
                    then
                      String.substr_replace_all text ~pattern:"\n" ~with_:"\r\n"
                    else text);
                 block.loc.stop.#offset)
           in
           Buffer.add_string
             buffer
             (String.sub
                file.contents
                ~pos
                ~len:(String.length file.contents - pos));
           Some
             { Correction.file
             ; corrected = Buffer.contents buffer
             ; stale = List.map stale ~f:(fun (block, _) -> block.loc)
             })
       in
       correction, errors)
;;

let corrections ~files (checked : Typecheck.Checked.t) =
  let results =
    List.filter_map files ~f:(fun ((file : Source_file.t), path) ->
      Option.some_if
        (Source_file.is_interface file.path)
        (let implementation = Typecheck.Checked.implementation checked ~path in
         correction
           ~frame_ability:checked.frame_ability
           ~interface_crossing:checked.interface_crossing
           implementation
           file
           ~path))
  in
  List.filter_map results ~f:fst, List.concat_map results ~f:snd
;;

let stale_diagnostic loc =
  Diagnostic.create
    ~loc
    "This [%%generated] block is out of date: its correction is written to the \
     .corrected file"
;;

let print ?of_prelude ?polar (checked : Typecheck.Checked.t) ~path =
  let crosses, crosses_access = checked.interface_crossing ~path () in
  Signature.interface_to_string_hum
    ?of_prelude
    ?polar
    ~crosses
    ~frame_ability:checked.frame_ability
    ~crosses_access
    (Typecheck.Checked.implementation checked ~path)
    ~path
;;
