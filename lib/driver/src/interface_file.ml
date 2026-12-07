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

(* For each block, the items of the module [items] it is to hold, or why it
   can't. *)
let blocks items interface ~written =
  let blocks = Interface.generated interface in
  let block_names =
    List.filter_map blocks ~f:(fun block ->
      Option.map block.name ~f:(fun name -> name.txt))
  in
  let undeclared item = not (Set.mem written (Signature.declared_name item)) in
  let named name item =
    String.equal (snd (Signature.declared_name item)) name
  in
  let unnamed_seen = ref false in
  List.map blocks ~f:(fun (block : Interface.Generated.t) ->
    let error message =
      block, Error (Diagnostic.create ~loc:block.loc message)
    in
    match block.name with
    | None when !unnamed_seen ->
      error "An interface can have only one unnamed [%%generated] block"
    | None ->
      unnamed_seen := true;
      ( block
      , Ok
          (List.filter items ~f:(fun item ->
             undeclared item
             && not (List.exists block_names ~f:(fun name -> named name item))))
      )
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
        | items -> block, Ok items))
;;

let generated_concrete_types ~path items =
  let rec go ~module_path =
    List.concat_map ~f:(function
      | Signature.Item.Type { name; kind = Alias _ | Record _ | Variant _; _ }
        ->
        [ Canonical_name.create module_path name |> Canonical_name.to_string ]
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
      | Type { kind = Abstract; _ }
      | Value _ | Exception _ | Module_alias _ | Module_type _ -> [])
  in
  String.Set.of_list (go ~module_path:(Module_path.of_names Program path) items)
;;

let correction
  ~(interface_crossing :
      ?generated:(string -> bool)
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
         List.filter_map blocks ~f:(fun (_, result) -> Result.error result)
       in
       let generated =
         List.concat_map blocks ~f:(fun (_, result) ->
           Result.ok result |> Option.value ~default:[])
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
       let abbreviation canonical =
         let { Canonical_name.module_; name } =
           Canonical_name.of_string canonical
         in
         match Module_path.chop_prefix module_ ~prefix with
         | Some [] -> Set.mem declared (Type, name)
         | Some (Name sub :: _) -> Set.mem declared (Module, sub)
         | Some ((Apply _ | Struct_arg _ | Sig_stub _) :: _) -> false
         | None -> true
       in
       let stale =
         List.filter_map
           blocks
           ~f:(fun ((block : Interface.Generated.t), result) ->
             let%bind.Option items = Result.ok result in
             let%bind.Option lines =
               Signature.interface_lines
                 implementation
                 ~path
                 ~only:(List.mem items ~equal:phys_equal)
                 ~abbreviation
                 ~crosses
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

let print ?of_prelude (checked : Typecheck.Checked.t) ~path =
  let crosses, crosses_access = checked.interface_crossing ~path () in
  Signature.interface_to_string_hum
    ?of_prelude
    ~crosses
    ~crosses_access
    (Typecheck.Checked.implementation checked ~path)
    ~path
;;
