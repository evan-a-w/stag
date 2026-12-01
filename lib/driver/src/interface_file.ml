open! Import
module Interface = Stag_syntax.Interface

module Correction = struct
  type t =
    { file : Source_file.t
    ; corrected : string
    ; stale : Loc.t list
    }
end

let block_text
  implementation
  ~module_name
  ~declared
  (block : Interface.Generated.t)
  =
  let only item =
    let namespace, name = Signature.declared_name item in
    match block.name with
    | Some block_name -> String.equal name block_name.txt
    | None -> not (Set.mem declared (namespace ^ " " ^ name))
  in
  Signature.interface_lines implementation ~name:module_name ~only
  |> Option.map ~f:(fun lines ->
    Interface.print_generated
      ~name:(Option.map block.name ~f:(fun name -> name.txt))
      ~lines)
;;

let correction implementation (file : Source_file.t) =
  let%bind.Option interface = Result.ok (Source_file.parse_interface file) in
  let%bind.Option module_name = Result.ok (Source_file.module_name file.path) in
  let blocks = Interface.generated interface in
  if List.is_empty blocks
  then None
  else (
    let written =
      List.filter_map interface ~f:(function
        | Item item -> Interface.declared_name item
        | Generated _ -> None)
    in
    let named =
      List.filter_map blocks ~f:(fun block -> block.name)
      |> List.concat_map ~f:(fun name ->
        List.map
          [ "value"; "type"; "exception"; "module"; "module type" ]
          ~f:(fun namespace -> namespace, name.txt))
    in
    let declared =
      List.map (written @ named) ~f:(fun (namespace, name) ->
        namespace ^ " " ^ name)
      |> String.Set.of_list
    in
    let%bind.Option replacements =
      List.map blocks ~f:(fun block ->
        let%map.Option text =
          block_text implementation ~module_name ~declared block
        in
        block, text)
      |> Option.all
    in
    let stale =
      List.filter
        replacements
        ~f:(fun ((block : Interface.Generated.t), text) ->
          let start = block.loc.start.#offset in
          let stop = block.loc.stop.#offset in
          not
            (String.equal
               (String.sub file.contents ~pos:start ~len:(stop - start))
               text))
    in
    if List.is_empty stale
    then None
    else (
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
            Buffer.add_string buffer text;
            block.loc.stop.#offset)
      in
      Buffer.add_string
        buffer
        (String.sub file.contents ~pos ~len:(String.length file.contents - pos));
      Some
        { Correction.file
        ; corrected = Buffer.contents buffer
        ; stale = List.map stale ~f:(fun (block, _) -> block.loc)
        }))
;;

let corrections ~files (checked : Typecheck.Checked.t) =
  List.filter_map files ~f:(fun (file : Source_file.t) ->
    if Source_file.is_interface file.path
    then correction checked.implementations file
    else None)
;;

let stale_diagnostic loc =
  Diagnostic.create
    ~loc
    "This [%%generated] block is out of date: its correction is written to the \
     .corrected file"
;;
