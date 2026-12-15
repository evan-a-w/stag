open! Import

let document_contents = lazy (In_channel.read_all "../../../docs/learn_stag.md")

let position_cmp (a : Lsp_types.Position.t) (b : Lsp_types.Position.t) =
  match Int.compare a.line b.line with
  | 0 -> Int.compare a.character b.character
  | c -> c
;;

let check_range ~context ~(text : Text.t) (range : Lsp_types.Range.t) failures =
  let lines = String.split_lines (Text.contents text) |> Array.of_list in
  let line_count = Array.length lines in
  let valid_pos (pos : Lsp_types.Position.t) =
    pos.line >= 0
    && pos.character >= 0
    &&
    if pos.line < line_count
    then pos.character <= String.length lines.(pos.line)
    else pos.line = line_count && pos.character = 0
  in
  if (not (valid_pos range.start))
     || (not (valid_pos range.end_))
     || position_cmp range.start range.end_ > 0
  then
    Queue.enqueue
      failures
      (sprintf
         "%s: invalid range %d:%d-%d:%d"
         context
         range.start.line
         range.start.character
         range.end_.line
         range.end_.character)
;;

let check_semantic_tokens ~context ~client ~file ~contents failures =
  let lines = String.split_lines contents |> Array.of_list in
  match
    Client.request
      client
      "textDocument/semanticTokens/full"
      (Client.text_document client file)
  with
  | None ->
    Queue.enqueue failures (sprintf "%s: semanticTokens returned None" context);
    0
  | Some json ->
    let tokens =
      (Lsp_types.SemanticTokens.t_of_yojson json).data |> Semantic_tokens.decode
    in
    if List.is_empty tokens && not (String.is_empty (String.strip contents))
    then
      Queue.enqueue
        failures
        (sprintf "%s: empty semantic tokens for non-empty file" context);
    ignore
      (List.fold
         tokens
         ~init:None
         ~f:(fun prev (tok : Semantic_tokens.Token.t) ->
           let in_bounds =
             tok.line >= 0
             && tok.line < Array.length lines
             && tok.character >= 0
             && tok.length > 0
             && tok.character + tok.length <= String.length lines.(tok.line)
           in
           if not in_bounds
           then
             Queue.enqueue
               failures
               (sprintf
                  "%s: token out of bounds %d:%d+%d"
                  context
                  tok.line
                  tok.character
                  tok.length);
           (match prev with
            | Some (prev_line, prev_end) ->
              if tok.line < prev_line
                 || (tok.line = prev_line && tok.character < prev_end)
              then
                Queue.enqueue
                  failures
                  (sprintf
                     "%s: overlapping/out-of-order token %d:%d after %d:%d"
                     context
                     tok.line
                     tok.character
                     prev_line
                     prev_end)
            | None -> ());
           Some (tok.line, tok.character + tok.length))
       : (int * int) option);
    List.length tokens
;;

let rec expected_toplevel_names (toplevel : Stag_syntax.Syntax.Toplevel.t) =
  match toplevel.txt with
  | Let (name, _, _, _, _)
  | Let_nonrec (name, _, _, _, _)
  | Let_mut (name, _, _)
  | External { name; _ }
  | Type { name; _ }
  | Exception (name, _)
  | Malformed_exception (name, _)
  | Module (name, _)
  | Sealed_module (name, _, _)
  | Module_alias (name, _, _)
  | Module_type (name, _)
  | Functor { name; _ }
  | Module_apply { name; _ }
  | Implicit_module { name; _ }
  | Module_splice (name, _, _)
  | Expect_test { name; _ }
  | Bench { name; _ } -> [ name.txt ]
  | Include (_, Some expansion) ->
    List.concat_map expansion.txt ~f:expected_toplevel_names
  | Include (_, None) | Attribute _ | Default_apply _ | Apply_rest _ -> []
  | Attributed (inner, _) | Apply (_, inner) -> expected_toplevel_names inner
  | Include_apply (_, items) -> List.concat_map items ~f:expected_toplevel_names
;;

let check_document_symbols
  ~context
  ~client
  ~file
  ~contents
  ~expect_complete
  failures
  =
  let text = Text.create ~encoding:(Client.encoding client) contents in
  match
    Client.request
      client
      "textDocument/documentSymbol"
      (Client.text_document client file)
  with
  | None ->
    if expect_complete
    then
      Queue.enqueue
        failures
        (sprintf "%s: documentSymbol returned None" context);
    0
  | Some `Null ->
    if expect_complete
    then
      Queue.enqueue
        failures
        (sprintf "%s: documentSymbol returned null" context);
    0
  | Some (`List items) ->
    let symbols = List.map items ~f:Lsp_types.DocumentSymbol.t_of_yojson in
    let rec check_sym (sym : Lsp_types.DocumentSymbol.t) =
      check_range ~context ~text sym.range failures;
      check_range ~context ~text sym.selectionRange failures;
      if position_cmp sym.selectionRange.start sym.range.start < 0
         || position_cmp sym.selectionRange.end_ sym.range.end_ > 0
      then
        Queue.enqueue
          failures
          (sprintf
             "%s: symbol %s selectionRange outside range"
             context
             sym.name);
      List.iter (Option.value sym.children ~default:[]) ~f:check_sym
    in
    List.iter symbols ~f:check_sym;
    if expect_complete && not (Stag_syntax.Source_file.is_interface file)
    then (
      match Stag_syntax.Source_file.parse { path = file; contents } with
      | Error _ -> ()
      | Ok toplevel ->
        let toplevels =
          match toplevel.txt with
          | Module (_, toplevels) -> toplevels
          | _ -> [ toplevel ]
        in
        let expected = List.concat_map toplevels ~f:expected_toplevel_names in
        let actual =
          List.map symbols ~f:(fun s -> s.name) |> String.Set.of_list
        in
        List.iter expected ~f:(fun name ->
          if not (Set.mem actual name)
          then
            Queue.enqueue
              failures
              (sprintf "%s: missing document symbol %s" context name)));
    List.length symbols
  | Some other ->
    Queue.enqueue
      failures
      (sprintf
         "%s: unexpected documentSymbol response %s"
         context
         (Yojson.Safe.to_string other));
    0
;;

let check_hover_and_definitions
  ~context
  ~client
  ~file
  ~contents
  ~expect_hover
  failures
  =
  let text = Text.create ~encoding:(Client.encoding client) contents in
  let occurrences =
    if Stag_syntax.Source_file.is_interface file
    then
      fst (Stag_syntax.Parser.interface_recovering ~file contents)
      |> Stag_lsp.Syntax_names.of_interface
    else (
      match Stag_syntax.Source_file.parse { path = file; contents } with
      | Ok toplevel -> Stag_lsp.Syntax_names.of_toplevels [ toplevel ]
      | Error _ -> [])
  in
  let hover_ok = ref 0 in
  let def_ok = ref 0 in
  let files_by_uri = String.Table.create () in
  let check_location (loc : Lsp_types.Location.t) =
    let path = Lsp.Uri.to_path loc.uri in
    let target_text =
      Hashtbl.find_or_add files_by_uri path ~default:(fun () ->
        if Sys_unix.file_exists_exn path
        then
          Some
            (Text.create
               ~encoding:(Client.encoding client)
               (In_channel.read_all path))
        else None)
    in
    match target_text with
    | None ->
      Queue.enqueue
        failures
        (sprintf
           "%s: definition points to missing file %s"
           context
           (Client.relativize client path))
    | Some target_text ->
      check_range
        ~context:(context ^ " def")
        ~text:target_text
        loc.range
        failures
  in
  List.iter occurrences ~f:(fun (occ : Stag_lsp.Syntax_names.Occurrence.t) ->
    if (not occ.quoted) && not (Stag_common.Loc.is_none occ.loc)
    then (
      let pos = Text.position_of_offset text occ.loc.start.#offset in
      let is_wildcard =
        match occ.path with
        | [ "_" ] -> true
        | _ -> false
      in
      let should_have_hover =
        expect_hover
        && (not is_wildcard)
        &&
        match occ.kind with
        | Let _ | Value | Type | Module_type -> true
        | Constructor | Field -> not occ.declaration
        | Module | Poly_field | Poly_tag | Parameter | Pattern_var | Forgotten
          -> false
      in
      let check_ref =
        match occ.kind with
        | Let _
        | Value
        | Type
        | Module_type
        | Constructor
        | Field
        | Parameter
        | Pattern_var -> not is_wildcard
        | Module | Poly_field | Poly_tag | Forgotten -> false
      in
      if check_ref
      then (
        (match
           Client.request
             client
             "textDocument/hover"
             (Client.text_document
                client
                file
                ~extra:
                  [ ( "position"
                    , Client.position ~line:pos.line ~character:pos.character )
                  ])
         with
         | Some (`Assoc _ as json) ->
           let hover = Lsp_types.Hover.t_of_yojson json in
           Option.iter hover.range ~f:(fun range ->
             check_range ~context:(context ^ " hover") ~text range failures);
           let text_body =
             match hover.contents with
             | `MarkupContent { value; _ } -> value
             | `MarkedString { value; _ } -> value
             | `List parts ->
               List.map parts ~f:(fun (p : Lsp_types.MarkedString.t) -> p.value)
               |> String.concat ~sep:"\n"
           in
           if String.is_substring text_body ~substring:"#self"
           then
             Queue.enqueue
               failures
               (sprintf
                  "%s: hover at %d:%d leaked #self: %s"
                  context
                  pos.line
                  pos.character
                  text_body);
           incr hover_ok
         | None | Some `Null ->
           if should_have_hover
           then
             Queue.enqueue
               failures
               (sprintf
                  "%s: missing hover at %d:%d for %s"
                  context
                  pos.line
                  pos.character
                  (String.concat ~sep:"." occ.path))
         | Some other ->
           Queue.enqueue
             failures
             (sprintf
                "%s: unexpected hover %s"
                context
                (Yojson.Safe.to_string other)));
        match
          Client.request
            client
            "textDocument/definition"
            (Client.text_document
               client
               file
               ~extra:
                 [ ( "position"
                   , Client.position ~line:pos.line ~character:pos.character )
                 ])
        with
        | Some (`List locs) when not (List.is_empty locs) ->
          List.iter locs ~f:(fun loc ->
            check_location (Lsp_types.Location.t_of_yojson loc));
          incr def_ok
        | None | Some `Null | Some (`List []) -> ()
        | Some other ->
          Queue.enqueue
            failures
            (sprintf
               "%s: unexpected definition %s"
               context
               (Yojson.Safe.to_string other)))));
  !hover_ok, !def_ok
;;

let%expect_test "LSP handles every code block in docs/learn_stag.md" =
  let blocks = Doc_blocks.parse (force document_contents) in
  let failures = Queue.create () in
  let program_blocks = ref 0 in
  let project_blocks = ref 0 in
  let error_blocks = ref 0 in
  let total_files = ref 0 in
  let total_symbols = ref 0 in
  let total_tokens = ref 0 in
  let total_hovers = ref 0 in
  let total_defs = ref 0 in
  let total_warnings = ref 0 in
  let total_expected_errors = ref 0 in
  List.iter blocks ~f:(fun (block : Doc_blocks.Block.t) ->
    let context = sprintf "learn_stag.md:%d" block.line in
    let files, open_files =
      match block.kind with
      | Program ->
        incr program_blocks;
        [ "doc.stag", block.code ], [ "doc.stag", block.code ]
      | Error ->
        incr error_blocks;
        [ "doc.stag", block.code ], [ "doc.stag", block.code ]
      | Project ->
        incr project_blocks;
        let project_files = Doc_blocks.project_files block.code in
        let stag_files =
          List.filter project_files ~f:(fun (path, _) ->
            String.is_suffix path ~suffix:Stag_syntax.Source_file.extension
            || Stag_syntax.Source_file.is_interface path)
        in
        ("stag-project", "") :: project_files, stag_files
    in
    let published = String.Table.create () in
    let on_diagnostics (params : Lsp_types.PublishDiagnosticsParams.t) =
      Hashtbl.set
        published
        ~key:(Lsp.Uri.to_string params.uri)
        ~data:params.diagnostics
    in
    Client.with_server ~files ~on_diagnostics (fun client ->
      List.iter open_files ~f:(fun (file, _) -> Client.did_open client file);
      let all_diags = Hashtbl.data published |> List.concat in
      let errors, warnings =
        List.partition_tf all_diags ~f:(fun (d : Lsp_types.Diagnostic.t) ->
          match d.severity with
          | Some Warning | Some Information | Some Hint -> false
          | Some Error | None -> true)
      in
      let claims = Doc_blocks.claims block.code in
      let claims_warning =
        List.exists claims ~f:(function
          | Warning _ -> true
          | Item _ | Value _ | Prints _ | Error _ -> false)
      in
      (match block.kind with
       | Program | Project ->
         if not (List.is_empty errors)
         then
           List.iter errors ~f:(fun (d : Lsp_types.Diagnostic.t) ->
             let msg =
               match d.message with
               | `String s -> s
               | `MarkupContent { value; _ } -> value
             in
             Queue.enqueue
               failures
               (sprintf "%s: unexpected error: %s" context msg));
         total_warnings := !total_warnings + List.length warnings;
         if (not (List.is_empty warnings)) && not claims_warning
         then
           Queue.enqueue failures (sprintf "%s: unexpected warning(s)" context)
       | Error ->
         if List.is_empty errors
         then
           Queue.enqueue
             failures
             (sprintf "%s: expected at least one error diagnostic" context)
         else
           total_expected_errors := !total_expected_errors + List.length errors);
      let expect_complete =
        match block.kind with
        | Program | Project -> true
        | Error -> false
      in
      List.iter open_files ~f:(fun (file, contents) ->
        incr total_files;
        let file_ctx = sprintf "%s (%s)" context file in
        total_symbols
        := !total_symbols
           + check_document_symbols
               ~context:file_ctx
               ~client
               ~file
               ~contents
               ~expect_complete
               failures;
        total_tokens
        := !total_tokens
           + check_semantic_tokens
               ~context:file_ctx
               ~client
               ~file
               ~contents
               failures;
        let hovers, defs =
          check_hover_and_definitions
            ~context:file_ctx
            ~client
            ~file
            ~contents
            ~expect_hover:expect_complete
            failures
        in
        total_hovers := !total_hovers + hovers;
        total_defs := !total_defs + defs)));
  printf
    "blocks: %d program, %d project, %d error\n\
     files: %d\n\
     symbols: %d\n\
     tokens: %d\n\
     hovers: %d\n\
     definitions: %d\n\
     warnings: %d\n\
     expected errors: %d\n\
     failures: %d\n"
    !program_blocks
    !project_blocks
    !error_blocks
    !total_files
    !total_symbols
    !total_tokens
    !total_hovers
    !total_defs
    !total_warnings
    !total_expected_errors
    (Queue.length failures);
  Queue.iter failures ~f:(fun f -> printf "FAILURE: %s\n" f);
  [%expect
    {|
    blocks: 35 program, 1 project, 26 error
    files: 64
    symbols: 322
    tokens: 4083
    hovers: 1490
    definitions: 1123
    warnings: 2
    expected errors: 29
    failures: 0
    |}]
;;
