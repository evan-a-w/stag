open! Import

module Note = struct
  type t =
    { loc : Loc.t
    ; message : string
    }
  [@@deriving sexp_of]
end

type t =
  { loc : Loc.t
  ; whole_file : bool
  ; message : string
  ; notes : Note.t list
  ; warning : bool [@sexp.bool]
  }
[@@deriving sexp_of]

let create ?(notes = []) ?(whole_file = false) ?(warning = false) ~loc message =
  { loc; whole_file; message; notes; warning }
;;

let sort ts = Loc.sort_by ts ~f:(fun t -> t.loc)

let relocate t ~(local_ f) =
  { t with
    loc = f t.loc
  ; notes =
      List.map t.notes ~f:(fun (note : Note.t) ->
        { note with loc = f note.loc })
  }
;;

let of_parse_error error =
  create
    ~loc:(Parser.Error.loc error)
    (String.capitalize (Parser.Error.message error))
;;

let of_source_file_error (error : Source_file.Error.t) =
  match error with
  | Parse error -> of_parse_error error
  | Invalid_file_name { message; path = _ } ->
    { (create ~loc:(Source_file.Error.loc error) message) with
      whole_file = true
    }
  | No_implementation path ->
    { (create
         ~loc:(Source_file.Error.loc error)
         (sprintf
            "The interface %s has no implementation: %s is not given"
            (Filename.basename path)
            (Filename.basename (String.chop_suffix_exn path ~suffix:"i"))))
      with
      whole_file = true
    }
;;

let max_source_lines = 12

(* Indented, its first lines only if it is long. *)
let indented_source source =
  let lines = String.split_lines source in
  let lines =
    if List.length lines <= max_source_lines
    then lines
    else (
      let shown = max_source_lines - 1 in
      List.take lines shown
      @ [ sprintf "... (%d more lines)" (List.length lines - shown) ])
  in
  List.map lines ~f:(fun line ->
    if String.is_empty line then line else "  " ^ line)
  |> String.concat ~sep:"\n"
;;

let declaration_source ?root_modules toplevel =
  indented_source (Printer.toplevel ~width:78 ?root_modules toplevel)
;;

let of_typecheck_error ?warning (error : Typecheck_error.t) =
  let root_modules =
    Option.map error.in_scope ~f:(fun in_scope -> in_scope.root_modules)
  in
  let rec notes : Typecheck_error.Kind.t -> Note.t list = function
    | Splice_evaluation_failed { error; code = _ }
    | Declaration_splice_failed error ->
      (match Runtime_error.of_error error with
       | Some { loc; kind = _ } when not (Loc.is_none loc) ->
         [ { Note.loc; message = "The error was raised here" } ]
       | Some _ | None -> [])
    | Free_in_spliced_code { name; unusable } ->
      [ { Note.loc = unusable.loc
        ; message = sprintf "%s is a variable of the code's context here" name
        }
      ]
    | Declaration_splice_cycle { splice; splice_kind; name = _; module_ = _ } ->
      [ { Note.loc = splice
        ; message =
            (match splice_kind with
             | Include -> "The declaration splice is here"
             | Type_definition -> "The type splice is here")
        }
      ]
    | Via_quote { toplevel; quote; error } ->
      notes error
      @ [ { Note.loc = quote
          ; message =
              sprintf
                "The use in %s's quote is here"
                (Canonical_name.to_string toplevel)
          }
        ]
    | Generated_after_include { error; include_; splice_kind } ->
      notes error
      @ [ { Note.loc = include_
          ; message =
              (match splice_kind with
               | Include ->
                 "This include generates it, but it is visible only after the \
                  include"
               | Type_definition ->
                 "This type splice defines it, but it is visible only after \
                  the type's declaration")
          }
        ]
    | Maybe_generated_by_running_include { error; include_; splice_kind; after }
      ->
      let splice, being =
        match splice_kind with
        | Include -> "include", "generated"
        | Type_definition -> "type splice", "computed"
      in
      notes error
      @ [ { Note.loc = include_
          ; message =
              (if after
               then
                 sprintf
                   "This %s, after this point, may define it, but is still \
                    being %s because its expression uses this code"
                   splice
                   being
               else
                 sprintf
                   "This %s, still being %s because its expression uses this \
                    code, may define it: move this code before the %s or into \
                    another module"
                   splice
                   being
                   (match splice_kind with
                    | Include -> "include"
                    | Type_definition -> "type"))
          }
        ]
    | Shadowed_prelude_module { error; module_; shadowed_by } ->
      notes error
      @ [ { Note.loc = shadowed_by
          ; message = sprintf "The program's module %s is here" module_
          }
        ]
    | In_implicit_argument { error; param; declared_at } ->
      notes error
      @ [ { Note.loc = declared_at
          ; message =
              sprintf
                "The signature of the implicit parameter %s declares it here"
                param
          }
        ]
    | In_type_splice { generated; error } ->
      notes error
      @ [ { Note.loc = Loc.none
          ; message =
              "The type splice gave the type: "
              ^ Printer.type_expr ~width:78 ?root_modules generated
          }
        ]
    | In_syntax_splice { generated; error } ->
      notes error
      @ [ { Note.loc = Loc.none
          ; message =
              "The splice gave the expression:\n"
              ^ indented_source (Printer.expr ~width:78 ?root_modules generated)
          }
        ]
    | In_generated_declaration { generated = None; error; declaration = _ } ->
      notes error
    | In_generated_declaration
        { generated = Some generated; error; declaration = _ } ->
      notes error
      @ [ { Note.loc = Loc.none
          ; message =
              "The generated declaration is:\n"
              ^ declaration_source ?root_modules generated
          }
        ]
    | Signature_value_mismatch { defined_at; _ }
    | Signature_value_returns_function { defined_at; _ }
    | Signature_type_mismatch { defined_at; _ }
    | Signature_exception_mismatch { defined_at; _ }
    | Signature_module_type_mismatch { defined_at; _ }
    | Signature_not_mutable { defined_at; _ }
      when not (Loc.is_none defined_at) ->
      [ { Note.loc = defined_at; message = "The module defines it here" } ]
    | _ -> []
  in
  create
    ?warning
    ~notes:(notes error.kind)
    ~loc:error.loc
    (Typecheck_error.message error)
;;

let of_driver_error : Driver.Error.t -> t = function
  | Source error -> of_source_file_error error
  | Typecheck error -> of_typecheck_error error
;;

let of_runtime_error error =
  match Runtime_error.of_error error with
  | Some ({ loc; kind = _ } as error) ->
    create ~loc (Runtime_error.message error)
  | None -> create ~loc:Loc.none (Error.to_string_hum error)
;;

let indented output =
  if String.is_empty output
  then "  (no output)"
  else
    String.split_lines output
    |> List.map ~f:(fun line ->
      if String.is_empty line then line else "  " ^ line)
    |> String.concat ~sep:"\n"
;;

let of_test_result
  ({ name; error; output_before_error; different_outputs; _ } :
    Expect_test_runner.Test_result.t)
  =
  let in_test = sprintf "Expect test %S" name.txt in
  let error =
    Option.map error ~f:(fun error ->
      let diagnostic = of_runtime_error error in
      let output =
        if String.is_empty output_before_error
        then ""
        else
          "\nOutput since the last [%expect]:\n" ^ indented output_before_error
      in
      { diagnostic with
        message = sprintf "%s failed: %s%s" in_test diagnostic.message output
      })
  in
  List.map different_outputs ~f:(fun { loc; outputs } ->
    create
      ~loc
      (sprintf
         "%s: this [%%expect] was reached with different outputs:\n%s"
         in_test
         (List.mapi outputs ~f:(fun i output ->
            sprintf "Output %d:\n%s" (i + 1) (indented output))
          |> String.concat ~sep:"\n")))
  @ Option.to_list error
;;

let header (loc : Loc.t) ~whole_file =
  if whole_file
  then sprintf "File %S:" (Loc.file_name loc)
  else if loc.start.#line = loc.stop.#line
  then
    sprintf
      "File %S, line %d, characters %d-%d:"
      (Loc.file_name loc)
      loc.start.#line
      loc.start.#col
      loc.stop.#col
  else
    sprintf
      "File %S, lines %d-%d, characters %d-%d:"
      (Loc.file_name loc)
      loc.start.#line
      loc.stop.#line
      loc.start.#col
      loc.stop.#col
;;

let max_quoted_lines = 6

(* Bytes continuing a UTF-8 character take no column. *)
let is_continuation_byte c = Char.to_int c land 0xC0 = 0x80

(* Blanks as wide as [prefix], keeping its tabs. *)
let padding prefix =
  String.filter_map prefix ~f:(fun c ->
    if Char.equal c '\t'
    then Some '\t'
    else if is_continuation_byte c
    then None
    else Some ' ')
;;

let width string = String.count string ~f:(Fn.non is_continuation_byte)

let quote (loc : Loc.t) contents =
  let lines = String.split contents ~on:'\n' |> Array.of_list in
  if loc.stop.#line > Array.length lines
  then []
  else (
    let number_width = String.length (Int.to_string loc.stop.#line) in
    let numbered n =
      sprintf "%*d | %s" number_width n (String.rstrip lines.(n - 1))
    in
    if loc.start.#line = loc.stop.#line
    then (
      let line = lines.(loc.start.#line - 1) in
      let start = Int.min loc.start.#col (String.length line) in
      let stop = Int.max start (Int.min loc.stop.#col (String.length line)) in
      let carets =
        Int.max 1 (width (String.sub line ~pos:start ~len:(stop - start)))
      in
      [ numbered loc.start.#line
      ; String.make (number_width + 3) ' '
        ^ padding (String.prefix line start)
        ^ String.make carets '^'
      ])
    else (
      let all = List.range loc.start.#line loc.stop.#line ~stop:`inclusive in
      if List.length all <= max_quoted_lines
      then List.map all ~f:numbered
      else
        List.map (List.take all 3) ~f:numbered
        @ [ String.make number_width ' ' ^ " | ..." ]
        @ List.map (List.drop all (List.length all - 2)) ~f:numbered))
;;

let located ~contents ~whole_file (loc : Loc.t) =
  if Loc.is_none loc
  then []
  else
    header loc ~whole_file
    ::
    (if whole_file
     then []
     else
       Option.value_map
         (contents (Loc.file_name loc))
         ~default:[]
         ~f:(quote loc))
;;

let to_string_hum
  ?(contents = fun _ -> None)
  { loc; whole_file; message; notes; warning }
  =
  let contents file =
    match contents file with
    | Some contents -> Some contents
    | None -> Prelude.source file
  in
  (located ~contents ~whole_file loc
   @ [ (if warning then "Warning: " else "Error: ") ^ message ])
  @ List.concat_map notes ~f:(fun { loc; message } ->
    located ~contents ~whole_file:false loc @ [ "Note: " ^ message ])
  |> List.map ~f:(fun line -> line ^ "\n")
  |> String.concat
;;

let max_shown = 50

let list_to_string_hum ?contents ts =
  let #(shown, hidden) = List.split_n ts max_shown in
  String.concat (List.map shown ~f:(to_string_hum ?contents))
  ^
  match List.length hidden with
  | 0 -> ""
  | count ->
    sprintf
      "... and %d more %s\n"
      count
      (if List.for_all hidden ~f:(fun t -> t.warning)
       then "warnings"
       else "errors")
;;
