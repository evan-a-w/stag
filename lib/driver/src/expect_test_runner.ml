open! Import

module Mismatch = struct
  type t =
    { loc : Loc.t
    ; expected : string option
    ; actual : string
    ; parenthesize : Loc.t option [@sexp.option]
    }
  [@@deriving bin_io, sexp_of]
end

module Different_outputs = struct
  type t =
    { loc : Loc.t
    ; outputs : string list
    }
  [@@deriving bin_io, sexp_of]
end

module Test_result = struct
  type t =
    { name : string Located.t
    ; mismatches : Mismatch.t list
    ; different_outputs : Different_outputs.t list [@sexp.list]
    ; error : Runtime_error.Report.t option
    ; output_before_error : string [@sexp_drop_if String.is_empty]
    ; generated : bool [@sexp.bool]
    }
  [@@deriving bin_io, sexp_of]

  let passed t =
    List.is_empty t.mismatches
    && List.is_empty t.different_outputs
    && Option.is_none t.error
  ;;
end

(* An [[%expect]] reached, with the outputs it was reached with, latest first. *)
module Reached = struct
  type t =
    { loc : Loc.t
    ; expected : string
    ; mutable outputs : string list
    }
end

let common_prefix a b =
  let rec go i =
    if i < String.length a && i < String.length b && Char.equal a.[i] b.[i]
    then go (i + 1)
    else i
  in
  String.prefix a (go 0)
;;

let normalize string =
  let lines =
    String.split_lines string
    |> List.map ~f:String.rstrip
    |> List.drop_while ~f:String.is_empty
    |> List.rev
    |> List.drop_while ~f:String.is_empty
    |> List.rev
  in
  let common =
    List.filter lines ~f:(Fn.non String.is_empty)
    |> List.map ~f:Source_edit.leading_whitespace
    |> List.reduce ~f:common_prefix
    |> Option.value ~default:""
  in
  List.map lines ~f:(fun line ->
    if String.is_empty line
    then line
    else String.drop_prefix line (String.length common))
  |> String.concat ~sep:"\n"
;;

let rec ends_in_match (expr : Typed.Expr.t) =
  match expr.desc with
  | Match _ -> true
  | Let { in_; _ } | Let_mut { in_; _ } | Seq (_, in_) -> ends_in_match in_
  | _ -> false
;;

module Recorder = struct
  type t =
    { buffer : Buffer.t
    ; in_order : Reached.t Queue.t
    ; by_loc : Reached.t Loc.Table.t
    }

  let create () =
    { buffer = Buffer.create 64
    ; in_order = Queue.create ()
    ; by_loc = Loc.Table.create ()
    }
  ;;

  let output t string = Buffer.add_string t.buffer string

  let take_output t =
    let output = normalize (Buffer.contents t.buffer) in
    Buffer.clear t.buffer;
    output
  ;;

  let expect t ({ txt; loc } : string Located.t) =
    let output = take_output t in
    let reached =
      Hashtbl.find_or_add t.by_loc loc ~default:(fun () ->
        let reached = { Reached.loc; expected = txt; outputs = [] } in
        Queue.enqueue t.in_order reached;
        reached)
    in
    reached.outputs <- output :: reached.outputs
  ;;

  let finish t (test : Typed.Expect_test.t) result =
    let mismatches = Queue.create () in
    let different_outputs = Queue.create () in
    Queue.iter t.in_order ~f:(fun { loc; expected; outputs } ->
      match List.rev outputs |> List.stable_dedup ~compare:String.compare with
      | [ actual ] ->
        if not (String.equal actual (normalize expected))
        then
          Queue.enqueue
            mismatches
            { Mismatch.loc
            ; expected = Some expected
            ; actual
            ; parenthesize = None
            }
      | outputs ->
        Queue.enqueue different_outputs { Different_outputs.loc; outputs });
    let output_before_error =
      match result with
      | Ok () ->
        let actual = take_output t in
        if not (String.is_empty actual)
        then (
          let stop = test.body.loc.stop in
          Queue.enqueue
            mismatches
            { Mismatch.loc = { test.body.loc with start = stop }
            ; expected = None
            ; actual
            ; parenthesize =
                Option.some_if (ends_in_match test.body) test.body.loc
            });
        ""
      | Error _ -> take_output t
    in
    { Test_result.name = test.name
    ; mismatches = Queue.to_list mismatches
    ; different_outputs = Queue.to_list different_outputs
    ; error = Result.error result
    ; output_before_error
    ; generated = test.generated
    }
  ;;
end

let evaluate ?(limits = Limits.unlimited) driver test ~output ~expect =
  let interpreter = Driver.interpreter driver in
  Interpreter.set_limits interpreter limits;
  Interpreter.with_output interpreter output ~f:(fun () ->
    Interpreter.run_expect_test interpreter test ~on_expect:expect)
  |> Result.map_error ~f:Runtime_error.report_of_error
;;

let run_test ~limits driver (test : Typed.Expect_test.t) =
  let recorder = Recorder.create () in
  let result =
    evaluate
      ~limits
      driver
      test
      ~output:(Recorder.output recorder)
      ~expect:(Recorder.expect recorder)
  in
  Recorder.finish recorder test result
;;

let run_one ?(limits = Limits.unlimited) driver test =
  run_test ~limits driver test
;;

let tests ?files driver =
  (Driver.checked driver).program.expect_tests
  |> List.filter ~f:(fun (test : Typed.Expect_test.t) ->
    Option.for_all files ~f:(fun files ->
      Set.mem files (Loc.file_name test.name.loc)))
;;

let run ?(limits = Limits.unlimited) ?files driver =
  Timings.record Tests
  @@ fun () -> tests ?files driver |> List.map ~f:(run_test ~limits driver)
;;

(* The indentation of what starts at [offset]: that of its line, deeper if
   [offset] is not the first thing on it. *)
let indentation contents ~offset =
  let indentation = Source_edit.indentation contents ~offset in
  if Source_edit.first_on_line contents ~offset
  then indentation
  else indentation ^ "  "
;;

let deeper indentation =
  if String.is_suffix indentation ~suffix:"\t"
  then indentation ^ "\t"
  else indentation ^ "  "
;;

let quoted actual ~indentation =
  let id =
    Sequence.unfold ~init:0 ~f:(fun n ->
      Some ((if n = 0 then "" else String.make n 'x'), n + 1))
    |> Sequence.find_exn ~f:(fun id ->
      not (String.is_substring actual ~substring:("|" ^ id ^ "}")))
  in
  let body =
    match String.split_lines actual with
    | [] -> " "
    | [ line ] -> sprintf " %s " line
    | lines ->
      "\n"
      ^ String.concat
          (List.map lines ~f:(fun line ->
             (if String.is_empty line then "" else indentation ^ line) ^ "\n"))
      ^ indentation
  in
  sprintf "{%s|%s|%s}" id body id
;;

let mismatch_edits
  contents
  ({ loc; expected; actual; parenthesize } : Mismatch.t)
  =
  let start = loc.start.#offset in
  match expected, parenthesize with
  | Some _, _ ->
    let indentation = Source_edit.indentation contents ~offset:start in
    let quoted = quoted actual ~indentation:(deeper indentation) in
    [ { Source_edit.start
      ; stop = loc.stop.#offset
      ; replacement =
          (if loc.start.#offset = loc.stop.#offset then " " ^ quoted else quoted)
      }
    ]
  | None, None ->
    let indentation = Source_edit.indentation contents ~offset:start in
    [ { start
      ; stop = start
      ; replacement =
          sprintf
            ";\n%s[%%expect %s]"
            indentation
            (quoted actual ~indentation:(deeper indentation))
      }
    ]
  | None, Some body ->
    let indentation = indentation contents ~offset:body.start.#offset in
    [ { start = body.start.#offset
      ; stop = body.start.#offset
      ; replacement = "("
      }
    ; { start
      ; stop = start
      ; replacement =
          sprintf
            ");\n%s[%%expect %s]"
            indentation
            (quoted actual ~indentation:(deeper indentation))
      }
    ]
;;

let edits ~path ~contents results =
  List.concat_map results ~f:(fun (result : Test_result.t) ->
    if result.generated then [] else result.mismatches)
  |> List.filter ~f:(fun (mismatch : Mismatch.t) ->
    String.equal (Loc.file_name mismatch.loc) path)
  |> List.concat_map ~f:(mismatch_edits contents)
;;
