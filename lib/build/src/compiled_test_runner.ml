open! Import

module Marker = struct
  module Kind = struct
    type t =
      | Ready
      | Start of int
      | Expect of int
      | End of int
      | Exn of int * Runtime_error.Uncaught.t
      | Unknown
      | Exit (** The program's own [exit]: it is exiting. *)
      | Done
  end

  (* The offsets of stdout and stderr when it was written, then the marker. *)
  type t =
    { stdout : int
    ; stderr : int
    ; kind : Kind.t
    }

  let parse_exception exceptions message : Runtime_error.Uncaught.t option =
    let open Runtime_error.Uncaught in
    let%bind.Option id, rest = String.lsplit2 message ~on:' ' in
    let%bind.Option field, diagnostic = String.lsplit2 rest ~on:' ' in
    let%bind.Option name =
      if String.equal id "-"
      then Some None
      else
        Option.map (Int.of_string_opt id) ~f:(fun id ->
          Option.map (Map.find exceptions id) ~f:fst)
    in
    let%map.Option payload =
      match field with
      | "e" -> Some Payload.Empty
      | "-" -> Some Unreported
      | _ when String.is_prefix field ~prefix:"i" ->
        Option.try_with (fun () ->
          Payload.Integer (Int64.of_string (String.drop_prefix field 1)))
      | _
        when String.is_prefix field ~prefix:"s" && String.length field mod 2 = 1
        ->
        Option.try_with (fun () ->
          Payload.Text
            (String.init
               (String.length field / 2)
               ~f:(fun i ->
                 Char.of_int_exn
                   (Int.of_string
                      ("0x" ^ String.sub field ~pos:(1 + (2 * i)) ~len:2)))))
      | _ -> None
    in
    let diagnostic =
      match payload with
      | Integer i -> diagnostic ^ " " ^ Int64.to_string i
      | Unreported when Option.is_some name ->
        Stag_types.Canonical_name.to_string_hum (Option.value_exn name)
        ^ " (payload not reported)"
      | Empty | Text _ | Unreported -> diagnostic
    in
    { name; payload; diagnostic }
  ;;

  let parse exceptions line =
    let fail () = Or_error.error_s [%message "malformed marker" line] in
    match String.lsplit2 line ~on:' ' with
    | None -> fail ()
    | Some (stdout, rest) ->
      (match String.lsplit2 rest ~on:' ' with
       | None -> fail ()
       | Some (stderr, text) ->
         let kind : Kind.t option =
           let word, rest =
             String.lsplit2 text ~on:' ' |> Option.value ~default:(text, "")
           in
           let index () = Int.of_string_opt rest in
           match word with
           | "ready" -> Some Ready
           | "done" -> Some Done
           | "unknown" -> Some Unknown
           | "exit" -> Some Exit
           | "start" -> Option.map (index ()) ~f:(fun i -> Kind.Start i)
           | "expect" -> Option.map (index ()) ~f:(fun i -> Kind.Expect i)
           | "end" -> Option.map (index ()) ~f:(fun i -> Kind.End i)
           | "exn" ->
             let%bind.Option i, message = String.lsplit2 rest ~on:' ' in
             let%bind.Option i = Int.of_string_opt i in
             let%map.Option exn = parse_exception exceptions message in
             Kind.Exn (i, exn)
           | _ -> None
         in
         (match Int.of_string_opt stdout, Int.of_string_opt stderr, kind with
          | Some stdout, Some stderr, Some kind -> Ok { stdout; stderr; kind }
          | _ -> fail ()))
  ;;
end

module Program = struct
  type t =
    { prog : string
    ; use_path : bool
    ; args : string list
    ; exceptions : Core_ir.Lower.Harness.Exceptions.t
    ; expect_points : string Located.t array
    }

  let of_binary ({ path; exceptions; expect_points } : Compiled_binary.t) =
    { prog = path; use_path = false; args = []; exceptions; expect_points }
  ;;
end

module Running = struct
  type t =
    { test : Typed.Expect_test.t
    ; recorder : Expect_test_runner.Recorder.t
    ; mutable stdout : int
    ; stderr : int
    }
end

module Outcome = struct
  type t =
    | Finished
    | Stopped_at of
        int (* The position in the tests of the test it stopped in. *)
    | Toplevel_failed of string
end

let run
  ?group_owner
  ?in_dir
  (program : Program.t)
  ~time_limit
  ~toplevel_output
  ?indices
  tests
  =
  let tests =
    let all = Array.of_list tests in
    match indices with
    | None -> Array.mapi all ~f:(fun index test -> index, test)
    | Some indices ->
      Array.of_list_map indices ~f:(fun index -> index, all.(index))
  in
  let results = Array.map tests ~f:(fun _ -> None) in
  let dir = Filename_unix.temp_dir ?in_dir "stag_test" "" in
  let stdout_file = Output_file.create (dir ^/ "stdout") in
  let stderr_file = Output_file.create (dir ^/ "stderr") in
  let new_deadline () =
    Option.map time_limit ~f:(Time_ns.add (Time_ns.now ()))
  in
  (* Runs the tests from position [from] on, in a runner of its own. *)
  let run_from from ~first =
    let process =
      Runner_process.spawn
        ?group_owner
        ~prog:program.prog
        ~use_path:program.use_path
        ~args:program.args
        ~env:
          [ ( "STAG_TEST_EXN_FIELDS"
            , String.init
                (Option.value_map
                   (Map.max_elt program.exceptions)
                   ~default:0
                   ~f:(fun (id, _) -> id + 1))
                ~f:(fun i ->
                  match Map.find program.exceptions i with
                  | Some (_, field) -> field
                  | _ -> '-') )
          ]
        ~stdout:(Output_file.path stdout_file)
        ~stderr:(Output_file.path stderr_file)
        ()
    in
    let malformed line = Or_error.error_s [%message "unexpected marker" line] in
    let toplevel_failed message =
      if first
      then toplevel_output (Output_file.slice stdout_file ~pos:0 ~stop:None);
      Ok (Outcome.Toplevel_failed message)
    in
    (* How it stopped, given whether it said it exits. *)
    let stopped_kind ~exiting ~status ~stderr : Runtime_error.Report.Kind.t =
      match exiting, Runner_process.status_of status with
      | true, Exit_code code -> Exited code
      | _ -> Runner_process.crashed ~status ~stderr
    in
    let rec until_ready ~deadline ~exiting =
      match Runner_process.read_line process ~deadline with
      | `Timeout ->
        Runner_process.kill process;
        ignore (Runner_process.wait process : Core_unix.Exit_or_signal.t);
        toplevel_failed
          (Runtime_error.Report.Kind.message
             (Exceeded (Time (Option.value_exn time_limit))))
      | `Eof ->
        let status = Runner_process.wait process in
        toplevel_failed
          (Runtime_error.Report.Kind.message
             (stopped_kind
                ~exiting
                ~status
                ~stderr:(Output_file.slice stderr_file ~pos:0 ~stop:None)))
      | `Line line ->
        let%bind.Or_error { stdout; stderr = _; kind } =
          Marker.parse program.exceptions line
        in
        (match kind with
         | Ready ->
           if first
           then
             toplevel_output
               (Output_file.slice stdout_file ~pos:0 ~stop:(Some stdout));
           run_tests from
         | Exit -> until_ready ~deadline ~exiting:true
         | Start _ | Expect _ | End _ | Exn _ | Unknown | Done -> malformed line)
    and run_tests position =
      if position >= Array.length tests
      then finish_runner ()
      else (
        let index, test = tests.(position) in
        if not (Runner_process.write process (sprintf "test %d\n" index))
        then stopped position ~test ~running:None ~exiting:false
        else
          run_test
            position
            ~index
            ~test
            ~running:None
            ~exiting:false
            ~deadline:(new_deadline ()))
    and run_test position ~index ~test ~running ~exiting ~deadline =
      let finish (r : Running.t) result =
        results.(position)
        <- Some (Expect_test_runner.Recorder.finish r.recorder r.test result)
      in
      let output_to (r : Running.t) offset =
        Expect_test_runner.Recorder.output
          r.recorder
          (Output_file.slice stdout_file ~pos:r.stdout ~stop:offset);
        Option.iter offset ~f:(fun offset -> r.stdout <- offset)
      in
      let error kind : Runtime_error.Report.t =
        { loc = test.Typed.Expect_test.name.loc; kind }
      in
      match Runner_process.read_line process ~deadline with
      | `Timeout ->
        Runner_process.kill process;
        ignore (Runner_process.wait process : Core_unix.Exit_or_signal.t);
        let r =
          Option.value_or_thunk running ~default:(fun () ->
            { Running.test
            ; recorder = Expect_test_runner.Recorder.create ()
            ; stdout = 0
            ; stderr = 0
            })
        in
        if Option.is_some running then output_to r None;
        finish r (Error (error (Exceeded (Time (Option.value_exn time_limit)))));
        Ok (Outcome.Stopped_at position)
      | `Eof -> stopped position ~test ~running ~exiting
      | `Line line ->
        let%bind.Or_error { stdout; stderr; kind } =
          Marker.parse program.exceptions line
        in
        (match kind, running with
         | Start i, None when i = index ->
           run_test
             position
             ~index
             ~test
             ~running:
               (Some
                  { Running.test
                  ; recorder = Expect_test_runner.Recorder.create ()
                  ; stdout
                  ; stderr
                  })
             ~exiting
             ~deadline
         | Expect point, Some r ->
           if point < 0 || point >= Array.length program.expect_points
           then
             Or_error.error_s [%message "marker of an unknown [%expect]" line]
           else (
             output_to r (Some stdout);
             Expect_test_runner.Recorder.expect
               r.recorder
               program.expect_points.(point);
             run_test position ~index ~test ~running ~exiting ~deadline)
         | Exit, Some _ ->
           run_test position ~index ~test ~running ~exiting:true ~deadline
         | End i, Some r when i = index ->
           output_to r (Some stdout);
           finish r (Ok ());
           run_tests (position + 1)
         | Exn (i, exn), Some r when i = index ->
           output_to r (Some stdout);
           finish r (Error (error (Uncaught exn)));
           run_tests (position + 1)
         | ( (Ready | Start _ | Expect _ | End _ | Exn _ | Unknown | Exit | Done)
           , _ ) -> malformed line)
    and stopped position ~test ~running ~exiting =
      let status = Runner_process.wait process in
      let r =
        Option.value_or_thunk running ~default:(fun () ->
          { Running.test
          ; recorder = Expect_test_runner.Recorder.create ()
          ; stdout = Output_file.size stdout_file
          ; stderr = Output_file.size stderr_file
          })
      in
      Expect_test_runner.Recorder.output
        r.recorder
        (Output_file.slice stdout_file ~pos:r.stdout ~stop:None);
      let stderr = Output_file.slice stderr_file ~pos:r.stderr ~stop:None in
      results.(position)
      <- Some
           (Expect_test_runner.Recorder.finish
              r.recorder
              r.test
              (Error
                 { loc = test.name.loc
                 ; kind = stopped_kind ~exiting ~status ~stderr
                 }));
      Ok (Outcome.Stopped_at position)
    and finish_runner () =
      let status =
        Runner_process.stop process ~grace:(Time_ns.Span.of_int_sec 10)
      in
      match status with
      | Ok () -> Ok Outcome.Finished
      | Error _ ->
        Or_error.error_s
          [%message
            "the compiled runner failed after its tests"
              (Runner_process.stop_message
                 ~status
                 ~stderr:(Output_file.slice stderr_file ~pos:0 ~stop:None)
               : string)]
    in
    Runner_process.protect process ~f:(fun () ->
      until_ready ~deadline:(new_deadline ()) ~exiting:false)
  in
  let rec run_all from ~first =
    if from >= Array.length tests && not first
    then Ok ()
    else (
      match%bind.Or_error run_from from ~first with
      | Finished -> Ok ()
      | Stopped_at position -> run_all (position + 1) ~first:false
      | Toplevel_failed message ->
        Or_error.error_string
          (if first
           then message
           else sprintf "The program's toplevel failed when rerun: %s" message))
  in
  let outcome =
    Exn.protect
      ~f:(fun () -> run_all 0 ~first:true)
      ~finally:(fun () ->
        Output_file.close stdout_file;
        Output_file.close stderr_file;
        try Core_unix.rmdir dir with
        | Core_unix.Unix_error _ -> ())
  in
  let%bind.Or_error () = outcome in
  Array.to_list results
  |> List.mapi ~f:(fun position result ->
    match result with
    | Some result -> Ok result
    | None ->
      Or_error.error_s
        [%message
          "the compiled runner did not run a test"
            ~name:((snd tests.(position)).name.txt : string)])
  |> Or_error.all
;;
