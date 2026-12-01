open! Import
module Runtime_error = Stag_eval.Runtime_error

module Marker = struct
  module Kind = struct
    type t =
      | Ready
      | Start of int
      | Expect of int
      | End of int
      | Exn of int * string
      | Done
  end

  (* The offsets of stdout and stderr when it was written, then the marker. *)
  type t =
    { stdout : int
    ; stderr : int
    ; kind : Kind.t
    }

  let parse line =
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
           | "start" -> Option.map (index ()) ~f:(fun i -> Kind.Start i)
           | "expect" -> Option.map (index ()) ~f:(fun i -> Kind.Expect i)
           | "end" -> Option.map (index ()) ~f:(fun i -> Kind.End i)
           | "exn" ->
             let%bind.Option i, message = String.lsplit2 rest ~on:' ' in
             let%map.Option i = Int.of_string_opt i in
             Kind.Exn (i, message)
           | _ -> None
         in
         (match Int.of_string_opt stdout, Int.of_string_opt stderr, kind with
          | Some stdout, Some stderr, Some kind -> Ok { stdout; stderr; kind }
          | _ -> fail ()))
  ;;
end

(* The bytes of [path] in [pos, stop), or to its end without [stop]. *)
let slice path ~pos ~stop =
  In_channel.with_file path ~f:(fun ic ->
    let length = Int64.to_int_exn (In_channel.length ic) in
    let stop = Option.value_map stop ~default:length ~f:(Int.min length) in
    if stop <= pos
    then ""
    else (
      let buf = Bytes.create (stop - pos) in
      In_channel.seek ic (Int64.of_int pos);
      In_channel.really_input_exn ic ~buf ~pos:0 ~len:(stop - pos);
      Bytes.to_string buf))
;;

module Running = struct
  type t =
    { index : int
    ; test : Typed.Expect_test.t
    ; recorder : Expect_test_runner.Recorder.t
    ; mutable stdout : int
    ; stderr : int
    }
end

let error (test : Typed.Expect_test.t) message =
  Runtime_error.to_error (Runtime_error.create ~loc:test.name.loc message)
;;

(* Why the runner stopped in a test, from how it exited and what it wrote to
   stderr since the test started, as the interpreter would say it. *)
let crash_message ~(status : Core_unix.Exit_or_signal.t) ~stderr =
  match String.strip stderr, status with
  | "", Ok () -> "Exited with code 0"
  | "", Error (`Exit_non_zero code) -> sprintf "Exited with code %d" code
  | "", Error (`Signal signal) ->
    sprintf "Crashed: killed by %s" (Signal.to_string signal)
  | stderr, _ -> stderr
;;

module Outcome = struct
  type t =
    | Finished
    | Stopped_in of int
    | Toplevel_failed of string
end

let run (binary : Compiled_binary.t) ~time_limit ~toplevel_output tests =
  let tests = Array.of_list tests in
  let results = Array.map tests ~f:(fun _ -> None) in
  let dir = Filename_unix.temp_dir "stag_test" "" in
  let stdout_path = dir ^/ "stdout" in
  let stderr_path = dir ^/ "stderr" in
  (* Runs the tests from [start] on, in a runner of its own. *)
  let run_from start ~first =
    let process =
      Runner_process.spawn
        ~prog:binary.path
        ~env:[ "STAG_TEST_START", Int.to_string start ]
        ~stdin_pipe:false
        ~stdout:stdout_path
        ~stderr:stderr_path
    in
    let running = ref None in
    let new_deadline () =
      Option.map time_limit ~f:(Time_ns.add (Time_ns.now ()))
    in
    let output_to (r : Running.t) offset =
      Expect_test_runner.Recorder.output
        r.recorder
        (slice stdout_path ~pos:r.stdout ~stop:offset);
      Option.iter offset ~f:(fun offset -> r.stdout <- offset)
    in
    let finish (r : Running.t) result =
      results.(r.index)
      <- Some (Expect_test_runner.Recorder.finish r.recorder r.test result);
      running := None
    in
    let rec loop ~deadline ~ready =
      match Runner_process.read_line process ~deadline with
      | `Timeout ->
        Runner_process.kill process;
        ignore (Runner_process.wait process : Core_unix.Exit_or_signal.t);
        (match !running with
         | None -> Ok (Outcome.Toplevel_failed "Time limit exceeded")
         | Some r ->
           output_to r None;
           finish
             r
             (Error
                (error
                   r.test
                   (sprintf
                      "Time limit exceeded: evaluation took more than %s"
                      (Time_ns.Span.to_string_hum (Option.value_exn time_limit)))));
           Ok (Stopped_in r.index))
      | `Eof ->
        let status = Runner_process.wait process in
        (match !running with
         | Some r ->
           output_to r None;
           let stderr = slice stderr_path ~pos:r.stderr ~stop:None in
           finish r (Error (error r.test (crash_message ~status ~stderr)));
           Ok (Stopped_in r.index)
         | None when not ready ->
           if first then toplevel_output (slice stdout_path ~pos:0 ~stop:None);
           let stderr = slice stderr_path ~pos:0 ~stop:None in
           Ok (Toplevel_failed (crash_message ~status ~stderr))
         | None -> Ok Finished)
      | `Line line ->
        let%bind.Or_error { stdout; stderr; kind } = Marker.parse line in
        let test i =
          if i < 0 || i >= Array.length tests
          then Or_error.error_s [%message "marker of an unknown test" line]
          else Ok tests.(i)
        in
        let in_test i =
          match !running with
          | Some r when r.index = i -> Ok r
          | _ -> Or_error.error_s [%message "marker outside its test" line]
        in
        (match kind with
         | Ready ->
           if first
           then toplevel_output (slice stdout_path ~pos:0 ~stop:(Some stdout));
           loop ~deadline ~ready:true
         | Start index ->
           let%bind.Or_error test = test index in
           running
           := Some
                { Running.index
                ; test
                ; recorder = Expect_test_runner.Recorder.create ()
                ; stdout
                ; stderr
                };
           loop ~deadline:(new_deadline ()) ~ready
         | Expect point ->
           let%bind.Or_error r =
             match !running with
             | Some r -> Ok r
             | None -> Or_error.error_s [%message "marker outside a test" line]
           in
           let%bind.Or_error point =
             if point < 0 || point >= Array.length binary.expect_points
             then
               Or_error.error_s [%message "marker of an unknown [%expect]" line]
             else Ok binary.expect_points.(point)
           in
           output_to r (Some stdout);
           Expect_test_runner.Recorder.expect r.recorder point;
           loop ~deadline ~ready
         | End index ->
           let%bind.Or_error r = in_test index in
           output_to r (Some stdout);
           finish r (Ok ());
           loop ~deadline:None ~ready
         | Exn (index, message) ->
           let%bind.Or_error r = in_test index in
           output_to r (Some stdout);
           finish r (Error (error r.test message));
           loop ~deadline:None ~ready
         | Done -> loop ~deadline:None ~ready)
    in
    let outcome = loop ~deadline:None ~ready:false in
    if Result.is_error outcome
    then (
      Runner_process.kill process;
      ignore (Runner_process.wait process : Core_unix.Exit_or_signal.t));
    outcome
  in
  let rec run_all start ~first =
    if start >= Array.length tests && not first
    then Ok ()
    else (
      match%bind.Or_error run_from start ~first with
      | Finished -> Ok ()
      | Stopped_in index -> run_all (index + 1) ~first:false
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
        List.iter [ stdout_path; stderr_path ] ~f:(fun path ->
          try Core_unix.unlink path with
          | Core_unix.Unix_error _ -> ());
        try Core_unix.rmdir dir with
        | Core_unix.Unix_error _ -> ())
  in
  let%bind.Or_error () = outcome in
  Array.to_list results
  |> List.mapi ~f:(fun i result ->
    match result with
    | Some result -> Ok result
    | None ->
      Or_error.error_s
        [%message
          "the compiled runner did not run a test"
            ~name:(tests.(i).name.txt : string)])
  |> Or_error.all
;;
