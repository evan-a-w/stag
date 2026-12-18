open! Import

module Marker = struct
  module Kind = struct
    type t =
      | Ready
      | Start of int
      | Expect of int
      | End of int
      | Exn of int * string
      | Unknown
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
           | "unknown" -> Some Unknown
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

(* A file the runner writes, read back by byte offsets. Not through a channel,
   whose buffer could be stale once a rerun truncates the file. *)
module Output_file = struct
  type t =
    { path : string
    ; mutable fd : Core_unix.File_descr.t option
    }

  let create path = { path; fd = None }

  let fd t =
    match t.fd with
    | Some fd -> fd
    | None ->
      let fd = Core_unix.openfile t.path ~mode:[ O_RDONLY; O_CLOEXEC ] in
      t.fd <- Some fd;
      fd
  ;;

  (* The bytes in [pos, stop), or to its end without [stop]. *)
  let slice t ~pos ~stop =
    let fd = fd t in
    let length = Int64.to_int_exn (Core_unix.fstat fd).st_size in
    let stop = Option.value_map stop ~default:length ~f:(Int.min length) in
    if stop <= pos
    then ""
    else (
      let buf = Bytes.create (stop - pos) in
      ignore (Core_unix.lseek fd (Int64.of_int pos) ~mode:SEEK_SET : int64);
      let rec fill off =
        if off < Bytes.length buf
        then (
          let n =
            Core_unix.read fd ~buf ~pos:off ~len:(Bytes.length buf - off)
          in
          if n > 0 then fill (off + n) else off)
        else off
      in
      Bytes.To_string.sub buf ~pos:0 ~len:(fill 0))
  ;;

  let close t =
    Option.iter t.fd ~f:Core_unix.close;
    t.fd <- None;
    try Core_unix.unlink t.path with
    | Core_unix.Unix_error _ -> ()
  ;;
end

module Program = struct
  type t =
    { prog : string
    ; use_path : bool
    ; args : string list
    ; expect_points : string Located.t array
    }

  let of_binary ({ path; expect_points } : Compiled_binary.t) =
    { prog = path; use_path = false; args = []; expect_points }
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
        ~env:[]
        ~stdout:stdout_file.path
        ~stderr:stderr_file.path
        ()
    in
    let malformed line = Or_error.error_s [%message "unexpected marker" line] in
    let toplevel_failed message =
      if first
      then toplevel_output (Output_file.slice stdout_file ~pos:0 ~stop:None);
      Ok (Outcome.Toplevel_failed message)
    in
    let rec until_ready ~deadline =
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
          (Runner_process.stop_message
             ~status
             ~stderr:(Output_file.slice stderr_file ~pos:0 ~stop:None))
      | `Line line ->
        let%bind.Or_error { stdout; stderr = _; kind } = Marker.parse line in
        (match kind with
         | Ready ->
           if first
           then
             toplevel_output
               (Output_file.slice stdout_file ~pos:0 ~stop:(Some stdout));
           run_tests from
         | Start _ | Expect _ | End _ | Exn _ | Unknown | Done -> malformed line)
    and run_tests position =
      if position >= Array.length tests
      then finish_runner ()
      else (
        let index, test = tests.(position) in
        if not (Runner_process.write process (sprintf "test %d\n" index))
        then stopped position ~index ~test ~running:None
        else
          run_test
            position
            ~index
            ~test
            ~running:None
            ~deadline:(new_deadline ()))
    and run_test position ~index ~test ~running ~deadline =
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
      | `Eof -> stopped position ~index ~test ~running
      | `Line line ->
        let%bind.Or_error { stdout; stderr; kind } = Marker.parse line in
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
             run_test position ~index ~test ~running ~deadline)
         | End i, Some r when i = index ->
           output_to r (Some stdout);
           finish r (Ok ());
           run_tests (position + 1)
         | Exn (i, exn), Some r when i = index ->
           output_to r (Some stdout);
           finish r (Error (error (Uncaught exn)));
           run_tests (position + 1)
         | (Ready | Start _ | Expect _ | End _ | Exn _ | Unknown | Done), _ ->
           malformed line)
    and stopped position ~index ~test ~running =
      let status = Runner_process.wait process in
      let r =
        Option.value_or_thunk running ~default:(fun () ->
          { Running.test
          ; recorder = Expect_test_runner.Recorder.create ()
          ; stdout = Int64.to_int_exn (Core_unix.stat stdout_file.path).st_size
          ; stderr = Int64.to_int_exn (Core_unix.stat stderr_file.path).st_size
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
                 ; kind = Runner_process.stopped ~status ~stderr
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
      until_ready ~deadline:(new_deadline ()))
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
