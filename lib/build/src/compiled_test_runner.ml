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

module Outcome = struct
  type t =
    | Finished
    | Stopped_in of int
    | Toplevel_failed of string
end

let run
  (program : Program.t)
  ~time_limit
  ~toplevel_output
  ?(start = 0)
  ?stop
  tests
  =
  let tests = Array.of_list tests in
  let stop = Option.value stop ~default:(Array.length tests) in
  if start < 0 || stop > Array.length tests || start > stop
  then
    raise_s
      [%message
        "Compiled_test_runner.run: bad range"
          (start : int)
          (stop : int)
          ~tests:(Array.length tests : int)];
  let results = Array.map tests ~f:(fun _ -> None) in
  let dir = Filename_unix.temp_dir "stag_test" "" in
  let stdout_file = Output_file.create (dir ^/ "stdout") in
  let stderr_file = Output_file.create (dir ^/ "stderr") in
  let time_limit_message =
    lazy
      (sprintf
         "Time limit exceeded: evaluation took more than %s"
         (Time_ns.Span.to_string_hum (Option.value_exn time_limit)))
  in
  (* Runs the tests from [start] on, in a runner of its own. *)
  let run_from start ~first =
    let process =
      Runner_process.spawn
        ~prog:program.prog
        ~use_path:program.use_path
        ~args:program.args
        ~env:
          [ "STAG_TEST_START", Int.to_string start
          ; "STAG_TEST_STOP", Int.to_string stop
          ]
        ~stdin_pipe:false
        ~stdout:stdout_file.path
        ~stderr:stderr_file.path
    in
    let running = ref None in
    let new_deadline () =
      Option.map time_limit ~f:(Time_ns.add (Time_ns.now ()))
    in
    let output_to (r : Running.t) offset =
      Expect_test_runner.Recorder.output
        r.recorder
        (Output_file.slice stdout_file ~pos:r.stdout ~stop:offset);
      Option.iter offset ~f:(fun offset -> r.stdout <- offset)
    in
    let finish (r : Running.t) result =
      results.(r.index)
      <- Some (Expect_test_runner.Recorder.finish r.recorder r.test result);
      running := None
    in
    let toplevel_failed ~status =
      if first
      then toplevel_output (Output_file.slice stdout_file ~pos:0 ~stop:None);
      let stderr = Output_file.slice stderr_file ~pos:0 ~stop:None in
      Outcome.Toplevel_failed (Runner_process.stop_message ~status ~stderr)
    in
    let rec loop ~deadline ~ready =
      match Runner_process.read_line process ~deadline with
      | `Timeout ->
        Runner_process.kill process;
        ignore (Runner_process.wait process : Core_unix.Exit_or_signal.t);
        (match !running with
         | None ->
           if first
           then
             toplevel_output (Output_file.slice stdout_file ~pos:0 ~stop:None);
           Ok (Outcome.Toplevel_failed (force time_limit_message))
         | Some r ->
           output_to r None;
           finish r (Error (error r.test (force time_limit_message)));
           Ok (Stopped_in r.index))
      | `Eof ->
        let status = Runner_process.wait process in
        (match !running with
         | Some r ->
           output_to r None;
           let stderr =
             Output_file.slice stderr_file ~pos:r.stderr ~stop:None
           in
           finish
             r
             (Error (error r.test (Runner_process.stop_message ~status ~stderr)));
           Ok (Stopped_in r.index)
         | None when not ready -> Ok (toplevel_failed ~status)
         | None -> Ok Finished)
      | `Line line ->
        let%bind.Or_error { stdout; stderr; kind } = Marker.parse line in
        let test i =
          if i < start || i >= stop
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
           then
             toplevel_output
               (Output_file.slice stdout_file ~pos:0 ~stop:(Some stdout));
           loop ~deadline:None ~ready:true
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
             if point < 0 || point >= Array.length program.expect_points
             then
               Or_error.error_s [%message "marker of an unknown [%expect]" line]
             else Ok program.expect_points.(point)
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
    Runner_process.protect process ~f:(fun () ->
      loop ~deadline:(new_deadline ()) ~ready:false)
  in
  let rec run_all start ~first =
    if start >= stop && not first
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
      ~f:(fun () -> run_all start ~first:true)
      ~finally:(fun () ->
        Output_file.close stdout_file;
        Output_file.close stderr_file;
        try Core_unix.rmdir dir with
        | Core_unix.Unix_error _ -> ())
  in
  let%bind.Or_error () = outcome in
  Array.sub results ~pos:start ~len:(stop - start)
  |> Array.to_list
  |> List.mapi ~f:(fun i result ->
    let i = start + i in
    match result with
    | Some result -> Ok result
    | None ->
      Or_error.error_s
        [%message
          "the compiled runner did not run a test"
            ~name:(tests.(i).name.txt : string)])
  |> Or_error.all
;;
