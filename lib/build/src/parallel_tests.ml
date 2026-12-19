open! Import

(* The tests from [start] up to [stop]: those of a file, which are together, as
   tests run in the order of their modules. *)
module Shard = struct
  type t =
    { start : int
    ; stop : int
    }

  let of_tests (tests : Typed.Expect_test.t array) =
    let file i = Loc.file_name tests.(i).name.loc in
    let rec from start acc =
      if start >= Array.length tests
      then List.rev acc
      else (
        let rec stop i =
          if i < Array.length tests && String.equal (file i) (file start)
          then stop (i + 1)
          else i
        in
        let stop = stop (start + 1) in
        from stop ({ start; stop } :: acc))
    in
    from 0 []
  ;;
end

let default_jobs () = Stdlib.Domain.recommended_domain_count ()

let jobs_param =
  let%map_open.Command jobs =
    flag
      "-j"
      (optional_with_default (default_jobs ()) int)
      ~doc:
        "N run the tests of up to N files at once (default: the number of \
         cores). For every N, each file's tests run in a process of their own, \
         so they don't see state changed by the tests of other files."
  in
  if jobs < 1 then failwith "-j must be at least 1";
  jobs
;;

(* What the worker running a shard's tests says, with offsets in the file it
   writes the tests' output to, and in its stderr. *)
module Interpreted_message = struct
  type t =
    | Started of
        { test : int
        ; output : int
        ; stderr : int
        }
    | Expect of
        { point : string Located.t
        ; output : int
        }
    | Ended of
        { error : Runtime_error.Report.t option
        ; output : int
        }
  [@@deriving bin_io]
end

let tests_output scratch_dir = scratch_dir ^/ "tests"

(* Runs the tests of [shard], writing their output to [tests_output]: written
   straight to the file, it is there up to a crash. *)
let interpreted_work ~limits driver tests { Shard.start; stop } worker =
  let file =
    Core_unix.openfile
      (tests_output (Worker_pool.Worker.scratch_dir worker))
      ~mode:[ O_WRONLY; O_CREAT; O_APPEND; O_CLOEXEC ]
      ~perm:0o600
  in
  let written = ref 0 in
  let write output =
    let length = String.length output in
    let rec from pos =
      if pos < length
      then
        from
          (pos
           + Core_unix.write_substring file ~buf:output ~pos ~len:(length - pos)
          )
    in
    from 0;
    written := !written + length
  in
  let send (message : Interpreted_message.t) =
    Worker_pool.Worker.send worker message
  in
  for test = start to stop - 1 do
    Out_channel.flush stdout;
    Out_channel.flush stderr;
    let stderr =
      Int64.to_int_exn (Core_unix.lseek Core_unix.stderr 0L ~mode:SEEK_CUR)
    in
    send (Started { test; output = !written; stderr });
    let result =
      Expect_test_runner.evaluate
        ~limits
        driver
        tests.(test)
        ~output:write
        ~expect:(fun point -> send (Expect { point; output = !written }))
    in
    send (Ended { error = Result.error result; output = !written })
  done
;;

(* A test of a shard running in a worker, and what of it was read. *)
module Running = struct
  type t =
    { test : int
    ; recorder : Expect_test_runner.Recorder.t
    ; started : Time_ns.t
    ; mutable output : int
    ; stderr : int
    }
end

(* Once the interpreter's own time limit should have stopped a test, its worker
   is killed, eg. if the test is blocked in a system call. *)
let time_limit_grace = Time_ns.Span.of_int_sec 1

let interpreted ~jobs ~(limits : Limits.t) driver tests =
  Timings.record Tests
  @@ fun () ->
  let tests = Array.of_list tests in
  let results = Array.map tests ~f:(fun _ -> None) in
  (* By the start of each running shard. *)
  let running = Int.Table.create () in
  let files = Int.Table.create () in
  let file { Shard.start; _ } ~scratch_dir =
    Hashtbl.find_or_add files start ~default:(fun () ->
      Output_file.create (tests_output scratch_dir))
  in
  let read (r : Running.t) file ~until =
    Expect_test_runner.Recorder.output
      r.recorder
      (Output_file.slice file ~pos:r.output ~stop:until);
    Option.iter until ~f:(fun until -> r.output <- until)
  in
  let finish (r : Running.t) error =
    results.(r.test)
    <- Some
         (Expect_test_runner.Recorder.finish
            r.recorder
            tests.(r.test)
            (Option.value_map error ~default:(Ok ()) ~f:Result.fail))
  in
  Exn.protect
    ~finally:(fun () -> Hashtbl.iter files ~f:Output_file.close)
    ~f:(fun () ->
      Worker_pool.run
        ~jobs
        (module Interpreted_message)
        (Shard.of_tests tests)
        ~work:(interpreted_work ~limits driver tests)
        ~deadline:(fun { start; _ } ->
          let%bind.Option time_limit = limits.time_limit in
          let%map.Option (r : Running.t) = Hashtbl.find running start in
          Time_ns.add r.started (Time_ns.Span.( + ) time_limit time_limit_grace))
        ~on_message:(fun shard message ~scratch_dir ->
          let file = file shard ~scratch_dir in
          match message with
          | Started { test; output; stderr } ->
            Hashtbl.set
              running
              ~key:shard.start
              ~data:
                { Running.test
                ; recorder = Expect_test_runner.Recorder.create ()
                ; started = Time_ns.now ()
                ; output
                ; stderr
                }
          | Expect { point; output } ->
            let r = Hashtbl.find_exn running shard.start in
            read r file ~until:(Some output);
            Expect_test_runner.Recorder.expect r.recorder point
          | Ended { error; output } ->
            let r = Hashtbl.find_exn running shard.start in
            Hashtbl.remove running shard.start;
            read r file ~until:(Some output);
            finish r error)
        ~on_exit:(fun ({ start; stop } as shard) ending ~output ~scratch_dir ->
          let file = file shard ~scratch_dir in
          Hashtbl.remove files start;
          Exn.protect
            ~finally:(fun () -> Output_file.close file)
            ~f:(fun () ->
              match
                List.range start stop
                |> List.find ~f:(fun i -> Option.is_none results.(i))
              with
              | None -> []
              | Some test ->
                let r =
                  match Hashtbl.find_and_remove running start with
                  | Some r when r.test = test ->
                    read r file ~until:None;
                    r
                  | _ ->
                    { Running.test
                    ; recorder = Expect_test_runner.Recorder.create ()
                    ; started = Time_ns.now ()
                    ; output = 0
                    ; stderr = 0
                    }
                in
                let kind : Runtime_error.Report.Kind.t =
                  match ending with
                  | Timed_out ->
                    Exceeded (Time (Option.value_exn limits.time_limit))
                  | Exited status ->
                    Runner_process.crashed
                      ~status
                      ~stderr:(String.drop_prefix output r.stderr)
                in
                finish r (Some { loc = tests.(test).name.loc; kind });
                if test + 1 < stop
                then [ { Shard.start = test + 1; stop } ]
                else []))
        ());
  Array.to_list results |> List.map ~f:(fun result -> Option.value_exn result)
;;

module Compiled_message = struct
  type t =
    | Toplevel_output of string
    | Finished of Expect_test_runner.Test_result.t list
    | Failed of Error.t
  [@@deriving bin_io]
end

let compiled ~jobs program ~time_limit ~toplevel_output tests =
  let shards =
    match Shard.of_tests (Array.of_list tests) with
    | [] -> [ { Shard.start = 0; stop = 0 } ] (* Run the toplevel. *)
    | shards -> shards
  in
  let outcomes = Array.of_list_map shards ~f:(fun _ -> None) in
  Worker_pool.run
    ~jobs
    (module Compiled_message)
    (List.mapi shards ~f:(fun index shard -> index, shard))
    ~work:(fun (index, { Shard.start; stop }) worker ->
      let toplevel_output =
        if index = 0
        then
          fun output ->
          Worker_pool.Worker.send worker (Toplevel_output output)
        else ignore
      in
      Worker_pool.Worker.send
        worker
        (match
           Compiled_test_runner.run
             ~group_owner:
               { adopt = Worker_pool.Worker.adopt_group worker
               ; release = Worker_pool.Worker.release_group worker
               ; lifeline = Worker_pool.Worker.lifeline worker
               ; abandon = (fun () -> Worker_pool.Worker.abandon worker)
               }
             ~in_dir:(Worker_pool.Worker.scratch_dir worker)
             program
             ~time_limit
             ~toplevel_output
             ~indices:(List.range start stop)
             tests
         with
         | Ok results -> Finished results
         | Error error -> Failed error))
    ~on_message:(fun (index, _) message ~scratch_dir:_ ->
      match message with
      | Toplevel_output output -> toplevel_output output
      | Finished results -> outcomes.(index) <- Some (Ok results)
      | Failed error -> outcomes.(index) <- Some (Error error))
    ~on_exit:(fun (index, _) ending ~output ~scratch_dir:_ ->
      if Option.is_none outcomes.(index)
      then
        outcomes.(index)
        <- Some
             (Or_error.error_s
                [%message
                  "A process running tests stopped"
                    (ending : Worker_pool.Ending.t)
                    (output : string)]);
      [])
    ();
  (* The first error, as running them in one process stops at it. *)
  Array.fold_result outcomes ~init:[] ~f:(fun acc outcome ->
    let%map.Or_error results = Option.value_exn outcome in
    List.rev_append results acc)
  |> Or_error.map ~f:List.rev
;;
