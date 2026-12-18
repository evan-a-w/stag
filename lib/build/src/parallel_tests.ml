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
  if jobs < 1 || jobs > Worker_pool.max_jobs
  then failwithf "-j must be from 1 to %d" Worker_pool.max_jobs ();
  jobs
;;

module Interpreted_message = struct
  type t =
    | Started of int
    | Output of string
    | Expect of string Located.t
    | Ended of Runtime_error.Report.t option
  [@@deriving bin_io]
end

let interpreted ~jobs ~limits driver tests =
  Timings.record Tests
  @@ fun () ->
  let tests = Array.of_list tests in
  let results = Array.map tests ~f:(fun _ -> None) in
  (* The test each shard, by its start, is running, and its recorder. *)
  let running = Int.Table.create () in
  Worker_pool.run
    ~jobs
    (module Interpreted_message)
    (Shard.of_tests tests)
    ~work:(fun { Shard.start; stop } worker ->
      for i = start to stop - 1 do
        Worker_pool.Worker.send worker (Started i);
        let result =
          Expect_test_runner.evaluate
            ~limits
            driver
            tests.(i)
            ~output:(fun output ->
              Worker_pool.Worker.send worker (Output output))
            ~expect:(fun point -> Worker_pool.Worker.send worker (Expect point))
        in
        Worker_pool.Worker.send worker (Ended (Result.error result))
      done)
    ~on_message:(fun { start; stop = _ } -> function
      | Started i ->
        Hashtbl.set
          running
          ~key:start
          ~data:(i, Expect_test_runner.Recorder.create ())
      | Output output ->
        let _, recorder = Hashtbl.find_exn running start in
        Expect_test_runner.Recorder.output recorder output
      | Expect point ->
        let _, recorder = Hashtbl.find_exn running start in
        Expect_test_runner.Recorder.expect recorder point
      | Ended error ->
        let i, recorder = Hashtbl.find_exn running start in
        Hashtbl.remove running start;
        results.(i)
        <- Some
             (Expect_test_runner.Recorder.finish
                recorder
                tests.(i)
                (Option.value_map error ~default:(Ok ()) ~f:Result.fail)))
    ~on_exit:(fun { start; stop } ~status ~output ->
      let recorder = Hashtbl.find_and_remove running start in
      match
        List.range start stop
        |> List.find ~f:(fun i -> Option.is_none results.(i))
      with
      | None -> []
      | Some i ->
        let recorder =
          match recorder with
          | Some (j, recorder) when j = i -> recorder
          | _ -> Expect_test_runner.Recorder.create ()
        in
        results.(i)
        <- Some
             (Expect_test_runner.Recorder.finish
                recorder
                tests.(i)
                (Error
                   { loc = tests.(i).name.loc
                   ; kind = Runner_process.stopped ~status ~stderr:output
                   }));
        if i + 1 < stop then [ { Shard.start = i + 1; stop } ] else []);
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
  let shards = Shard.of_tests (Array.of_list tests) in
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
    ~on_message:(fun (index, _) -> function
      | Toplevel_output output -> toplevel_output output
      | Finished results -> outcomes.(index) <- Some (Ok results)
      | Failed error -> outcomes.(index) <- Some (Error error))
    ~on_exit:(fun (index, _) ~status ~output ->
      if Option.is_none outcomes.(index)
      then
        outcomes.(index)
        <- Some
             (Or_error.error_s
                [%message
                  "A process running tests stopped"
                    ~_:
                      (Runner_process.stop_message ~status ~stderr:output
                       : string)]);
      []);
  (* The first error, as running them in one process stops at it. *)
  Array.fold_result outcomes ~init:[] ~f:(fun acc outcome ->
    let%map.Or_error results = Option.value_exn outcome in
    List.rev_append results acc)
  |> Or_error.map ~f:List.rev
;;
