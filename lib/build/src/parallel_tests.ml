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
        "N run the tests of up to N files at once, each file's in a process of \
         its own (default: the number of cores)"
  in
  if jobs < 1 then failwith "-j must be at least 1";
  jobs
;;

let parallel ~jobs shards = jobs > 1 && List.length shards > 1

let crashed (test : Typed.Expect_test.t) ~status ~output =
  Expect_test_runner.Recorder.finish
    (Expect_test_runner.Recorder.create ())
    test
    (Error
       (Stag_eval.Runtime_error.to_error
          (Stag_eval.Runtime_error.create
             ~loc:test.name.loc
             (Runner_process.stop_message ~status ~stderr:output))))
;;

module Interpreted_message = struct
  type t = int * Expect_test_runner.Test_result.t [@@deriving bin_io]
end

let interpreted ~jobs ~limits driver tests =
  Timings.record Tests
  @@ fun () ->
  let tests = Array.of_list tests in
  let shards = Shard.of_tests tests in
  if not (parallel ~jobs shards)
  then
    Array.to_list tests
    |> List.map ~f:(Expect_test_runner.run_one ~limits driver)
  else (
    let results = Array.map tests ~f:(fun _ -> None) in
    Worker_pool.run
      ~jobs
      (module Interpreted_message)
      shards
      ~work:(fun { Shard.start; stop } ~send ->
        for i = start to stop - 1 do
          send (i, Expect_test_runner.run_one ~limits driver tests.(i))
        done)
      ~on_message:(fun (_ : Shard.t) (i, result) -> results.(i) <- Some result)
      ~on_exit:(fun { start; stop } ~status ~output ->
        match
          List.range start stop
          |> List.find ~f:(fun i -> Option.is_none results.(i))
        with
        | None -> []
        | Some i ->
          results.(i) <- Some (crashed tests.(i) ~status ~output);
          if i + 1 < stop then [ { Shard.start = i + 1; stop } ] else []);
    Array.to_list results |> List.map ~f:(fun result -> Option.value_exn result))
;;

module Compiled_message = struct
  type t =
    | Toplevel_output of string
    | Finished of Expect_test_runner.Test_result.t list
    | Failed of string
  [@@deriving bin_io]
end

let compiled ~jobs program ~time_limit ~toplevel_output tests =
  let shards = Shard.of_tests (Array.of_list tests) in
  if not (parallel ~jobs shards)
  then Compiled_test_runner.run program ~time_limit ~toplevel_output tests
  else (
    let outcomes = Array.of_list_map shards ~f:(fun _ -> None) in
    Worker_pool.run
      ~on_terminate:Runner_process.kill_all
      ~jobs
      (module Compiled_message)
      (List.mapi shards ~f:(fun index shard -> index, shard))
      ~work:(fun (index, { Shard.start; stop }) ~send ->
        let toplevel_output =
          if index = 0
          then fun output -> send (Toplevel_output output)
          else ignore
        in
        send
          (match
             Compiled_test_runner.run
               program
               ~time_limit
               ~toplevel_output
               ~start
               ~stop
               tests
           with
           | Ok results -> Finished results
           | Error error -> Failed (Error.to_string_hum error)))
      ~on_message:(fun (index, _) -> function
        | Toplevel_output output -> toplevel_output output
        | Finished results -> outcomes.(index) <- Some (Ok results)
        | Failed message ->
          outcomes.(index) <- Some (Error (Error.of_string message)))
      ~on_exit:(fun (index, _) ~status ~output ->
        if Option.is_none outcomes.(index)
        then
          outcomes.(index)
          <- Some
               (Or_error.error_string
                  (sprintf
                     "A process running tests stopped: %s"
                     (Runner_process.stop_message ~status ~stderr:output)));
        []);
    (* The first error, as running them in one process stops at it. *)
    Array.fold_result outcomes ~init:[] ~f:(fun acc outcome ->
      let%map.Or_error results = Option.value_exn outcome in
      List.rev_append results acc)
    |> Or_error.map ~f:List.rev)
;;
