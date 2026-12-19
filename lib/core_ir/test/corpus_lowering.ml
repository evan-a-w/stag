open! Import

let tests_dir = "../../../tests"
let bench_dir = "../../../bench/programs"

(* Deterministic limits only: a wall-clock limit fails whenever the machine is
   loaded, and fuel bounds a runaway evaluation as surely. *)
let corpus_limits =
  { Limits.fuel = Some 100_000_000
  ; max_depth = Some 100_000
  ; time_limit = None
  }
;;

let lower_and_verify_file ~dir filename =
  let full_path = Filename.concat dir filename in
  let source_file =
    { Source_file.path = filename; contents = In_channel.read_all full_path }
  in
  let out = Buffer.create 64 in
  match
    Driver.check_files
      ~interpreter:Runtime_eval.interpreter
      ~limits:corpus_limits
      ~output:(Buffer.add_string out)
      [ source_file ]
  with
  | Error errs ->
    Error (Error.create_s [%message "Check_error" (errs : Driver.Error.t list)])
  | Ok driver ->
    let rt = Runtime_eval.of_interpreter (Driver.interpreter driver) in
    Exn.protect
      ~finally:(fun () -> Runtime_eval.destroy rt)
      ~f:(fun () ->
        let checked = Driver.checked driver in
        let toplevels =
          List.concat_map checked.program.items ~f:Typed.Program.Item.toplevels
        in
        let expect_exprs =
          List.mapi checked.program.expect_tests ~f:(fun i t ->
            sprintf "expect_%d" i, t.body)
        in
        let bench_exprs =
          List.concat_mapi checked.program.benches ~f:(fun i b ->
            match b.param with
            | None -> [ sprintf "bench_%d" i, b.body ]
            | Some (_param, arg_exprs) ->
              List.mapi arg_exprs ~f:(fun j arg ->
                sprintf "bench_%d_arg_%d" i j, arg))
        in
        match
          Core_ir.Lower.of_lower
            (Runtime_eval.lower rt)
            ~state:(Runtime_eval.runtime_state rt)
            ~toplevels
            ~extra_exprs:(expect_exprs @ bench_exprs)
            ()
        with
        | Error err -> Error err
        | Ok prog ->
          (match Core_ir.Verify.check_program prog with
           | Error verr ->
             Error
               (Error.create_s
                  [%message
                    "VERIFY FAILED" (filename : string) (verr : Error.t)])
           | Ok () -> Ok (Map.length prog.functions, Map.length prog.statics)))
;;

let summarize_result = function
  | Ok (fns, _statics) -> sprintf "Ok (%d fns)" fns
  | Error err -> sprintf "ERROR: %s" (Error.to_string_hum err)
;;

let print_results ~label ~dir files =
  let results =
    List.map files ~f:(fun file ->
      file, lower_and_verify_file ~dir file |> summarize_result)
  in
  print_s [%message label (results : (string * string) list)]
;;

let tests_shard ~shard ~shards =
  print_results
    ~label:(sprintf "tests/*.stag, shard %d of %d" shard shards)
    ~dir:tests_dir
    (Corpus.shard tests_dir ~shard ~shards)
;;

let bench () =
  print_results
    ~label:"bench/programs/*.stag"
    ~dir:bench_dir
    (Corpus.stag_files bench_dir)
;;
