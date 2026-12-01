open! Import
module Runtime_error = Stag_eval.Runtime_error

module Server = struct
  module Process = struct
    type t =
      { process : Runner_process.t
      ; mutable session : int option
      }
  end

  type t =
    { binary : Compiled_binary.t
    ; fake_clock : Time_ns.Span.t option
    ; dir : string
    ; mutable process : Process.t option
    }

  let stderr_path t = t.dir ^/ "stderr"

  let stop t =
    Option.iter t.process ~f:(fun { process; _ } ->
      ignore (Runner_process.write process "quit\n" : bool);
      Runner_process.kill process;
      ignore (Runner_process.wait process : Core_unix.Exit_or_signal.t));
    t.process <- None
  ;;

  (* After its replies end: why it stopped. *)
  let stopped t (process : Process.t) =
    let status = Runner_process.wait process.process in
    t.process <- None;
    let stderr =
      try In_channel.read_all (stderr_path t) with
      | Sys_error _ -> ""
    in
    Runner_process.stop_message ~status ~stderr
  ;;

  let start t =
    let process =
      Runner_process.spawn
        ~prog:t.binary.path
        ~env:
          (Option.value_map t.fake_clock ~default:[] ~f:(fun tick ->
             [ ( "STAG_BENCH_FAKE_TICK_NS"
               , Int.to_string (Time_ns.Span.to_int_ns tick) )
             ]))
        ~stdin_pipe:true
        ~stdout:"/dev/null"
        ~stderr:(stderr_path t)
    in
    let process = { Process.process; session = None } in
    t.process <- Some process;
    match Runner_process.read_line process.process ~deadline:None with
    | `Line "ready" -> Ok process
    | `Line line ->
      stop t;
      Error (sprintf "Malformed reply of the bench server: %S" line)
    | `Eof | `Timeout ->
      Error ("The program's toplevel failed: " ^ stopped t process)
  ;;

  (* Sends [command] and reads the reply, an error if it crashed, which ends its
     process. *)
  let request t command =
    let%bind.Result process =
      match t.process with
      | Some process -> Ok process
      | None -> start t
    in
    let (_ : bool) = Runner_process.write process.process (command ^ "\n") in
    match Runner_process.read_line process.process ~deadline:None with
    | `Line line -> Ok (process, line)
    | `Eof | `Timeout -> Error (stopped t process)
  ;;

  let exn_message line = String.chop_prefix line ~prefix:"exn "

  let malformed t line =
    stop t;
    Error (sprintf "Malformed reply of the bench server: %S" line)
  ;;

  let start_session t index =
    match t.process with
    | Some { session = Some session; _ } when session = index -> Ok ()
    | _ ->
      let%bind.Result process, line = request t (sprintf "session %d" index) in
      (match line, exn_message line with
       | "ready", _ ->
         process.session <- Some index;
         Ok ()
       | _, Some message ->
         process.session <- None;
         Error message
       | _, None -> malformed t line)
  ;;

  let run t ~session iterations =
    let%bind.Result () = start_session t session in
    let%bind.Result process, line = request t (sprintf "run %d" iterations) in
    match String.split line ~on:' ', exn_message line with
    | [ "ok"; ns; heap_words; stack_words; collections ], _ ->
      (match
         ( Int.of_string_opt ns
         , Float.of_string_opt heap_words
         , Float.of_string_opt stack_words
         , Float.of_string_opt collections )
       with
       | Some ns, Some heap_words, Some stack_words, Some collections ->
         Ok
           ( Time_ns.Span.of_int_ns ns
           , Measure.Alloc.Stag { heap_words; stack_words; collections } )
       | _ -> malformed t line)
    | _, Some message ->
      process.session <- None;
      Error message
    | _, None -> malformed t line
  ;;
end

type t =
  { server : Server.t
  ; benches : Measure.Suite.Bench.t list
  }

let benches t = t.benches

let close t =
  Server.stop t.server;
  List.iter
    [ (fun () -> Core_unix.unlink (Server.stderr_path t.server))
    ; (fun () -> Core_unix.rmdir t.server.dir)
    ]
    ~f:(fun remove ->
      try remove () with
      | Core_unix.Unix_error _ -> ())
;;

let error ~loc message =
  Runtime_error.to_error (Runtime_error.create ~loc message)
;;

let create ?files options ~cache_dir ~fake_clock ~source driver =
  let benches =
    (Driver.checked driver).program.benches
    |> List.filter ~f:(fun (bench : Typed.Bench.t) ->
      Option.for_all files ~f:(fun files ->
        Set.mem files (Loc.file_name bench.name.loc)))
  in
  let seen = String.Table.create () in
  let claim name ~(loc : Loc.t) =
    match Hashtbl.find seen name with
    | Some (previous : Loc.t) -> Error previous
    | None ->
      Hashtbl.set seen ~key:name ~data:loc;
      Ok ()
  in
  let%bind.Result () =
    List.filter_map benches ~f:(fun (bench : Typed.Bench.t) ->
      match bench.param with
      | Some _ -> None
      | None ->
        let name = bench.name.txt
        and loc = bench.name.loc in
        Some
          (claim name ~loc
           |> Result.map_error ~f:(fun previous ->
             Diagnostic.create
               ~loc
               ~notes:[ { loc = previous; message = "The other is here" } ]
               (sprintf "Two benchmarks are named %S" name))))
    |> Result.all_unit
  in
  (* Each bench's sessions, by their index in [sessions]. *)
  let sessions =
    List.concat_map benches ~f:(fun (bench : Typed.Bench.t) ->
      match bench.param with
      | None ->
        [ { Core_ir.Lower.Harness.Bench_session.param = None
          ; body = bench.body
          }
        ]
      | Some (ident, args) ->
        List.map args ~f:(fun arg ->
          { Core_ir.Lower.Harness.Bench_session.param = Some (ident, arg)
          ; body = bench.body
          }))
  in
  let%map.Result binary =
    Compiled_binary.build options ~cache_dir driver (Bench_server sessions)
    |> Result.map_error ~f:Diagnostic.of_runtime_error
  in
  let server =
    { Server.binary
    ; fake_clock
    ; dir = Filename_unix.temp_dir "stag_bench" ""
    ; process = None
    }
  in
  let routine ~loc session : Measure.Routine.t =
    Self_timed
      (fun iterations ->
        Server.run server ~session iterations
        |> Result.map ~f:(fun (time, alloc) -> time, Some alloc)
        |> Result.map_error ~f:(error ~loc))
  in
  let next_session = ref 0 in
  let take_session () =
    let session = !next_session in
    incr next_session;
    session
  in
  let benches =
    List.map benches ~f:(fun (bench : Typed.Bench.t) : Measure.Suite.Bench.t ->
      let name = bench.name.txt
      and loc = bench.name.loc in
      match bench.param with
      | None -> Single { name; routine = routine ~loc (take_session ()) }
      | Some (_, args) ->
        Parameterised
          { name
          ; args =
              List.mapi args ~f:(fun i (arg : Typed.Expr.t) ->
                let session = take_session () in
                fun () ->
                  let label =
                    Bench_runner.label
                      (match source arg.loc with
                       | Some text ->
                         String.split_on_chars text ~on:[ ' '; '\n'; '\t' ]
                         |> List.filter ~f:(Fn.non String.is_empty)
                         |> String.concat ~sep:" "
                       | None -> Int.to_string i)
                  in
                  let%bind.Or_error () =
                    claim (name ^ "/" ^ label) ~loc
                    |> Result.map_error ~f:(fun previous ->
                      error
                        ~loc
                        (sprintf
                           "Two benchmarks are named %S, the other at %s"
                           (name ^ "/" ^ label)
                           (Loc.to_string previous)))
                  in
                  let%map.Or_error () =
                    Server.start_session server session
                    |> Result.map_error ~f:(error ~loc)
                  in
                  label, routine ~loc session)
          })
  in
  { server; benches }
;;

let param =
  let%map_open.Command compiled =
    flag
      "compiled"
      no_arg
      ~doc:" run the benchmarks compiled to a native binary"
  and options = Compiled_binary.Options.param in
  match compiled, options with
  | false, None -> None
  | false, Some _ -> failwith "-runtime and -O need -compiled"
  | true, options ->
    Some (Option.value options ~default:Compiled_binary.Options.default)
;;

let read_source ~root (loc : Loc.t) =
  if Loc.is_none loc
  then None
  else (
    try
      let contents =
        In_channel.read_all
          (let file = Loc.file_name loc in
           if Filename.is_relative file then root ^/ file else file)
      in
      let start = loc.start.#offset
      and stop = loc.stop.#offset in
      if 0 <= start && start <= stop && stop <= String.length contents
      then Some (String.sub contents ~pos:start ~len:(stop - start))
      else None
    with
    | Sys_error _ -> None)
;;

let readme ~cache_dir =
  sprintf
    "With -compiled, the benchmarks run in a native binary, built (see \
     -runtime and -O) and cached in %s/, which times them and counts what they \
     allocate on the stag runtime's heap and data stack. Its baselines can \
     only be compared with other compiled runs. A parameterised benchmark's \
     labels are the source text of its arguments."
    cache_dir
;;
