open! Import
module Worker_pool = Stag_build.Worker_pool

(* Runs [tasks], printing, in task order, the messages each sent and how each of
   its children exited. *)
let run
  ?(jobs = 3)
  ?(show = Fn.id)
  ?(on_exit = fun _ ~status:_ ~output:_ -> [])
  tasks
  ~work
  =
  let log = String.Table.create () in
  let add task event = Hashtbl.add_multi log ~key:task ~data:event in
  Worker_pool.run
    ~jobs
    (module String)
    tasks
    ~work
    ~on_message:(fun task message ->
      add task [%sexp Message (show message : string)])
    ~on_exit:(fun task ~status ~output ->
      add
        task
        [%sexp
          Exit (status : Core_unix.Exit_or_signal.t), Output (output : string)];
      on_exit task ~status ~output);
  List.iter
    (Hashtbl.keys log |> List.sort ~compare:String.compare)
    ~f:(fun task ->
      print_s
        [%sexp
          (task : string)
          , (List.rev (Hashtbl.find_multi log task) : Sexp.t list)])
;;

let%expect_test "messages arrive in order, per task" =
  run
    (List.init 5 ~f:(sprintf "task%d"))
    ~work:(fun task ~send ->
      print_endline "kept as output";
      List.iter [ "a"; "b"; "c" ] ~f:(fun m -> send (task ^ "." ^ m)));
  [%expect
    {|
    (task0
     ((Message task0.a) (Message task0.b) (Message task0.c)
      ((Exit (Ok ())) (Output "kept as output\n"))))
    (task1
     ((Message task1.a) (Message task1.b) (Message task1.c)
      ((Exit (Ok ())) (Output "kept as output\n"))))
    (task2
     ((Message task2.a) (Message task2.b) (Message task2.c)
      ((Exit (Ok ())) (Output "kept as output\n"))))
    (task3
     ((Message task3.a) (Message task3.b) (Message task3.c)
      ((Exit (Ok ())) (Output "kept as output\n"))))
    (task4
     ((Message task4.a) (Message task4.b) (Message task4.c)
      ((Exit (Ok ())) (Output "kept as output\n"))))
    |}]
;;

let%expect_test "messages bigger than a pipe's buffer" =
  run
    [ "big" ]
    ~show:(fun message ->
      sprintf
        "%d bytes, all x: %b"
        (String.length message)
        (String.for_all message ~f:(Char.equal 'x')))
    ~work:(fun _ ~send ->
      send (String.make 1_000_000 'x');
      send "");
  [%expect
    {|
    (big
     ((Message "1000000 bytes, all x: true") (Message "0 bytes, all x: true")
      ((Exit (Ok ())) (Output ""))))
    |}]
;;

let%expect_test "a crashed or raising child, and resuming after it" =
  run
    [ "crashes"; "raises" ]
    ~work:(fun task ~send ->
      match task with
      | "crashes" ->
        send "before crashing";
        eprintf "dying\n%!";
        Signal_unix.send_i Signal.kill (`Pid (Core_unix.getpid ()));
        send "unreachable"
      | "raises" ->
        send "before raising";
        failwith "raised"
      | _ -> send "resumed")
    ~on_exit:(fun task ~status ~output:_ ->
      match task, status with
      | "crashes", Error _ -> [ "resumes after crashing" ]
      | _ -> []);
  [%expect
    {|
    (crashes
     ((Message "before crashing")
      ((Exit (Error (Signal sigkill))) (Output "dying\n"))))
    (raises
     ((Message "before raising")
      ((Exit (Error (Exit_non_zero 2))) (Output "(Failure raised)\n"))))
    ("resumes after crashing" ((Message resumed) ((Exit (Ok ())) (Output ""))))
    |}]
;;

(* Each task waits for the other to have started, which only ends if they run at
   once. *)
let%expect_test "tasks run at once" =
  let dir = Filename_unix.temp_dir "worker_pool" "" in
  let marker task = dir ^/ task in
  run ~jobs:2 [ "x"; "y" ] ~work:(fun task ~send ->
    Out_channel.write_all (marker task) ~data:"";
    let other = if String.equal task "x" then "y" else "x" in
    let deadline = Time_ns.add (Time_ns.now ()) (Time_ns.Span.of_sec 30.) in
    let rec wait () =
      if Stdlib.Sys.file_exists (marker other)
      then send "saw the other"
      else if Time_ns.( > ) (Time_ns.now ()) deadline
      then send "timed out"
      else (
        ignore (Core_unix.nanosleep 0.01 : float);
        wait ())
    in
    wait ());
  List.iter [ "x"; "y" ] ~f:(fun task -> Core_unix.unlink (marker task));
  Core_unix.rmdir dir;
  [%expect
    {|
    (x ((Message "saw the other") ((Exit (Ok ())) (Output ""))))
    (y ((Message "saw the other") ((Exit (Ok ())) (Output ""))))
    |}]
;;

let%expect_test "children are killed if [on_message] raises" =
  let pid = ref None in
  let result =
    Result.try_with (fun () ->
      Worker_pool.run
        ~jobs:1
        (module String)
        [ "blocks" ]
        ~work:(fun _ ~send ->
          send (Pid.to_string (Core_unix.getpid ()));
          Core_unix.sleep 600)
        ~on_message:(fun _ message ->
          pid := Some (Pid.of_string message);
          failwith "on_message raised")
        ~on_exit:(fun _ ~status:_ ~output:_ -> []))
  in
  print_s [%sexp (result : (unit, exn) Result.t)];
  print_s
    [%sexp
      "the child is gone"
      , (not (Signal_unix.can_send_to (Option.value_exn !pid)) : bool)];
  [%expect
    {|
    (Error (Failure "on_message raised"))
    ("the child is gone" true)
    |}]
;;

(* Whether [pid] is gone within 10s: once killed, a process is only gone when
   its parent, or init, waits for it. *)
let gone pid =
  let deadline = Time_ns.add (Time_ns.now ()) (Time_ns.Span.of_int_sec 10) in
  let rec loop () =
    if not (Signal_unix.can_send_to pid)
    then true
    else if Time_ns.( > ) (Time_ns.now ()) deadline
    then false
    else (
      ignore (Core_unix.nanosleep 0.01 : float);
      loop ())
  in
  loop ()
;;

let%expect_test "runners a child started are killed with it" =
  let pids = ref [] in
  let dir = Filename_unix.temp_dir "test_worker_pool" "" in
  let result =
    Result.try_with (fun () ->
      Worker_pool.run
        ~on_terminate:Stag_build.Runner_process.kill_all
        ~jobs:2
        (module String)
        [ "a"; "b" ]
        ~work:(fun task ~send ->
          let runner =
            Stag_build.Runner_process.spawn
              ~prog:"sh"
              ~use_path:true
              ~args:[ "-c"; "sleep 600 & echo $$ $! >&3; wait" ]
              ~env:[]
              ~stdin_pipe:false
              ~stdout:(dir ^/ task ^ ".out")
              ~stderr:(dir ^/ task ^ ".err")
          in
          Stag_build.Runner_process.protect runner ~f:(fun () ->
            match Stag_build.Runner_process.read_line runner ~deadline:None with
            | `Line pids ->
              send pids;
              ignore
                (Stag_build.Runner_process.wait runner
                 : Core_unix.Exit_or_signal.t)
            | `Eof | `Timeout -> failwith "no pids"))
        ~on_message:(fun _ message ->
          pids
          := List.map (String.split message ~on:' ') ~f:Pid.of_string @ !pids;
          if List.length !pids = 4 then failwith "on_message raised")
        ~on_exit:(fun _ ~status:_ ~output:_ -> []))
  in
  print_s [%sexp (result : (unit, exn) Result.t)];
  print_s
    [%sexp
      "the runners and their children are gone"
      , ((List.length !pids, List.for_all !pids ~f:gone) : int * bool)];
  [%expect
    {|
    (Error (Failure "on_message raised"))
    ("the runners and their children are gone" (4 true))
    |}]
;;

let%expect_test "a child that ignores SIGTERM is killed after the grace period" =
  let pid = ref None in
  let result =
    Result.try_with (fun () ->
      Worker_pool.run
        ~grace:(Time_ns.Span.of_int_ms 100)
        ~jobs:1
        (module String)
        [ "ignores" ]
        ~work:(fun _ ~send ->
          Signal.Expert.set Signal.term Ignore;
          send (Pid.to_string (Core_unix.getpid ()));
          Core_unix.sleep 600)
        ~on_message:(fun _ message ->
          pid := Some (Pid.of_string message);
          failwith "on_message raised")
        ~on_exit:(fun _ ~status:_ ~output:_ -> []))
  in
  print_s [%sexp (result : (unit, exn) Result.t)];
  print_s [%sexp "the child is gone", (gone (Option.value_exn !pid) : bool)];
  [%expect
    {|
    (Error (Failure "on_message raised"))
    ("the child is gone" true)
    |}]
;;
