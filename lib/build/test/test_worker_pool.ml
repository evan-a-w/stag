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
    ~work:(fun task worker ->
      let send = Worker_pool.Worker.send worker in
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
    ~work:(fun _ worker ->
      let send = Worker_pool.Worker.send worker in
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
    ~work:(fun task worker ->
      let send = Worker_pool.Worker.send worker in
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
      ((Exit (Error (Exit_non_zero 2))) (Output "Failure(\"raised\")\n"))))
    ("resumes after crashing" ((Message resumed) ((Exit (Ok ())) (Output ""))))
    |}]
;;

(* Each task waits for the other to have started, which only ends if they run at
   once. *)
let%expect_test "tasks run at once" =
  let dir = Filename_unix.temp_dir "worker_pool" "" in
  let marker task = dir ^/ task in
  run ~jobs:2 [ "x"; "y" ] ~work:(fun task worker ->
    let send = Worker_pool.Worker.send worker in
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

let pids message = List.map (String.split message ~on:' ') ~f:Pid.of_string

(* A worker reporting its pid, then the pids of a process it started and of a
   runner, which started one of its own. *)
let spawn_and_block worker =
  let send = Worker_pool.Worker.send worker in
  send (Pid.to_string (Core_unix.getpid ()));
  let dir = Worker_pool.Worker.scratch_dir worker in
  let process = Core_unix.create_process ~prog:"sleep" ~args:[ "600" ] in
  let runner =
    Stag_build.Runner_process.spawn
      ~group_owner:
        { adopt = Worker_pool.Worker.adopt_group worker
        ; release = Worker_pool.Worker.release_group worker
        }
      ~prog:"sh"
      ~use_path:true
      ~args:[ "-c"; "sleep 600 & echo $$ $! >&3; wait" ]
      ~env:[]
      ~stdout:(dir ^/ "out")
      ~stderr:(dir ^/ "err")
      ()
  in
  match Stag_build.Runner_process.read_line runner ~deadline:None with
  | `Line runner_pids ->
    send (sprintf "%s %s %s" (Pid.to_string process.pid) runner_pids dir);
    Core_unix.sleep 600
  | `Eof | `Timeout -> failwith "no pids"
;;

module Spawned = struct
  type t =
    { worker : Pid.t
    ; others : Pid.t list
    ; scratch_dir : string
    }

  let of_messages = function
    | [ worker; others ] ->
      let others = String.split others ~on:' ' in
      let scratch_dir = List.last_exn others in
      { worker = Pid.of_string worker
      ; others = List.map (List.drop_last_exn others) ~f:Pid.of_string
      ; scratch_dir
      }
    | messages ->
      raise_s [%message "unexpected messages" (messages : string list)]
  ;;

  let print { worker; others; scratch_dir } =
    print_s
      [%sexp
        { worker_gone = (gone worker : bool)
        ; others_gone =
            ((List.length others, List.for_all others ~f:gone) : int * bool)
        ; scratch_dir_gone = (not (Stdlib.Sys.file_exists scratch_dir) : bool)
        }]
  ;;
end

let%expect_test "a worker, what it started and its runners are killed if \
                 [on_message] raises"
  =
  let messages = Queue.create () in
  let result =
    Result.try_with (fun () ->
      Worker_pool.run
        ~jobs:1
        (module String)
        [ "blocks" ]
        ~work:(fun _ worker -> spawn_and_block worker)
        ~on_message:(fun _ message ->
          Queue.enqueue messages message;
          if Queue.length messages = 2 then failwith "on_message raised")
        ~on_exit:(fun _ ~status:_ ~output:_ -> []))
  in
  print_s [%sexp (result : (unit, exn) Result.t)];
  Spawned.print (Spawned.of_messages (Queue.to_list messages));
  [%expect
    {|
    (Error (Failure "on_message raised"))
    ((worker_gone true) (others_gone (3 true)) (scratch_dir_gone true))
    |}]
;;

let%expect_test "a SIGKILLed worker's runners are killed" =
  let messages = Queue.create () in
  let exits = Queue.create () in
  Worker_pool.run
    ~jobs:1
    (module String)
    [ "blocks" ]
    ~work:(fun _ worker -> spawn_and_block worker)
    ~on_message:(fun _ message ->
      Queue.enqueue messages message;
      if Queue.length messages = 2
      then
        Signal_unix.send_i
          Signal.kill
          (`Pid (Pid.of_string (Queue.peek_exn messages))))
    ~on_exit:(fun _ ~status ~output:_ ->
      Queue.enqueue exits status;
      []);
  print_s [%sexp (Queue.to_list exits : Core_unix.Exit_or_signal.t list)];
  Spawned.print (Spawned.of_messages (Queue.to_list messages));
  [%expect
    {|
    ((Error (Signal sigkill)))
    ((worker_gone true) (others_gone (3 true)) (scratch_dir_gone true))
    |}]
;;

(* Eg. Ctrl-C, a timeout killing it, a test harness's SIGTERM. *)
let%expect_test "a pool whose process is interrupted kills its workers and \
                 their runners, then dies of the signal"
  =
  List.iter [ Signal.term; Signal.int; Signal.hup ] ~f:(fun signal ->
    let replies, replies_w = Core_unix.pipe () in
    match Core_unix.fork () with
    | `In_the_child ->
      Core_unix.close replies;
      let channel = Core_unix.out_channel_of_descr replies_w in
      Worker_pool.run
        ~jobs:1
        (module String)
        [ "blocks" ]
        ~work:(fun _ worker -> spawn_and_block worker)
        ~on_message:(fun _ message ->
          Out_channel.output_string channel (message ^ "\n");
          Out_channel.flush channel)
        ~on_exit:(fun _ ~status:_ ~output:_ -> []);
      Core_unix.exit_immediately 0
    | `In_the_parent pool ->
      Core_unix.close replies_w;
      let channel = Core_unix.in_channel_of_descr replies in
      let first = In_channel.input_line_exn channel in
      let messages = [ first; In_channel.input_line_exn channel ] in
      In_channel.close channel;
      Signal_unix.send_i signal (`Pid pool);
      let status = Core_unix.waitpid pool in
      print_s
        [%sexp
          (signal : Signal.t)
          , "pool exited"
          , (status : Core_unix.Exit_or_signal.t)];
      Spawned.print (Spawned.of_messages messages));
  [%expect
    {|
    (sigterm "pool exited" (Error (Signal sigterm)))
    ((worker_gone true) (others_gone (3 true)) (scratch_dir_gone true))
    (sigint "pool exited" (Error (Signal sigint)))
    ((worker_gone true) (others_gone (3 true)) (scratch_dir_gone true))
    (sighup "pool exited" (Error (Signal sighup)))
    ((worker_gone true) (others_gone (3 true)) (scratch_dir_gone true))
    |}]
;;

let%expect_test "a runner whose owner dies before it says go never runs" =
  let dir = Filename_unix.temp_dir "test_worker_pool" "" in
  let marker = dir ^/ "ran" in
  let replies, replies_w = Core_unix.pipe () in
  (match Core_unix.fork () with
   | `In_the_child ->
     Core_unix.close replies;
     ignore
       (Stag_build.Runner_process.spawn
          ~group_owner:
            { adopt =
                (fun pid ->
                  let channel = Core_unix.out_channel_of_descr replies_w in
                  Out_channel.output_string channel (Pid.to_string pid ^ "\n");
                  Out_channel.flush channel;
                  Core_unix.sleep 600)
            ; release = ignore
            }
          ~prog:"touch"
          ~use_path:true
          ~args:[ marker ]
          ~env:[]
          ~stdout:(dir ^/ "out")
          ~stderr:(dir ^/ "err")
          ()
        : Stag_build.Runner_process.t);
     Core_unix.exit_immediately 0
   | `In_the_parent owner ->
     Core_unix.close replies_w;
     let channel = Core_unix.in_channel_of_descr replies in
     let runner = In_channel.input_line_exn channel |> Pid.of_string in
     In_channel.close channel;
     Signal_unix.send_i Signal.kill (`Pid owner);
     ignore (Core_unix.waitpid owner : Core_unix.Exit_or_signal.t);
     print_s
       [%sexp
         { runner_gone = (gone runner : bool)
         ; ran = (Stdlib.Sys.file_exists marker : bool)
         }]);
  List.iter [ "out"; "err"; "ran" ] ~f:(fun name ->
    try Core_unix.unlink (dir ^/ name) with
    | Core_unix.Unix_error _ -> ());
  Core_unix.rmdir dir;
  [%expect {| ((runner_gone true) (ran false)) |}]
;;

let%expect_test "too many jobs" =
  print_s
    [%sexp
      (Result.try_with (fun () ->
         Worker_pool.run
           ~jobs:(Worker_pool.max_jobs + 1)
           (module String)
           []
           ~work:(fun _ _ -> ())
           ~on_message:(fun _ _ -> ())
           ~on_exit:(fun _ ~status:_ ~output:_ -> []))
       : (unit, exn) Result.t)];
  [%expect
    {| (Error ("Worker_pool.run: jobs out of range" (jobs 257) (max_jobs 256))) |}]
;;

(* [Stack_overflow] is asynchronous: it unwinds to the closest
   [Sys.with_async_exns], which, without one in the worker, would be in the code
   of the pool's process that the worker is a copy of. *)
let%expect_test "a worker overflowing its stack exits" =
  let rec deep n = 1 + deep (n + 1) in
  run [ "deep" ] ~work:(fun _ _ -> ignore (deep 0 : int));
  [%expect
    {| (deep (((Exit (Error (Exit_non_zero 2))) (Output "Stack overflow\n")))) |}]
;;
