open! Import

let reason = Reason.create
let stage var = Var.node var Stage

let ok result =
  match result with
  | Ok () -> ()
  | Error error -> print_s [%message "unexpected" (error : Error.t)]
;;

let%expect_test "the candidates joined to the targets, but through fixed nodes" =
  let ids = Id_source.create () in
  let v = Array.init 7 ~f:(fun (_ : int) -> Var.create ids ~rank:1) in
  let edge a b = ok (Var.submode_on v.(a) v.(b) Stage (reason "edge")) in
  ok (Var.at_least v.(3) Stage Portable (reason "fixed"));
  ok (Var.at_most v.(3) Stage Portable (reason "fixed"));
  (* On the stage axis only, [0 -> 1 -> 2 -> 3 -> 4], with [3] fixed, [6 -> 2]
     and [5] alone. *)
  edge 0 1;
  edge 1 2;
  edge 2 3;
  edge 3 4;
  edge 6 2;
  print_s
    [%sexp
      (Array.map v ~f:(fun var ->
         Var.Node.lower (stage var), Var.Node.upper (stage var))
       : (int * int) array)];
  let connected targets =
    Var.Node.connected
      ~targets:(List.map targets ~f:(fun i -> stage v.(i)))
      [ 0; 2; 3; 4; 5; 6 ]
      ~node:(fun i -> stage v.(i))
  in
  print_s
    [%message
      (connected [ 1 ] : int list)
        (connected [ 4 ] : int list)
        (connected [ 5 ] : int list)];
  [%expect
    {|
    ((0 1) (0 1) (0 1) (1 1) (1 2) (0 2) (0 1))
    (("connected [1]" (0 2 3 6)) ("connected [4]" (3 4)) ("connected [5]" (5)))
    |}];
  (* What is not joined can't change the targets' bounds: [1]'s bounds are the
     same assuming points on [4] and [5], unlike on [2]. *)
  let bounds () = Var.Node.lower (stage v.(1)), Var.Node.upper (stage v.(1)) in
  let before = bounds () in
  let after =
    Var.assuming
      (fun () ->
        Result.bind
          (Var.Node.at_least (stage v.(4)) 2 (reason "point"))
          ~f:(fun () -> Var.Node.at_most (stage v.(5)) 0 (reason "point")))
      ~read:bounds
  in
  let joined =
    Var.assuming
      (fun () -> Var.at_most v.(2) Stage Const (reason "point"))
      ~read:bounds
  in
  print_s
    [%message
      (before : int * int)
        (after : (int * int) option)
        (joined : (int * int) option)];
  [%expect {| ((before (0 1)) (after ((0 1))) (joined ((0 0)))) |}]
;;
