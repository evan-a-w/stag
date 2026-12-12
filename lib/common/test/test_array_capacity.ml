open! Import

let%expect_test "grow clamps initial and doubled capacities to small limits" =
  List.iter [ 0; 1; 2; 3; 4; 5 ] ~f:(fun limit ->
    let steps =
      List.init (limit + 2) ~f:(fun cap -> cap, Array_capacity.grow ~limit cap)
    in
    print_s [%message (limit : int) (steps : (int * int option) list)]);
  [%expect
    {|
    ((limit 0) (steps ((0 ()) (1 ()))))
    ((limit 1) (steps ((0 (1)) (1 ()) (2 ()))))
    ((limit 2) (steps ((0 (2)) (1 (2)) (2 ()) (3 ()))))
    ((limit 3) (steps ((0 (3)) (1 (2)) (2 (3)) (3 ()) (4 ()))))
    ((limit 4) (steps ((0 (4)) (1 (2)) (2 (4)) (3 (4)) (4 ()) (5 ()))))
    ((limit 5) (steps ((0 (4)) (1 (2)) (2 (4)) (3 (5)) (4 (5)) (5 ()) (6 ()))))
    |}]
;;

let%expect_test "grow clamps near max_length without overflow" =
  let limit = Array_capacity.max_length in
  let half = limit / 2 in
  let cases = [ 0; 1; half - 1; half; half + 1; limit - 2; limit - 1; limit ] in
  List.iter cases ~f:(fun cap ->
    let next = Array_capacity.grow ~limit cap in
    print_s [%message (cap : int) (next : int option)]);
  [%expect
    {|
    ((cap 0) (next (4)))
    ((cap 1) (next (2)))
    ((cap 2305843009213693950) (next (4611686018427387900)))
    ((cap 2305843009213693951) (next (4611686018427387902)))
    ((cap 2305843009213693952) (next (4611686018427387903)))
    ((cap 4611686018427387901) (next (4611686018427387903)))
    ((cap 4611686018427387902) (next (4611686018427387903)))
    ((cap 4611686018427387903) (next ()))
    |}]
;;

let%expect_test "repeated growth reaches zero-stride max_length" =
  let limit = Array_capacity.max_length in
  let rec loop cap steps =
    match Array_capacity.grow ~limit cap with
    | None -> cap, steps
    | Some next ->
      assert (next > cap && next <= limit);
      loop next (steps + 1)
  in
  let final_cap, steps = loop 0 0 in
  print_s
    [%message
      (final_cap : int) ~reached_limit:(final_cap = limit : bool) (steps : int)];
  [%expect
    {|
    ((final_cap 4611686018427387903) (reached_limit true) (steps 61))
    |}]
;;
