open! Import

let%expect_test "init, map and filter of a million elements" =
  Long_lists.run Map;
  [%expect
    {|
    init 1000000 (1 2 3) (1000000)
    map 1000000 (2 4 6) (2000000)
    filter 500000 (2 4 6) (1000000)
    |}]
;;

let%expect_test "the parts have the fuel of one program of them all" =
  print_s
    [%sexp
      (List.map Long_lists.Part.all ~f:(fun part ->
         part, Long_lists.Part.fuel_per_element part)
       : (Long_lists.Part.t * int) list)];
  let total =
    List.sum
      (module Int)
      Long_lists.Part.all
      ~f:Long_lists.Part.fuel_per_element
  in
  print_s [%message (total : int)];
  [%expect
    {|
    ((Map 220) (Append 260) (Sort 110) (Sort_two_runs 500) (Sort_scrambled 70)
     (Fold 180) (Result 160))
    (total 1500)
    |}]
;;
