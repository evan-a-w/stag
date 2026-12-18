open! Import

let%expect_test "the fuel of the toplevel and parts is that of one program of \
                 all the checks"
  =
  print_s
    [%sexp
      (List.map Long_lists.Part.all ~f:(fun part ->
         part, Long_lists.Part.fuel_per_element part)
       : (Long_lists.Part.t * int) list)];
  let total =
    Long_lists.toplevel_fuel_per_element
    + List.sum
        (module Int)
        Long_lists.Part.all
        ~f:Long_lists.Part.fuel_per_element
  in
  print_s [%message (total : int)];
  [%expect
    {|
    ((Map 200) (Append 260) (Sort 180) (Sort_two_runs 500) (Fold 180)
     (Result 160))
    (total 1500)
    |}]
;;

let%expect_test "[Core.List] on a million elements" =
  Long_lists.run ();
  [%expect
    {|
    Map
    init 1000000 (1 2 3) (1000000)
    map 1000000 (2 4 6) (2000000)
    filter 500000 (2 4 6) (1000000)
    Append
    append 2000000 (1 2 3) (1000000)
    concat_map 1000000 (1 2 3) (1000000)
    Sort
    sort reversed 1000000 (1 2 3) (1000000)
    sort scrambled 100000 (0 1 2) (100002)
    Sort_two_runs
    sort two runs 1000000 (1 2 3) (1000000)
    Fold
    500000500000
    zip, unzip 1000000 (1 2 3) (1000000)
    Result
    Result.all 1000000 (1 2 3) (1000000)
    |}]
;;
