open! Import

let show source =
  match Mode_helpers.signature source with
  | Ok signature -> print_string signature
  | Error errors -> List.iter errors ~f:print_endline
;;

let%expect_test "a signature's exception arguments are checked" =
  show
    {|
module P : sig exception E of 'a end = struct exception E of int end
module Q : sig exception E of (int -> int @ 'm) end = struct
  exception E of (int -> int)
end
module R : sig exception E of int end = struct exception E of int end
|};
  [%expect
    {|
    Unbound type variable 'a
    The mode variable 'm is not allowed in a declaration unless it is a parameter declared ['m : mode]: its arrows have fixed modes
    |}]
;;
