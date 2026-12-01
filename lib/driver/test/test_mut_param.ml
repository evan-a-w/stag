open! Import

(* The errors of [source], else its signature with modes. *)
let check source =
  match Mode_helpers.located_errors source with
  | Error errors ->
    List.iter errors ~f:(fun (loc, message) ->
      printf "%s: %s\n" (Loc.to_string loc) message)
  | Ok () ->
    (match Mode_helpers.signature source with
     | Ok signature -> print_string signature
     | Error errors -> List.iter errors ~f:print_endline)
;;

let%expect_test "[mut] parameters and arguments are not yet typed" =
  check
    {|
let incr (mut n : int) = n <- Int.add n 1
let main (u : unit) =
  let mut c = 0 in
  incr (mut c)
|};
  [%expect
    {|
    t.stag:2:14-15: [mut] parameters are not yet supported
    t.stag:2:25-41: The variable n is not mutable: only one bound by [let mut] can be assigned to
    t.stag:5:7-14: [mut] arguments are not yet supported
    |}]
;;
