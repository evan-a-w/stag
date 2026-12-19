open! Import
open Test_helpers

let%expect_test "Array.capacity after making, growing, shrinking and copying" =
  diff_source
    ~js:true
    {|
let show (what : string) (a : array[int] @ local) =
  print_endline
    (Core.String.concat
       ""
       [what; ": length "; Int.to_string (Array.length a); ", capacity ";
        Int.to_string (Array.capacity a)])

let _ =
  let a = [| |] in
  show "empty" a;
  Array.push a 1;
  show "one pushed" a;
  let fill i = match Int.lt i 20 with true -> (Array.push a i; true) | false -> false in
  let loop i = match fill i with true -> loop (Int.add i 1) | false -> () in
  loop 1;
  show "twenty pushed" a;
  let _ = Array.pop a in
  show "one popped" a;
  show "a copy" (Array.copy a);
  Array.clear a;
  show "cleared" a;
  show "made" (Array.make 5 0);
  show "a literal" [| 1; 2; 3 |]
|};
  [%expect
    {|
    empty: length 0, capacity 0
    one pushed: length 1, capacity 4
    twenty pushed: length 20, capacity 32
    one popped: length 19, capacity 32
    a copy: length 19, capacity 19
    cleared: length 0, capacity 32
    made: length 5, capacity 5
    a literal: length 3, capacity 3
    |}]
;;
