open! Import
open Test_helpers

(* Implicit arguments in a coroutine's body resolved to local instances, which
   the frame then holds. *)

let counted =
  {|
type counted = {n : int; copies : ptr[int]}

let report (r : counted) =
  print_endline
    (Core.String.concat ", " [Int.to_string r.n; "copies"; Int.to_string r.copies.*])
|}
;;

let%expect_test "a local instance an implicit argument in the body resolves to" =
  diff_source
    ~js:true
    (counted
     ^ {|
let _ =
  let copies = Ptr.make 0 in
  let implicit module Counted : Copy with type t = counted = struct
    type t = counted
    let free (_ : t @ local) = ()
    let copy (t : t) = (copies.* <- Int.add copies.* 1; {n = Int.add t.n 10; copies = t.copies})
  end in
  let x = {n = 1; copies = copies} in
  let mut c = fun (_ : unit) => (yield 0; copy x) in
  let _ = resume (&c) () in
  let r = match resume (&c) () with Return v -> v | Yield _ -> x in
  report r
|}
    );
  [%expect {| 11, copies, 1 |}]
;;
