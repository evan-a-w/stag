open! Import
open Test_helpers

(* A function with implicit parameters whose result is a sealed frame: each
   call's specialisation makes frames of the literal the seal stands for. *)

let sealed_hold =
  {|
module M : sig
  val hold : {C : Copy with type t = 'a} -> 'a -> (unit =[int]=> 'a)[_ : Copy]
end = struct
  let hold {C : Copy with type t = 'a} (x : 'a) : (unit =[int]=> 'a)[_] =
    fun (_ : unit) => (yield 0; copy x)
end
|}
;;

let%expect_test "called with a global instance, copied and resumed" =
  diff_source
    (sealed_hold
     ^ {|
let _ =
  let mut a = M.hold 3 in
  let mut b = copy a in
  let first = match resume (&a) () with Yield n -> n | Return n -> n in
  let a_ret = match resume (&a) () with Yield n -> n | Return n -> n in
  let b_first = match resume (&b) () with Yield n -> n | Return n -> n in
  let b_ret = match resume (&b) () with Yield n -> n | Return n -> n in
  free a;
  free b;
  print_endline
    (Core.String.concat ", "
       [Int.to_string first; Int.to_string a_ret; Int.to_string b_first; Int.to_string b_ret])
|}
    );
  [%expect {| 0, 3, 0, 3 |}]
;;

let%expect_test "called from generic code, with the caller's instance" =
  diff_source
    (sealed_hold
     ^ {|
type counted = {n : int; copies : ptr[int]}

implicit module Counted : Copy with type t = counted = struct
  type t = counted
  let free (_ : t @ local) = ()
  let copy (t : t) =
    t.copies.* <- Int.add t.copies.* 1;
    {n = Int.add t.n 10; copies = t.copies}
end

let twice {C : Copy with type t = 'a} (x : 'a) : 'a =
  let mut a = M.hold x in
  let mut b = copy a in
  let _ = resume (&b) () in
  let r = match resume (&b) () with Return v -> v | Yield _ -> copy x in
  free a;
  free b;
  r

let _ =
  let copies = Ptr.make 0 in
  let r = twice {n = 1; copies = copies} in
  print_endline
    (Core.String.concat ", " [Int.to_string r.n; "copies"; Int.to_string copies.*]);
  print_endline (Int.to_string (twice 5))
|}
    );
  [%expect {|
    21, copies, 2
    5
    |}]
;;
