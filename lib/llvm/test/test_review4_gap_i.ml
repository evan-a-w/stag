open! Import
open Test_helpers

(* From an independent review of gap I ([Done] holds the captures). Each object
   counts its own frees: a count of 2 for one object is a double free. *)

let tracked =
  {|
module Tracked = struct
  type t = {id : int; frees : ptr[int]; copies : ptr[int]}

  implicit module Copy : Copy with type t = t = struct
    type nonrec t = t

    let free (t : t @ local) = t.frees.* <- Int.add t.frees.* 1

    let copy (t : t) =
      t.copies.* <- Int.add t.copies.* 1;
      {id = t.id; frees = Ptr.make 0; copies = t.copies}
  end
end

let report (t : Tracked.t) (what : string) =
  print_endline
    (Core.String.concat
       ""
       [what; ": frees of this object="; Int.to_string t.frees.*])

let new_tracked (_ : unit) = {Tracked.id = 1; frees = Ptr.make 0; copies = Ptr.make 0}
|}
;;

let%expect_test "a coroutine that frees its own capture when it finishes" =
  (* Cleaning up at the end of the body was correct while [Done] held nothing;
     now freeing the finished frame frees the capture again. *)
  diff_source
    (tracked
     ^ {|
let main =
  let t = new_tracked () in
  let mut c = fun (_ : unit) => (yield 1; free t; 7) in
  let _ = resume (&c) () in
  let _ = resume (&c) () in
  report t "after the body freed it";
  free c;
  report t "after freeing the finished frame"
|}
    );
  [%expect
    {|
    after the body freed it: frees of this object=1
    after freeing the finished frame: frees of this object=1
    |}]
;;

let%expect_test "a coroutine that returns its capture (no copy)" =
  (* Documented as "aliases": the caller owns [r] and the frame still frees it,
     so the one object is freed twice. Should be rejected (or moved out of the
     frame); the output records the double free. *)
  diff_source
    (tracked
     ^ {|
let main =
  let t = new_tracked () in
  let mut c = fun (_ : unit) => (yield 1; t) in
  let _ = resume (&c) () in
  let r = match resume (&c) () with Return r -> r | Yield _ -> new_tracked () in
  free c;
  free r;
  report t "after freeing the frame and what it returned"
|}
    );
  [%expect
    {| after freeing the frame and what it returned: frees of this object=2 |}]
;;

let%expect_test "a coroutine that yields its capture (no copy)" =
  (* The same aliasing through [yield], before this change too: the output
     records the double free. *)
  diff_source
    (tracked
     ^ {|
let main =
  let t = new_tracked () in
  let mut c = fun (_ : unit) => (yield t; 0) in
  let y = match resume (&c) () with Yield y -> y | Return _ -> new_tracked () in
  free c;
  free y;
  report t "after freeing the frame and what it yielded"
|}
    );
  [%expect
    {| after freeing the frame and what it yielded: frees of this object=2 |}]
;;

let%expect_test "an exception leaves the frame after the body freed a capture" =
  diff_source
    (tracked
     ^ {|
exception Boom
let main =
  let t = new_tracked () in
  let mut c = fun (_ : unit) => (yield 1; free t; raise Boom) in
  let _ = resume (&c) () in
  (match resume (&c) () with _ -> () | exception Boom -> print_endline "raised");
  free c;
  report t "after freeing the frame the exception left"
|}
    );
  [%expect
    {|
    raised
    after freeing the frame the exception left: frees of this object=1
    |}]
;;

let%expect_test "a frame freed twice after it finished" =
  diff_source
    (tracked
     ^ {|
let main =
  let t = new_tracked () in
  let mut c = fun (_ : unit) => (yield 1; t.id) in
  let _ = resume (&c) () in
  let _ = resume (&c) () in
  let d = copy c in
  free c;
  report t "after freeing the finished frame";
  let mut d = d in
  (match resume (&d) () with _ -> print_endline "resumed a copy of a finished frame" | exception _ -> print_endline "raised");
  free d;
  report t "after freeing its copy"
|}
    );
  [%expect
    {|
    after freeing the finished frame: frees of this object=1
    raised
    after freeing its copy: frees of this object=1
    |}]
;;
