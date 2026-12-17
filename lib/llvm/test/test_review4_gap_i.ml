open! Import
open Test_helpers

(* From an independent review of gap I ([Done] holds the captures). Each object
   counts its own frees: a count of 2 for one object is a double free. A frame
   that frees, returns or yields a capture has no [Free] (nor [Copy]): freeing
   it would free the capture again. *)

let tracked =
  {|
module Tracked = struct
  type t = {id : int; frees : ptr[int]; copies : ptr[int]}

  implicit module Copy : Copy with type t = t = struct
    type nonrec t = t

    let free (t : t @ local) = t.frees.* <- Int.add t.frees.* 1

    let copy (t : t @ borrowed) =
      t.copies.* <- Int.add t.copies.* 1;
      {id = t.id; frees = Ptr.make 0; copies = Unsafe.assume_owned t.copies}
  end
end

let report (t : Tracked.t @ borrowed) (what : string) =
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
  print_check_errors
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
    {| No implicit `Free` for (unit =[int]=> int)[<coroutine at test.stag:26:14-52>]: freeing the coroutine's frame frees t, which it captures (at test.stag:26:47-48), but it is passed to a function (at test.stag:26:42-48), which needs it owned: it is annotated owned (at <prelude>:32:31-42) |}]
;;

let%expect_test "a coroutine that returns its capture (no copy)" =
  (* Documented as "aliases": the caller owns [r] and the frame still frees it,
     so the one object is freed twice. Should be rejected (or moved out of the
     frame); the output records the double free. *)
  print_check_errors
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
    {| No implicit `Free` for (unit =[int]=> Tracked.t)[<coroutine at test.stag:26:14-44>]: freeing the coroutine's frame frees t, which it captures (at test.stag:26:42-43), but the coroutine returns it (at test.stag:26:32-44), which needs it owned: the coroutine returns it, for whoever resumes it to own (at test.stag:26:14-44) |}]
;;

let%expect_test "a coroutine that yields its capture (no copy)" =
  (* The same aliasing through [yield], before this change too: the output
     records the double free. *)
  print_check_errors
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
    {| No implicit `Free` for (unit =[Tracked.t]=> int)[<coroutine at test.stag:26:14-44>]: freeing the coroutine's frame frees t, which it captures (at test.stag:26:39-40), but the coroutine yields it, for whoever resumes it to own (at test.stag:26:39-40) |}]
;;

let%expect_test "an exception leaves the frame after the body freed a capture" =
  print_check_errors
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
    {| No implicit `Free` for (unit =[int]=> '_a)[<coroutine at test.stag:27:14-61>]: freeing the coroutine's frame frees t, which it captures (at test.stag:27:47-48), but it is passed to a function (at test.stag:27:42-48), which needs it owned: it is annotated owned (at <prelude>:32:31-42) |}]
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

let%expect_test "a coroutine that returns a copy of its capture" =
  diff_source
    (tracked
     ^ {|
let main =
  let t = new_tracked () in
  let mut c = fun (_ : unit) => (yield 1; copy t) in
  let _ = resume (&c) () in
  let r = match resume (&c) () with Return r -> r | Yield _ -> new_tracked () in
  free c;
  report t "after freeing the frame";
  report r "the copy it returned, before freeing it";
  free r;
  report r "the copy it returned, after freeing it"
|}
    );
  [%expect
    {|
    after freeing the frame: frees of this object=1
    the copy it returned, before freeing it: frees of this object=0
    the copy it returned, after freeing it: frees of this object=1
    |}]
;;
