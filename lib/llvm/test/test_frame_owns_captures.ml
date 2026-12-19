open! Import
open Test_helpers

(* A frame owns its captures in every state, [Done] included: freeing it frees
   them, once. Its body reads them and hands out copies ([copy t]), never the
   captures themselves. Each object counts its own frees. *)

let tracked =
  {|
module Tracked = struct
  type t = {id : int; frees : ptr[int]}

  implicit module Copy : Copy with type t = t = struct
    type nonrec t = t

    let free (t : t @ local) = t.frees.* <- Int.add t.frees.* 1

    let copy (t : t) = {id = Int.add t.id 1; frees = Ptr.make 0}
  end
end

let report (t : Tracked.t) (what : string) =
  print_endline
    (Core.String.concat
       ""
       [what; ": object "; Int.to_string t.id; " freed "; Int.to_string t.frees.*; " time(s)"])

let new_tracked (_ : unit) = {Tracked.id = 1; frees = Ptr.make 0}
|}
;;

let%expect_test "freeing a finished frame frees its captures" =
  diff_source
    ~js:true
    (tracked
     ^ {|
let main =
  let t = new_tracked () in
  let mut c = fun (_ : unit) => (yield 1; t.id) in
  let _ = resume (&c) () in
  let _ = resume (&c) () in
  report t "finished";
  free c;
  report t "after freeing the frame"
|}
    );
  [%expect
    {|
    finished: object 1 freed 0 time(s)
    after freeing the frame: object 1 freed 1 time(s)
    |}]
;;

let%expect_test "a coroutine returns and yields copies of its capture" =
  diff_source
    ~js:true
    (tracked
     ^ {|
let main =
  let t = new_tracked () in
  let mut c = fun (_ : unit) => (yield copy t; copy t) in
  let y = match resume (&c) () with Yield y -> y | Return _ -> new_tracked () in
  let r = match resume (&c) () with Return r -> r | Yield _ -> new_tracked () in
  free c;
  free y;
  free r;
  report t "the capture";
  report y "what it yielded";
  report r "what it returned"
|}
    );
  [%expect
    {|
    the capture: object 1 freed 1 time(s)
    what it yielded: object 2 freed 1 time(s)
    what it returned: object 2 freed 1 time(s)
    |}]
;;

let%expect_test "freeing a frame an exception left frees its captures" =
  diff_source
    ~js:true
    (tracked
     ^ {|
exception Boom
let main =
  let t = new_tracked () in
  let mut c = fun (_ : unit) => (yield t.id; raise Boom) in
  let _ = resume (&c) () in
  (match resume (&c) () with _ -> () | exception Boom -> print_endline "raised");
  free c;
  report t "after freeing the frame the exception left"
|}
    );
  [%expect
    {|
    raised
    after freeing the frame the exception left: object 1 freed 1 time(s)
    |}]
;;

let%expect_test "a copy of a finished frame owns copies of its captures" =
  diff_source
    ~js:true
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
  free d;
  report t "after freeing its copy"
|}
    );
  [%expect
    {|
    after freeing the finished frame: object 1 freed 1 time(s)
    after freeing its copy: object 1 freed 1 time(s)
    |}]
;;

let%expect_test "a body that breaks the convention by returning its capture" =
  (* Not rejected: the convention is unchecked (docs/uniqueness.md designs the
     check). The caller and the frame both own [t], so it is freed twice: this
     pins that, for the check to change. *)
  diff_source
    ~js:true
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
    {| after freeing the frame and what it returned: object 1 freed 2 time(s) |}]
;;
