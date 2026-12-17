open! Import
open Test_helpers

(* A frame holds its captures until it is freed, in every state: one that ran to
   its end, or that an exception left, frees them when it is freed. What it
   returns is the caller's: of a capture, a copy. *)

let%expect_test "a frame freed after it returned" =
  diff_source
    {|
module Tracked = struct
  type t = {id : int; frees : ptr[int]; copies : ptr[int]}

  implicit module Copy : Copy with type t = t = struct
    type nonrec t = t

    let free (t : t @ local) = t.frees.* <- Int.add t.frees.* 1

    let copy (t : t @ borrowed) =
      t.copies.* <- Int.add t.copies.* 1;
      Unsafe.assume_owned {id = t.id; frees = t.frees; copies = t.copies}
  end
end

let report (t : Tracked.t @ borrowed) (what : string) =
  print_endline
    (Core.String.concat
       ""
       [what; ": copies="; Int.to_string t.copies.*; " frees="; Int.to_string t.frees.*])

let go {C : Copy with type t = (unit =[int]=> int)['k]} (c : C.t) (t : Tracked.t) =
  report t "before";
  let c2 = C.copy c in
  report t "after copy";
  C.free c2;
  report t "after free of the copy";
  let p = Ptr.make (C.copy c) in
  report t "after copy into ptr";
  C.free p.*;
  report t "after free through ptr";
  let q = Ptr.make (C.copy c) in
  (match resume q () with
   | Yield _ -> report t "suspended"
   | Return _ -> report t "returned");
  C.free q.*;
  report t "after free of a suspended frame";
  let r = Ptr.make (C.copy c) in
  let loop _ =
    match resume r () with
    | Yield _ -> loop ()
    | Return _ -> report t "returned"
  in
  loop ();
  C.free r.*;
  report t "after free of a returned frame"

let main =
  let t = {Tracked.id = 1; frees = Ptr.make 0; copies = Ptr.make 0} in
  go (fun (_ : unit) => yield 1; Int.add t.id 1) t;
  ()

let returns_capture (t : Tracked.t) =
  let mut c = fun (_ : unit) => (yield 1; copy t) in
  let mut d = copy c in
  report t "copied";
  let loop (_ : unit) = match resume (&d) () with Yield _ -> loop () | Return r -> r in
  let r = loop () in
  report t "returned";
  free d;
  report t "freed the returned frame";
  free r;
  report t "freed what it returned";
  free c;
  report t "freed the fresh frame"

exception Boom

let raises (t : Tracked.t) =
  let mut c = fun (_ : unit) => (yield 1; match Int.equal t.id 1 with true -> raise Boom | false -> 0) in
  let mut d = copy c in
  let _ = resume (&d) () in
  (match resume (&d) () with
   | _ -> report t "returned"
   | exception Boom -> report t "raised");
  free d;
  report t "freed the frame an exception left";
  free c;
  report t "freed the fresh frame"

let main3 =
  let t = {Tracked.id = 1; frees = Ptr.make 0; copies = Ptr.make 0} in
  raises t

let main2 =
  let t = {Tracked.id = 1; frees = Ptr.make 0; copies = Ptr.make 0} in
  returns_capture t
|};
  [%expect
    {|
    before: copies=0 frees=0
    after copy: copies=1 frees=0
    after free of the copy: copies=1 frees=1
    after copy into ptr: copies=2 frees=1
    after free through ptr: copies=2 frees=2
    suspended: copies=3 frees=2
    after free of a suspended frame: copies=3 frees=3
    returned: copies=4 frees=3
    after free of a returned frame: copies=4 frees=4
    raised: copies=1 frees=0
    freed the frame an exception left: copies=1 frees=1
    freed the fresh frame: copies=1 frees=2
    copied: copies=1 frees=0
    returned: copies=2 frees=0
    freed the returned frame: copies=2 frees=1
    freed what it returned: copies=2 frees=2
    freed the fresh frame: copies=2 frees=3
    |}]
;;
