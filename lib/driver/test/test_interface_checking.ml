open! Import

(* Within a program, code outside a file with an interface sees only the
   interface: its types and values' types come from it, never from the
   implementation (stag-build's separate checking of libraries is in
   lib/build/test/test_separate_checking.ml). *)

let%expect_test "an implementation's errors are its own" =
  File_check.check_files
    [ "a.stag", {|type t = int
let make (n : int) : t = "n"
let id x = x|}
    ; "a.stagi", {|type t
val make : int -> t
val id : 'a -> 'a|}
    ; "b.stag", {|let x = A.make 1
let y = A.id 1
let z = A.id "z"|}
    ];
  [%expect
    {|
    File "a.stag", line 2, characters 25-28:
    2 | let make (n : int) : t = "n"
                                 ^^^
    Error: This expression has type string but an expression was expected of type int
    |}]
;;

let%expect_test "uses through an interface are polymorphic, even in a cycle" =
  let files ~interface =
    [ "a.stag", {|let f x = let _ = B.h 0 in x|}
    ; "b.stag", {|let h (n : int) = let _ = A.f 1 in A.f "s"|}
    ]
    @ if interface then [ "a.stagi", {|val f : 'a -> 'a|} ] else []
  in
  File_check.check_files (files ~interface:true);
  [%expect
    {|
    module A : sig
      val f : 'a -> 'a
    end
    module B : sig
      val h : int -> string
    end
    |}];
  File_check.check_files (files ~interface:false);
  [%expect
    {|
    File "b.stag", line 1, characters 39-42:
    1 | let h (n : int) = let _ = A.f 1 in A.f "s"
                                               ^^^
    Error: This expression has type string but an expression was expected of type int
    |}]
;;

let%expect_test "an interface's manifest type is the dependents' only view" =
  File_check.check_files
    [ "a.stag", {|type t = int
let v : t = 1|}
    ; "a.stagi", {|type t = int
val v : t|}
    ; "b.stag", {|let w = Int.add A.v 1|}
    ];
  [%expect
    {|
    module A : sig
      type t = int
      val v : t
    end
    module B : sig
      val w : int
    end
    |}]
;;
