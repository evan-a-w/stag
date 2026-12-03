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

let%expect_test "an interface's type parameters are distinct" =
  File_check.check_files
    [ "a.stag", {|type t['a, 'b] = 'a
let x = 1|}
    ; "a.stagi", {|type t['a, 'a] = 'a
val x : int|}
    ];
  [%expect
    {|
    File "a.stagi", line 1, characters 11-13:
    1 | type t['a, 'a] = 'a
                   ^^
    Error: The parameter a occurs more than once in type A.t
    |}]
;;

let%expect_test "an interface's val is no more general than a let mut" =
  File_check.check_files
    [ "a.stag", {|let mut x = "before"
let flip u = x <- "after"|}
    ; "a.stagi", {|val x : string @@ const
val flip : unit -> unit|}
    ];
  [%expect
    {|
    File "a.stagi", line 1, characters 18-23:
    1 | val x : string @@ const
                          ^^^^^
    Error: This is nonportable, because A.x is mutable (at a.stagi:1:0-23), but must be at most const, because the signature gives x mode const (the value's mode needs `@@ static`) (at a.stagi:1:18-23)
    |}]
;;

let%expect_test "an interface's modalities are checked" =
  File_check.check_files
    [ "a.stag", {|type w = { c : ptr[int] }|}
    ; "a.stagi", {|type w = { c : ptr[int] @@ writable }|}
    ];
  [%expect
    {|
    File "a.stagi", line 1, characters 27-35:
    1 | type w = { c : ptr[int] @@ writable }
                                   ^^^^^^^^
    Error: A modality can't be [writable]: access is deep, so what is read from a [read_only] block is [read_only] whatever its field's modality
    |}]
;;
