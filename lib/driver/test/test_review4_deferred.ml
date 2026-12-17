open! Import

(* From an independent review of deferred sealed-frame instances (holes filled
   once the recursive component defining the seal is inferred). *)

let run source = File_check.check ~run:true source

let run_re source =
  File_check.check ~interpreter:Stag_runtime_eval.interpreter ~run:true source
;;

let%expect_test "a compile-time splice copies a sealed frame of its own \
                 component"
  =
  (* The splice is evaluated while the component is inferred, before the hole is
     filled. *)
  run
    {|
module M : sig
  val hold : int -> (unit =[int]=> int)[_ : Copy]
  val v : int
end = struct
  let hold (n : int) : (unit =[int]=> int)[_] = fun (_ : unit) => (yield 0; n)
  let v = User.f ()
end
module User = struct
  let f (_ : unit) : int =
    .~(let mut a = M.hold 3 in
       let mut b = copy a in
       free a; free b;
       .< 4 >.)
end
let _ = print_endline (Int.to_string M.v)
|};
  [%expect
    {|
    File "a.stag", line 12, characters 19-23:
    12 |        let mut b = copy a in
                            ^^^^
    Error: The Copy instance of (unit =[int]=> int)[<frame 0 of A.M.hold : Copy>] is used at compile time before it is fully checked (what it frees or copies is in the same recursive group as this splice)
    File "a.stag", line 13, characters 7-11:
    13 |        free a; free b;
                ^^^^
    Error: The Free instance of (unit =[int]=> int)[<frame 0 of A.M.hold : Copy>] is used at compile time before it is fully checked (what it frees or copies is in the same recursive group as this splice)
    File "a.stag", line 13, characters 15-19:
    13 |        free a; free b;
                        ^^^^
    Error: The Free instance of (unit =[int]=> int)[<frame 0 of A.M.hold : Copy>] is used at compile time before it is fully checked (what it frees or copies is in the same recursive group as this splice)
    |}]
;;

let%expect_test "a deferred copy in a polymorphic function of the component" =
  run
    {|
module M : sig
  val hold : 'a -> (unit =[int]=> int)[_ : Copy]
  val dup : int -> int
end = struct
  let hold (x : 'a) : (unit =[int]=> int)[_] =
    fun (_ : unit) => (yield 0; let _ = x in 3)
  let dup (k : int) : int =
    let _ = User.twice "s" in
    User.twice k
end
module User = struct
  let twice {C : Copy with type t = 'a} (x : 'a) : int =
    let mut a = M.hold x in
    let mut b = copy a in
    let r = match resume (&b) () with Return n -> n | Yield _ -> 3 in
    free a; free b; r
end
let _ = print_endline (Int.to_string (M.dup 3))
|};
  [%expect
    {|
    module A : sig
      module M : sig
        val hold : 'a -> (unit =[int]=> int)[<frame 0 of A.M.hold : Copy>]
        val dup : int -> int
      end
      module User : sig
        val twice : {C : Copy with type t = 'a} -> 'a -> int
      end
      val _ : unit
    end
    --- output ---
    3
    |}]
;;

let%expect_test "a deferred copy whose seal fails" =
  (* The error in filling the hole is reported where? *)
  run
    {|
module M : sig
  val hold : int -> (unit =[int]=> int)[_ : Copy]
  val dup : int -> int
  val missing : int
end = struct
  let hold (n : int) : (unit =[int]=> int)[_] = fun (_ : unit) => (yield 0; n)
  let dup (k : int) : int = Int.add (User.user k) 1
end
module User = struct
  let user (k : int) : int =
    let mut a = M.hold k in
    let mut b = copy a in
    let r = match resume (&b) () with Return n -> n | Yield k -> k in
    free a; free b; r
end
let _ = print_endline (Int.to_string (M.dup 3))
|};
  [%expect
    {|
    File "a.stag", line 5, characters 6-13:
    5 |   val missing : int
              ^^^^^^^
    Error: The value missing of the signature is not defined by the module
    |}]
;;

let%expect_test "a deferred copy whose frame isn't Copy" =
  run
    {|
module M : sig
  val hold : int -> (unit =[int]=> int)[_ : Copy]
  val dup : int -> int
end = struct
  let hold (n : int) : (unit =[int]=> int)[_] =
    let f = fun (x : int) -> Int.add x n in
    fun (_ : unit) => (yield 0; f n)
  let dup (k : int) : int = Int.add (User.user k) 1
end
module User = struct
  let user (k : int) : int =
    let mut a = M.hold k in
    let mut b = copy a in
    let r = match resume (&b) () with Return n -> n | Yield k -> k in
    free a; free b; r
end
let _ = print_endline (Int.to_string (M.dup 3))
|};
  [%expect
    {|
    File "a.stag", line 2, characters 7-8:
    2 | module M : sig
               ^
    Error: No implicit `Copy` for <coroutine at a.stag:8:4-36>: in what the frame holds (1): closures and code values have automatic `Free` but not automatic `Copy`
    File "a.stag", line 3, characters 2-49:
    3 |   val hold : int -> (unit =[int]=> int)[_ : Copy]
          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The signature says the frame of hold's coroutine type number 1 allows [Copy], but its implementation's frame does not: in what the frame holds (1): closures and code values have automatic `Free` but not automatic `Copy`
    |}]
;;

let%expect_test "two sealed modules, each copying the other's frame" =
  run_re
    {|
module A : sig
  val hold : int -> (unit =[int]=> int)[_ : Copy]
  val dup : int -> int
end = struct
  let hold (n : int) : (unit =[int]=> int)[_] = fun (_ : unit) => (yield 0; n)
  let dup (k : int) : int =
    match Int.lt k 1 with
    | true -> 0
    | false ->
      let mut a = B.hold k in
      let mut b = copy a in
      let r = match resume (&b) () with Return n -> n | Yield k -> k in
      free a; free b; Int.add r (B.dup (Int.sub k 1))
end
module B : sig
  val hold : int -> (unit =[int]=> int)[_ : Copy]
  val dup : int -> int
end = struct
  let hold (n : int) : (unit =[int]=> int)[_] = fun (_ : unit) => (yield 0; n)
  let dup (k : int) : int =
    match Int.lt k 1 with
    | true -> 0
    | false ->
      let mut a = A.hold k in
      let mut b = copy a in
      let r = match resume (&b) () with Return n -> n | Yield k -> k in
      free a; free b; Int.add r (A.dup (Int.sub k 1))
end
let _ = print_endline (Int.to_string (A.dup 3))
|};
  [%expect
    {|
    module A : sig
      module A : sig
        val hold : int -> (unit =[int]=> int)[<frame 0 of A.A.hold : Copy>]
        val dup : int -> int
      end
      module B : sig
        val hold : int -> (unit =[int]=> int)[<frame 0 of A.B.hold : Copy>]
        val dup : int -> int
      end
      val _ : unit
    end
    --- output ---
    0
    |}]
;;

let%expect_test "a deferred copy inside a quote of the component" =
  run
    {|
module M : sig
  val hold : int -> (unit =[int]=> int)[_ : Copy]
  val dup : int -> int
end = struct
  let hold (n : int) : (unit =[int]=> int)[_] = fun (_ : unit) => (yield 0; n)
  let dup (k : int) : int = Int.add (Stag.Code.run (User.q k)) 1
end
module User = struct
  let q (k : int) =
    .< let mut a = M.hold k in
       let mut b = copy a in
       let r = match resume (&b) () with Return n -> n | Yield k -> k in
       free a; free b; r >.
end
let _ = print_endline (Int.to_string (M.dup 3))
|};
  [%expect
    {|
    module A : sig
      module M : sig
        val hold : int -> (unit =[int]=> int)[<frame 0 of A.M.hold : Copy>]
        val dup : int -> int
      end
      module User : sig
        val q : int -> <int>{}
      end
      val _ : unit
    end
    --- output ---
    1
    |}]
;;

let%expect_test "a deferred copy, a value of the sealing module ill typed" =
  run
    {|
module M : sig
  val hold : int -> (unit =[int]=> int)[_ : Copy]
  val dup : int -> int
  val bad : int
end = struct
  let hold (n : int) : (unit =[int]=> int)[_] = fun (_ : unit) => (yield 0; n)
  let dup (k : int) : int = Int.add (User.user k) 1
  let bad = Int.add 1 "s"
end
module User = struct
  let user (k : int) : int =
    let mut a = M.hold k in
    let mut b = copy a in
    let r = match resume (&b) () with Return n -> n | Yield k -> k in
    free a; free b; r
end
|};
  [%expect
    {|
    File "a.stag", line 9, characters 22-25:
    9 |   let bad = Int.add 1 "s"
                              ^^^
    Error: This expression has type string but an expression was expected of type int
    |}]
;;

let%expect_test "a copy, outside the component, a value of the sealing module \
                 ill typed"
  =
  run
    {|
module M : sig
  val hold : int -> (unit =[int]=> int)[_ : Copy]
  val bad : int
end = struct
  let hold (n : int) : (unit =[int]=> int)[_] = fun (_ : unit) => (yield 0; n)
  let bad = Int.add 1 "s"
end
let user (k : int) : int =
  let mut a = M.hold k in
  let mut b = copy a in
  let r = match resume (&b) () with Return n -> n | Yield k -> k in
  free a; free b; r
|};
  [%expect
    {|
    File "a.stag", line 7, characters 22-25:
    7 |   let bad = Int.add 1 "s"
                              ^^^
    Error: This expression has type string but an expression was expected of type int
    |}]
;;

let%expect_test "a deferred copy, a value of the sealing module ill typed and \
                 in the component"
  =
  run
    {|
module M : sig
  val hold : int -> (unit =[int]=> int)[_ : Copy]
  val dup : int -> int
end = struct
  let hold (n : int) : (unit =[int]=> int)[_] = fun (_ : unit) => (yield 0; n)
  let dup (k : int) : int = Int.add (User.user k) "s"
end
module User = struct
  let user (k : int) : int =
    let mut a = M.hold k in
    let mut b = copy a in
    let r = match resume (&b) () with Return n -> n | Yield k -> k in
    free a; free b; r
end
|};
  [%expect
    {|
    File "a.stag", line 7, characters 50-53:
    7 |   let dup (k : int) : int = Int.add (User.user k) "s"
                                                          ^^^
    Error: This expression has type string but an expression was expected of type int
    |}]
;;
