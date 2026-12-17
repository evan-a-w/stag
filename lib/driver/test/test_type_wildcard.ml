open! Import

let show source =
  match Mode_helpers.signature source with
  | Ok signature -> print_string signature
  | Error errors -> List.iter errors ~f:print_endline
;;

let%expect_test "[_] in an annotation is a type to infer" =
  show
    {|
let deref (p : ptr[_]) = p.*
let first (l : list[_]) = match l with [] -> 0 | Cons *(x, _) -> x
let any (x : _) = x
let pair (x : (_ * _)) = x
let boxed (b : box[_]) = b
|};
  [%expect
    {|
    val deref : ptr['a] @ 'm0 -> 'a @ 'm1 with access('m0) <= access('m1) and ownership('m0) <= ownership('m1) and nonportable gc <= 'm1
    val first : list[int] @ _ -> int @ _
    val any : 'a @ 'm0 -> 'a @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val pair : 'a * 'b @ 'm0 -> 'a * 'b @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val boxed : box['a] @ 'm0 -> box['a] @ 'm1 with 'a : unsized and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    |}]
;;

let%expect_test "each [_] is its own" =
  show
    {|
let f (x : _) (y : _) = x
let g (p : (_ * _)) = match p with (a, b) -> Int.add a 0
|};
  [%expect
    {|
    val f : 'a @ 'm0 -> 'b @ _ -> 'a @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val g : int * 'a @ _ -> int @ _
    |}]
;;

let%expect_test "[_] of an unsized type: a coroutine's frame behind a pointer" =
  show
    {|
let step (c : ptr[_]) : step[int, string] = resume c ()
let run (_ : unit) =
  let mut c = fun (_ : unit) => yield 1; "done" in
  step (&c) [@nontail]
|};
  [%expect
    {|
    val step : ptr[(unit =[int]=> string)['a]] @ 'm0 -> step[int, string] @ 'm1 with 'a : unsized and 'm0 <= gc writable owned and nonportable gc <= 'm1
    val run : unit @ _ -> step[int, string] @ 'm0 with nonportable gc <= 'm0
    |}]
;;

let%expect_test "[_] as a mode argument is an anonymous mode" =
  show {|
let f (p : ptr[int, _]) = p.*
|};
  [%expect {| val f : ptr[int @@ _] @ _ -> int @ _ |}]
;;

let%expect_test "[_] is not a type of a declaration or a signature's [val]" =
  show {|
type t = list[_]
|};
  [%expect
    {| The type _ is only allowed in an annotation, as a type to infer: a declaration or a signature's [val] names its types |}];
  show {|
type t = { f : _ }
|};
  [%expect
    {| The type _ is only allowed in an annotation, as a type to infer: a declaration or a signature's [val] names its types |}];
  show {|
module M : sig val x : _ end = struct let x = 1 end
|};
  [%expect
    {| The type _ is only allowed in an annotation, as a type to infer: a declaration or a signature's [val] names its types |}]
;;
