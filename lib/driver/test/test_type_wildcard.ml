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
    val deref : ptr['a] -> 'a
    val first : list[int] -> int
    val any : 'a -> 'a
    val pair : 'a * 'b -> 'a * 'b
    val boxed : box['a] -> box['a]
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
    val f : 'a -> 'b -> 'a
    val g : int * 'a -> int
    |}]
;;

let%expect_test "[_] of an unsized type: a coroutine's frame behind a pointer" =
  show
    {|
let step (c : ptr[_]) : step[int, string] = resume c ()
let run (_ : unit) =
  let mut c = fun (_ : unit) => yield 1; "done" in
  step (&c)
|};
  [%expect
    {|
    val step : ptr[(unit =[int]=> string)['a]] -> step[int, string]
    val run : unit -> step[int, string]
    |}]
;;

let%expect_test "[_] as a mode argument is an anonymous mode" =
  show {|
let f (p : ptr[int, _]) = p.*
|};
  [%expect {| val f : ptr[int, 'a] -> int |}]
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
