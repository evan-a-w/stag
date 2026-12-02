open! Import

let show source =
  match Mode_helpers.signature source with
  | Ok signature -> print_string signature
  | Error errors -> List.iter errors ~f:print_endline
;;

let%expect_test "a pointer-free signature variable crosses locality" =
  show
    {|
module B : sig
  val id2 : 'a @ local -> 'a with 'a : pointer_free
end = struct
  let id2 (x : 'a @ local) : 'a = x
end
module C : sig
  val id2 : 'a @ local -> 'a with 'a : pointer_free
end = struct
  let id2 x = x
end
module D : sig
  val pair : ('a * 'b) @ local -> 'a * 'b with 'a : pointer_free and 'b : pointer_free
end = struct
  let pair x = x
end
let kept (x : int @ local) = B.id2 x
|};
  [%expect
    {|
    module B : sig
      val id2 : 'a @ local -> 'a with 'a : pointer_free
    end
    module C : sig
      val id2 : 'a @ local -> 'a with 'a : pointer_free
    end
    module D : sig
      val pair : 'a * 'b @ local -> 'a * 'b with 'a : pointer_free and 'b : pointer_free
    end
    val kept : int @ 'm0 -> int @ _ with local <= 'm0
    |}]
;;

let%expect_test "a signature variable not annotated pointer-free doesn't cross" =
  show
    {|
module B : sig
  val id2 : 'a @ local -> 'a
end = struct
  let id2 x = x
end
|};
  show
    {|
module C : sig
  val pair : ('a * 'b) @ local -> 'a * 'b with 'a : pointer_free
end = struct
  let pair x = x
end
|};
  show
    {|
module E : sig
  val id2 : 'a @ local -> 'a
end = struct
  let id2 : 'a @ local -> 'a with 'a : pointer_free = fun x -> x
end
|};
  show
    {|
module B : sig
  val id2 : 'a @ local -> 'a with 'a : pointer_free
end = struct
  let id2 (x : 'a @ local) : 'a = x
end
let leak = B.id2 (Ptr.make 1)
|};
  [%expect
    {|
    The value id2 has type 'a -> 'a, which is not as general as the type 'a @ local -> 'a of the signature
    The value pair has type 'a -> 'a, which is not as general as the type 'a * 'b @ local -> 'a * 'b with 'a : pointer_free of the signature
    The value id2 has type 'a @ local -> 'a with 'a : pointer_free, which is not as general as the type 'a @ local -> 'a of the signature
    This type has pointers, because its type turned out to be ptr['_a], which has pointers, but must be pointer-free, because it is annotated 'a : pointer_free (at t.stag:3:12-51)
    |}]
;;
