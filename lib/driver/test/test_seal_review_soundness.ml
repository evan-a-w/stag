open! Import

let show source =
  match Mode_helpers.signature source with
  | Ok signature -> print_string signature
  | Error errors -> List.iter errors ~f:print_endline
;;

let%expect_test "a weakly polymorphic value doesn't match a polymorphic val" =
  show
    {|
module M : sig
  val id : 'a -> 'a
end = struct
  let id =
    let mut c = Nil in
    fun x -> (match c with [y] -> (c <- [x]; y) | _ -> (c <- [x]; x))
end
let a = M.id 1
let b = M.id "s"
|};
  [%expect
    {| The value id has type '_a -> '_a, which is not as general as the type 'a -> 'a of the signature |}]
;;

let%expect_test "a let mut's weak type doesn't match a polymorphic val" =
  show
    {|
module M : sig
  val r : list['a]
  val set_any : 'a -> unit
end = struct
  let mut r = Nil
  let set_any x = r <- [x]
end
|};
  [%expect
    {|
    The value r has type list['_a], which is not as general as the type list['a] of the signature
    The value set_any has type '_a -> unit, which is not as general as the type 'a -> unit of the signature
    |}];
  show
    {|
module M : sig
  val r : list[int]
  val set : int -> unit
end = struct
  let mut r = Nil
  let set x = r <- [x]
end
let a : list[int] = M.r
|};
  [%expect
    {|
    module M : sig
      val r : list[int]
      val set : int -> unit
    end
    val a : list[int]
    |}]
;;

let%expect_test "val mut types are monomorphic" =
  show
    {|
module M : sig
  val mut f : 'a -> 'a
end = struct
  let mut f = fun x -> x
end
let g _ = M.f <- (fun (x : int) -> x)
let s = M.f "s"
|};
  [%expect
    {| The value f has type '_a -> '_a, which is not as general as the type 'a -> 'a of the signature |}];
  show
    {|
module M : sig
  val mut f : int -> int
end = struct
  let mut f = fun x -> x
end
let g _ = M.f <- (fun (x : int) -> x)
|};
  [%expect
    {|
    module M : sig
      val mut f : int -> int
    end
    val g : 'a @ _ -> unit @ _
    |}]
;;
