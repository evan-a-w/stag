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

let%expect_test "a module type is expanded once, however often it is included" =
  let source n =
    "module type A0 = sig val x : int end\n"
    ^ String.concat
        (List.init n ~f:(fun i ->
           sprintf
             "module type A%d = sig include A%d include A%d end\n"
             (i + 1)
             i
             i))
    ^ sprintf "module M : A%d = struct let x = 1 end\nlet y = M.x\n" n
  in
  print_s
    [%message
      ""
        ~growth:
          (Work.Private.growth ~net_of:1 ~small:5 ~large:20 (fun n ->
             snd
               (Work.Private.measure (fun () ->
                  assert (Result.is_ok (Mode_helpers.checked (source n))))))
           : Work.Private.Growth.t String.Map.t)];
  [%expect
    {|
    (growth
     ((allocated_words Quadratic) (syntax.format Linear)
      (typecheck.module_types Quadratic)))
    |}]
;;

let%expect_test "a repeated [val] replaces the earlier, as in OCaml" =
  show
    {|
module type S = sig val x : int end
module type T = sig include S include S val x : string end
module M : T = struct let x = "a" end
let s : string = M.x
module N : sig include S include S end = struct let x = 1 end
|};
  [%expect
    {|
    module type S = sig
      val x : int
    end
    module type T = sig
      val x : string
    end
    module M : sig
      val x : string
    end
    val s : string
    module N : sig
      val x : int
    end
    |}];
  show
    {|
module M : sig
  val x : int
  val x : string
end = struct let x = 1 end
|};
  show
    {|
module type S = sig type t module N : sig end end
module M : sig include S include S end = struct type t = int module N = struct end end
|};
  [%expect
    {|
    The value x has type int, which is not as general as the type string of the signature
    The signature already declares the type t
    The signature already declares the module N
    |}]
;;
