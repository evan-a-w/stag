open! Import

let show source =
  match Mode_helpers.signature source with
  | Ok signature -> print_string signature
  | Error errors -> List.iter errors ~f:print_endline
;;

let%expect_test "a signature's exception arguments are checked" =
  show
    {|
module P : sig exception E of 'a end = struct exception E of int end
module Q : sig exception E of (int -> int @ 'm) end = struct
  exception E of (int -> int)
end
module R : sig exception E of int end = struct exception E of int end
|};
  [%expect
    {|
    Unbound type variable 'a
    The mode variable 'm is not allowed in a declaration unless it is a parameter declared ['m : mode]: its arrows have fixed modes
    |}]
;;

let%expect_test "a signature's curried arrow lets a tail call give a local \
                 partial application further arguments"
  =
  show
    {|
module L : sig val iter : (int -> unit) @ local -> list[int] -> unit end = struct
  let iter (f @ local) l =
    match l with [] -> () | Cons * (x, rest) -> f x; iter f rest
end
let show l = L.iter (fun x -> print_int x) l
module G : sig val add : int -> int -> int end = struct
  let add x = fun y -> Int.add x y
end
let g (a : int) = G.add a 2
|};
  [%expect
    {|
    module L : sig
      val iter : (int -> unit) @ local -> (list[int] -> unit) @ local
    end
    val show : list[int] @ 'm0 -> unit @ _ with 'm0 <= global gc writable
    module G : sig
      val add : int -> int -> int
    end
    val g : int @ _ -> int @ _
    |}]
;;

let%expect_test "a function value that may be local doesn't match a curried \
                 arrow"
  =
  let check impl =
    show
      (sprintf
         {|
module A : sig val f : int @ local -> int -> int end = struct
  %s
end
let call (a : int) = A.f a 2
|}
         impl)
  in
  check "let f (x @ local) = exclave_ stack_ (fun (y : int) -> y)";
  check "let f = fun (x @ local) -> exclave_ stack_ (fun (y : int) -> y)";
  check "let g (x @ local) = exclave_ stack_ (fun (y : int) -> y)\n  let f = g";
  [%expect
    {|
    The value f returns a function value that may be local, but the signature's curried arrow lets a tail call give it further arguments: write the mode of the function value it returns, as in 'a @ 'm0 -> (int @ _ -> int @ _) @ 'm1 with local <= 'm0 and local <= 'm1
    The value f returns a function value that may be local, but the signature's curried arrow lets a tail call give it further arguments: write the mode of the function value it returns, as in 'a @ 'm0 -> (int @ _ -> int @ _) @ 'm1 with local <= 'm0 and local <= 'm1
    The value f returns a function value that may be local, but the signature's curried arrow lets a tail call give it further arguments: write the mode of the function value it returns, as in 'a @ 'm0 -> (int @ _ -> int @ _) @ 'm1 with local <= 'm0 and local <= 'm1
    |}];
  (* Writing the result's mode says it is a function value. *)
  show
    {|
module A : sig val f : int @ local -> (int -> int) @ local end = struct
  let f (x @ local) = exclave_ stack_ (fun (y : int) -> y)
end
let call (a : int) = A.f a 2
let call_nontail (a : int) = A.f a 2 [@nontail]
|};
  [%expect
    {| This is local, because it is annotated local (at t.stag:2:53-58), then a tail call gives it further arguments, after the current region has ended (mark the call [@nontail]) (at t.stag:5:21-26), but must be at most regional, because a function type fixes it, as the function types are unified |}]
;;

let%expect_test "a signature may bound a curry its implementation's own uses \
                 leave unbounded"
  =
  (* [iter]'s own tail call needs its partial application unbounded, which the
     printed signature, writing the result's mode, bounds. *)
  show
    {|
module L : sig
  val iter : ('a -> 'b) @ local -> (list['a] -> unit) @ local
end = struct
  let iter (f @ local) l =
    match l with [] -> () | Cons * (x, rest) -> f x; iter f rest
end
let show l = L.iter (fun x -> print_int x) l
let show_nontail l = L.iter (fun x -> print_int x) l [@nontail]
|};
  [%expect
    {| This is local, because it is annotated local (at t.stag:3:56-61), then a tail call gives it further arguments, after the current region has ended (mark the call [@nontail]) (at t.stag:8:13-42), but must be at most regional, because a function type fixes it, as the function types are unified |}]
;;

let%expect_test "views' parameterised variants are compared by parameter \
                 position"
  =
  let views arg =
    show
      (sprintf
         {|
module M : sig
  module I : sig type p['a, 'b] = P of 'a * 'b type a exception E of %s end
  module J : sig type p['a, 'b] = P of 'a * 'b type a = int exception E of %s end
end = struct
  module I = struct type p['a, 'b] = P of 'a * 'b type a = int exception E of %s end
  module J = I
end
|}
         arg
         arg
         arg)
  in
  views "p[int, string]";
  views "p[a, string]";
  [%expect
    {|
    module M : sig
      module I : sig
        type p['a, 'b] = P of 'a * 'b
        type a
        exception E of p[int, string]
      end
      module J : sig
        type p['a, 'b] = P of 'a * 'b
        type a = int
        exception E of p[int, string]
      end
    end
    The exception M.J.E takes other arguments than M.I.E, the same exception, as seen from the root: one would make values of the other's types. To share the types, declare `module J = I` in the signature
    |}]
;;
