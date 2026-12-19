open! Import
open Test_helpers

(* Engine agreement (Treewalk, Runtime_eval, native) for sealed [[_ : Copy]]
   frames' templates and [yield_from]'s held [Instance] slot, from an
   independent review. *)

let%expect_test "a nested functor's sealed frame, copied" =
  diff_source
    ~js:true
    {|
module type S = sig
  val make : int -> (unit =[int]=> int)[_ : Copy]
end
module type T = sig val k : int end
module Outer (Y : T) = struct
  module Inner (X : S) : S = struct
    let make (n : int) = X.make (Int.add n Y.k)
  end
end
type u = U of int
module M : S = struct
  implicit module U_copy : Copy with type t = u = struct
    type t = u
    let free (_ : t @ local) = print_endline "M free"
    let copy (x : t) = (print_endline "M copy"; x)
  end
  let make (n : int) = fun (_ : unit) =>
    let p = U n in
    yield 0;
    match p with U k -> k
end
module K = struct let k = 10 end
module R = Outer(K).Inner(M)
let _ =
  let mut a = R.make 4 in
  let _ = a () in
  let mut b = copy a in
  (match b () with Return n -> print_endline (Int.to_string n) | Yield _ -> ());
  free a;
  free b
|};
  [%expect {|
    M copy
    14
    M free
    |}]
;;

let%expect_test "a sealed frame generic in what it holds, copied at two types" =
  diff_source
    ~js:true
    {|
module H : sig
  val hold : 'a -> (unit =[int]=> int)[_ : Copy]
end = struct
  let hold x = fun (_ : unit) => (yield 0; let _ = x in 1)
end
type v = V of box[int]
let free_box (b : box[int] @ local) = free b
type w = W of int
implicit module V_copy : Copy with type t = v = struct
  type t = v
  let free (x : t @ local) = match x with V b -> (print_endline "free v"; free_box b)
  let copy (x : t) = match x with V b -> (print_endline "copy v"; V (Box.make b.*))
end
implicit module W_copy : Copy with type t = w = struct
  type t = w
  let free (_ : t @ local) = print_endline "free w"
  let copy (x : t) = (print_endline "copy w"; x)
end
let _ =
  let mut a = H.hold (V (Box.make 1)) in
  let _ = a () in
  let mut b = copy a in
  let mut c = H.hold (W 1) in
  let mut d = copy c in
  free a;
  free b;
  free c;
  free d
|};
  [%expect
    {|
    copy v
    copy w
    free v
    free v
    free w
    free w
    |}]
;;

let%expect_test "yield_from of a local instance closing over a local, the \
                 coroutine escaping its scope"
  =
  diff_source
    ~js:true
    {|
type once = { v : string }
let mk (prefix : string) =
  let counter = Ptr.make 0 in
  let implicit module C : Coroutine with type t = once with type arg = unit
      with type yield = int with type ret = string = struct
    type t = once
    type arg = unit
    type yield = int
    type ret = string
    let resume (c : ptr[t] @ local) (_ : unit) : step[int, string] =
      counter.* <- Int.add counter.* 1;
      match Int.lt counter.* 3 with
      | true -> Yield counter.*
      | false -> Return (String.append prefix c.*.v)
  end in
  fun (_ : unit) =>
    let s = yield_from { v = "x" } () in
    String.append s "!"
let drain (c : ptr[(unit =[int]=> string)[_]] @ local) =
  match resume c () with
  | Yield n -> (print_endline (Int.to_string n); drain c)
  | Return s -> print_endline s
let _ =
  let mut a = mk "pre-" in
  let mut b = mk "other-" in
  drain (&a);
  drain (&b);
  free a;
  free b
|};
  [%expect {|
    1
    2
    pre-x!
    1
    2
    other-x!
    |}]
;;

let%expect_test "a copy of a frame in [yield_from] of a static instance with \
                 module state: the copies share the instance"
  =
  diff_source
    ~js:true
    {|
type once = { v : box[int] }
let free_box (b : box[int] @ local) = free b
implicit module Count : Coroutine with type t = once with type arg = unit
    with type yield = int with type ret = int = struct
  let calls = Ptr.make 0
  type t = once
  type arg = unit
  type yield = int
  type ret = int
  let resume (c : ptr[t] @ local) (_ : unit) : step[int, int] =
    calls.* <- Int.add calls.* 1;
    match Int.lt calls.* 4 with
    | true -> Yield calls.*
    | false -> Return c.*.v.*
end
implicit module Once_copy : Copy with type t = once = struct
  type t = once
  let free (x : t @ local) = (print_endline "free once"; free_box x.v)
  let copy (x : t) = (print_endline "copy once"; { v = Box.make x.v.* })
end
let body = fun (_ : unit) =>
  let n = yield_from { v = Box.make 7 } () in
  Int.add n 1
let drain (name : string) (c : ptr[(unit =[int]=> int)[_]] @ local) =
  match resume c () with
  | Yield n -> (print_endline (String.append name (Int.to_string n)); drain name c)
  | Return n -> print_endline (String.append name (Int.to_string n))
let _ =
  let mut a = body in
  (match resume (&a) () with Yield n -> print_endline (Int.to_string n) | Return n -> print_endline (Int.to_string n));
  let mut b = copy a in
  drain "a " (&a);
  drain "b " (&b);
  free a;
  free b
|};
  [%expect {|
    1
    copy once
    a 2
    a 3
    a 8
    b 8
    |}]
;;
