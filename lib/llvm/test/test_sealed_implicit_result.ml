open! Import
open Test_helpers

(* A function with implicit parameters whose result is a sealed frame: each
   call's specialisation makes frames of the literal the seal stands for. *)

let sealed_hold =
  {|
module M : sig
  val hold : {C : Copy with type t = 'a} -> 'a -> (unit =[int]=> 'a)[_ : Copy]
end = struct
  let hold {C : Copy with type t = 'a} (x : 'a) : (unit =[int]=> 'a)[_] =
    fun (_ : unit) => (yield 0; copy x)
end
|}
;;

let%expect_test "called with a global instance, copied and resumed" =
  diff_source
    ~js:true
    (sealed_hold
     ^ {|
let _ =
  let mut a = M.hold 3 in
  let mut b = copy a in
  let first = match resume (&a) () with Yield n -> n | Return n -> n in
  let a_ret = match resume (&a) () with Yield n -> n | Return n -> n in
  let b_first = match resume (&b) () with Yield n -> n | Return n -> n in
  let b_ret = match resume (&b) () with Yield n -> n | Return n -> n in
  free a;
  free b;
  print_endline
    (Core.String.concat ", "
       [Int.to_string first; Int.to_string a_ret; Int.to_string b_first; Int.to_string b_ret])
|}
    );
  [%expect {| 0, 3, 0, 3 |}]
;;

let%expect_test "called from generic code, with the caller's instance" =
  diff_source
    ~js:true
    (sealed_hold
     ^ {|
type counted = {n : int; copies : ptr[int]}

implicit module Counted : Copy with type t = counted = struct
  type t = counted
  let free (_ : t @ local) = ()
  let copy (t : t) =
    t.copies.* <- Int.add t.copies.* 1;
    {n = Int.add t.n 10; copies = t.copies}
end

let twice {C : Copy with type t = 'a} (x : 'a) : 'a =
  let mut a = M.hold x in
  let mut b = copy a in
  let _ = resume (&b) () in
  let r = match resume (&b) () with Return v -> v | Yield _ -> copy x in
  free a;
  free b;
  r

let _ =
  let copies = Ptr.make 0 in
  let r = twice {n = 1; copies = copies} in
  print_endline
    (Core.String.concat ", " [Int.to_string r.n; "copies"; Int.to_string copies.*]);
  print_endline (Int.to_string (twice 5))
|}
    );
  [%expect {|
    21, copies, 2
    5
    |}]
;;

let%expect_test "with a local instance that closes over a local" =
  diff_source
    ~js:true
    (sealed_hold
     ^ {|
let f (k : int) =
  let implicit module L : Copy with type t = int = struct
    type t = int
    let free (_ : t @ local) = ()
    let copy (x : t) = Int.add x k
  end in
  let mut a = M.hold 1 in
  let mut b = copy a in
  let _ = resume (&a) () in
  let _ = resume (&b) () in
  let ra = match resume (&a) () with Return v -> v | Yield n -> n in
  let rb = match resume (&b) () with Return v -> v | Yield n -> n in
  free a;
  free b;
  Core.String.concat ", " [Int.to_string ra; Int.to_string rb]

let _ = print_endline (f 5)
|}
    );
  [%expect {| 6, 11 |}]
;;

let%expect_test "the body calls the parameter's own value" =
  diff_source
    ~js:true
    {|
module M : sig
  val hold : {C : Copy with type t = 'a} -> 'a -> (unit =[int]=> 'a)[_ : Copy]
end = struct
  let hold {C : Copy with type t = 'a} (x : 'a) : (unit =[int]=> 'a)[_] =
    fun (_ : unit) => (yield 0; C.copy x)
end

module C1 = struct
  type t = int
  let free (_ : t @ local) = ()
  let copy (x : t) = Int.add x 100
end

let _ =
  let mut a = M.hold {C1} 1 in
  let _ = resume (&a) () in
  let mut b = copy a in
  let ra = match resume (&a) () with Return v -> v | Yield n -> n in
  let rb = match resume (&b) () with Return v -> v | Yield n -> n in
  free a;
  free b;
  print_endline (Core.String.concat ", " [Int.to_string ra; Int.to_string rb])
|};
  [%expect {| 101, 101 |}]
;;

let%expect_test "two instances of one type give different code" =
  diff_source
    ~js:true
    (sealed_hold
     ^ {|
module C1 = struct
  type t = int
  let free (_ : t @ local) = ()
  let copy (x : t) = Int.add x 100
end

module C2 = struct
  type t = int
  let free (_ : t @ local) = ()
  let copy (x : t) = Int.add x 200
end

let _ =
  let mut a = M.hold {C1} 1 in
  let mut b = M.hold {C2} 1 in
  let _ = resume (&a) () in
  let _ = resume (&b) () in
  let ra = match resume (&a) () with Return v -> v | Yield n -> n in
  let rb = match resume (&b) () with Return v -> v | Yield n -> n in
  free a;
  free b;
  print_endline (Core.String.concat ", " [Int.to_string ra; Int.to_string rb])
|}
    );
  [%expect {| 101, 201 |}]
;;

let%expect_test "a literal made by a macro" =
  diff_source
    ~js:true
    {|
let ident (e : Stag.Expr.t) : Stag.Expr.t = e

module M : sig
  val hold : {C : Copy with type t = 'a} -> 'a -> (unit =[int]=> 'a)[_ : Copy]
end = struct
  let hold {C : Copy with type t = 'a} (x : 'a) : (unit =[int]=> 'a)[_] =
    let%apply.ident co = fun (_ : unit) => (yield 0; copy x) in
    co
end

let _ =
  let mut a = M.hold 3 in
  let mut b = M.hold "s" in
  let _ = resume (&a) () in
  let _ = resume (&b) () in
  let ra = match resume (&a) () with Return v -> v | Yield n -> n in
  let rb = match resume (&b) () with Return v -> v | Yield _ -> "y" in
  free a;
  free b;
  print_endline (Core.String.concat ", " [Int.to_string ra; rb])
|};
  [%expect {| 3, s |}]
;;

let%expect_test "unsealed: the specialisation's frame type" =
  diff_source
    ~js:true
    {|
let hold {C : Copy with type t = 'a} (x : 'a) = fun (_ : unit) => (yield 0; copy x)

module L = struct
  type t = int
  let free (_ : t @ local) = ()
  let copy (x : t) = Int.add x 100
end

let f (k : int) =
  let implicit module K : Copy with type t = int = struct
    type t = int
    let free (_ : t @ local) = ()
    let copy (x : t) = Int.add x k
  end in
  let mut a = hold 1 in
  let _ = resume (&a) () in
  let r = match resume (&a) () with Return v -> v | Yield n -> n in
  free a;
  r

let _ =
  let mut a = hold 4 in
  let mut b = hold "s" in
  let mut c = hold {L} 5 in
  let _ = resume (&a) () in
  let _ = resume (&b) () in
  let _ = resume (&c) () in
  let ra = match resume (&a) () with Return v -> v | Yield n -> n in
  let rb = match resume (&b) () with Return v -> v | Yield _ -> "y" in
  let rc = match resume (&c) () with Return v -> v | Yield n -> n in
  free a;
  free b;
  free c;
  print_endline
    (Core.String.concat ", " [Int.to_string ra; rb; Int.to_string rc; Int.to_string (f 7)])
|};
  [%expect {| 4, s, 105, 8 |}]
;;

let%expect_test "a module-level instance with a value of type variables of its \
                 own"
  =
  diff_source
    ~js:true
    {|
module type Picky = sig
  type t
  val get : t -> int
  val pick : 'b -> 'b -> 'b
end

module M : sig
  val hold : {P : Picky with type t = 'a} -> 'a -> (unit =[int]=> int)[_ : Copy]
end = struct
  let hold {P : Picky with type t = 'a} (x : 'a) : (unit =[int]=> int)[_] =
    fun (_ : unit) => (yield 0; P.pick (P.get x) 0)
end

implicit module K : Picky with type t = int = struct
  type t = int
  let get (x : t) = Int.add x 3
  let pick (a : 'b) (_ : 'b) = a
end

let _ =
  let mut a = M.hold 1 in
  let _ = resume (&a) () in
  let mut b = copy a in
  let ra = match resume (&a) () with Return v -> v | Yield n -> n in
  let rb = match resume (&b) () with Return v -> v | Yield n -> n in
  free a;
  free b;
  print_endline (Core.String.concat ", " [Int.to_string ra; Int.to_string rb])
|};
  [%expect {| 4, 4 |}]
;;

let%expect_test "a local instance with a value of type variables of its own" =
  print_check_errors
    {|
module type Picky = sig
  type t
  val get : t -> int
  val pick : 'b -> 'b -> 'b
end

module M : sig
  val hold : {P : Picky with type t = 'a} -> 'a -> (unit =[int]=> int)[_]
end = struct
  let hold {P : Picky with type t = 'a} (x : 'a) : (unit =[int]=> int)[_] =
    fun (_ : unit) => (yield 0; P.pick (P.get x) 0)
end

let f (k : int) =
  let implicit module K : Picky with type t = int = struct
    type t = int
    let get (x : t) = Int.add x k
    let pick (a : 'b) (_ : 'b) = let _ = k in a
  end in
  let mut a = M.hold 1 in
  let _ = resume (&a) () in
  match resume (&a) () with Return v -> v | Yield n -> n
|};
  [%expect
    {| The coroutine at test.stag:12:4-51, which this call gives out, holds the values of this call's implicit arguments otherwise than the function's own coroutine does: it refers to P.pick, of a local instance and with type variables of its own, so holds what that refers to; so its frame can't be of that coroutine's type. Pass a module-level instance, or one whose values have no type variables of their own |}]
;;
