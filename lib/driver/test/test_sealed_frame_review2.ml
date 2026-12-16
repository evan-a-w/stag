open! Import

(* Adversarial reproducers from an independent review of sealed [[_ : Copy]]
   frames (frame templates, instance frames, placeholder instances) and of
   [yield_from]'s held [Instance] slot. The expectations are the correct
   behaviour. *)

let run source = File_check.check ~run:true source

let%expect_test "nested functors: the inner functor's instance" =
  run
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
  [%expect
    {|
    module A : sig
      module type S = sig
        val make : int -> (unit =[int]=> int)[_ : Copy]
      end
      module type T = sig
        val k : int
      end
      module Outer (Y : sig
        val k : int
      end) : sig
        module Inner (X : sig
          val make : int -> (unit =[int]=> int)[<frame 0 of A.Outer.Inner.X.make : Copy>]
        end) : sig
          val make : int -> (unit =[int]=> int)[<frame 0 of A.Outer.Inner.make : Copy>]
        end
      end
      type u = U of int
      module M : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.M.make : Copy>]
      end
      module K : sig
        val k : int
      end
      module R = Outer(K).Inner(M)
      val _ : unit
    end
    --- output ---
    M copy
    14
    M free
    |}]
;;

let%expect_test "a functor applied inside a functor body" =
  (* Raises "the instance of a sealed frame was not built" for [F(M).make]: the
     application is recorded as [F(G.X)] (in a functor body: no template), and
     nothing records [F(M)] for [G(M)]'s instance. *)
  run
    {|
module type S = sig
  val make : int -> (unit =[int]=> int)[_ : Copy]
end
module F (X : S) : S = struct
  let make (n : int) = X.make (Int.add n 1)
end
module G (X : S) = struct
  module R = F (X)
  let dup (n : int) =
    let mut a = R.make n in
    let _ = a () in
    let mut b = copy a in
    (match b () with Return n -> print_endline (Int.to_string n) | Yield _ -> ());
    free a;
    free b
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
module GM = G (M)
let _ = GM.dup 4
|};
  [%expect
    {|
    module A : sig
      module type S = sig
        val make : int -> (unit =[int]=> int)[_ : Copy]
      end
      module F (X : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.F.X.make : Copy>]
      end) : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.F.make : Copy>]
      end
      module G (X : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.G.X.make : Copy>]
      end) : sig
        module R = F(X)
        val dup : int -> unit
      end
      type u = U of int
      module M : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.M.make : Copy>]
      end
      module GM = G(M)
      val _ : unit
    end
    --- output ---
    M copy
    5
    M free
    |}]
;;

let%expect_test "a functor's sealed result resealed" =
  (* Raises "the instance of a sealed frame was not built" for [R2.make]: see "a
     functor's result sealed once". *)
  run
    {|
module type S = sig
  val make : int -> (unit =[int]=> int)[_ : Copy]
end
module F (X : S) : S = struct
  let make (n : int) = X.make (Int.add n 1)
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
module R : S = F (M)
module R2 : S = F (R)
let _ =
  let mut a = R2.make 4 in
  let _ = a () in
  let mut b = copy a in
  (match b () with Return n -> print_endline (Int.to_string n) | Yield _ -> ());
  free a;
  free b
|};
  [%expect
    {|
    module A : sig
      module type S = sig
        val make : int -> (unit =[int]=> int)[_ : Copy]
      end
      module F (X : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.F.X.make : Copy>]
      end) : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.F.make : Copy>]
      end
      type u = U of int
      module M : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.M.make : Copy>]
      end
      module R : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.R.make : Copy>]
      end
      module R2 : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.R2.make : Copy>]
      end
      val _ : unit
    end
    --- output ---
    M copy
    6
    M free
    |}]
;;

let%expect_test "a functor's frame over its parameter's type, copied by the \
                 parameter's instance"
  =
  (* The functor's definition checks ("...without the parameter's instance"),
     but its instances' [Frame_template]s fail to resolve the frame's [Copy] in
     [F(A)]: an internal error. *)
  run
    {|
module type P = sig
  type t
  implicit module C : Copy with type t = t
  val show : t -> string
end
module F (X : P) : sig
  val hold : X.t -> (unit =[int]=> string)[_ : Copy]
end = struct
  let hold (x : X.t) = fun (_ : unit) => (yield 0; X.show x)
end
type v = V of int
module A = struct
  type t = v
  implicit module C : Copy with type t = v = struct
    type t = v
    let free (_ : t @ local) = print_endline "A free"
    let copy (x : t) = (print_endline "A copy"; x)
  end
  let show (x : t) = match x with V n -> Int.to_string n
end
module B = struct
  type t = v
  implicit module C : Copy with type t = v = struct
    type t = v
    let free (_ : t @ local) = print_endline "B free"
    let copy (x : t) = (print_endline "B copy"; x)
  end
  let show (x : t) = match x with V n -> String.append "b" (Int.to_string n)
end
module FA = F (A)
module FB = F (B)
let _ =
  let mut a = FA.hold (V 1) in
  let _ = a () in
  let mut b = copy a in
  (match b () with Return s -> print_endline s | Yield _ -> ());
  free a;
  free b;
  let mut c = FB.hold (V 2) in
  let _ = c () in
  let mut d = copy c in
  (match d () with Return s -> print_endline s | Yield _ -> ());
  free c;
  free d
|};
  [%expect
    {|
    module A : sig
      module type P = sig
        type t
        implicit module C : Copy with type t = t
        val show : t -> string
      end
      module F (X : sig
        type t
        implicit module C : Copy with type t = t
        val show : t -> string
      end) : sig
        val hold : X.t -> (unit =[int]=> string)[<frame 0 of A.F.hold : Copy>]
      end
      type v = V of int
      module A : sig
        type t = v
        implicit module C : Copy with type t = v
        val show : t -> string
      end
      module B : sig
        type t = v
        implicit module C : Copy with type t = v
        val show : t -> string
      end
      module FA = F(A)
      module FB = F(B)
      val _ : unit
    end
    --- output ---
    A copy
    1
    A free
    A free
    B copy
    b2
    B free
    B free
    |}]
;;

let%expect_test "a frame generic in what it holds, copied at two types in one \
                 function"
  =
  run
    {|
module H : sig
  val hold : 'a -> (unit =[int]=> int)[_ : Copy]
end = struct
  let hold x = fun (_ : unit) => (yield 0; let _ = x in 1)
end
type v = V of int
type w = W of int
implicit module V_copy : Copy with type t = v = struct
  type t = v
  let free (_ : t @ local) = print_endline "free v"
  let copy (x : t) = (print_endline "copy v"; x)
end
implicit module W_copy : Copy with type t = w = struct
  type t = w
  let free (_ : t @ local) = print_endline "free w"
  let copy (x : t) = (print_endline "copy w"; x)
end
let _ =
  let mut a = H.hold (V 1) in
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
    module A : sig
      module H : sig
        val hold : 'a -> (unit =[int]=> int)[<frame 0 of A.H.hold : Copy>]
      end
      type v = V of int
      type w = W of int
      implicit module V_copy : Copy with type t = v
      implicit module W_copy : Copy with type t = w
      val _ : unit
    end
    --- output ---
    copy v
    copy w
    free v
    free v
    free w
    free w
    |}]
;;

let%expect_test "a sealed frame copied in a toplevel splice, at compile time" =
  (* The placeholder [$frame_N.instance] (a use before the seal is matched) is
     called at compile time, before the seal is matched and its body built. *)
  run
    {|
module H : sig
  val hold : int -> (unit =[int]=> int)[_ : Copy]
end = struct
  let hold (n : int) = fun (_ : unit) => (yield 0; n)
end
let count (_ : unit) =
  let mut a = H.hold 5 in
  let _ = a () in
  let mut b = copy a in
  let r = match b () with Return n -> n | Yield _ -> 0 in
  free a;
  free b;
  .<r>.
let x = .~(count ())
let _ = print_endline (Int.to_string x)
|};
  [%expect
    {|
    module A : sig
      module H : sig
        val hold : int -> (unit =[int]=> int)[<frame 0 of A.H.hold : Copy>]
      end
      val count : unit -> <int>{..'a}
      val x : int
      val _ : unit
    end
    --- output ---
    5
    |}]
;;

let%expect_test "yield_from of a local instance closing over a local, the \
                 coroutine escaping"
  =
  run
    {|
type once = { v : string }
let mk (prefix : string) =
  let implicit module C : Coroutine with type t = once with type arg = unit
      with type yield = int with type ret = string = struct
    type t = once
    type arg = unit
    type yield = int
    type ret = string
    let resume (c : ptr[t] @ local) (_ : unit) : step[int, string] =
      Return (String.append prefix c.*.v)
  end in
  fun (_ : unit) =>
    let s = yield_from { v = "x" } () in
    String.append s "!"
let _ =
  let mut a = mk "pre-" in
  (match resume (&a) () with Yield _ -> () | Return s -> print_endline s);
  free a
|};
  [%expect
    {|
    module A : sig
      type once = { v : string }
      val mk : string -> (unit =[int]=> string)[<coroutine at a.stag:13:2-15:23>]
      val _ : unit
    end
    --- output ---
    pre-x!
    |}]
;;

let%expect_test "yield_from of a local instance: a copied frame and the \
                 original each resume through it after the original's scope"
  =
  (* The frame holds the instance ([Instance], shared by copies) and also the
     local module it was made from (a closure, without [Copy]), which it no
     longer needs once the instance is made. *)
  run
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
let drain (name : string) (c : ptr[(unit =[int]=> string)[_]] @ local) =
  match resume c () with
  | Yield n -> (print_endline (String.append name (Int.to_string n)); drain name c)
  | Return s -> print_endline (String.append name s)
let _ =
  let mut a = mk "pre-" in
  (match resume (&a) () with Yield n -> print_endline (Int.to_string n) | Return s -> print_endline s);
  let mut b = copy a in
  drain "a " (&a);
  drain "b " (&b);
  free a;
  free b
|};
  [%expect
    {|
    module A : sig
      type once = { v : string }
      val mk : string -> (unit =[int]=> string)[<coroutine at a.stag:17:2-19:23>]
      val drain : string -> ptr[(unit =[int]=> string)['a]] @ local -> unit
      val _ : unit
    end
    --- output ---
    1
    a 2
    a pre-x!
    b pre-x!
    |}]
;;

let%expect_test "a functor's result sealed once" =
  (* Raises "the instance of a sealed frame was not built" for [R.make]: the
     alias seal's signature is instantiated at the target [F(M)], so its frame
     ids are [F(M).make]'s own, and [Frame_seal.witnesses] opens no frame (0
     witnesses at [A.R]): nothing is recorded at [frames_at] = [R]. *)
  run
    {|
module type S = sig
  val make : int -> (unit =[int]=> int)[_ : Copy]
end
module F (X : S) : S = struct
  let make (n : int) = X.make (Int.add n 1)
end
module M : S = struct
  let make (n : int) = fun (_ : unit) => (yield 0; n)
end
module R : S = F (M)
let _ =
  let mut a = R.make 4 in
  let _ = a () in
  let mut b = copy a in
  (match b () with Return n -> print_endline (Int.to_string n) | Yield _ -> ());
  free a;
  free b
|};
  [%expect
    {|
    module A : sig
      module type S = sig
        val make : int -> (unit =[int]=> int)[_ : Copy]
      end
      module F (X : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.F.X.make : Copy>]
      end) : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.F.make : Copy>]
      end
      module M : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.M.make : Copy>]
      end
      module R : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.R.make : Copy>]
      end
      val _ : unit
    end
    --- output ---
    5
    |}]
;;

let%expect_test "a functor applied inside a functor body, to a module of the \
                 body"
  =
  (* As above, for [F(G(K).N).make]. *)
  run
    {|
module type S = sig
  val make : int -> (unit =[int]=> int)[_ : Copy]
end
module F (X : S) : S = struct
  let make (n : int) = X.make (Int.add n 1)
end
module type T = sig val k : int end
module G (Y : T) = struct
  module N : S = struct
    let make (n : int) = fun (_ : unit) => (yield 0; Int.add n Y.k)
  end
  module R = F (N)
  let dup (n : int) =
    let mut a = R.make n in
    let _ = a () in
    let mut b = copy a in
    (match b () with Return n -> print_endline (Int.to_string n) | Yield _ -> ());
    free a;
    free b
end
module K = struct let k = 10 end
module GK = G (K)
let _ = GK.dup 4
|};
  [%expect
    {|
    module A : sig
      module type S = sig
        val make : int -> (unit =[int]=> int)[_ : Copy]
      end
      module F (X : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.F.X.make : Copy>]
      end) : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.F.make : Copy>]
      end
      module type T = sig
        val k : int
      end
      module G (Y : sig
        val k : int
      end) : sig
        module N : sig
          val make : int -> (unit =[int]=> int)[<frame 0 of A.G.N.make : Copy>]
        end
        module R = F(N)
        val dup : int -> unit
      end
      module K : sig
        val k : int
      end
      module GK = G(K)
      val _ : unit
    end
    --- output ---
    15
    |}]
;;

let%expect_test "a functor's frame over its parameter's type, without the \
                 parameter's instance"
  =
  run
    {|
module type P = sig
  type t
  implicit module C : Copy with type t = t
end
module F (X : P) : sig
  val hold : X.t -> (unit =[int]=> int)[_ : Copy]
end = struct
  let hold (x : X.t) = fun (_ : unit) => (yield 0; let _ = x in 1)
end
|};
  [%expect
    {|
    module A : sig
      module type P = sig
        type t
        implicit module C : Copy with type t = t
      end
      module F (X : sig
        type t
        implicit module C : Copy with type t = t
      end) : sig
        val hold : X.t -> (unit =[int]=> int)[<frame 0 of A.F.hold : Copy>]
      end
    end
    --- output ---
    |}]
;;

let%expect_test "yield_from of a local instance closing over a local-mode \
                 value, the coroutine escaping"
  =
  (* Rightly refused, but reported twice, the first error located in the
     prelude's [coroutine_instance] (the package [yield_from] holds). *)
  run
    {|
type once = { v : string }
let mk (prefix : string @ local) =
  let implicit module C : Coroutine with type t = once with type arg = unit
      with type yield = int with type ret = string = struct
    type t = once
    type arg = unit
    type yield = int
    type ret = string
    let resume (c : ptr[t] @ local) (_ : unit) : step[int, string] =
      Return (String.append prefix c.*.v)
  end in
  fun (_ : unit) =>
    let s = yield_from { v = "x" } () in
    String.append s "!"
|};
  [%expect
    {|
    File "a.stag", lines 10-11, characters 4-41:
    10 |     let resume (c : ptr[t] @ local) (_ : unit) : step[int, string] =
    11 |       Return (String.append prefix c.*.v)
    Error: This is local, because it is annotated local (at a.stag:3:26-31), then prefix is passed to the function (at a.stag:4:2-15:23), then prefix is captured by a closure (at a.stag:11:28-34), then the closure is made (at a.stag:10:4-11:41), then resume is captured by a closure (at a.stag:14:12-37), then the coroutine's frame holds what it captures (at a.stag:13:2-15:23), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at a.stag:10:4-11:41)
    |}]
;;
