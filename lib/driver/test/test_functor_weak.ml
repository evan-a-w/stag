open! Import
open Source_helpers

let%expect_test "each instance has its own weak variables" =
  run
    {|
module type S = sig
  type t
  val x : t
end
module F (O : S) = struct
  let mut cell = None
  let mut last = None
  let set y = cell <- Some (O.x, y)
  let push y = last <- Some y
  let is_some _ = match cell with None -> false | Some _ -> true
  let get d = match cell with None -> d | Some (_, y) -> y
  let peek d = match last with None -> d | Some y -> y
end
module A = struct type t = int let x = 1 end
module B = struct type t = string let x = "b" end
module FA = F (A)
module FB = F (B)
module V : S = A
module FV = F (V)
let keep (v : V.t) = v
let a = FA.set 42; FA.push 3; (FA.is_some (), FA.get 0, FA.peek 0)
let b = FB.set "s"; FB.push "t"; (FB.get "", FB.peek "")
let v = FV.set (5, "five"); FV.get (0, "")
let c = match FV.cell with None -> None | Some (v, _) -> Some (keep v)
|};
  [%expect
    {|
    module type S = sig
      type t
      val x : t
    end
    module F (O : sig
      type t
      val x : t
    end) : sig
      val mut cell : option[O.t * '_a]
      val mut last : option['_a]
      val set : '_a -> unit
      val push : '_a -> unit
      val is_some : 'a -> bool
      val get : '_a -> '_a
      val peek : '_a -> '_a
    end
    module A : sig
      type t = int
      val x : int
    end
    module B : sig
      type t = string
      val x : string
    end
    module FA = F(A)
    module FB = F(B)
    module V : sig
      type t
      val x : t
    end
    module FV = F(V)
    val keep : V.t -> V.t
    val a : bool * int * int
    val b : string * string
    val v : int * string
    val c : option[V.t]
    -- evaluated at compile time
    -- evaluated
    (A.x 1)
    (B.x (String b))
    ("F(A).cell" (Some (Tuple 1 42)))
    ("F(A).last" (Some 3))
    ("F(A).set" <fun>)
    ("F(A).push" <fun>)
    ("F(A).is_some" <fun>)
    ("F(A).get" <fun>)
    ("F(A).peek" <fun>)
    ("F(B).cell" (Some (Tuple (String b) (String s))))
    ("F(B).last" (Some (String t)))
    ("F(B).set" <fun>)
    ("F(B).push" <fun>)
    ("F(B).is_some" <fun>)
    ("F(B).get" <fun>)
    ("F(B).peek" <fun>)
    ("F(V).cell" (Some (Tuple 1 (Tuple 5 (String five)))))
    ("F(V).last" (None))
    ("F(V).set" <fun>)
    ("F(V).push" <fun>)
    ("F(V).is_some" <fun>)
    ("F(V).get" <fun>)
    ("F(V).peek" <fun>)
    (keep <fun>)
    (a (Tuple true 42 3))
    (b (Tuple (String s) (String t)))
    (v (Tuple 5 (String five)))
    (c (Some 1))
    |}]
;;

let%expect_test "a functor's weak variables are not fixed by its instances' \
                 uses"
  =
  check
    {|
module type S = sig
  type t
end
module F (O : S) = struct
  let mut cell = None
  let set y = cell <- Some y
end
module A = struct type t = int end
module FA = F (A)
let u = FA.set 1
|};
  [%expect
    {|
    module type S = sig
      type t
    end
    module F (O : sig
      type t
    end) : sig
      val mut cell : option['_a]
      val set : '_a -> unit
    end
    module A : sig
      type t = int
    end
    module FA = F(A)
    val u : unit
    |}]
;;

let%expect_test "an instance's weak variables are fixed by its uses" =
  check
    {|
module type S = sig
  type t
end
module F (O : S) = struct
  let mut cell = None
  let set y = cell <- Some y
end
module A = struct type t = int end
module FA = F (A)
let u = FA.set 1
let w = FA.set "s"
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon string ())
       (Base_types_not_equal int string)))
     @ t.stag:12:15-18)
    |}]
;;

(* The errors of [source], each where it is, else its signature with modes. *)
let modes source =
  match Mode_helpers.located_errors source with
  | Error errors ->
    List.iter errors ~f:(fun (loc, message) ->
      printf "%s: %s\n" (Loc.to_string loc) message)
  | Ok () ->
    (match Mode_helpers.signature source with
     | Ok signature -> print_string signature
     | Error errors -> List.iter errors ~f:print_endline)
;;

let cell_functor =
  {|
module F (X : sig end) = struct
  let mut cell = None
  let store x = cell <- Some x
  let get u = cell
end
module I = F (struct end)
module J = F (struct end)
|}
;;

let%expect_test "a use of an instance's weak value constrains the instance's \
                 modes"
  =
  (* As without the functor, a local pointer can't be stored in the instance's
     cell, to be read once its region has ended. *)
  modes
    (cell_functor
     ^ {|
let fill (y : int) = let p = stack_ (Ptr.make y) in I.store p [@nontail]
let deep n = match n with | 0 -> 0 | _ -> let q = stack_ (Ptr.make (Int.mul n 1000)) in Int.add (deep (Int.sub n 1)) q.* [@nontail]
let main = fill 5; let _ = deep 10 in match I.get () with | Some p -> p.* | None -> 0
|}
    );
  [%expect
    {| t.stag:10:52-61: This is local, because it is allocated by [stack_] (at t.stag:10:29-48), then it is part of the value (at t.stag:10:29-48), then p is used (at t.stag:10:60-61), then it is passed to a function (at t.stag:10:52-61), but must be at most global, because F(I#1).cell is a toplevel (at t.stag:3:17-21), then its type turned out to be ptr[int], which has pointers, then F(I#1).cell holds it (at t.stag:3:17-21), then it is assigned to F(I#1).cell (at t.stag:4:16-30), then it is held (at t.stag:4:29-30), then x is used (at t.stag:4:29-30), then x is passed to the function (at t.stag:4:16-30) |}];
  (* A read_only pointer stored is written through once read back. *)
  modes
    (cell_functor
     ^ {|
let fill (p : ptr[int] @ read_only) = I.store p
let main = match I.get () with Some p -> p.* <- 1 | None -> ()
|}
    );
  [%expect
    {| t.stag:11:41-44: This is read_only, because it is annotated read_only (at t.stag:10:25-34), then p is passed to the function (at t.stag:10:38-47), then p is used (at t.stag:10:46-47), then it is passed to a function (at t.stag:10:38-47), then x is passed to the function (at t.stag:4:16-30), then x is used (at t.stag:4:29-30), then it is held (at t.stag:4:29-30), then it is assigned to F(I#1).cell (at t.stag:4:16-30), then its type turned out to be ptr[int], which has pointers, then F(I#1).cell is used (at t.stag:5:14-18), then the function returns it (at t.stag:5:14-18), then the function returns it (at t.stag:11:17-25), then p is used (at t.stag:11:41-42), then it is read from a pointer's cell, which may hold it (at t.stag:11:41-44), then it is dereferenced (at t.stag:11:41-44), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:11:41-44) |}];
  (* What is read from the cell has pointers, so is nonportable. *)
  modes
    (cell_functor
     ^ {|
let fill (f : int -> int) = I.store f
let use u = match I.get () with Some f -> let g @ portable = f in g 1 | None -> 0
|}
    );
  [%expect
    {| t.stag:11:50-58: This is nonportable, because F(I#1).cell is mutable (at t.stag:5:14-18), then the function returns it (at t.stag:5:14-18), then its type turned out to be int -> int, which has pointers, then the function returns it (at t.stag:11:18-26), then f is used (at t.stag:11:61-62), then it is bound by an annotated let (at t.stag:11:50-58), but must be at most portable, because it is annotated portable (at t.stag:11:50-58) |}]
;;

let%expect_test "instances' modes are their own" =
  (* [I] holds local ints, which cross; [J] global pointers. *)
  modes
    (cell_functor
     ^ {|
let fill_i (y : int) = let p = stack_ (Ptr.make y) in I.store p.*
let fill_j (y : int) = J.store (Ptr.make y)
let read (p : ptr[int] @ read_only) = I.store p.*; J.get ()
|}
    );
  [%expect
    {|
    module F (X : sig end) : sig
      val mut cell : option['_a]
      val store : '_a @ _ -> unit @ _
      val get : 'a @ _ -> option['_b] @ 'm0 with nonportable <= 'm0 unless pointer_free('_b)
    end
    module I : sig
      val mut cell : option[int]
      val store : int @ _ -> unit @ _
      val get : 'a @ _ -> option[int] @ _
    end
    module J : sig
      val mut cell : option[ptr[int]]
      val store : ptr[int] @ 'm0 -> unit @ _ with 'm0 <= global
      val get : 'a @ _ -> option[ptr[int]] @ 'm0 with nonportable gc <= 'm0
    end
    val fill_i : int @ _ -> unit @ _
    val fill_j : int @ _ -> unit @ _
    val read : ptr[int] @ 'm0 -> option[ptr[int]] @ 'm1 with read_only <= 'm0 and nonportable gc <= 'm1
    |}];
  modes
    (cell_functor
     ^ {|
let fill_i (y : int) = I.store (stack_ (Ptr.make y)) [@nontail]
let fill_j (y : int) = J.store y
|}
    );
  [%expect
    {| t.stag:10:23-52: This is local, because it is allocated by [stack_] (at t.stag:10:31-52), then it is part of the value (at t.stag:10:31-52), then it is passed to a function (at t.stag:10:23-52), but must be at most global, because F(I#1).cell is a toplevel (at t.stag:3:17-21), then its type turned out to be ptr['_a], which has pointers, then F(I#1).cell holds it (at t.stag:3:17-21), then it is assigned to F(I#1).cell (at t.stag:4:16-30), then it is held (at t.stag:4:29-30), then x is used (at t.stag:4:29-30), then x is passed to the function (at t.stag:4:16-30) |}]
;;

let%expect_test "an instance's code sees a sealed argument through its seal" =
  check
    {|
module type T = sig type t val v : t end
module A = struct type t = string let v = "hello" end
module V : T = A
module F (X : T) = struct
  let mut r = None
  let set x = r <- Some x
  let init = set X.v
end
module I = F (V)
module K = F (A)
let i : option[V.t] = I.r
let k : option[string] = K.r
|};
  [%expect
    {|
    module type T = sig
      type t
      val v : t
    end
    module A : sig
      type t = string
      val v : string
    end
    module V : sig
      type t
      val v : t
    end
    module F (X : sig
      type t
      val v : t
    end) : sig
      val mut r : option[X.t]
      val set : X.t -> unit
      val init : unit
    end
    module I = F(V)
    module K = F(A)
    val i : option[V.t]
    val k : option[string]
    |}]
;;
