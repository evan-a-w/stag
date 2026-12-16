open! Import

(* Reproducers from a review of sealed [[_ : Copy]] frame instances, and of
   holding a [yield_from] child's [Coroutine] instance. *)

let run source = File_check.check ~run:true source

let%expect_test "sealing a module path: [module M : S = N]" =
  (* The seal records [N.make]'s frame witness (the signature's [self] is the
     alias's target), but users see [M.make]'s frame: its instance is never
     built ("unknown toplevel"). *)
  run
    {|
module type S = sig
  val make : int -> (unit =[int]=> int)[_ : Copy]
end
module N = struct
  let make (n : int) = fun (_ : unit) => (yield 0; Int.add n 1)
end
module M : S = N
let _ =
  let mut a = M.make 4 in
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
      module N : sig
        val make : int -> (unit =[int]=> int)[<coroutine at a.stag:6:23-63>]
      end
      module M : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.M.make : Copy>]
      end
      val _ : unit
    end
    --- output ---
    5
    |}]
;;

let%expect_test "a signature's submodule sealing an alias" =
  run
    {|
module type S = sig
  val make : int -> (unit =[int]=> int)[_ : Copy]
end
module M0 = struct
  let make (n : int) = fun (_ : unit) => (yield 0; n)
end
module A : sig
  module C : S
end = struct
  module C = M0
end
let _ =
  let mut a = A.C.make 4 in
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
      module M0 : sig
        val make : int -> (unit =[int]=> int)[<coroutine at a.stag:6:23-53>]
      end
      module A : sig
        module C : sig
          val make : int -> (unit =[int]=> int)[<frame 0 of A.A.C.make : Copy>]
        end
      end
      val _ : unit
    end
    --- output ---
    4
    |}]
;;

let%expect_test "a functor's result sealed by its signature" =
  (* The witness is recorded for [F.make], but users of [F (M)] see
     [F(M).make]'s frame. *)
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
    let copy (x : t) = (print_endline "M's copy"; x)
  end
  let make (n : int) = fun (_ : unit) =>
    let p = U n in
    yield 0;
    match p with U k -> k
end
module R = F (M)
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
      type u = U of int
      module M : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.M.make : Copy>]
      end
      module R = F(M)
      val _ : unit
    end
    --- output ---
    M's copy
    5
    M free
    |}]
;;

let%expect_test "a functor sealed by its enclosing module's signature" =
  run
    {|
module type S = sig
  val make : int -> (unit =[int]=> int)[_ : Copy]
end
module L : sig
  module Make (X : S) : S
end = struct
  module Make (X : S) = struct
    let make (n : int) = X.make (Int.add n 1)
  end
end
module M : S = struct
  let make (n : int) = fun (_ : unit) => (yield 0; n)
end
module R = L.Make (M)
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
      module L : sig
        module Make (X : sig
          val make : int -> (unit =[int]=> int)[<frame 0 of A.L.Make.X.make : Copy>]
        end) : sig
          val make : int -> (unit =[int]=> int)[<frame 0 of A.L.Make.make : Copy>]
        end
      end
      module M : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.M.make : Copy>]
      end
      module R = L.Make(M)
      val _ : unit
    end
    --- output ---
    5
    |}]
;;

let%expect_test "an unsealed functor argument's frame: the argument's \
                 instance, not the application's scope's"
  =
  (* [witness_parameter_frames] records the application's scope as the owner of
     [F(M).X.make]'s frame, so [User_copy] (seen there, not in [M]) copies it. *)
  run
    {|
module type S = sig
  val make : int -> (unit =[int]=> int)[_ : Copy]
end
module F (X : S) = struct
  let dup (n : int) =
    let mut a = X.make n in
    let _ = a () in
    let mut b = copy a in
    (match b () with Return n -> print_endline (Int.to_string n) | Yield _ -> ());
    free a;
    free b
end
type u = U of int
module M = struct
  implicit module U_copy : Copy with type t = u = struct
    type t = u
    let free (_ : t @ local) = print_endline "M free"
    let copy (x : t) = (print_endline "M's copy"; x)
  end
  let make (n : int) = fun (_ : unit) =>
    let p = U n in
    yield 0;
    match p with U k -> Int.add k 1
end
module User = struct
  implicit module User_copy : Copy with type t = u = struct
    type t = u
    let free (_ : t @ local) = print_endline "user free"
    let copy (x : t) = (print_endline "user copy"; x)
  end
  module R = F (M)
end
let _ = User.R.dup 4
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
        val dup : int -> unit
      end
      type u = U of int
      module M : sig
        implicit module U_copy : Copy with type t = u
        val make : int -> (unit =[int]=> int)[<coroutine at a.stag:21:23-24:35>]
      end
      module User : sig
        implicit module User_copy : Copy with type t = u
        module R = F(M)
      end
      val _ : unit
    end
    --- output ---
    M's copy
    5
    M free
    |}]
;;

let%expect_test "a [struct] functor argument's frame: freed twice by the \
                 application scope's instance"
  =
  (* The argument deep-copies the box it holds; [User_copy] shares it, so both
     frames free the same box. *)
  run
    {|
module type S = sig
  val make : int -> (unit =[int]=> int)[_ : Copy]
end
module F (X : S) = struct
  let dup (n : int) =
    let mut a = X.make n in
    let _ = a () in
    let mut b = copy a in
    free a;
    free b
end
type u = U of box[int]
let free_box (b : box[int] @ local) = free b
module User = struct
  implicit module User_copy : Copy with type t = u = struct
    type t = u
    let free (x : t @ local) = match x with U b -> (print_endline "user free"; free_box b)
    let copy (x : t) = x
  end
  module R = F (struct
    implicit module U_copy : Copy with type t = u = struct
      type t = u
      let free (x : t @ local) = match x with U b -> (print_endline "arg free"; free_box b)
      let copy (x : t) = match x with U b -> (print_endline "arg copy"; U (Box.make b.*))
    end
    let make (n : int) = fun (_ : unit) =>
      let p = U (Box.make n) in
      yield 0;
      match p with U b -> b.*
  end)
end
let _ = User.R.dup 4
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
        val dup : int -> unit
      end
      type u = U of box[int]
      val free_box : box[int] @ local -> unit
      module User : sig
        implicit module User_copy : Copy with type t = u
        module R : sig
          val dup : int -> unit
        end
      end
      val _ : unit
    end
    --- output ---
    arg copy
    arg free
    arg free
    |}]
;;

let%expect_test "yield_from of a locally made instance: its state is made anew \
                 at each resume"
  =
  (* Known gap ([docs/plans.md]): beyond repeating effects, a module-level
     [let mut] of the instance is reset at each resume. *)
  run
    {|
type once['a] = { v : 'a }

implicit module Count ['a] {D : Copy with type t = 'a} : Coroutine with type t = once['a] with type arg = unit
    with type yield = int with type ret = 'a = struct
  let calls = Ptr.make 0
  type t = once['a]
  type arg = unit
  type yield = int
  type ret = 'a
  let resume (c : ptr[t] @ local) (_ : unit) : step[int, 'a] =
    calls.* <- Int.add calls.* 1;
    match Int.lt calls.* 3 with
    | true -> Yield calls.*
    | false -> Return c.*.v
end

let body = fun (_ : unit) =>
  let s = yield_from { v = "x" } () in
  String.append s "!"

let _ =
  let mut a = body in
  let loop (fuel : int) =
    match Int.lt fuel 1 with
    | true -> print_endline "out of fuel"
    | false ->
      match resume (&a) () with
      | Yield n -> (print_endline (Int.to_string n); loop (Int.sub fuel 1))
      | Return s -> print_endline s
  in
  loop 5;
  free a
|};
  [%expect
    {|
    module A : sig
      type once['a] = { v : 'a }
      implicit module Count ['a] {D : Copy with type t = 'a} : Coroutine with type t = once['a] with type arg = unit with type yield = int with type ret = 'a
      val body : (unit =[int]=> string)[<coroutine at a.stag:18:11-20:21>]
      val _ : unit
    end
    --- output ---
    1
    2
    x!
    |}]
;;

let%expect_test "copying a sealed frame over an implicit parameter's type" =
  (* Known gap: the frame's instance is made for statically known instances of
     what it is over only. *)
  run
    {|
module H : sig
  val hold : 'a -> (unit =[int]=> int)[_ : Copy]
end = struct
  let hold x = fun (_ : unit) => (yield 0; let _ = x in 1)
end
type v = V of int
implicit module V_copy : Copy with type t = v = struct
  type t = v
  let free (_ : t @ local) = print_endline "free v"
  let copy (x : t) = (print_endline "copy v"; x)
end
let dup {C : Copy} (x : C.t) =
  let mut a = H.hold x in
  let mut b = copy a in
  free a;
  free b
let _ = dup (V 1)
|};
  [%expect
    {|
    module A : sig
      module H : sig
        val hold : 'a -> (unit =[int]=> int)[<frame 0 of A.H.hold : Copy>]
      end
      type v = V of int
      implicit module V_copy : Copy with type t = v
      val dup : {C : Copy} -> C.t -> unit
      val _ : unit
    end
    --- output ---
    copy v
    free v
    free v
    |}]
;;

let%expect_test "a copy of a frame suspended in [yield_from] of a hand-written \
                 instance shares the instance it holds"
  =
  run
    {|
type once['a] = { v : 'a }

implicit module Count ['a] {D : Copy with type t = 'a} : Coroutine with type t = once['a] with type arg = unit
    with type yield = int with type ret = 'a = struct
  let calls = Ptr.make 0
  type t = once['a]
  type arg = unit
  type yield = int
  type ret = 'a
  let resume (c : ptr[t] @ local) (_ : unit) : step[int, 'a] =
    calls.* <- Int.add calls.* 1;
    match Int.lt calls.* 4 with
    | true -> Yield calls.*
    | false -> Return c.*.v
end

let body = fun (_ : unit) =>
  let s = yield_from { v = "x" } () in
  String.append s "!"

let drain (name : string) (c : ptr[(unit =[int]=> string)[_]] @ local) =
  match resume c () with
  | Yield n -> (print_endline (String.append name (Int.to_string n)); drain name c)
  | Return s -> print_endline (String.append name s)

let _ =
  let mut a = body in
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
      type once['a] = { v : 'a }
      implicit module Count ['a] {D : Copy with type t = 'a} : Coroutine with type t = once['a] with type arg = unit with type yield = int with type ret = 'a
      val body : (unit =[int]=> string)[<coroutine at a.stag:18:11-20:21>]
      val drain : string -> ptr[(unit =[int]=> string)['a]] @ local -> unit
      val _ : unit
    end
    --- output ---
    1
    a 2
    a 3
    a x!
    b x!
    |}]
;;

let%expect_test "a sealed frame copied with a local instance before its seal \
                 is matched"
  =
  run
    {|
module H : sig
  val hold : 'a -> (unit =[int]=> int)[_ : Copy]
end = struct
  let hold x = fun (_ : unit) => (yield 0; let _ = x in 1)
end
type v = V of int
let dup (n : string) (x : v) =
  let implicit module C : Copy with type t = v = struct
    type t = v
    let free (_ : t @ local) = print_endline (String.append "free " n)
    let copy (x : t) = (print_endline (String.append "copy " n); x)
  end in
  let mut a = H.hold x in
  let mut b = copy a in
  free a;
  free b
let _ = dup "v" (V 1)
|};
  [%expect
    {|
    File "a.stag", line 15, characters 14-18:
    15 |   let mut b = copy a in
                       ^^^^
    Error: Unsupported: copying or freeing, with a local instance, a sealed frame whose signature is not matched yet
    File "a.stag", line 16, characters 2-6:
    16 |   free a;
           ^^^^
    Error: Unsupported: copying or freeing, with a local instance, a sealed frame whose signature is not matched yet
    File "a.stag", line 17, characters 2-6:
    17 |   free b
           ^^^^
    Error: Unsupported: copying or freeing, with a local instance, a sealed frame whose signature is not matched yet
    |}]
;;

let%expect_test "a package cannot seal a frame" =
  run
    {|
module type S = sig
  val make : int -> (unit =[int]=> int)[_ : Copy]
end
let p : (module S) = (module struct
  let make (n : int) = fun (_ : unit) => (yield n; n)
end : S)
let q =
  let module P = (val p : S) in
  let mut a = P.make 1 in
  let b = copy a in
  free a; b
|};
  [%expect
    {|
    Error: Unbound value P.make
    File "a.stag", line 5, characters 8-18:
    5 | let p : (module S) = (module struct
                ^^^^^^^^^^
    Error: The value `make` of a first-class module package seals a coroutine's frame with an ability (`[_ : Copy]` or `[_ : Free]`): a package cannot, as the instances are of each module packed
    File "a.stag", line 7, characters 6-7:
    7 | end : S)
              ^
    Error: The value `make` of a first-class module package seals a coroutine's frame with an ability (`[_ : Copy]` or `[_ : Free]`): a package cannot, as the instances are of each module packed
    File "a.stag", line 9, characters 26-27:
    9 |   let module P = (val p : S) in
                                  ^
    Error: The value `make` of a first-class module package seals a coroutine's frame with an ability (`[_ : Copy]` or `[_ : Free]`): a package cannot, as the instances are of each module packed
    |}]
;;
