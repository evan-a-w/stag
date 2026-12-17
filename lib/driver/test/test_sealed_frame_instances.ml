open! Import

(* The instances of frames a signature seals [[_ : Copy]]: their
   implementation's, never resolved where they are used. *)

let run source = File_check.check ~run:true source

let%expect_test "a sealed frame is copied with the implementation's instances, \
                 not the user's"
  =
  (* [A]'s frame holds a [u], which [A] copies deeply with an instance only it
     sees. A user's own instance for [u] must not be used instead: the copies
     would share the array. *)
  run
    {|
type u = U of array[int]
let copy_arr (a : array[int]) = copy a
module A : sig
  val make : int -> (unit =[int]=> int)[_ : Copy]
end = struct
  implicit module U_copy : Copy with type t = u = struct
    type t = u
    let free (_ : t @ local) = ()
    let copy (x : t) = match x with U a -> (print_endline "A's deep copy"; U (copy_arr a))
  end
  let make (n : int) = fun (_ : unit) =>
    let p = U [| n |] in
    yield 0;
    match p with U a -> (a.[0] <- Int.add a.[0] 1; a.[0])
end
implicit module User_copy : Copy with type t = u = struct
  type t = u
  let free (_ : t @ local) = ()
  let copy (x : t @ borrowed) = (print_endline "user's shallow copy"; Unsafe.assume_owned x)
end
let _ =
  let mut a = A.make 3 in
  let _ = a () in
  let mut b = copy a in
  (match b () with
   | Return n -> print_endline (Int.to_string n)
   | Yield _ -> ());
  match a () with
  | Return n -> print_endline (Int.to_string n)
  | Yield _ -> ()
|};
  [%expect
    {|
    module A : sig
      type u = U of array[int]
      val copy_arr : array[int] -> array[int]
      module A : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.A.make : Copy>]
      end
      implicit module User_copy : Copy with type t = u
      val _ : unit
    end
    --- output ---
    A's deep copy
    4
    4
    |}];
  (* Without a user instance for [u], the frame is still [Copy]. *)
  run
    {|
type u = U of array[int]
let copy_arr (a : array[int]) = copy a
module A : sig
  val make : int -> (unit =[int]=> int)[_ : Copy]
end = struct
  implicit module U_copy : Copy with type t = u = struct
    type t = u
    let free (_ : t @ local) = ()
    let copy (x : t) = match x with U a -> U (copy_arr a)
  end
  let make (n : int) = fun (_ : unit) =>
    let p = U [| n |] in
    yield 0;
    match p with U a -> a.[0]
end
let _ =
  let mut a = A.make 3 in
  let _ = a () in
  let mut b = copy a in
  free a;
  free b
|};
  [%expect
    {|
    module A : sig
      type u = U of array[int]
      val copy_arr : array[int] -> array[int]
      module A : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.A.make : Copy>]
      end
      val _ : unit
    end
    --- output ---
    |}]
;;

let%expect_test "copying a sealed frame within its own recursive component" =
  (* [A.make] and [B.k] are one component: copying [A.make]'s frame from [B.k]
     applies [A]'s frame instance, made once [A]'s seal is matched. *)
  run
    {|
module A : sig
  val make : int -> (unit =[int]=> int)[_ : Copy]
end = struct
  let make (n : int) = fun (_ : unit) => (yield (B.k n); n)
end
module B = struct
  let k (n : int) =
    match Int.lt n 0 with
    | true -> (let mut a = A.make 1 in let mut b = copy a in let _ = b () in free b; free a; 0)
    | false -> n
end
let _ =
  let mut a = A.make 3 in
  let mut b = copy a in
  (match b () with Yield n -> print_endline (Int.to_string n) | Return _ -> ());
  free a;
  free b
|};
  [%expect
    {|
    module A : sig
      module A : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.A.make : Copy>]
      end
      module B : sig
        val k : int -> int
      end
      val _ : unit
    end
    --- output ---
    3
    |}]
;;

let%expect_test "an inferred interface: a frame taken is printed as [_]" =
  (* [take]'s argument is [lit]'s frame, which a signature cannot name: [_] in
     argument position is any frame, so [take] is not as general as that. *)
  let source =
    {|
let lit = fun (_ : unit) => (yield 1; 2)
let take c = let _ = (match true with true -> lit | false -> c) in ()
|}
  in
  match Source_helpers.check_files [ "a.stag", source ] with
  | None -> ()
  | Some t ->
    let interface =
      Option.value_exn
        (Stag_driver.Interface_file.print
           (Source_helpers.checked t)
           ~path:[ "A" ])
    in
    print_string interface;
    File_check.check_files [ "a.stag", source; "a.stagi", interface ];
    [%expect
      {|
      default %apply.Stag.Sig.const_vals
      val lit : (unit @ _ =[int @ _]=> int @ _)[_ : Copy]
      val take : (unit @ _ =[int @ _]=> int @ _)[_] @ _ -> unit @ _
      File "a.stagi", line 3, characters 0-61:
      3 | val take : (unit @ _ =[int @ _]=> int @ _)[_] @ _ -> unit @ _
          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
      Error: The value take has type (unit =[int]=> int)[<coroutine at a.stag:2:10-40>] -> unit, which is not as general as the type (unit =[int]=> int)['a] -> unit of the signature
      File "a.stag", line 3, characters 0-69:
      3 | let take c = let _ = (match true with true -> lit | false -> c) in ()
          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
      Note: The module defines it here
      |}]
;;

let%expect_test "yield_from of a locally made instance makes it at each resume" =
  (* [Once] is type-parameterised, so made where it is used: the resume is
     evaluated at each resume, to keep frames of static instances copyable. *)
  run
    {|
type once['a] = { started : bool; v : 'a }

implicit module Once ['a] {D : Copy with type t = 'a} : Coroutine with type t = once['a] with type arg = unit
    with type yield = int with type ret = 'a = struct
  let _ = print_endline "instantiated"
  type t = once['a]
  type arg = unit
  type yield = int
  type ret = 'a
  let resume (c : ptr[t] @ local) (_ : unit) : step[int, 'a] =
    match c.*.started with
    | false -> c.*.started <- true; Yield 1
    | true -> Return c.*.v
end

let body = fun (_ : unit) =>
  let s = yield_from { started = false; v = "x" } () in
  String.append s "!"

let _ =
  let mut a = body in
  let _ = resume (&a) () in
  (match resume (&a) () with
   | Return s -> print_endline s
   | Yield _ -> ());
  free a
|};
  [%expect
    {|
    module A : sig
      type once['a] = { started : bool; v : 'a }
      implicit module Once ['a] {D : Copy with type t = 'a} : Coroutine with type t = once['a] with type arg = unit with type yield = int with type ret = 'a
      val body : (unit =[int]=> string)[<coroutine at a.stag:17:11-19:21>]
      val _ : unit
    end
    --- output ---
    instantiated
    x!
    |}]
;;

let%expect_test "an early seal match is not the seal's check" =
  (* [B.k]'s [copy] of [A.make]'s frame, in one component with [A.f], must not
     match [A]'s seal before [A.f] is inferred: [A.f : 'a -> 'a] is refused for
     [int -> int]. *)
  run
    {|
module A : sig
  val make : int -> (unit =[int]=> int)[_ : Copy]
  val f : 'a -> 'a
end = struct
  let make (n : int) = fun (_ : unit) => (yield n; n)
  let f x = Int.add (B.k 0) x
end
module B = struct
  let k (n : int) =
    match Int.lt n 0 with
    | true -> (let mut a = A.make 1 in let mut b = copy a in let _ = b () in free b; free a; A.f 0)
    | false -> n
end
let _ = print_endline (A.f "boom")
|};
  [%expect
    {|
    File "a.stag", line 4, characters 2-18:
    4 |   val f : 'a -> 'a
          ^^^^^^^^^^^^^^^^
    Error: The value f has type int -> int, which is not as general as the type 'a -> 'a of the signature
    File "a.stag", line 7, characters 2-29:
    7 |   let f x = Int.add (B.k 0) x
          ^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    |}]
;;

let%expect_test "a sealed frame is freed by the implementation's instance" =
  (* Were [User_copy] used, both frames would hold the same box, freed twice
     (printing "free box"). *)
  run
    {|
type u = U of box[int]
let free_box (b : box[int] @ local) = free b
module A : sig
  val make : int -> (unit =[int]=> int)[_ : Copy]
end = struct
  implicit module U_copy : Copy with type t = u = struct
    type t = u
    let free (x : t @ local) = match x with U b -> free_box b
    let copy (x : t) = match x with U b -> U (Box.make b.*)
  end
  let make (n : int) = fun (_ : unit) =>
    let p = U (Box.make n) in
    yield 0;
    match p with U b -> b.*
end
implicit module User_copy : Copy with type t = u = struct
  type t = u
  let free (x : t @ local) = match x with U b -> (print_endline "free box"; free_box b)
  let copy (x : t @ borrowed) = Unsafe.assume_owned x
end
let _ =
  let mut a = A.make 3 in
  let _ = a () in
  let mut b = copy a in
  free a;
  free b
|};
  [%expect
    {|
    module A : sig
      type u = U of box[int]
      val free_box : box[int] @ local -> unit
      module A : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.A.make : Copy>]
      end
      implicit module User_copy : Copy with type t = u
      val _ : unit
    end
    --- output ---
    |}]
;;

let%expect_test "a functor's parameter's sealed frame is its argument's" =
  (* In [F (M)], [X.make]'s frame is [M.make]'s: resumed, and copied with [M]'s
     instance. *)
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
    free a
end
type u = U of int
module M : S = struct
  implicit module U_copy : Copy with type t = u = struct
    type t = u
    let free (_ : t @ local) = ()
    let copy (x : t @ borrowed) = (print_endline "M's copy"; Unsafe.assume_owned x)
  end
  let make (n : int) = fun (_ : unit) =>
    let p = U n in
    yield 0;
    match p with U k -> Int.add k 1
end
module R = F (M)
let _ = R.dup 4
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
        val make : int -> (unit =[int]=> int)[<frame 0 of A.M.make : Copy>]
      end
      module R = F(M)
      val _ : unit
    end
    --- output ---
    M's copy
    5
    |}]
;;

let%expect_test "calling a callable in a functor's body" =
  run
    {|
module type S = sig
  val n : int
end
module F (X : S) = struct
  let go (_ : unit) =
    let mut a = fun (_ : unit) => (yield X.n; 1) in
    match a () with Yield n -> print_endline (Int.to_string n) | Return _ -> ()
end
module M : S = struct
  let n = 4
end
module R = F (M)
let _ = R.go ()
|};
  [%expect
    {|
    module A : sig
      module type S = sig
        val n : int
      end
      module F (X : sig
        val n : int
      end) : sig
        val go : unit -> unit
      end
      module M : sig
        val n : int
      end
      module R = F(M)
      val _ : unit
    end
    --- output ---
    4
    |}]
;;
