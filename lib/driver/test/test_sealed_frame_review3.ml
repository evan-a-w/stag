open! Import

(* From an independent review of on-demand seal matching for sealed frames and
   of the [Coroutine] instance [yield_from] resumes through. *)

let run source = File_check.check ~run:true source

let%expect_test "a sealed frame freed by a toplevel before the sealing module" =
  (* The use is checked before [M] is declared: whether [M] is sealed is asked
     of its module scope, and its seal matched then. *)
  run
    {|
let user (k : int) : int =
  let mut a = M.hold k in
  let r = match resume (&a) () with Return n -> n | Yield k -> k in
  free a; r
module M : sig
  val hold : int -> (unit =[int]=> int)[_ : Free]
end = struct
  let hold (n : int) : (unit =[int]=> int)[_] = fun (_ : unit) => (yield 0; n)
end
let _ = print_endline (Int.to_string (user 3))
|};
  [%expect
    {|
    module A : sig
      val user : int -> int
      module M : sig
        val hold : int -> (unit =[int]=> int)[<frame 0 of A.M.hold : Free>]
      end
      val _ : unit
    end
    --- output ---
    0
    |}]
;;

let%expect_test "a sealed frame copied by a toplevel before the sealing module" =
  run
    {|
let user (k : int) : int =
  let mut a = M.hold k in
  let mut b = copy a in
  let r = match resume (&b) () with Return n -> n | Yield k -> k in
  free a; free b; r
module M : sig
  val hold : int -> (unit =[int]=> int)[_ : Copy]
end = struct
  let hold (n : int) : (unit =[int]=> int)[_] = fun (_ : unit) => (yield 0; n)
end
let _ = print_endline (Int.to_string (user 3))
|};
  [%expect
    {|
    module A : sig
      val user : int -> int
      module M : sig
        val hold : int -> (unit =[int]=> int)[<frame 0 of A.M.hold : Copy>]
      end
      val _ : unit
    end
    --- output ---
    0
    |}]
;;

let%expect_test "a sealed frame freed before its (nested) sealing module" =
  run
    {|
module Outer = struct
  let user (k : int) : int =
    let mut a = Inner.hold k in
    let r = match resume (&a) () with Return n -> n | Yield k -> k in
    free a; r
  module Inner : sig
    val hold : int -> (unit =[int]=> int)[_ : Free]
  end = struct
    let hold (n : int) : (unit =[int]=> int)[_] = fun (_ : unit) => (yield 0; n)
  end
end
let _ = print_endline (Int.to_string (Outer.user 3))
|};
  [%expect
    {|
    module A : sig
      module Outer : sig
        val user : int -> int
        module Inner : sig
          val hold : int -> (unit =[int]=> int)[<frame 0 of A.Outer.Inner.hold : Free>]
        end
      end
      val _ : unit
    end
    --- output ---
    0
    |}]
;;

let%expect_test "a sealed frame copied with a local instance in the recursive \
                 component defining it"
  =
  (* Before the seal can be matched, the use is a hole filled once the component
     is inferred, inline for the local instance. *)
  run
    {|
type u = U of int
module M : sig
  val hold : 'a -> int -> (unit =[int]=> int)[_ : Copy]
  val dup : int -> int
end = struct
  let hold (x : 'a) (n : int) : (unit =[int]=> int)[_] = fun (_ : unit) => (yield 0; let _ = x in n)
  let dup (k : int) : int = Int.add (User.user k) 1
end
module User = struct
  let user (k : int) : int =
    let implicit module C : Copy with type t = u = struct
      type t = u
      let free (_ : t @ local) = ()
      let copy (x : t) = (print_endline "copy"; x)
    end in
    let mut a = M.hold (U k) k in
    let mut b = copy a in
    let r = match resume (&b) () with Return n -> n | Yield k -> k in
    free a; free b; r
end
let _ = print_endline (Int.to_string (M.dup 3))
|};
  [%expect
    {|
    module A : sig
      type u = U of int
      module M : sig
        val hold : 'a -> int -> (unit =[int]=> int)[<frame 0 of A.M.hold : Copy>]
        val dup : int -> int
      end
      module User : sig
        val user : int -> int
      end
      val _ : unit
    end
    --- output ---
    copy
    1
    |}]
;;

let%expect_test "yield_from of a local instance closing over the coroutine's \
                 own [let mut]: a copy resumes through the original's state"
  =
  (* The instance closes over the coroutine's own [seen]: made anew from the
     frame's own state at each resume, so a copy's reads its own [seen]. *)
  run
    {|
type once = { v : string }
let mk (prefix : string) =
  fun (_ : unit) =>
    let mut seen = 0 in
    let implicit module C : Coroutine with type t = once with type arg = unit
        with type yield = int with type ret = string = struct
      type t = once
      type arg = unit
      type yield = int
      type ret = string
      let resume (c : ptr[t] @ local) (_ : unit) : step[int, string] =
        seen <- Int.add seen 1;
        match Int.lt seen 3 with
        | true -> Yield seen
        | false -> Return (String.append prefix c.*.v)
    end in
    let s = yield_from { v = "x" } () in
    String.append s (Int.to_string seen)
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
      val mk : string -> (unit =[int]=> string)[<coroutine at a.stag:4:2-19:40>]
      val drain : string -> ptr[(unit =[int]=> string)['a]] @ local -> unit
      val _ : unit
    end
    --- output ---
    1
    a 2
    a pre-x3
    b 2
    b pre-x3
    |}]
;;

let%expect_test "yield_from of a local instance closing over the coroutine's \
                 own [let mut]: the copy resumed after the original is freed"
  =
  run
    {|
type once = { v : string }
let mk (prefix : string) =
  fun (_ : unit) =>
    let mut seen = 0 in
    let implicit module C : Coroutine with type t = once with type arg = unit
        with type yield = int with type ret = string = struct
      type t = once
      type arg = unit
      type yield = int
      type ret = string
      let resume (c : ptr[t] @ local) (_ : unit) : step[int, string] =
        seen <- Int.add seen 1;
        match Int.lt seen 3 with
        | true -> Yield seen
        | false -> Return (String.append prefix c.*.v)
    end in
    let s = yield_from { v = "x" } () in
    String.append s (Int.to_string seen)
let drain (name : string) (c : ptr[(unit =[int]=> string)[_]] @ local) =
  match resume c () with
  | Yield n -> (print_endline (String.append name (Int.to_string n)); drain name c)
  | Return s -> print_endline (String.append name s)
let _ =
  let mut a = mk "pre-" in
  (match resume (&a) () with Yield n -> print_endline (Int.to_string n) | Return s -> print_endline s);
  let mut b = copy a in
  free a;
  drain "b " (&b);
  free b
|};
  [%expect
    {|
    module A : sig
      type once = { v : string }
      val mk : string -> (unit =[int]=> string)[<coroutine at a.stag:4:2-19:40>]
      val drain : string -> ptr[(unit =[int]=> string)['a]] @ local -> unit
      val _ : unit
    end
    --- output ---
    1
    b 2
    b pre-x3
    |}]
;;
