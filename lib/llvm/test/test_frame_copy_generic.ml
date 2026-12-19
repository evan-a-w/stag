open! Import
open Test_helpers

(* Copying frames holding values of generic types, and [yield_from] of generic
   hand-written coroutines. *)

let%expect_test "copying a suspended frame holding a generic instance's type" =
  (* The held value's instance is called at its type, [once[string]], not its
     generic scheme's (see also [compile.t]). *)
  diff_source
    ~js:true
    {|
type once['a] = { started : bool; v : 'a }
implicit module Once_copy ['a] : Copy with type t = once['a] = struct
  type t = once['a]
  let free (_ : t @ local) = ()
  let copy (x : t) = x
end
let body = fun (_ : unit) =>
  let c = { started = true; v = "x" } in
  yield 0;
  match c.started with
  | true -> 1
  | false -> 2
let show (s : step[int, int]) =
  match s with
  | Yield n -> print_endline (String.append "yield " (Int.to_string n))
  | Return s -> print_endline (String.append "return " (Int.to_string s))
let _ =
  let mut a = body in
  show (resume (&a) ());
  let mut b = copy a in
  show (resume (&a) ());
  show (resume (&b) ());
  free a;
  free b
|};
  [%expect {|
    yield 0
    return 1
    return 1
    |}]
;;

let%expect_test "yield_from a generic hand-written Coroutine of an implicit \
                 functor"
  =
  (* [Once] is made where it is used, at each resume. *)
  diff_source
    ~js:true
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
  [%expect {|
    instantiated
    x!
    |}]
;;

let%expect_test "freeing a copy, made generically, of a frame holding a sealed \
                 frame"
  =
  (* [C.free] of the frame frees the [H.read] frame it holds with the sealed
     frame's [free] instance, not its [copy]. *)
  diff_source
    ~js:true
    {|
module H : sig
  type t['a]
  implicit module T_copy ['a] : Copy with type t = t['a]
  val make : 'a -> t['a]
  val read : t['a] -> (unit =[int]=> 'a)[_ : Copy]
end = struct
  type t['a] = {cell : ptr['a]}
  implicit module T_copy ['a] : Copy with type t = t['a] = struct
    type nonrec t = t['a]
    let free (_ : t @ local) = ()
    let copy (x : t) = x
  end
  let make (x : 'a) : t['a] = {cell = Ptr.make x}
  let read (n : t['a]) = fun (_ : unit) =>
    yield 0;
    n.cell.*
end
let h = H.make 5
let run {C : Copy with type t = (unit =[int]=> int)['k]} (body : C.t) =
  let mut co = C.copy body in
  let _ = resume (&co) () in
  let snap = Box.make (C.copy co) in
  C.free snap.*;
  (match resume (&co) () with Return n -> print_int n | Yield _ -> ());
  C.free co;
  print_endline ""
let _ = run (fun (_ : unit) => (let x = yield_from (H.read h) () in Int.add x 1))
|};
  [%expect {| 6 |}]
;;

let%expect_test "copying and freeing frames holding a polymorphic local, which \
                 they don't store"
  =
  (* [pair] is held [Static]: each copy's and free's instances are of the stored
     values only, [n] and [s] here, before and after a yield. *)
  diff_source
    ~js:true
    {|
type counted = { id : int }
implicit module Counted : Copy with type t = counted = struct
  type t = counted
  let free (x : t @ local) = print_endline (String.append "free " (Int.to_string x.id))
  let copy (x : t) = print_endline (String.append "copy " (Int.to_string x.id)); { id = Int.add x.id 10 }
end
let show (s : step[int, int]) =
  match s with
  | Yield n -> print_endline (String.append "yield " (Int.to_string n))
  | Return n -> print_endline (String.append "return " (Int.to_string n))
let _ =
  let pair x = (x, x) in
  let n = { id = 1 } in
  let mut a = fun (_ : unit) =>
    match pair 5 with
    | (i, _) ->
      match pair "s" with
      | (t, _) ->
        let s = { id = 2 } in
        yield (Int.add i n.id);
        print_endline t;
        Int.add s.id n.id
  in
  let mut b = copy a in
  show (resume (&b) ());
  let mut c = copy b in
  show (resume (&c) ());
  show (resume (&b) ());
  free a;
  free b;
  free c
|};
  [%expect
    {|
    copy 1
    yield 16
    copy 11
    copy 2
    s
    return 33
    s
    return 13
    free 1
    free 11
    free 21
    |}]
;;
