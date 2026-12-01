open! Import

(* The errors of [source], else its signature with modes. *)
let check source =
  match Mode_helpers.located_errors source with
  | Error errors ->
    List.iter errors ~f:(fun (loc, message) ->
      printf "%s: %s\n" (Loc.to_string loc) message)
  | Ok () ->
    (match Mode_helpers.signature source with
     | Ok signature -> print_string signature
     | Error errors -> List.iter errors ~f:print_endline)
;;

let%expect_test "[mut] parameters and arguments" =
  check
    {|
let incr (mut n : int) = n <- Int.add n 1
let twice (mut n) = incr (mut n); incr (mut n)
let swap (mut a : int) (mut b : int) =
  let t = a in
  a <- b;
  b <- t
let main (u : unit) =
  let mut c = 0 in
  incr (mut c);
  twice (mut c);
  c
|};
  [%expect
    {|
    val incr : mut int @ 'm0 -> unit @ _ with portable <= 'm0
    val twice : mut int @ 'm0 -> unit @ _ with portable <= 'm0
    val swap : mut int @ 'm0 -> (mut int @ 'm2 -> unit @ _) @ 'm1 with portable <= 'm0 and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and portable <= 'm2 and gc <= 'm1
    val main : unit @ _ -> int @ _
    |}]
;;

let%expect_test "places" =
  check
    {|
type r = { a : int; b : int }
let incr (mut n : int) = n <- Int.add n 1
let mut g = 0
let main (p : ptr[r]) (arr : array[int]) (o : offset[r, int]) =
  let mut x = { a = 1; b = 2 } in
  incr (mut g);
  incr (mut x.a);
  incr (mut p.*.b);
  incr (mut arr.[0]);
  incr (mut p.*.@o);
  x
|};
  [%expect
    {|
    type r = { a : int; b : int }
    val incr : mut int @ 'm0 -> unit @ _ with portable <= 'm0
    val g : int
    val main : ptr[r] @ 'm0 -> (array[int] @ 'm2 -> (offset[r, int] @ _ -> r @ _) @ 'm3) @ 'm1 with 'm0 <= 'm3 and release(locality('m0)) <= locality('m3) and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm0 <= writable and 'm2 <= 'm3 and release(locality('m2)) <= locality('m3) and 'm2 <= writable and gc <= 'm3 and gc <= 'm1
    |}]
;;

let%expect_test "arrow types" =
  check
    {|
let apply (f : mut int -> unit) =
  let mut c = 0 in
  f (mut c);
  c
let set (mut n : int) (v : int) = n <- v
let k = set
|};
  [%expect
    {|
    val apply : (mut int -> unit) @ _ -> int @ _
    val set : mut int @ 'm0 -> (int @ _ -> unit @ _) @ 'm1 with portable <= 'm0 and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and gc <= 'm1
    val k : mut int @ 'm0 -> (int @ _ -> unit @ _) @ 'm1 with portable <= 'm0 and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and gc <= 'm1
    |}]
;;

let%expect_test "not places" =
  check
    {|
let incr (mut n : int) = n <- Int.add n 1
let main (y : int) (b : box[int]) =
  incr (mut y);
  incr (mut 1);
  incr (mut b.*);
  incr y
|};
  [%expect
    {|
    t.stag:4:12-13: y is not mutable: only a [let mut] variable or a [mut] parameter can be passed [mut]
    t.stag:5:12-13: a [mut] argument must be a place: a [let mut] variable, a [mut] parameter, a pointee ([p.*]), an array element ([a.[i]]), or a field of one
    t.stag:6:12-15: A box is immutable: only a pointer ([ptr]) can be stored to
    t.stag:7:2-6: This expression has type mut[int] but an expression was expected of type '_a
    Only a [mut] parameter takes a place, and it is passed as [(mut place)].
    |}]
;;

let%expect_test "misplaced [mut] argument" =
  check {|
let main (u : unit) =
  let mut c = 0 in
  let d = (mut c) in
  d
|};
  [%expect
    {| t.stag:4:10-17: a [mut] argument can only be a function's argument |}]
;;

let%expect_test "a type variable can't be [mut]" =
  check
    {|
let apply (f : 'a -> 'b) (x : 'a) = f x
let incr (mut n : int) = n <- Int.add n 1
let main (u : unit) =
  let mut c = 0 in
  apply incr (mut c)
|};
  [%expect
    {|
    t.stag:6:2-12: This expression has type '_b but an expression was expected of type mut['_a]
    Only a [mut] parameter takes a place, and it is passed as [(mut place)].
    t.stag:6:8-12: This expression has type mut[int] but an expression was expected of type '_a
    Only a [mut] parameter takes a place, and it is passed as [(mut place)].
    |}]
;;

let%expect_test "partial application" =
  check
    {|
let set (mut n : int) (v : int) = n <- v
let main (u : unit) =
  let mut c = 0 in
  let f = set (mut c) in
  f 1
|};
  [%expect
    {| t.stag:5:10-21: a call with a [mut] argument must be complete: its result can't be a function |}]
;;

let%expect_test "recursion: the result's type is known after the call" =
  check
    {|
let incr (mut n : int) = n <- Int.add n 1
let count_to (mut n : int) (k : int) =
  match Int.lt n k with
  | true -> incr (mut n); count_to (mut n) k
  | false -> ()
let down (mut n : int) =
  match Int.lt 0 n with
  | true -> n <- Int.sub n 1; up (mut n)
  | false -> 0
let up (mut n : int) = down (mut n)
let main (u : unit) =
  let local (mut n : int) =
    match Int.lt n 10 with
    | true -> incr (mut n); local (mut n)
    | false -> n
  in
  let mut c = 0 in
  local (mut c)
|};
  [%expect
    {|
    val incr : mut int @ 'm0 -> unit @ _ with portable <= 'm0
    val count_to : mut int @ 'm0 -> (int @ 'm2 -> unit @ _) @ 'm1 with nonportable <= 'm0 and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and portable <= 'm2 and gc <= 'm1
    val down : mut int @ 'm0 -> int @ _ with nonportable <= 'm0
    val up : mut int @ 'm0 -> int @ _ with nonportable <= 'm0
    val main : unit @ _ -> int @ _
    |}]
;;

let%expect_test "recursion: the result turns out a function, or stays unknown" =
  check
    {|
let returns_fun (mut n : int) =
  let g = returns_fun (mut n) in
  fun (k : int) -> k
let unknown (mut n : int) = unknown (mut n)
let main (u : unit) =
  let local (mut n : int) =
    let g = local (mut n) in
    fun (k : int) -> g k
  in
  ()
|};
  [%expect
    {|
    t.stag:3:10-29: a call with a [mut] argument must be complete: its result can't be a function
    t.stag:5:28-43: a call with a [mut] argument must be complete: its result can't be of an unknown type, which could be a function
    t.stag:8:12-25: a call with a [mut] argument must be complete: its result can't be a function
    |}]
;;

let%expect_test "capture" =
  check
    {|
let f (mut n : int) =
  let g (u : unit) = n in
  g ()
let h (mut n : int) = &n
|};
  [%expect
    {|
    t.stag:3:21-22: the [mut] parameter n can't be used in a closure or quote
    t.stag:5:22-24: This has no address to take: a [mut] parameter's address can't be taken
    |}]
;;

let%expect_test "read_only pointers" =
  check
    {|
let incr (mut n : int) = n <- Int.add n 1
let f (p : ptr[int] @ read_only) = incr (mut p.*)
let g (a : array[int] @ read_only) = incr (mut a.[0])
|};
  [%expect
    {|
    t.stag:3:45-48: This is read_only, because it is annotated read_only (at t.stag:3:22-31), then p is passed to the function (at t.stag:3:35-49), then p is used (at t.stag:3:45-46), but must be at most writable, because it is passed [mut], so the pointer it is reached through is writable (at t.stag:3:45-48)
    t.stag:4:47-52: This is read_only, because it is annotated read_only (at t.stag:4:24-33), then a is passed to the function (at t.stag:4:37-53), then a is used (at t.stag:4:47-48), but must be at most writable, because it is passed [mut], so the pointer it is reached through is writable (at t.stag:4:47-52)
    |}]
;;

let%expect_test "exclusivity" =
  check
    {|
type r = { a : int; b : int }
let swap (mut a : int) (mut b : int) =
  let t = a in
  a <- b;
  b <- t
let set (mut n : int) (v : int) = n <- v
let setr (mut n : r) (v : int) = n <- { a = v; b = v }
let ok (p : ptr[r]) (arr : array[int]) =
  let mut x = { a = 1; b = 2 } in
  swap (mut x.a) (mut x.b);
  swap (mut p.*.a) (mut p.*.b);
  set (mut x.a) x.b
let bad (p : ptr[r]) (arr : array[int]) (i : int) =
  let mut x = { a = 1; b = 2 } in
  let mut c = 0 in
  swap (mut c) (mut c);
  swap (mut x.a) (mut x.a);
  swap (mut arr.[0]) (mut arr.[1]);
  set (mut c) c;
  setr (mut x) x.a;
  set (mut x.a) (Int.add x.a 1);
  set (mut p.*.a) p.*.a;
  swap (mut c) (mut arr.[c])
|};
  [%expect
    {|
    t.stag:17:2-22: c is passed [mut] twice, at overlapping places
    t.stag:18:2-26: x is passed [mut] twice, at overlapping places
    t.stag:19:2-34: arr is passed [mut] twice, at overlapping places
    t.stag:20:2-15: c is passed [mut], and another argument accesses an overlapping place
    t.stag:21:2-18: x is passed [mut], and another argument accesses an overlapping place
    t.stag:22:2-31: x is passed [mut], and another argument accesses an overlapping place
    t.stag:23:2-23: p is passed [mut], and another argument accesses an overlapping place
    t.stag:24:2-28: c is passed [mut], and another argument accesses an overlapping place
    |}]
;;

let%expect_test "modes: the callee stores only what outlives the call" =
  check
    {|
let leak (mut n : box[int]) = n <- stack_ (Box.make 1)
let ok (mut n : box[int]) (b : box[int] @ local) = n <- b
let fine (mut n : box[int]) = n <- Box.make 1
|};
  [%expect
    {| t.stag:2:30-54: This is local, because it is allocated by [stack_] (at t.stag:2:35-54), then it is part of the value (at t.stag:2:35-54), then it is assigned to n (at t.stag:2:30-54), but must be at most regional, because n is a [mut] parameter, which outlives the call (at t.stag:2:30-54) |}]
;;

let%expect_test "modes: the place must hold what the callee may store" =
  check
    {|
let set_local (mut n : box[int]) (b : box[int] @ local) = n <- b
let set (mut n : box[int]) (b : box[int]) = n <- b
let keep (mut n : box[int]) = ()
let local_ok (u : unit) =
  let mut x = stack_ (Box.make 1) in
  set_local (mut x) (stack_ (Box.make 2));
  x.*
let global_cell (p : ptr[box[int]]) (b : box[int] @ local) = set_local (mut p.*) b
let global_array (a : array[box[int]]) = keep (mut a.[0])
let in_closure (u : unit) =
  let mut x = stack_ (Box.make 1) in
  let f (b : box[int] @ local) = set_local (mut x) b in
  f (stack_ (Box.make 2));
  x.*
let passed_on (mut n : box[int]) (b : box[int] @ local) = set_local (mut n) b
let passed_on_ok (mut n : box[int]) (b : box[int]) = set (mut n) b
let global_cell_ok (p : ptr[box[int]]) (b : box[int]) = set (mut p.*) b
let global_array_ok (a : array[box[int]]) = set (mut a.[0]) (Box.make 1)
|};
  [%expect
    {|
    t.stag:9:76-79: This is local, because it is annotated local (at t.stag:2:49-54), then b is passed to the function (at t.stag:2:58-64), then b is used (at t.stag:2:63-64), then it is assigned to n (at t.stag:2:58-64), then n is a [mut] parameter, of the caller's place (at t.stag:2:58-64), then a [mut] parameter's mode is both read and stored to, but must be at most global, because it is passed [mut] and stored to through a pointer (at t.stag:9:76-79)
    t.stag:13:48-49: This is local, because it is annotated local (at t.stag:2:49-54), then b is passed to the function (at t.stag:2:58-64), then b is used (at t.stag:2:63-64), then it is assigned to n (at t.stag:2:58-64), then n is a [mut] parameter, of the caller's place (at t.stag:2:58-64), then a [mut] parameter's mode is both read and stored to, but must be at most global, because it is assigned to x from a closure, which may be called from a shorter region (at t.stag:13:48-49)
    t.stag:16:73-74: This is local, because it is annotated local (at t.stag:2:49-54), then b is passed to the function (at t.stag:2:58-64), then b is used (at t.stag:2:63-64), then it is assigned to n (at t.stag:2:58-64), then n is a [mut] parameter, of the caller's place (at t.stag:2:58-64), then a [mut] parameter's mode is both read and stored to, then it is assigned to n (at t.stag:16:73-74), but must be at most regional, because n is a [mut] parameter, which outlives the call (at t.stag:16:58-77)
    |}]
;;

let%expect_test "stage: a [let mut] holding a portable value" =
  check
    {|
let set (mut n : int -> int) (f : int -> int) = n <- f
let main (k : int) =
  let mut g = fun (x : int) -> x in
  set (mut g) (fun (x : int) -> Int.add x k);
  g 1
|};
  [%expect
    {|
    val set : mut (int -> int) @ 'm0 -> ((int -> int) @ 'm2 -> unit @ _) @ 'm1 with portable <= 'm0 and release(locality('m0)) <= locality('m0) and 'm0 <= 'm1 and 'm2 <= 'm0 and gc <= 'm1
    val main : int @ _ -> int @ _
    |}]
;;

let%expect_test "[mut] and plain arguments don't mix" =
  check
    {|
let incr (mut n : int) = n <- Int.add n 1
let plain (n : int) = n
let main (u : unit) =
  let mut y = 0 in
  incr y;
  plain (mut y)
|};
  [%expect
    {|
    t.stag:6:2-6: This expression has type mut[int] but an expression was expected of type '_a
    Only a [mut] parameter takes a place, and it is passed as [(mut place)].
    t.stag:7:2-7: This expression has type int but an expression was expected of type mut['_a]
    Only a [mut] parameter takes a place, and it is passed as [(mut place)].
    t.stag:7:2-15: a call with a [mut] argument must be complete: its result can't be of an unknown type, which could be a function
    |}]
;;

(* Evaluated by [Treewalk]: the values of the toplevels, then any error. *)
let eval source =
  match Source_helpers.typecheck source with
  | None -> ()
  | Some checked -> Source_helpers.eval_and_print_values checked
;;

let%expect_test "eval: callee writes are seen by the caller, for each place" =
  eval
    {|
type r = { a : int; b : int }
type s = { inner : r; c : int }
let incr (mut n : int) = n <- Int.add n 1
let mut g = 10
let top = incr (mut g); incr (mut g); g
let local =
  let mut c = 0 in
  incr (mut c);
  incr (mut c);
  c
let field =
  let mut x = { inner = { a = 1; b = 2 }; c = 3 } in
  incr (mut x.inner.b);
  incr (mut x.c);
  x
let pointee =
  let p = Ptr.make { a = 1; b = 2 } in
  incr (mut p.*.b);
  p
let element =
  let arr = [| 1; 2; 3 |] in
  incr (mut arr.[1]);
  arr
let at_offset =
  let p = Ptr.make { a = 1; b = 2 } in
  let o = (.a) in
  incr (mut p.*.@o);
  p
|};
  [%expect
    {|
    (incr <fun>)
    (g 12)
    (top 12)
    (local 2)
    (field (s (inner (r (a 1) (b 3))) (c 4)))
    (pointee (Ptr (r (a 1) (b 3))))
    (element (Array 1 3 3))
    (at_offset (Ptr (r (a 2) (b 2))))
    |}]
;;

let%expect_test "eval: passing on, reads, recursion" =
  eval
    {|
type r = { a : int; b : int }
let incr (mut n : int) = n <- Int.add n 1
let twice (mut n) = incr (mut n); incr (mut n)
let count_to (mut n : int) (k : int) =
  match Int.lt n k with
  | true -> incr (mut n); count_to (mut n) k
  | false -> ()
let swap (mut a : int) (mut b : int) =
  let t = a in
  a <- b;
  b <- t
let set_b (mut x : r) = incr (mut x.b)
let read (n : int) = n
let passed_on =
  let mut c = 0 in
  twice (mut c);
  c
let counted =
  let mut c = 3 in
  count_to (mut c) 10;
  c
let swapped =
  let mut x = 1 in
  let mut y = 2 in
  swap (mut x) (mut y);
  (x, y)
let field_of_param =
  let mut x = { a = 1; b = 2 } in
  set_b (mut x);
  x
let read_through (mut n : int) = incr (mut n); read n
let seen =
  let mut c = 5 in
  let r = read_through (mut c) in
  (r, c)
let counted_field =
  let p = Ptr.make { a = 0; b = 0 } in
  count_to (mut p.*.b) 4;
  p
exception Stop
let incr_then_fail (mut n : int) : unit = incr (mut n); raise Stop
let written_before_raise =
  let mut c = 0 in
  match incr_then_fail (mut c) with
  | () -> c
  | exception Stop -> c
|};
  [%expect
    {|
    (incr <fun>)
    (twice <fun>)
    (count_to <fun>)
    (swap <fun>)
    (set_b <fun>)
    (read <fun>)
    (passed_on 2)
    (counted 10)
    (swapped (Tuple 2 1))
    (field_of_param (r (a 1) (b 3)))
    (read_through <fun>)
    (seen (Tuple 6 6))
    (counted_field (Ptr (r (a 0) (b 4))))
    (incr_then_fail <fun>)
    (written_before_raise 1)
    |}]
;;

let%expect_test "eval: an element out of bounds raises at the call" =
  eval
    {|
let calls = Ptr.make 0
let incr (mut n : int) = calls.* <- Int.add calls.* 1; n <- Int.add n 1
let out =
  let arr = [| 1 |] in
  match incr (mut arr.[1]) with
  | () -> "returned"
  | exception Invalid_argument s -> s
let calls_made = calls.*
|};
  [%expect
    {|
    (calls (Ptr 0))
    (incr <fun>)
    (out (String "index out of bounds"))
    (calls_made 0)
    |}]
;;
