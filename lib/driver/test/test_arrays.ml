open! Import
open Source_helpers

let check_errors source =
  match Mode_helpers.signature source with
  | Ok text -> print_string text
  | Error errors -> List.iter errors ~f:print_endline
;;

let check_exhaustiveness source =
  let stamps = Stamp_counter.create () in
  let interpreter = Interpreter.create Treewalk.interpreter ~stamps in
  Interpreter.set_limits interpreter limits;
  let typecheck =
    Typecheck.create ~stamps ~interpreter ~warnings:Warning.Settings.default ()
  in
  let warnings, errors =
    match Typecheck.typecheck typecheck ~program:(program source) with
    | Ok checked -> checked.warnings, []
    | Error { errors; partial } -> partial.warnings, errors
  in
  let line kind (error : Typecheck_error.t) =
    error.loc, sprintf "%s: %s" kind (Typecheck_error.message error)
  in
  match
    List.map warnings ~f:(line "Warning") @ List.map errors ~f:(line "Error")
    |> List.stable_sort ~compare:(fun (a, _) (b, _) -> Loc.compare a b)
  with
  | [] -> print_endline "ok"
  | lines ->
    List.iter lines ~f:(fun (loc, line) ->
      print_endline (Loc.to_string loc ^ ": " ^ line))
;;

let%expect_test "array typechecking, invariance, recursion, and value \
                 restriction"
  =
  check_errors
    {|
type node = Node of int * array[node]
let mk_node n = Node (n, [| |])
let child_count n = match n with Node (_, cs) -> Array.length cs
let idx (a : array[int]) i = a.[i]
let set (a : array[int]) i v = a.[i] <- v
|};
  [%expect
    {|
    type node = Node of int * array[node]
    val mk_node : int @ _ -> node @ 'm0 with nonportable gc <= 'm0
    val child_count : node @ _ -> int @ _
    val idx : array[int] @ 'm0 -> (int @ _ -> int @ _) @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and gc <= 'm1
    val set : array[int] @ 'm0 -> (int @ 'm2 -> (int @ _ -> unit @ _) @ 'm3) @ 'm1 with 'm0 <= 'm3 and release(locality('m0)) <= locality('m3) and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm0 <= writable and 'm2 <= 'm3 and release(locality('m2)) <= locality('m3) and gc <= 'm3 and gc <= 'm1
    |}];
  check_errors {|
let a = [| fun x -> x |]
let i = a.[0] 1
let b = a.[0] true
|};
  [%expect
    {| This expression has type bool but an expression was expected of type int |}];
  check_errors
    {|
type box_m['a, 'm : mode] = Wrap of 'a @@ 'm
let invariant (a : array[box_m[string, gc]]) : array[box_m[string, external]] = a
|};
  [%expect
    {|
    This expression has type box_m[string, gc] but an expression was expected of type box_m[string, external]
    Their modes differ: The modes external and gc must be equal, because the types are unified
    |}]
;;

let%expect_test "array modes, locality, provenance, and stage restrictions" =
  check_errors
    {|
let ok_stack (_ : unit) =
  let a = stack_ [| 1; 2 |] in
  Array.push a 3;
  Array.set a 0 9;
  let x = Array.get a 0 in
  let b = stack_ Array.copy a in
  let p = Array.pop b in
  Array.clear b;
  let c = stack_ Array.make 2 7 in
  (x, Array.length a, p, c.[0])

let mk_exclave (_ : unit) = exclave_ [| 1; 2; 3 |]

let use_exclave (_ : unit) =
  let a @ local = mk_exclave () in
  Array.push a 4;
  Array.length a [@nontail]
|};
  [%expect
    {|
    val ok_stack : unit @ _ -> int * int * option[int] * int @ _
    val mk_exclave : unit @ _ -> array[int] @ 'm0 with nonportable gc <= 'm0
    val use_exclave : unit @ _ -> int @ _
    |}];
  check_errors
    {|
let reject_local_lit (_ : unit) =
  let p = stack_ Ptr.make 1 in
  [| p |]
|};
  [%expect
    {| This is local, because it is allocated by [stack_] (at t.stag:3:10-27), then it is part of the value (at t.stag:3:10-27), then p is used (at t.stag:4:5-6), but must be at most global, because it is stored in an array, which may outlive any region (at t.stag:4:5-6) |}];
  check_errors
    {|
let reject_local_set (_ : unit) =
  let p = stack_ Ptr.make 1 in
  let a = [| Ptr.make 0 |] in
  a.[0] <- p
|};
  [%expect
    {| This is local, because it is allocated by [stack_] (at t.stag:3:10-27), then it is part of the value (at t.stag:3:10-27), then p is used (at t.stag:5:11-12), but must be at most global, because it is stored in an array, which may outlive any region (at t.stag:5:11-12) |}];
  check_errors
    {|
let reject_local_push (_ : unit) =
  let p = stack_ Ptr.make 1 in
  let a = [| Ptr.make 0 |] in
  Array.push a p
|};
  [%expect
    {|
    This is local, because it is allocated by [stack_] (at t.stag:3:10-27), then it is part of the value (at t.stag:3:10-27), then p is used (at t.stag:5:15-16), then it is passed to a function (at t.stag:5:2-16), but must be at most global, because a function type fixes it, as a function is used at a type with other modes
    This is local, because it is allocated by [stack_] (at t.stag:3:10-27), then it is part of the value (at t.stag:3:10-27), then p is used (at t.stag:5:15-16), but must be at most regional, because it is passed in a tail call, after the current region has ended (mark the call [@nontail]) (at t.stag:5:15-16)
    |}];
  check_errors
    {|
let reject_escape (_ : unit) =
  let a = stack_ [| 1; 2 |] in
  a
|};
  [%expect
    {| This is local, because it is allocated by [stack_] (at t.stag:3:10-27), then it is part of the value (at t.stag:3:10-27), then a is used (at t.stag:4:2-3), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at t.stag:3:2-4:3) |}];
  check_errors
    {|
let reject_partial_escape (_ : unit) =
  let a = stack_ [| 1; 2 |] in
  Array.push a
|};
  [%expect
    {| This is local, because it is allocated by [stack_] (at t.stag:3:10-27), then it is part of the value (at t.stag:3:10-27), then a is used (at t.stag:4:13-14), then it is passed to a function (at t.stag:4:2-14), then a partial application holds it, then the function returns it (at t.stag:4:2-14), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at t.stag:3:2-4:14) |}];
  check_errors {|
let reject_const @ const = [| 1; 2 |]
|};
  [%expect
    {| This is nonportable, because the array is made (at t.stag:2:27-37), but must be at most const, because it is annotated const (at t.stag:2:19-24), then it is bound by an annotated let (at t.stag:2:19-24) |}];
  check_errors
    {|
let reject_persist (_ : unit) =
  let a = [| 1; 2 |] in
  .< a >.
|};
  [%expect
    {| The quote can't embed a, as it isn't portable. Write [forget a in ...] to make a a free variable of the quote |}];
  check_errors {|
let reject_external (s : string @ external) = [| s |]
|};
  [%expect
    {| This is external, because it is annotated external (at t.stag:2:34-42), then s is passed to the function (at t.stag:2:46-53), then s is used (at t.stag:2:49-50), but must be at most gc, because it is stored in an array, which holds only gc values (at t.stag:2:49-50) |}];
  check_errors
    {|
let index_cross (a : array[int] @ local nonportable) =
  let x = a.[0] in
  .< x >.

let external_array_ops (a : array[int] @ external) =
  let n = Array.length a in
  let x = Array.get a 0 in
  Array.set a 0 x;
  Array.push a n;
  let p = Array.pop a in
  let b = Array.copy a in
  Array.clear b;
  (n, x, p)

let local_iter (_ : unit) =
  let a = stack_ [| 1; 2; 3 |] in
  let mut sum = 0 in
  Array.iter (fun x -> sum <- Int.add sum x) a;
  sum
|};
  [%expect
    {|
    val index_cross : array[int] @ 'm0 -> <int @ _>{..'a} @ 'm1 with local nonportable <= 'm0 and nonportable gc <= 'm1
    val external_array_ops : array[int] @ 'm0 -> int * int * option[int] @ _ with external <= 'm0 and 'm0 <= writable
    val local_iter : unit @ _ -> int @ _
    |}];
  check_errors
    {|
let reject_external_push (a : array[string] @ external) (s : string @ external) =
  Array.push a s
|};
  [%expect
    {| This is external, because it is annotated external (at t.stag:2:70-78), then s is passed to the function (at t.stag:3:2-16), then s is used (at t.stag:3:15-16), then it is passed to a function (at t.stag:3:2-16), but must be at most gc, because a function type fixes it, as a function is used at a type with other modes |}]
;;

let%expect_test "region_check validates stack_ and exclave_ arrays" =
  let run_region source ~entry =
    print_s [%sexp (Region_check.run source ~entry : Region_check.Outcome.t)]
  in
  run_region
    ~entry:"use"
    {|
let use (_ : unit) =
  let a = stack_ [| 1; 2 |] in
  a.[0] <- 10;
  Array.push a 3;
  Array.set a 1 20;
  let b = stack_ Array.copy a in
  let last =
    match Array.pop b with
    | Some x -> x
    | None -> 0
  in
  let c = stack_ Array.make 2 5 in
  Int.add (Int.add a.[0] a.[1]) (Int.add last c.[0])
|};
  [%expect {| (Returned (value 38) (on_heap 0) (in_regions 3)) |}];
  run_region
    ~entry:"use"
    {|
let mk (_ : unit) = exclave_ [| 10; 20 |]
let use (_ : unit) =
  let a @ local = mk () in
  Array.push a 30;
  match a with
  | [| x; y; z |] -> Int.add x (Int.add y z)
  | [| .. |] -> 0
|};
  [%expect {| (Returned (value 60) (on_heap 0) (in_regions 1)) |}];
  run_region
    ~entry:"use"
    {|
let use (_ : unit) =
  let a = [| 1; 2; 3 |] in
  let f_copy = Array.copy in
  let b = f_copy a in
  let f_make = Array.make in
  let c = f_make 3 7 in
  let f_get = Array.get in
  Int.add (f_get b 2) (f_get c 1)
|};
  [%expect {| (Returned (value 10) (on_heap 2) (in_regions 1)) |}];
  run_region
    ~entry:"use"
    {|
let use (_ : unit) =
  let arr =
    region_ (
      let f = stack_ (Array.make 3) in
      f 9
    )
  in
  Int.add arr.[0] (Array.length arr)
|};
  [%expect {| (Returned (value 12) (on_heap 1) (in_regions 1)) |}];
  run_region
    ~entry:"use"
    {|
let use (_ : unit) =
  let v1 =
    region_ (
      let a = stack_ [| 1; 2; 3 |] in
      let f = Array.get a in
      f 1
    )
  in
  let v2 =
    region_ (
      let a = stack_ [| 1; 2; 3 |] in
      let f = stack_ (Array.set a 1) in
      f 99;
      a.[1]
    )
  in
  let v3 =
    region_ (
      let a = stack_ [| 1; 2 |] in
      let f = Array.push a in
      f 3;
      Array.length a
    )
  in
  Int.add v1 (Int.add v2 v3)
|};
  [%expect {| (Returned (value 104) (on_heap 0) (in_regions 6)) |}]
;;

let%expect_test "array pattern exhaustiveness and redundancy" =
  check_exhaustiveness
    {|
let exhaustive1 a =
  match a with
  | [| |] -> 0
  | [| _; .. |] -> 1

let exhaustive2 (a : array[bool]) =
  match a with
  | [| true; .. |] -> 0
  | [| false; .. |] -> 1
  | [| |] -> 2
|};
  [%expect {| ok |}];
  check_exhaustiveness
    {|
let missing_empty a =
  match a with
  | [| x; y |] -> Int.add x y
  | [| x; .. |] -> x

let missing_len2 a =
  match a with
  | [| |] -> 0
  | [| x |] -> x

let missing_bool (a : array[bool]) =
  match a with
  | [| true; .. |] -> 0
  | [| |] -> 1
|};
  [%expect
    {|
    t.stag:3:2-5:20: Error: This match is not exhaustive [non-exhaustive]: it does not cover `[||]`
    t.stag:8:2-10:16: Error: This match is not exhaustive [non-exhaustive]: it does not cover `[|_; _|]`
    t.stag:13:2-15:14: Error: This match is not exhaustive [non-exhaustive]: it does not cover `[|false|]`
    |}];
  check_exhaustiveness
    {|
let redundant_exact a =
  match a with
  | [| _; .. |] -> 0
  | [| x; y |] -> Int.add x y
  | [| |] -> 2

let redundant_open a =
  match a with
  | [| |] -> 0
  | [| _; .. |] -> 1
  | [| .. |] -> 2

let redundant_or a =
  match a with
  | [| (1 | 2); .. |] -> 0
  | [| 1; _ |] -> 1
  | [| .. |] -> 2
|};
  [%expect
    {|
    t.stag:5:4-14: Warning: This case is unused [unused-arm]: the cases before it match every value it does
    t.stag:12:4-12: Warning: This case is unused [unused-arm]: the cases before it match every value it does
    t.stag:17:4-14: Warning: This case is unused [unused-arm]: the cases before it match every value it does
    |}]
;;

let%expect_test "staging, quotes, and erasure with arrays" =
  run
    {|
let q = .<
  let a = [| 1; 2; 3 |] in
  a.[1] <- 20;
  match a with
  | [| x; y; .. |] -> Int.add x y
  | [| .. |] -> 0
>.
let v = .~q
include .~([Stag.Toplevel.let_ "erased" [] (Stag.Code.erase q)])
|};
  [%expect
    {|
    val q : <int>{..'a}
    val v : int
    val erased : int
    -- evaluated at compile time
    (q
     (Code
      (Let (ident a/14) (args ()) (generalized false)
       (body
        (Array ((Lit (Int 1) : int) (Lit (Int 2) : int) (Lit (Int 3) : int)) :
         array[int]))
       (in_
        (Seq
         (Index_set (Var (Bound (Local a/14)) : array[int]) (Lit (Int 1) : int)
          (Lit (Int 20) : int) : unit)
         (Match (scrutinee (Var (Bound (Local a/14)) : array[int]))
          (cases
           (((Array (items ((Var x/15 : int) (Var y/16 : int))) (open_ true) :
              array[int])
             (App
              (App (Var (Prim Int.add) : "int -> int -> int")
               (Var (Bound (Local x/15)) : int) : "int -> int")
              (Var (Bound (Local y/16)) : int) : int))
            ((Array (items ()) (open_ true) : array[int]) (Lit (Int 0) : int))))
          : int)
         : int))
       : int)))
    -- evaluated
    (q
     (Code
      (Let (ident a/14) (args ()) (generalized false)
       (body
        (Array ((Lit (Int 1) : int) (Lit (Int 2) : int) (Lit (Int 3) : int)) :
         array[int]))
       (in_
        (Seq
         (Index_set (Var (Bound (Local a/14)) : array[int]) (Lit (Int 1) : int)
          (Lit (Int 20) : int) : unit)
         (Match (scrutinee (Var (Bound (Local a/14)) : array[int]))
          (cases
           (((Array (items ((Var x/15 : int) (Var y/16 : int))) (open_ true) :
              array[int])
             (App
              (App (Var (Prim Int.add) : "int -> int -> int")
               (Var (Bound (Local x/15)) : int) : "int -> int")
              (Var (Bound (Local y/16)) : int) : int))
            ((Array (items ()) (open_ true) : array[int]) (Lit (Int 0) : int))))
          : int)
         : int))
       : int)))
    (v 21)
    (erased 21)
    |}]
;;
