open! Import
open Source_helpers

(* [stack_], [exclave_] and [[@nontail]] evaluate their body: the interpreter
   allocates everything on the heap. *)
let%expect_test "mode syntax typechecks and evaluates as its body" =
  run
    {|
type r = { x : int @@ global; y : int }
type t = A of int @@ global * int
let f (x @ local) (y : int @ 'm) : int @ global = Int.add x y
let pair (x @ local) = exclave_ (x, stack_ (fun u -> x))
let apply (h : int @ local -> int @ local) = h 1 [@nontail]
let annotated = (f : int @ local -> int -> int)
let mut counter : int @ static = 0
let record = let r = stack_ (Ptr.make { x = 1; y = 2 }) in match r.* with { x = x; y = _ } -> x
let constructed = A (1, 2)
let applied = apply (fun x -> Int.add x 1)
let summed = f 1 2
let paired = match pair 3 with (a, _) -> a
let counted = counter <- 1; counter
let var = (summed @ local)
|};
  [%expect
    {|
    type r = { x : int @@ global; y : int }
    type t = A of int @@ global * int
    val f : int @ local -> int -> int
    val pair : 'a @ local -> 'a * ('b -> 'a @ local) @ local
    val apply : (int @ local -> int @ local) -> int
    val annotated : int @ local -> int -> int
    val mut counter : int
    val record : int
    val constructed : t
    val applied : int
    val summed : int
    val paired : int
    val counted : int
    val var : int
    -- evaluated at compile time
    -- evaluated
    (f <fun>)
    (pair <fun>)
    (apply <fun>)
    (annotated <fun>)
    (counter 1)
    (record 1)
    (constructed (A 1 2))
    (applied 2)
    (summed 3)
    (paired 3)
    (counted 1)
    (var 3)
    |}]
;;

(* The typed tree keeps mode annotations, [stack_], [exclave_] and [[@nontail]],
   which erased code keeps. *)
let%expect_test "mode syntax in quotes" =
  run
    {|
let code = .< fun (x @ local) -> exclave_ stack_ (x, Ptr.make (Int.add x 1 [@nontail])) >.
let erased = Stag.Code.erase code
let spliced = match .~code 1 with (a, b) -> Int.add a (b.*)
|};
  [%expect
    {|
    val code : <int @ local -> int * ptr[int] @ local>{..'a}
    val erased : Stag.Expr.t
    val spliced : int
    -- evaluated at compile time
    (code
     (Code
      (Fun (args (x/15))
       (annots ((x/15 ((mode ((Atoms (Local)) @ t.stag:2:23-28))))))
       (body
        (Marked Exclave
         (Marked Stack
          (Tuple
           ((Var (Bound (Local x/15)) : int)
            (App
             (Var (Persistent (Toplevel prelude.Ptr.make)) : "int -> ptr[int]")
             (Marked Nontail
              (App
               (App (Var (Prim Int.add) : "int -> int -> int")
                (Var (Bound (Local x/15)) : int) : "int -> int")
               (Lit (Int 1) : int) : int)
              : int)
             : ptr[int]))
           : "int * ptr[int]")
          : "int * ptr[int]")
         : "int * ptr[int]"))
       : "int @ local -> int * ptr[int] @ local")))
    -- evaluated
    (code
     (Code
      (Fun (args (x/15))
       (annots ((x/15 ((mode ((Atoms (Local)) @ t.stag:2:23-28))))))
       (body
        (Marked Exclave
         (Marked Stack
          (Tuple
           ((Var (Bound (Local x/15)) : int)
            (App
             (Var (Persistent (Toplevel prelude.Ptr.make)) : "int -> ptr[int]")
             (Marked Nontail
              (App
               (App (Var (Prim Int.add) : "int -> int -> int")
                (Var (Bound (Local x/15)) : int) : "int -> int")
               (Lit (Int 1) : int) : int)
              : int)
             : ptr[int]))
           : "int * ptr[int]")
          : "int * ptr[int]")
         : "int * ptr[int]"))
       : "int @ local -> int * ptr[int] @ local")))
    (erased
     (Stag.Expr.Fun
      (Ptr
       (Tuple (Nil)
        (Cons
         (Tuple (String x)
          ((mode
            (Some
             (Stag.Mode_expr.Atoms (Cons (Stag.Mode_expr.Atom.Local) (Nil)))))
           (ty (None))))
         (Nil))
        (Stag.Expr.Exclave
         (Ptr
          (Stag.Expr.Stack
           (Ptr
            (Stag.Expr.Tuple
             (Cons
              (Stag.Expr.Var (Stag.Path.Name (String x))
               ((mode (None)) (ty (None))))
              (Cons
               (Stag.Expr.App
                (Ptr
                 (Tuple
                  (Stag.Expr.Var (Stag.Path.Ref (Ref (value Ptr.make)))
                   ((mode (None)) (ty (None))))
                  (Stag.Expr.Nontail
                   (Ptr
                    (Stag.Expr.App
                     (Ptr
                      (Tuple
                       (Stag.Expr.App
                        (Ptr
                         (Tuple
                          (Stag.Expr.Var
                           (Stag.Path.Ref (Ref (value Prim.Int.add)))
                           ((mode (None)) (ty (None))))
                          (Stag.Expr.Var (Stag.Path.Name (String x))
                           ((mode (None)) (ty (None)))))))
                       (Stag.Expr.Lit (Stag.Lit.Int 1))))))))))
               (Nil))))))))))))
    (spliced 3)
    |}]
;;

let show_mode_sig source =
  match Mode_helpers.signature source with
  | Ok s -> print_endline s
  | Error errs -> List.iter errs ~f:print_endline
;;

let%expect_test "inline mode variable bounds and projected joins typecheck" =
  show_mode_sig
    {|
type holder['a, 'm : mode] = { v : 'a @@ 'm }

module type S = sig
  val global_id : 'a @ 'm[<= global] -> 'a @ 'm
  val portable_id : 'a @ 'm[>= portable] -> 'a @ 'm
  val both : 'a @ 'm[<= global, >= portable] -> 'a @ 'm
  val anon : 'a @ _[>= portable] -> 'b @ _[<= global] -> int @ _
  val join_inline : 'a @ 'f -> 'b @ 'xs -> 'c @ 'out[>= gc, >= stage('f, 'xs)]
  val forward : 'a @ 'm[<= 'n] -> 'b @ 'n -> 'b @ 'n
  val mode_arg_named : holder['a, 'm[>= portable]] -> 'a @ 'm
  val mode_arg_named_loc : holder['a, 'm[<= global]] -> 'a @ 'm
  val mode_arg_anon : holder['a, _[>= portable]] -> int @ _
  val ptr_arg : ptr[int @@ _[>= gc]] -> int @ _
  val with_join : 'a @ 'f -> 'b @ 'xs -> 'c @ 'out with stage('f, 'xs) <= stage('out)
  val with_release_join : 'a @ 'f -> 'b @ 'xs -> 'c @ 'out with release(locality('f, 'xs)) <= locality('out)
end

let bind_fn = fun (x @ 'm[<= global]) -> x
let bind_let (y : string @ global) = let x @ _[<= global] = y in (x @ 'm[<= global])
|};
  [%expect
    {|
    type holder['a, 'm0 : mode] = { v : 'a @@ 'm0 }
    module type S = sig
      val global_id : 'a @ 'm0[<= global] -> 'a @ 'm0
      val portable_id : 'a @ 'm0 -> 'a @ 'm0
      val both : 'a @ 'm0[<= global] -> 'a @ 'm0
      val anon : 'a @ _[>= portable] -> 'b @ _[<= global] -> int @ _
      val join_inline : 'a @ 'm0 -> 'b @ 'm1 -> 'c @ _[>= gc, >= stage('m0, 'm1)]
      val forward : 'a @ 'm0 -> 'b @ 'm1[>= 'm0] -> 'b @ 'm1
      val mode_arg_named : holder['a, 'm0] -> 'a @ 'm0
      val mode_arg_named_loc : holder['a, 'm0[<= global]] -> 'a @ 'm0
      val mode_arg_anon : holder['a, _[>= portable]] -> int @ _
      val ptr_arg : ptr[int @@ _[>= gc]] -> int @ _
      val with_join : 'a @ 'm0 -> 'b @ 'm1 -> 'c @ _[>= stage('m0, 'm1)]
      val with_release_join : 'a @ 'm0 -> 'b @ 'm1 -> 'c @ 'm2 with release(locality('m0, 'm1)) <= locality('m2)
    end
    val bind_fn : 'a @ 'm0 -> 'a @ 'm1 with 'm0 <= 'm1 and 'm0 <= global
    val bind_let : string @ 'm0 -> string @ 'm1 with 'm0 <= 'm1 and 'm0 <= global
    |}]
;;

let%expect_test "semantic distinction: 'm[<= global] mutates 'm while ('m <= \
                 global) does not"
  =
  (* With ['m[<= global]], ['m] itself is constrained [<= global], so calling it
     with a local value fails. *)
  show_mode_sig
    {|
let needs_global : ptr[int] @ 'm[<= global] -> ptr[int] @ 'm = fun x -> x
let bad = region_ (let p = stack_ (Ptr.make 1) in needs_global p)
|};
  [%expect
    {| This is local, because it is allocated by [stack_] (at t.stag:3:27-46), then it is part of the value (at t.stag:3:27-46), then p is used (at t.stag:3:63-64), then it is passed to a function (at t.stag:3:50-64), but must be at most global, because it is annotated 'm[<= global] (at t.stag:2:30-43) |}];
  (* With [('m <= global)] on a contravariant callback parameter, ['m] itself
     remains unconstrained (can be [local]), while the callback receives
     [meet('m, global) = global]. *)
  show_mode_sig
    {|
let call_with_global (f : ptr[int] @ ('m <= global) -> int @ _) (x : ptr[int] @ 'm) =
  let _ = x in f (Ptr.make 1)
let ok = region_ (let p = stack_ (Ptr.make 1) in call_with_global (fun (g @ global) -> g.*) p)
|};
  [%expect
    {|
    val call_with_global : (ptr[int] @ 'm0 -> int @ _) @ _ -> ptr[int] @ 'm1 -> int @ _ with nonportable gc <= 'm0 and 'm0 <= 'm1 and 'm0 <= global
    val ok : int
    |}]
;;

let%expect_test "inline mode variable bounds error cases" =
  show_mode_sig
    {|
type holder['a, 'm : mode] = { v : 'a @@ 'm }
let f (x : holder[int, _[<= global]]) = x
|};
  show_mode_sig
    {|
type holder['a, 'm : mode] = { v : 'a @@ 'm }
let f (x : holder[int, _[>= read_only]]) = x
|};
  show_mode_sig {| let f : 'a @ ('m[<= global] >= gc) -> 'a = fun x -> x |};
  show_mode_sig {| let f : 'a @ exclave('m[<= global]) -> 'a = fun x -> x |};
  show_mode_sig {| type bad['m : mode] = int @ 'm[<= global] -> int |};
  show_mode_sig {| type bad['m : mode] = { f : int @@ 'm[>= portable] } |};
  show_mode_sig {| let f : 'a @ 'm[<= const gc] -> 'a = fun x -> x |};
  show_mode_sig {| let f : 'a -> 'a @ 'm[<= const] = fun x -> x |};
  [%expect
    {|
    A mode argument is on stage and provenance only ([const], [portable], [nonportable], [static], [gc], [external]) or a mode variable, as in [ptr[string @@ external]]: a pointer's cell is always [global], and a type's mode parameters relate only stage and provenance
    A mode argument is on stage and provenance only ([const], [portable], [nonportable], [static], [gc], [external]) or a mode variable, as in [ptr[string @@ external]]: a pointer's cell is always [global], and a type's mode parameters relate only stage and provenance
    This mode is invalid: inline mode variable bounds like `'m[<= global]` cannot appear inside `exclave(...)` or `(...)`
    This mode is invalid: inline mode variable bounds like `'m[<= global]` cannot appear inside `exclave(...)` or `(...)`
    This mode is invalid: a declaration's mode cannot have inline bounds: write the mode parameter alone
    This mode is invalid: a modality of a declaration cannot have inline bounds
    This mode is invalid: const and gc can't be combined: what is const is computed without running code, so is static
    This mode is invalid: the result of a function is never const
    |}]
;;
