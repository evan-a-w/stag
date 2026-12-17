open! Import
open Syntax

let file = "t.stag"

let show sexp_of_t round_trip = function
  | Ok t ->
    print_s (Round_trip.strip_locs (sexp_of_t t));
    round_trip t
  | Error error -> print_endline (Parser.Error.to_string error)
;;

let expr source = show Expr.sexp_of_t Round_trip.expr (Parser.expr ~file source)

let ty source =
  show Type_expr.sexp_of_t Round_trip.type_expr (Parser.type_expr ~file source)
;;

let prog source =
  show Program.sexp_of_t Round_trip.program (Parser.program ~file source)
;;

let print ?(width = 80) source =
  match Parser.program ~file source with
  | Error error -> print_endline (Parser.Error.to_string error)
  | Ok program ->
    Round_trip.program program;
    print_string (Printer.program ~width program)
;;

let%expect_test "mode expressions" =
  prog "let x @ local = 1";
  prog "let x @ 'm = 1";
  prog "let x @ local portable gc = 1";
  prog "let x : int @ const = 1";
  prog "let x @ local local = 1";
  prog "let x @ regional global = 1";
  prog "let x @ bogus = 1";
  prog "let x @ = 1";
  [%expect
    {|
    ((Let x () () ((mode (Atoms (Local)))) (Lit (Int 1))))
    ((Let x () () ((mode (Var (Named m)))) (Lit (Int 1))))
    ((Let x () () ((mode (Atoms (Local Portable Gc)))) (Lit (Int 1))))
    ((Let x () () ((ty (Con int ())) (mode (Atoms (Const)))) (Lit (Int 1))))
    t.stag:1:14-19: `local` and `local` are both locality modes
    t.stag:1:17-23: `regional` and `global` are both locality modes
    t.stag:1:8-13: unknown mode `bogus`, expected one of `const`, `portable`, `nonportable`, `static`, `gc`, `external`, `global`, `regional`, `local`, `writable`, `read_only`, `owned`, `borrowed`
    t.stag:1:8-9: expected a mode like `local`, or a mode variable like `'m`, found `=`
    |}]
;;

let%expect_test "annotated parameters, results and variables" =
  prog "let f (x @ local) (y : int @ 'm) : int @ global = x";
  expr "fun (x @ local) -> x";
  expr "(x : int @ local)";
  expr "(x @ local)";
  prog "let mut x @ local = 1";
  prog "let f (x @ local, y) = x";
  [%expect
    {|
    ((Let f ()
      ((x ((mode (Atoms (Local)))))
       (y ((ty (Con int ())) (mode (Var (Named m))))))
      ((ty (Con int ())) (mode (Atoms (Global)))) (Var x ())))
    (Fun () ((x ((mode (Atoms (Local)))))) (Var x ()))
    (Var x ((ty (Con int ())) (mode (Atoms (Local)))))
    (Var x ((mode (Atoms (Local)))))
    ((Let_mut x ((mode (Atoms (Local)))) (Lit (Int 1))))
    t.stag:1:16-17: expected `)` to close this `(` (opened at 1:6), found `,`
    |}]
;;

let%expect_test "moded arrow types" =
  ty "int @ local -> int @ local";
  ty "'a @ 'm -> 'b @ 'n";
  ty "int * int @ local -> int";
  ty "(int @ local -> int) @ local -> int";
  ty "int @ local -> int -> int @ global";
  ty "list[int @ local]";
  ty "int @ local";
  ty "(int @ local) -> int";
  ty "int @ local @ global -> int";
  [%expect
    {|
    (Arrow (Moded (Con int ()) (Atoms (Local)))
     (Moded (Con int ()) (Atoms (Local))))
    (Arrow (Moded (Var a) (Var (Named m))) (Moded (Var b) (Var (Named n))))
    (Arrow (Moded (Tuple ((Con int ()) (Con int ()))) (Atoms (Local)))
     (Con int ()))
    (Arrow
     (Moded (Arrow (Moded (Con int ()) (Atoms (Local))) (Con int ()))
      (Atoms (Local)))
     (Con int ()))
    (Arrow (Moded (Con int ()) (Atoms (Local)))
     (Arrow (Con int ()) (Moded (Con int ()) (Atoms (Global)))))
    t.stag:1:11-16: a mode is only written on a function type's argument or result, as in `t @ local -> u`, or on an annotation, as in `(x : t @ local)`
    t.stag:1:6-11: a mode is only written on a function type's argument or result, as in `t @ local -> u`, or on an annotation, as in `(x : t @ local)`
    t.stag:1:7-12: a mode is only written on a function type's argument or result, as in `t @ local -> u`, or on an annotation, as in `(x : t @ local)`
    t.stag:1:12-13: a type has one mode: write its modes together, as in `t @ local portable`
    |}]
;;

let%expect_test "stack_, exclave_ and [@nontail]" =
  expr "stack_ (1, 2)";
  expr "exclave_ f x";
  expr "let x = stack_ { a = 1 } in exclave_ (x, x)";
  expr "stack_ let x = 1 in x";
  expr "f (stack_ x) y";
  expr "f x [@nontail]";
  expr "(f x y [@nontail], g x [@nontail])";
  expr "x [@nontail]";
  expr "f x [@other]";
  expr "Some (f x) [@nontail]";
  expr "A f x [@nontail]";
  expr "`A (f x) [@nontail]";
  expr "Some (f x [@nontail])";
  expr "A [@nontail]";
  expr "`A [@nontail]";
  expr "g (Some (f x)) [@nontail]";
  expr "region_ let x = stack_ (Some 1) in f x";
  expr "(region_ (f x), region_ exclave_ g x)";
  expr "stack_ (Box.make 1), Box.make k";
  expr "region_ f x; g y";
  expr "region_ (f x; g y)";
  expr "exclave_ match x with A -> f x | B -> g x";
  expr "p.* <- stack_ (Ptr.make 1)";
  expr "region_ c <- Box.make 3";
  expr "stack_ p.* <- v";
  expr "exclave_ x <- v";
  expr "region_ (c <- Box.make 3)";
  expr "region_ f x <- v";
  [%expect
    {|
    (Stack (Tuple ((Lit (Int 1)) (Lit (Int 2)))))
    (Exclave (App (Var f ()) (Var x ())))
    (Let x () () () (Stack (Record ((a (Lit (Int 1))))))
     (Exclave (Tuple ((Var x ()) (Var x ())))))
    (Stack (Let x () () () (Lit (Int 1)) (Var x ())))
    (App (App (Var f ()) (Stack (Var x ()))) (Var y ()))
    (Nontail (App (Var f ()) (Var x ())))
    (Tuple
     ((Nontail (App (App (Var f ()) (Var x ())) (Var y ())))
      (Nontail (App (Var g ()) (Var x ())))))
    t.stag:1:2-12: `[@nontail]` is only written after an application, as in `f x [@nontail]`
    t.stag:1:6-11: unknown attribute `[@other]`: the attributes are `[@nontail]` and `[@warning "spec"]`
    t.stag:1:11-21: `[@nontail]` can't follow a constructor's argument: parenthesize the argument, as in `C (f x [@nontail])`
    t.stag:1:6-16: `[@nontail]` can't follow a constructor's argument: parenthesize the argument, as in `C (f x [@nontail])`
    t.stag:1:9-19: `[@nontail]` can't follow a constructor's argument: parenthesize the argument, as in `C (f x [@nontail])`
    (Construct Some ((Nontail (App (Var f ()) (Var x ())))))
    t.stag:1:2-12: `[@nontail]` is only written after an application, as in `f x [@nontail]`
    t.stag:1:3-13: `[@nontail]` is only written after an application, as in `f x [@nontail]`
    (Nontail (App (Var g ()) (Construct Some ((App (Var f ()) (Var x ()))))))
    (Region
     (Let x () () () (Stack (Construct Some ((Lit (Int 1)))))
      (App (Var f ()) (Var x ()))))
    (Tuple
     ((Region (App (Var f ()) (Var x ())))
      (Region (Exclave (App (Var g ()) (Var x ()))))))
    (Tuple
     ((Stack (App (Var Box.make ()) (Lit (Int 1))))
      (App (Var Box.make ()) (Var k ()))))
    (Seq (Region (App (Var f ()) (Var x ()))) (App (Var g ()) (Var y ())))
    (Region (Seq (App (Var f ()) (Var x ())) (App (Var g ()) (Var y ()))))
    (Exclave
     (Match (Var x ())
      (((Construct A ()) (App (Var f ()) (Var x ())))
       ((Construct B ()) (App (Var g ()) (Var x ()))))))
    (Store (Deref (Var p ())) (Stack (App (Var Ptr.make ()) (Lit (Int 1)))))
    t.stag:1:0-9: region_ applies to one item, not to an assignment: write [region_ (x <- v)] to assign inside it
    t.stag:1:0-10: stack_ applies to one item, not to an assignment: write [stack_ (x <- v)] to assign inside it
    t.stag:1:0-10: exclave_ applies to one item, not to an assignment: write [exclave_ (x <- v)] to assign inside it
    (Region (Assign c (App (Var Box.make ()) (Lit (Int 3)))))
    t.stag:1:8-11: only a variable or a dereference can be assigned to
    |}]
;;

let%expect_test "modalities of fields and constructor arguments" =
  prog "type r = { x : int @@ global; y : list[int] @@ portable gc }";
  prog "type t = A of int @@ global * int | B of (int -> int) @@ global";
  prog "type r = { x : int -> int @@ global }";
  prog "type r = { x : global_ int }";
  prog "exception E of int @@ global";
  prog "exception E of int @ local";
  prog "type t = A of int @ local";
  prog "type t = A of int @@ global @ local";
  ty "global_ int";
  [%expect
    {|
    ((Type
      ((name r) (params ())
       (kind
        (Record
         ((x (Modality (Con int ()) (Atoms (Global))))
          (y (Modality (Con list ((Ty (Con int ())))) (Atoms (Portable Gc))))))))))
    ((Type
      ((name t) (params ())
       (kind
        (Variant
         ((A ((Modality (Con int ()) (Atoms (Global))) (Con int ())))
          (B ((Modality (Arrow (Con int ()) (Con int ())) (Atoms (Global)))))))))))
    ((Type
      ((name r) (params ())
       (kind
        (Record
         ((x (Modality (Arrow (Con int ()) (Con int ())) (Atoms (Global))))))))))
    t.stag:1:15-22: a modality is written after the type: `t @@ global`
    t.stag:1:15-28: an exception's arguments are always global, and have no modality
    t.stag:1:19-20: an exception's arguments have no mode, they are always global
    t.stag:1:18-19: a constructor's argument has no mode: to make it always global, write `t @@ global`
    t.stag:1:28-29: a constructor's argument has no mode: to make it always global, write `t @@ global`
    t.stag:1:0-7: expected a type, found `global_`
    |}]
;;

let%expect_test "printing" =
  print
    {|
let f (x @ local) (y : int @ 'm) : int @ global = exclave_ (x, stack_ (y, y))
let g (h : int @ local -> int @ local) = h 1 [@nontail]
type r = { x : int @@ global; y : int }
let mut counter : int @ static = 0
|};
  [%expect
    {|
    let f (x @ local) (y : int @ 'm) : int @ global = exclave_ (x, stack_ (y, y))
    let g (h : int @ local -> int @ local) = h 1 [@nontail]

    type r = {x : int @@ global; y : int}

    let mut counter : int @ static = 0
    |}];
  print
    ~width:30
    {|
let f (x @ local) = exclave_ let y = stack_ (x, x) in some_function y [@nontail]
|};
  [%expect
    {|
    let f (x @ local) =
      exclave_
        let y = stack_ (x, x) in
        some_function y [@nontail]
    |}]
;;

let%expect_test "mode constraints" =
  prog
    "let compose : ('b @ 'n -> 'c) -> ('a -> 'b @ 'm) -> 'a -> 'c with 'm <= \
     'n = f";
  prog "let f : 'a @ 'm -> 'a @ 'n with 'm <= 'n and 'n <= portable = f";
  prog "let f : 'a @ 'm -> 'a with portable <= 'm and 'm <= local portable = f";
  expr "(x : int @ 'm with 'm <= portable)";
  expr "fun (x : int @ 'm with 'm <= 'n) -> x";
  prog "let f (x : int @ 'm with const <= 'm) : int @ 'n with 'm <= 'n = x";
  (* [with] closes an annotation, so needs no parentheses in [match]. *)
  expr "match (x : int @ 'm with 'm <= portable) with y -> y";
  [%expect
    {|
    ((Let compose () ()
      ((ty
        (Constrained
         (Arrow (Arrow (Moded (Var b) (Var (Named n))) (Var c))
          (Arrow (Arrow (Var a) (Moded (Var b) (Var (Named m))))
           (Arrow (Var a) (Var c))))
         ((Submode (lower (Mode (Var (Named m)))) (upper (Mode (Var (Named n)))))))))
      (Var f ())))
    ((Let f () ()
      ((ty
        (Constrained
         (Arrow (Moded (Var a) (Var (Named m))) (Moded (Var a) (Var (Named n))))
         ((Submode (lower (Mode (Var (Named m)))) (upper (Mode (Var (Named n)))))
          (Submode (lower (Mode (Var (Named n))))
           (upper (Mode (Atoms (Portable)))))))))
      (Var f ())))
    ((Let f () ()
      ((ty
        (Constrained (Arrow (Moded (Var a) (Var (Named m))) (Var a))
         ((Submode (lower (Mode (Atoms (Portable))))
           (upper (Mode (Var (Named m)))))
          (Submode (lower (Mode (Var (Named m))))
           (upper (Mode (Atoms (Local Portable)))))))))
      (Var f ())))
    (Var x
     ((ty
       (Constrained (Con int ())
        ((Submode (lower (Mode (Var (Named m))))
          (upper (Mode (Atoms (Portable))))))))
      (mode (Var (Named m)))))
    (Fun ()
     ((x
       ((ty
         (Constrained (Con int ())
          ((Submode (lower (Mode (Var (Named m))))
            (upper (Mode (Var (Named n))))))))
        (mode (Var (Named m))))))
     (Var x ()))
    ((Let f ()
      ((x
        ((ty
          (Constrained (Con int ())
           ((Submode (lower (Mode (Atoms (Const))))
             (upper (Mode (Var (Named m))))))))
         (mode (Var (Named m))))))
      ((ty
        (Constrained (Con int ())
         ((Submode (lower (Mode (Var (Named m)))) (upper (Mode (Var (Named n))))))))
       (mode (Var (Named n))))
      (Var x ())))
    (Match
     (Var x
      ((ty
        (Constrained (Con int ())
         ((Submode (lower (Mode (Var (Named m))))
           (upper (Mode (Atoms (Portable))))))))
       (mode (Var (Named m)))))
     (((Var y) (Var y ()))))
    |}]
;;

let%expect_test "mode constraint errors" =
  prog "let f : int with portable <= const = f";
  prog "let f : int with 'm = f";
  prog "let f : int with 'm < 'n = f";
  prog "let f : int with 'm <= 'n and = f";
  prog "let f (x @ 'm with 'm <= portable) = x";
  ty "int with 'm <= 'n";
  ty "list[int with 'm <= 'n]";
  [%expect
    {|
    t.stag:1:17-34: a mode constraint relates a mode variable, as in `'m <= 'n` or `'m <= portable`
    t.stag:1:20-21: expected `<=`, found `=`
    t.stag:1:20-21: expected `<=`, found `<`
    t.stag:1:30-31: expected a mode like `local`, or a mode variable like `'m`, found `=`
    t.stag:1:14-18: mode constraints follow an annotation's type, as in `(x : t @ 'm with 'm <= portable)`
    t.stag:1:4-8: expected end of file, found `with`
    t.stag:1:9-13: expected `]` to close this `[` (opened at 1:4), found `with`
    |}]
;;

let%expect_test "mode constraints on one axis" =
  prog "let f : 'a @ 'm -> 'a @ 'n with stage('m) <= stage('n) = f";
  prog
    "let f : 'a @ 'm -> 'a @ 'n with locality('m) <= locality('n) and \
     provenance('n) <= provenance('m) = f";
  prog "let f : int with stage('m) <= locality('n) = f";
  prog "let f : int with stage('m) <= portable = f";
  prog "let f : int with portable <= stage('m) = f";
  prog "let f : int with stage('m) <= 'n = f";
  prog "let f : int with height('m) <= height('n) = f";
  prog "let f : int with stage(local) <= stage('n) = f";
  print
    {|
let f : 'a @ 'm -> 'a @ 'n with stage('m) <= stage('n) and 'n <= portable = f
|};
  [%expect
    {|
    ((Let f () ()
      ((ty
        (Constrained
         (Arrow (Moded (Var a) (Var (Named m))) (Moded (Var a) (Var (Named n))))
         ((Submode (lower (Axis Stage (Var (Named m))))
           (upper (Axis Stage (Var (Named n)))))))))
      (Var f ())))
    ((Let f () ()
      ((ty
        (Constrained
         (Arrow (Moded (Var a) (Var (Named m))) (Moded (Var a) (Var (Named n))))
         ((Submode (lower (Axis Locality (Var (Named m))))
           (upper (Axis Locality (Var (Named n)))))
          (Submode (lower (Axis Provenance (Var (Named n))))
           (upper (Axis Provenance (Var (Named m)))))))))
      (Var f ())))
    t.stag:1:17-42: the sides of `<=` are on different axes, stage and locality
    t.stag:1:17-38: a bound is on the whole variable, as in `'m <= portable`
    t.stag:1:17-38: a bound is on the whole variable, as in `portable <= 'm`
    t.stag:1:17-32: both sides of a constraint on one axis name it: write `stage('n)` for `'n`
    t.stag:1:17-23: unknown mode `height`, expected one of `const`, `portable`, `nonportable`, `static`, `gc`, `external`, `global`, `regional`, `local`, `writable`, `read_only`, `owned`, `borrowed`
    t.stag:1:17-42: `stage(...)` takes a mode variable, as in `stage('m)`: a mode like `portable` names its axis
    let f : 'a @ 'm -> 'a @ 'n with stage('m) <= stage('n) and 'n <= portable = f
    |}]
;;

let%expect_test "functions in mode constraints" =
  print
    {|
let f : 'a @ 'm -> 'a @ 'n with meet(provenance('m), gc) <= provenance('n) = f
let f : 'a @ 'm -> 'a @ 'n with release(locality('m)) <= locality('n) = f
let f : 'a @ 'm -> 'a @ 'n with meet(release(locality('m)), regional) <= locality('n) = f
let f : 'a @ 'm -> 'a @ 'n with provenance('n) <= static_if_const(stage('m)) = f
let f : 'a @ 'm -> 'a @ 'n with stage('n) <= const_if_static(provenance('m)) = f
|};
  prog "let f : int with meet(stage('m), portable) <= stage('n) = f";
  [%expect
    {|
    let f : 'a @ 'm -> 'a @ 'n with meet(provenance('m), gc) <= provenance('n) = f
    let f : 'a @ 'm -> 'a @ 'n with release(locality('m)) <= locality('n) = f

    let f : 'a @ 'm -> 'a @ 'n
          with meet(release(locality('m)), regional) <= locality('n) =
      f

    let f : 'a @ 'm -> 'a @ 'n with provenance('n) <= static_if_const(stage('m)) = f
    let f : 'a @ 'm -> 'a @ 'n with stage('n) <= const_if_static(provenance('m)) = f
    ((Let f () ()
      ((ty
        (Constrained (Con int ())
         ((Submode (lower (Meet (Axis Stage (Var (Named m))) Portable))
           (upper (Axis Stage (Var (Named n)))))))))
      (Var f ())))
    |}];
  (* Each function is on its side of [<=], of a term on its axis. *)
  prog "let f : int with provenance('n) <= meet(provenance('m), gc) = f";
  prog "let f : int with static_if_const(stage('m)) <= provenance('n) = f";
  prog "let f : int with release(stage('m)) <= stage('n) = f";
  prog "let f : int with meet(stage('m), gc) <= stage('n) = f";
  prog "let f : int with static_if_const(stage('m)) <= stage('n) = f";
  prog "let f : int with meet('m, gc) <= 'n = f";
  prog "let f : int with meet(stage('m)) <= stage('n) = f";
  [%expect
    {|
    t.stag:1:17-59: `meet(...)` is only on the left of `<=`
    t.stag:1:17-61: `static_if_const(...)` is only on the right of `<=`
    t.stag:1:17-48: `release(...)` is on locality, but its term is on stage: as in `release(locality('m))`
    t.stag:1:17-49: `meet(...)` is on the axis of its mode gc, provenance, but its term is on stage: as in `meet(provenance('m), gc)`
    t.stag:1:17-56: `static_if_const(...)` is only on the right of `<=`
    t.stag:1:17-35: the variable in `meet(...)` names its axis, as in `meet(provenance('m), gc)`
    t.stag:1:31-32: expected `,`, found `)`
    |}]
;;

let%expect_test "meets of more than two terms" =
  print
    {|
let f : 'a @ 'm -> 'a @ 'n -> 'a @ 'k -> 'a @ 'o with meet('m, 'n, 'k) <= 'o = f
let f : 'a @ 'm -> 'a @ 'n -> 'a @ 'k -> 'a @ 'o with meet(stage('m), stage('n), stage('k), stage('o)) <= stage('o) = f
|};
  prog "let f : int with meet('m, 'n, 'k) <= 'o = f";
  prog
    "let f : int with meet(stage('m), stage('n), provenance('k)) <= stage('o) \
     = f";
  prog "let f : int with meet('m, 'n, gc) <= 'o = f";
  [%expect
    {|
    let f : 'a @ 'm -> 'a @ 'n -> 'a @ 'k -> 'a @ 'o with meet('m, 'n, 'k) <= 'o = f

    let f : 'a @ 'm -> 'a @ 'n -> 'a @ 'k -> 'a @ 'o
          with meet(stage('m), stage('n), stage('k), stage('o)) <= stage('o) =
      f
    ((Let f () ()
      ((ty
        (Constrained (Con int ())
         ((Submode
           (lower
            (Meet_terms
             (Meet_terms (Mode (Var (Named m))) (Mode (Var (Named n))))
             (Mode (Var (Named k)))))
           (upper (Mode (Var (Named o)))))))))
      (Var f ())))
    t.stag:1:17-72: `meet(...)` of terms meets variables on one axis, as in `meet(stage('m), stage('n))`, or on every axis, as in `meet('m, 'n) <= 'o`
    t.stag:1:17-39: `meet(...)` of terms meets variables on one axis, as in `meet(stage('m), stage('n))`, or on every axis, as in `meet('m, 'n) <= 'o`
    |}]
;;

let%expect_test "printing mode constraints" =
  print
    {|
let compose : ('b @ 'n -> 'c) -> ('a -> 'b @ 'm) -> 'a -> 'c with 'm <= 'n and portable <= 'm = fun f g x -> f (g x)
let f (x : int @ 'm with 'm <= portable) = x
|};
  print
    ~width:40
    {|
let compose : ('b @ 'n -> 'c) -> ('a -> 'b @ 'm) -> 'a -> 'c with 'm <= 'n and portable <= 'm = fun f g x -> f (g x)
|};
  [%expect
    {|
    let compose : ('b @ 'n -> 'c) -> ('a -> 'b @ 'm) -> 'a -> 'c
          with 'm <= 'n and portable <= 'm =
      fun f g x -> f (g x)

    let f (x : int @ 'm with 'm <= portable) = x
    let compose : ('b @ 'n -> 'c) ->
        ('a -> 'b @ 'm) ->
        'a ->
        'c
          with 'm <= 'n and portable <= 'm =
      fun f g x -> f (g x)
    |}]
;;

let%expect_test "modalities on type arguments" =
  ty "ptr[string @@ external]";
  ty "ptr[int * string @@ external]";
  ty "ptr[(int -> int) @@ external]";
  ty "ptr[int -> int @@ external]";
  ty "ptr[ptr[int @@ external] @@ external]";
  ty "ptr['a @@ 'm]";
  ty "ptr[string @@ gc external]";
  ty "ptr[string @@]";
  ty "string @@ external";
  prog "let f (x : string @@ external) = x";
  print
    "type t = { cell : ptr[(int -> int) @@ external]; pair : ptr[int * int @@ \
     external] }";
  [%expect
    {|
    (Con ptr ((Ty (Modality (Con string ()) (Atoms (External))))))
    (Con ptr
     ((Ty (Modality (Tuple ((Con int ()) (Con string ()))) (Atoms (External))))))
    (Con ptr
     ((Ty (Modality (Arrow (Con int ()) (Con int ())) (Atoms (External))))))
    (Con ptr
     ((Ty (Modality (Arrow (Con int ()) (Con int ())) (Atoms (External))))))
    (Con ptr
     ((Ty
       (Modality (Con ptr ((Ty (Modality (Con int ()) (Atoms (External))))))
        (Atoms (External))))))
    (Con ptr ((Ty (Modality (Var a) (Var (Named m))))))
    t.stag:1:17-25: `gc` and `external` are both provenance modes
    t.stag:1:13-14: expected a mode like `local`, or a mode variable like `'m`, found `]`
    t.stag:1:7-9: a modality (`@@`) is only written on a type argument, as in `ptr[t @@ external]`
    t.stag:1:18-20: expected `)` to close this `(` (opened at 1:6), found `@@`
    type t = {
      cell : ptr[(int -> int) @@ external];
      pair : ptr[int * int @@ external];
    }
    |}]
;;

let%expect_test "a locality with a mode variable" =
  ty "'a @ local 'm -> ('a @ local 'm -> int) @ regional 'n";
  ty "'a @ global _ -> 'a";
  prog "let f (x @ local 'm) : int @ global 'n = x";
  prog "type t['p : mode] = { f : string @ local 'p -> int }";
  print
    "type t['p : mode] = { f : string @ local 'p -> (int @ local 'p -> int) @ \
     global 'p }";
  ty "'a @ local 'm 'n -> 'a";
  ty "'a @ 'm local -> 'a";
  ty "'a @ portable 'm -> 'a";
  ty "'a @ local gc 'm -> 'a";
  ty "'a @ local local 'm -> 'a";
  ty "'a @ 'm external -> 'a";
  ty "'a @ local 'm external -> 'a";
  ty "'a @ local 'm global -> 'a";
  prog "let f (x : int @ 'm) : int @ 'n with local 'm <= 'n = x";
  prog
    "let f (x : int @ 'm) : int @ 'n with locality(local 'm) <= locality('n) = \
     x";
  [%expect
    {|
    (Arrow (Moded (Var a) (Var_at Local (Named m)))
     (Moded (Arrow (Moded (Var a) (Var_at Local (Named m))) (Con int ()))
      (Var_at Regional (Named n))))
    (Arrow (Moded (Var a) (Var_at Global Anonymous)) (Var a))
    ((Let f () ((x ((mode (Var_at Local (Named m))))))
      ((ty (Con int ())) (mode (Var_at Global (Named n)))) (Var x ())))
    ((Type
      ((name t) (params ((Mode p)))
       (kind
        (Record
         ((f
           (Arrow (Moded (Con string ()) (Var_at Local (Named p))) (Con int ())))))))))
    type t['p : mode] = {
      f : string @ local 'p -> (int @ local 'p -> int) @ global 'p;
    }
    t.stag:1:14-16: a mode has at most one mode variable
    t.stag:1:8-13: a locality comes before the mode variable, as in `local 'm`
    t.stag:1:14-16: only a locality may be written with a mode variable, as in `local 'm`: the variable gives the stage and provenance
    t.stag:1:14-16: only a locality may be written with a mode variable, as in `local 'm`: the variable gives the stage and provenance
    t.stag:1:11-16: `local` and `local` are both locality modes
    t.stag:1:8-16: the mode variable `'m` already gives the provenance
    t.stag:1:14-22: the mode variable `'m` already gives the provenance
    t.stag:1:14-20: a mode has at most one locality
    t.stag:1:37-51: a constraint relates whole variables or axes, as in `'m <= 'n` or `locality('m) <= locality('n)`: a locality with a variable, as in `local 'm`, is only the mode of a type or binding
    t.stag:1:37-71: a constraint relates whole variables or axes, as in `'m <= 'n` or `locality('m) <= locality('n)`: a locality with a variable, as in `local 'm`, is only the mode of a type or binding
    |}]
;;

let%expect_test "curried arrow mode syntax -> @(...)" =
  ty "string @ 'm0 -> @('m1) string @ _ -> bool";
  ty "'a @ 'm0 -> @('m1) 'b @ 'm2 -> @('m3) 'c -> 'd";
  ty "int * int @ local -> @(local external) int -> int";
  ty "(int -> @(local) int -> int) @ 'm0 -> int";
  print
    "module M : sig\n\
    \  val f : string @ 'm0 -> @('m1) string @ _ -> bool\n\
    \  val g : ('a @ 'm1 -> @(local) 'b -> 'c) @ 'm0 -> @('m2) 'a -> 'c\n\
     end = struct end";
  [%expect
    {|
    (Curried_arrow (Moded (Con string ()) (Var (Named m0))) (Var (Named m1))
     (Arrow (Moded (Con string ()) (Var Anonymous)) (Con bool ())))
    (Curried_arrow (Moded (Var a) (Var (Named m0))) (Var (Named m1))
     (Curried_arrow (Moded (Var b) (Var (Named m2))) (Var (Named m3))
      (Arrow (Var c) (Var d))))
    (Curried_arrow (Moded (Tuple ((Con int ()) (Con int ()))) (Atoms (Local)))
     (Atoms (Local External)) (Arrow (Con int ()) (Con int ())))
    (Arrow
     (Moded
      (Curried_arrow (Con int ()) (Atoms (Local))
       (Arrow (Con int ()) (Con int ())))
      (Var (Named m0)))
     (Con int ()))
    module M : sig
      val f : string @ 'm0 -> @('m1) string @ _ -> bool
      val g : ('a @ 'm1 -> @(local) 'b -> 'c) @ 'm0 -> @('m2) 'a -> 'c
    end = struct end
    |}]
;;

let%expect_test "exclave(...) and bounded modes" =
  ty "'a @ 'm -> option['a] @ exclave('m)";
  ty "option['a] @ 'm -> 'a @ (exclave('m) >= nonportable gc)";
  ty "option['a] @ ('m <= global) -> list['a] @ ('m >= gc)";
  ty "('a @ ('m <= regional >= portable) -> unit @ _) @ _ -> unit";
  ty "t @ (<= global) -> string @ (>= nonportable gc)";
  ty "t @ (_ <= global) -> t @ ((exclave('m) <= regional) >= gc)";
  ty "t @ (local 'm <= portable) -> t";
  ty "t @ exclave(local) -> t";
  ty "int -> @((exclave('m) >= gc)) int -> int";
  [%expect
    {|
    (Arrow (Moded (Var a) (Var (Named m)))
     (Moded (Con option ((Ty (Var a)))) (Exclave (Var (Named m)))))
    (Arrow (Moded (Con option ((Ty (Var a)))) (Var (Named m)))
     (Moded (Var a)
      (Bounded ((Exclave (Var (Named m)))) ((At_least (Nonportable Gc))))))
    (Arrow
     (Moded (Con option ((Ty (Var a))))
      (Bounded ((Var (Named m))) ((At_most (Global)))))
     (Moded (Con list ((Ty (Var a))))
      (Bounded ((Var (Named m))) ((At_least (Gc))))))
    (Arrow
     (Moded
      (Arrow
       (Moded (Var a)
        (Bounded ((Var (Named m))) ((At_most (Regional)) (At_least (Portable)))))
       (Moded (Con unit ()) (Var Anonymous)))
      (Var Anonymous))
     (Con unit ()))
    (Arrow (Moded (Con t ()) (Bounded () ((At_most (Global)))))
     (Moded (Con string ()) (Bounded () ((At_least (Nonportable Gc))))))
    (Arrow (Moded (Con t ()) (Bounded ((Var Anonymous)) ((At_most (Global)))))
     (Moded (Con t ())
      (Bounded ((Bounded ((Exclave (Var (Named m)))) ((At_most (Regional)))))
       ((At_least (Gc))))))
    (Arrow
     (Moded (Con t ())
      (Bounded ((Var_at Local (Named m))) ((At_most (Portable)))))
     (Con t ()))
    (Arrow (Moded (Con t ()) (Exclave (Atoms (Local)))) (Con t ()))
    (Curried_arrow (Con int ())
     (Bounded ((Exclave (Var (Named m)))) ((At_least (Gc))))
     (Arrow (Con int ()) (Con int ())))
    |}];
  ty "t @ ('m) -> t";
  ty "t @ ('m <=) -> t";
  ty "t @ ('m <= global global) -> t";
  ty "t @ ('m <= 'n) -> t";
  ty "t @ exclave 'm -> t";
  prog "let f (x : t with exclave('m) <= 'n) = x";
  prog "let f (x : t with ('m <= global) <= 'n) = x";
  ty "t @ (exclave('m) <= global >= gc) @@ exclave('m)";
  [%expect
    {|
    t.stag:1:7-8: expected `<=` or `>=`, found `)`
    t.stag:1:10-11: expected a mode like `global`, found `)`
    t.stag:1:18-24: `global` and `global` are both locality modes
    t.stag:1:11-13: expected a mode like `global`, found `'n`
    t.stag:1:4-11: unknown mode `exclave`, expected one of `const`, `portable`, `nonportable`, `static`, `gc`, `external`, `global`, `regional`, `local`, `writable`, `read_only`, `owned`, `borrowed`
    t.stag:1:18-35: `exclave(...)` and bounds like `('m <= global)` are only the mode of a function type's argument or result, as in `t @ 'm -> u @ exclave('m)`
    t.stag:1:18-38: `exclave(...)` and bounds like `('m <= global)` are only the mode of a function type's argument or result, as in `t @ 'm -> u @ exclave('m)`
    t.stag:1:4-33: a mode is only written on a function type's argument or result, as in `t @ local -> u`, or on an annotation, as in `(x : t @ local)`
    |}]
;;

let%expect_test "a curried arrow's brackets are its bounds'" =
  (* Each the same as its mode bracketed twice, which prints bracketed once. *)
  List.iter
    [ "int -> @('m >= gc) int -> int"
    ; "int -> @(('m >= gc)) int -> int"
    ; "int -> @(<= global) int -> int"
    ; "int -> @(exclave('m)) int -> int"
    ; "int -> @(exclave('m) >= nonportable gc) int -> int"
    ; "int -> @(local 'm <= portable >= gc) int -> int"
    ; "int -> @((exclave('m) <= regional) >= gc) int -> int"
    ; "int -> @(_ <= global) int -> int"
    ]
    ~f:ty;
  [%expect
    {|
    (Curried_arrow (Con int ()) (Bounded ((Var (Named m))) ((At_least (Gc))))
     (Arrow (Con int ()) (Con int ())))
    (Curried_arrow (Con int ()) (Bounded ((Var (Named m))) ((At_least (Gc))))
     (Arrow (Con int ()) (Con int ())))
    (Curried_arrow (Con int ()) (Bounded () ((At_most (Global))))
     (Arrow (Con int ()) (Con int ())))
    (Curried_arrow (Con int ()) (Exclave (Var (Named m)))
     (Arrow (Con int ()) (Con int ())))
    (Curried_arrow (Con int ())
     (Bounded ((Exclave (Var (Named m)))) ((At_least (Nonportable Gc))))
     (Arrow (Con int ()) (Con int ())))
    (Curried_arrow (Con int ())
     (Bounded ((Var_at Local (Named m))) ((At_most (Portable)) (At_least (Gc))))
     (Arrow (Con int ()) (Con int ())))
    (Curried_arrow (Con int ())
     (Bounded ((Bounded ((Exclave (Var (Named m)))) ((At_most (Regional)))))
      ((At_least (Gc))))
     (Arrow (Con int ()) (Con int ())))
    (Curried_arrow (Con int ()) (Bounded ((Var Anonymous)) ((At_most (Global))))
     (Arrow (Con int ()) (Con int ())))
    |}];
  (* Without bounds, as before. *)
  List.iter
    [ "int -> @('m) int -> int"
    ; "int -> @(local) int -> int"
    ; "int -> @(local 'm) int -> int"
    ; "int -> @(_) int -> int"
    ; "int -> @(local external) int -> int"
    ]
    ~f:ty;
  [%expect
    {|
    (Curried_arrow (Con int ()) (Var (Named m))
     (Arrow (Con int ()) (Con int ())))
    (Curried_arrow (Con int ()) (Atoms (Local))
     (Arrow (Con int ()) (Con int ())))
    (Curried_arrow (Con int ()) (Var_at Local (Named m))
     (Arrow (Con int ()) (Con int ())))
    (Curried_arrow (Con int ()) (Var Anonymous)
     (Arrow (Con int ()) (Con int ())))
    (Curried_arrow (Con int ()) (Atoms (Local External))
     (Arrow (Con int ()) (Con int ())))
    |}];
  List.iter
    [ "int -> @() int -> int"
    ; "int -> @('m <=) int -> int"
    ; "int -> @('m 'n) int -> int"
    ; "int -> @('m >= gc int -> int"
    ]
    ~f:ty;
  [%expect
    {|
    t.stag:1:9-10: expected a mode like `local`, or a mode variable like `'m`, found `)`
    t.stag:1:14-15: expected a mode like `global`, found `)`
    t.stag:1:12-14: a mode has at most one mode variable
    t.stag:1:18-21: unknown mode `int`, expected one of `const`, `portable`, `nonportable`, `static`, `gc`, `external`, `global`, `regional`, `local`, `writable`, `read_only`, `owned`, `borrowed`
    |}];
  print
    {|
module type S = sig
  val f : int -> @(('m >= gc)) int -> int
  val g : int @ 'm -> @(exclave('m) >= nonportable gc) int -> int
  val h : int -> @(<= global) int -> int
  val i : int -> @('m) int -> int
end
|};
  [%expect
    {|
    module type S = sig
      val f : int -> @('m >= gc) int -> int
      val g : int @ 'm -> @(exclave('m) >= nonportable gc) int -> int
      val h : int -> @(<= global) int -> int
      val i : int -> @('m) int -> int
    end
    |}]
;;

let%expect_test "printing exclave(...) and bounded modes" =
  print
    {|
module type S = sig
  val value_exn : option['a] @ 'm -> 'a @ (exclave('m) >= nonportable gc)
  val iter : ('a @ ('m <= regional >= portable) -> unit @ _) @ _ -> option['a] @ 'm -> unit @ _
  val to_string : t @ (<= global) -> string
end
|};
  [%expect
    {|
    module type S = sig
      val value_exn : option['a] @ 'm -> 'a @ (exclave('m) >= nonportable gc)
      val iter :
        ('a @ ('m <= regional >= portable) -> unit @ _) @ _ ->
        option['a] @ 'm ->
        unit @ _
      val to_string : t @ (<= global) -> string
    end
    |}]
;;

let%expect_test "exclave and default stay identifiers" =
  prog "let exclave = 1 let default = exclave";
  prog "let f exclave = exclave_ exclave";
  [%expect
    {|
    ((Let exclave () () () (Lit (Int 1)))
     (Let default () () () (Var exclave ())))
    ((Let f () ((exclave ())) () (Exclave (Var exclave ()))))
    |}]
;;

let%expect_test "inline mode variable bounds and projected joins" =
  List.iter
    [ "'a @ 'm[<= global] -> 'a @ 'm"
    ; "'a @ 'm[>= portable] -> 'a @ 'm"
    ; "'a @ 'm[<= global, >= portable] -> 'a @ 'm"
    ; "'a @ _[>= portable] -> 'b @ _[<= global]"
    ; "'a @ 'f -> list['b] @ 'xs -> list['c] @ 'out[>= gc, >= stage('f, 'xs)]"
    ; "'a @ 'm -> 'a @ 'n[<= 'm, >= stage('m)]"
    ; "t['a, 'm[<= global]] -> ptr[int @@ _[>= gc]] -> t['a, _[>= portable]]"
    ; "int -> @('m[<= global]) int -> int"
    ; "int -> @(_[>= gc]) int -> int"
    ]
    ~f:ty;
  [%expect
    {|
    (Arrow (Moded (Var a) (Var_bounded (Named m) ((At_most (Atoms (Global))))))
     (Moded (Var a) (Var (Named m))))
    (Arrow
     (Moded (Var a) (Var_bounded (Named m) ((At_least (Atoms (Portable))))))
     (Moded (Var a) (Var (Named m))))
    (Arrow
     (Moded (Var a)
      (Var_bounded (Named m)
       ((At_most (Atoms (Global))) (At_least (Atoms (Portable))))))
     (Moded (Var a) (Var (Named m))))
    (Arrow
     (Moded (Var a) (Var_bounded Anonymous ((At_least (Atoms (Portable))))))
     (Moded (Var b) (Var_bounded Anonymous ((At_most (Atoms (Global)))))))
    (Arrow (Moded (Var a) (Var (Named f)))
     (Arrow (Moded (Con list ((Ty (Var b)))) (Var (Named xs)))
      (Moded (Con list ((Ty (Var c))))
       (Var_bounded (Named out)
        ((At_least (Atoms (Gc))) (At_least (Axis Stage ((Named f) (Named xs)))))))))
    (Arrow (Moded (Var a) (Var (Named m)))
     (Moded (Var a)
      (Var_bounded (Named n)
       ((At_most (Var (Named m))) (At_least (Axis Stage ((Named m))))))))
    (Arrow
     (Con t
      ((Ty (Var a)) (Mode (Var_bounded (Named m) ((At_most (Atoms (Global))))))))
     (Arrow
      (Con ptr
       ((Ty
         (Modality (Con int ())
          (Var_bounded Anonymous ((At_least (Atoms (Gc)))))))))
      (Con t
       ((Ty (Var a))
        (Mode (Var_bounded Anonymous ((At_least (Atoms (Portable))))))))))
    (Curried_arrow (Con int ())
     (Var_bounded (Named m) ((At_most (Atoms (Global)))))
     (Arrow (Con int ()) (Con int ())))
    (Curried_arrow (Con int ()) (Var_bounded Anonymous ((At_least (Atoms (Gc)))))
     (Arrow (Con int ()) (Con int ())))
    |}];
  List.iter
    [ "module type S = sig val f : 'a @ 'f -> 'b @ 'xs -> 'c @ 'out with \
       stage('f, 'xs) <= stage('out) end"
    ; "module type S = sig val f : 'a @ 'f -> 'b @ 'xs -> 'c @ 'out with \
       release(locality('f, 'xs)) <= locality('out) end"
    ; "module type S = sig val f : 'a @ 'f -> 'b @ 'xs -> 'c @ 'out with \
       meet(stage('f, 'xs), portable) <= stage('out) end"
    ]
    ~f:prog;
  [%expect
    {|
    ((Module_type S
      (Sig
       ((Val (name f)
         (ty
          (Constrained
           (Arrow (Moded (Var a) (Var (Named f)))
            (Arrow (Moded (Var b) (Var (Named xs)))
             (Moded (Var c) (Var (Named out)))))
           ((Submode (lower (Axis_join Stage ((Var (Named f)) (Var (Named xs)))))
             (upper (Axis Stage (Var (Named out)))))))))))))
    ((Module_type S
      (Sig
       ((Val (name f)
         (ty
          (Constrained
           (Arrow (Moded (Var a) (Var (Named f)))
            (Arrow (Moded (Var b) (Var (Named xs)))
             (Moded (Var c) (Var (Named out)))))
           ((Submode
             (lower
              (Release (Axis_join Locality ((Var (Named f)) (Var (Named xs))))))
             (upper (Axis Locality (Var (Named out)))))))))))))
    ((Module_type S
      (Sig
       ((Val (name f)
         (ty
          (Constrained
           (Arrow (Moded (Var a) (Var (Named f)))
            (Arrow (Moded (Var b) (Var (Named xs)))
             (Moded (Var c) (Var (Named out)))))
           ((Submode
             (lower
              (Meet (Axis_join Stage ((Var (Named f)) (Var (Named xs))))
               Portable))
             (upper (Axis Stage (Var (Named out)))))))))))))
    |}];
  prog "let f (x @ 'm[<= global]) = (x @ _[>= portable])";
  prog "let g (x @ 'm) = f (x @ 'm) [@nontail]";
  prog "let h (x : 'a @ 'm[<= global]) : 'a @ 'm = x [@@warning \"-all\"]";
  print
    {|
module type S = sig
  val f : 'a @ 'm[<= global, >= portable] -> 'a @ 'm
  val map : ('a @ ('m0 <= regional >= portable) -> 'b @ ('m1 <= global)) @ _ -> list['a] @ 'm0 -> list['b] @ 'm1[>= gc, >= stage('m0)]
  val join : 'a @ 'm0 -> 'b @ 'm1 -> 'c @ 'm2 with stage('m0, 'm1) <= stage('m2) and release(locality('m0, 'm1)) <= locality('m2)
end
|};
  [%expect
    {|
    ((Let f ()
      ((x ((mode (Var_bounded (Named m) ((At_most (Atoms (Global))))))))) ()
      (Var x ((mode (Var_bounded Anonymous ((At_least (Atoms (Portable))))))))))
    ((Let g () ((x ((mode (Var (Named m)))))) ()
      (Nontail (App (Var f ()) (Var x ((mode (Var (Named m)))))))))
    ((Attributed
      (Let h ()
       ((x
         ((ty (Var a))
          (mode (Var_bounded (Named m) ((At_most (Atoms (Global)))))))))
       ((ty (Var a)) (mode (Var (Named m)))) (Var x ()))
      ((name warning) (payload (-all)))))
    module type S = sig
      val f : 'a @ 'm[<= global, >= portable] -> 'a @ 'm
      val map :
        ('a @ ('m0 <= regional >= portable) -> 'b @ ('m1 <= global)) @ _ ->
        list['a] @ 'm0 ->
        list['b] @ 'm1[>= gc, >= stage('m0)]
      val join :
        'a @ 'm0 -> 'b @ 'm1 -> 'c @ 'm2
          with stage('m0, 'm1) <= stage('m2)
          and release(locality('m0, 'm1)) <= locality('m2)
    end
    |}];
  List.iter
    [ "'a @ 'm[] -> int"
    ; "'a @ 'm[<= global >= portable] -> int"
    ; "'a @ 'm[<= _] -> int"
    ; "'a @ 'm[>= stage(_)] -> int"
    ; "'a @ 'm[<= stage('a, 'b)] -> int"
    ; "'a @ local 'm[<= global] -> int"
    ]
    ~f:ty;
  List.iter
    [ "module type S = sig val f : 'a @ 'm -> int with 'm[<= global] <= 'n end"
    ; "module type S = sig val f : 'a @ 'm -> int with stage('m[<= global]) <= \
       stage('n) end"
    ; "module type S = sig val f : 'a @ 'm -> 'b @ 'n -> 'c @ 'o with \
       stage('o) <= stage('m, 'n) end"
    ]
    ~f:prog;
  [%expect
    {|
    t.stag:1:8-9: inline mode bounds `[...]` must contain at least one bound, as in `'m[<= global]` or `'m[>= portable]`
    t.stag:1:18-19: inline mode bounds are separated by `,`, as in `'m[<= global, >= portable]`
    t.stag:1:11-12: cannot use `_` as an inline mode bound target: name the mode variable, like `<= 'm`
    t.stag:1:17-18: cannot use `_` as an inline mode bound target: name the mode variable, like `'m`
    t.stag:1:16-17: a projected join `stage(...)` can only be used with `>=`, not `<=`
    t.stag:1:13-14: inline mode bounds `[...]` cannot be attached to a locality-qualified mode variable like `local 'm[...]`: write `'m[...]` on a bare mode variable or use a `with` clause
    t.stag:1:48-67: inline mode variable bounds like `'m[<= global]` are written on a type or binding, not inside a `with` constraint
    t.stag:1:48-81: inline mode variable bounds like `'m[<= global]` are written on a type or binding, not inside a `with` constraint
    t.stag:1:63-89: a projected join `stage(...)` is only on the left of `<=`
    |}]
;;
