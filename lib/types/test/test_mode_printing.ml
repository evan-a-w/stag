open! Import
module Mode_printing = Stag_types.Mode_printing
module Curried_capture = Stag_types.Curried_capture

let ok_exn = function
  | Ok () -> ()
  | Error err -> raise_s [%message "mode error" (err : Mode.Error.t)]
;;

let%expect_test "settle marks weak when an internal meet node has an outer \
                 constraint"
  =
  let ids = Mode.Id_source.create () in
  let reason = Mode.Reason.create "test" in
  let outer = Mode.Var.create ids ~rank:0 in
  let a = Mode.Var.create ids ~rank:1 in
  let b = Mode.Var.create ids ~rank:1 in
  let internal = Mode.Var.create ids ~rank:1 in
  ok_exn (Mode.Var.submode_meets_on a b internal Locality reason);
  ok_exn (Mode.Var.submode_on internal outer Locality reason);
  Mode.Var.generalize [ a; b ] ~rank:0;
  let mp = Mode_printing.create () in
  Mode_printing.count mp a ~side:`Arg ~reads_access:true ~polarity:Invariant;
  Mode_printing.count mp b ~side:`Arg ~reads_access:true ~polarity:Invariant;
  Mode_printing.settle mp;
  print_s
    [%message
      "with outer constraint on internal meet node"
        ~a_has_outer:
          (Mode.Var.Node.has_outer_constraint (Mode.Var.node a Locality) : bool)
        ~b_has_outer:
          (Mode.Var.Node.has_outer_constraint (Mode.Var.node b Locality) : bool)
        ~internal_has_outer:
          (Mode.Var.Node.has_outer_constraint (Mode.Var.node internal Locality)
           : bool)
        ~weak:(Mode_printing.weak mp : bool)];
  [%expect
    {|
    ("with outer constraint on internal meet node" (a_has_outer false)
     (b_has_outer false) (internal_has_outer true) (weak true))
    |}];
  (* Control: without the outer constraint, the printed scheme is not weak. *)
  let a2 = Mode.Var.create ids ~rank:1 in
  let b2 = Mode.Var.create ids ~rank:1 in
  let internal2 = Mode.Var.create ids ~rank:1 in
  ok_exn (Mode.Var.submode_meets_on a2 b2 internal2 Locality reason);
  Mode.Var.generalize [ a2; b2 ] ~rank:0;
  let mp2 = Mode_printing.create () in
  Mode_printing.count mp2 a2 ~side:`Arg ~reads_access:true ~polarity:Invariant;
  Mode_printing.count mp2 b2 ~side:`Arg ~reads_access:true ~polarity:Invariant;
  Mode_printing.settle mp2;
  print_s
    [%message "without outer constraint" ~weak:(Mode_printing.weak mp2 : bool)];
  [%expect {| ("without outer constraint" (weak false)) |}]
;;

(* A type's mode variables, constrained before they are generalized, printed as
   a [val] of an interface ([polar]) and as one of a module type. *)
module Scheme = struct
  let ids = Mode.Id_source.create ()
  let reason = Mode.Reason.create "test"
  let vars = Queue.create ()

  let var () =
    let var = Mode.Var.create ids ~rank:1 in
    Queue.enqueue vars var;
    var
  ;;

  let weak () = Mode.Var.create ids ~rank:0

  let arrow ?(curry = Arrow_modes.default_curry) arg a res b =
    Type.TArrow
      ( a
      , b
      , { arg = Arrow_modes.Side.Var arg
        ; res = Arrow_modes.Side.Var res
        ; curry
        } )
  ;;

  let ( <= ) a b = ok_exn (Mode.Var.submode a b reason)
  let relate a m b = ok_exn (Mode.Var.relate a m b reason)

  (* On every axis but locality, as is; on locality, through [locality]. *)
  let via locality a b =
    List.iter Mode.Axis.Any.all ~f:(fun axis ->
      match axis with
      | T Locality -> relate a locality b
      | _ -> relate a (Mode.Morphism.identity axis) b)
  ;;

  let regional = Mode.Morphism.meet_with (T Locality) 1
  let at_most var axis point = ok_exn (Mode.Var.at_most var axis point reason)
  let at_least var axis point = ok_exn (Mode.Var.at_least var axis point reason)

  let print ty =
    Mode.Var.generalize (Queue.to_list vars) ~rank:0;
    Queue.clear vars;
    let render ~polar =
      let printer = Type.Printer.create ~modes:true ~signature:true ~polar () in
      let line = Type.Printer.ty printer ty in
      line ^ Type.Printer.where printer
    in
    print_endline ("polar: " ^ render ~polar:true);
    print_endline ("exact: " ^ render ~polar:false)
  ;;
end

open Scheme

let%expect_test "an argument bounded only from above is written inline" =
  let a = var () in
  let r = var () in
  at_most a Locality Global;
  print (arrow a Type.string r Type.int);
  [%expect
    {|
    polar: string @ (<= global) -> int @ _
    exact: string @ (<= global) -> int @ _
    |}]
;;

let%expect_test "a result bounded from below only by the default is unwritten \
                 when polar"
  =
  let a = var () in
  let r = var () in
  at_least r Stage Nonportable;
  at_least r Provenance Gc;
  print (arrow a Type.int r Type.string);
  [%expect
    {|
    polar: int @ _ -> string
    exact: int @ _ -> string @ (>= nonportable gc)
    |}]
;;

let%expect_test "a result bounded from below by a non-default point" =
  let a = var () in
  let r = var () in
  at_least r Provenance Gc;
  print (arrow a Type.int r Type.string);
  [%expect
    {|
    polar: int @ _ -> string @ (>= gc)
    exact: int @ _ -> string @ (>= gc)
    |}]
;;

let%expect_test "a result bounded by its argument alone" =
  let a = var () in
  let r = var () in
  a <= r;
  print (arrow a Type.string r Type.string);
  [%expect
    {|
    polar: string @ 'm0 -> string @ ('m0 >= portable)
    exact: string @ 'm0 -> string @ ('m0 >= portable)
    |}]
;;

let%expect_test "a result bounded by its argument released" =
  let a = var () in
  let r = var () in
  via Mode.Morphism.release a r;
  print (arrow a Type.string r Type.string);
  [%expect
    {|
    polar: string @ 'm0 -> string @ exclave('m0)
    exact: string @ 'm0 -> string @ exclave('m0)
    |}];
  let a = var () in
  let r = var () in
  via Mode.Morphism.release a r;
  at_least r Stage Nonportable;
  at_least r Provenance Gc;
  print (arrow a Type.string r Type.string);
  [%expect
    {|
    polar: string @ 'm0 -> string @ (exclave('m0) >= nonportable gc)
    exact: string @ 'm0 -> string @ (exclave('m0) >= nonportable gc)
    |}]
;;

let%expect_test "a result bounded by its argument and a point" =
  let a = var () in
  let r = var () in
  a <= r;
  at_least r Provenance Gc;
  at_most a Locality Global;
  print (arrow a Type.string r Type.string);
  [%expect
    {|
    polar: string @ 'm0 -> string @ ('m0 >= gc) with 'm0 <= global
    exact: string @ 'm0 -> string @ ('m0 >= gc) with 'm0 <= global
    |}]
;;

let%expect_test "a callback's argument bounded by an argument met with \
                 regional, and from below"
  =
  (* [('a @ 'v -> unit) -> 'a @ 'm -> unit] with
     [meet(locality('m), regional) <= locality('v)] and [portable <= 'v]. *)
  let f = var () in
  let v = var () in
  let u = var () in
  let m = var () in
  let r = var () in
  via regional m v;
  at_least v Stage Portable;
  print
    (arrow
       f
       (arrow v Type.string u Type.unit)
       (var ())
       (arrow m Type.string r Type.unit));
  [%expect
    {|
    polar: (string @ ('m0 <= regional >= portable) -> unit @ _) @ _ -> (string @ 'm0 -> unit @ _) @ _
    exact: (string @ ('m0 <= regional >= portable) -> unit @ _) @ _ -> (string @ 'm0 -> unit @ _) @ _
    |}]
;;

let%expect_test "an argument bounded by another and a point" =
  (* [string @ 'v -> (string @ 'm -> unit)] with ['v <= 'm] and ['v <= global]:
     ['v] is contravariant, ['m] a callback's argument, covariant... *)
  let v = var () in
  let g = var () in
  let m = var () in
  let u = var () in
  v <= m;
  at_most v Locality Global;
  print
    (arrow
       v
       Type.string
       (var ())
       (arrow g (arrow m Type.string u Type.unit) (var ()) Type.unit));
  [%expect
    {|
    polar: string @ 'm0 -> ((string @ 'm0 -> unit @ _) @ _ -> unit @ _) @ _ with 'm0 <= global
    exact: string @ ('m0 <= global) -> ((string @ 'm0 -> unit @ _) @ _ -> unit @ _) @ _
    |}]
;;

let%expect_test "arguments joined into a result stay apart, as match_value \
                 takes no join"
  =
  (* [Option.value]: ['a <= 'r] and ['b <= 'r], released on locality. *)
  let a = var () in
  let b = var () in
  let r = var () in
  let c = var () in
  via Mode.Morphism.release a r;
  via Mode.Morphism.release b r;
  print (arrow a Type.string c (arrow b Type.string r Type.string));
  [%expect
    {|
    polar: string @ 'm0 -> (string @ 'm1 -> string @ 'm2) @ _ with 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm1 <= 'm2 and release(locality('m1)) <= locality('m2)
    exact: string @ 'm0 -> (string @ 'm1 -> string @ 'm2) @ _ with 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm1 <= 'm2 and release(locality('m1)) <= locality('m2)
    |}]
;;

let%expect_test "arguments bounded by different points are not one" =
  let a = var () in
  let b = var () in
  let r = var () in
  let c = var () in
  a <= r;
  b <= r;
  at_most a Locality Global;
  print (arrow a Type.string c (arrow b Type.string r Type.string));
  [%expect
    {|
    polar: string @ ('m0 <= global) -> (string @ 'm0 -> string @ 'm0) @ _
    exact: string @ ('m0 <= global) -> (string @ 'm1 -> string @ 'm0) @ _ with 'm1 <= 'm0
    |}]
;;

let%expect_test "arguments joined into a result through different functions \
                 are not one"
  =
  let a = var () in
  let b = var () in
  let r = var () in
  let c = var () in
  a <= r;
  via Mode.Morphism.release b r;
  print (arrow a Type.string c (arrow b Type.string r Type.string));
  [%expect
    {|
    polar: string @ 'm0 -> (string @ 'm1 -> string @ 'm0) @ _ with 'm1 <= 'm0 and release(locality('m1)) <= locality('m0)
    exact: string @ 'm0 -> (string @ 'm1 -> string @ 'm2) @ _ with 'm0 <= 'm2 and 'm1 <= 'm2 and release(locality('m1)) <= locality('m2)
    |}]
;;

let%expect_test "an argument also bounding another result is not merged" =
  let a = var () in
  let b = var () in
  let r = var () in
  let c = var () in
  a <= r;
  b <= r;
  a <= c;
  print (arrow a Type.string c (arrow b Type.string r Type.string));
  [%expect
    {|
    polar: string @ 'm0 -> (string @ 'm1 -> string @ 'm1) @ ('m0 >= portable) with 'm0 <= 'm1
    exact: string @ 'm0 -> (string @ 'm1 -> string @ 'm2) @ ('m0 >= portable) with 'm0 <= 'm2 and 'm1 <= 'm2
    |}]
;;

let%expect_test "a variable both an argument and a result stays named" =
  let m = var () in
  at_most m Locality Global;
  print (arrow m Type.string m Type.string);
  [%expect
    {|
    polar: string @ 'm0 -> string @ 'm0 with 'm0 <= global
    exact: string @ 'm0 -> string @ 'm0 with 'm0 <= global
    |}]
;;

let%expect_test "a weak variable stays named" =
  let a = weak () in
  let r = var () in
  at_most a Locality Global;
  a <= r;
  print (arrow a Type.string r Type.string);
  [%expect
    {|
    polar: string @ '_m0 -> string @ 'm1 with '_m0 <= 'm1 and '_m0 <= global
    exact: string @ '_m0 -> string @ 'm1 with '_m0 <= 'm1 and '_m0 <= global
    |}]
;;

let%expect_test "a relation no inline mode writes stays in [with]" =
  let a = var () in
  let r = var () in
  via Mode.Morphism.release a r;
  relate r Mode.Morphism.const_is_static a;
  print (arrow a Type.string r Type.string);
  [%expect
    {|
    polar: string @ 'm0 -> string @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and provenance('m1) <= static_if_const(stage('m0))
    exact: string @ 'm0 -> string @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and provenance('m1) <= static_if_const(stage('m0))
    |}];
  (* Only some axes. *)
  let a = var () in
  let r = var () in
  ok_exn (Mode.Var.submode_on a r Stage reason);
  print (arrow a Type.string r Type.string);
  [%expect
    {|
    polar: string @ 'm0 -> string @ 'm1 with stage('m0) <= stage('m1)
    exact: string @ 'm0 -> string @ 'm1 with stage('m0) <= stage('m1)
    |}]
;;

(* A curried arrow's result written without a mode reads back as the partial
   application holding the arguments before it ([Curried_capture]), with the
   curry [Curried_capture.unwritten_curry] gives: of an argument not known, an
   unbounded one. A function value's curry isn't that, so its mode is written.
   Programs returning function values are in test_interface_round_trip.ml. *)
let function_value = Type.TArrow (Type.int, Type.int, Arrow_modes.default)

(* A function value's curry, as [Type_env] gives a function returning one. *)
let value_curry : Arrow_modes.Side.t = Fixed Arrow_modes.default_curry_const

let%expect_test "a function value result bounded from below by the default" =
  let a = var () in
  let r = var () in
  at_least r Stage Nonportable;
  at_least r Provenance Gc;
  print (arrow ~curry:value_curry a Type.int r function_value);
  [%expect
    {|
    polar: int @ _ -> (int -> int) @ global
    exact: int @ _ -> (int -> int) @ (>= nonportable gc)
    |}]
;;

let%expect_test "a function value result fixed at the default" =
  let a = var () in
  let r = var () in
  at_least r Stage Nonportable;
  at_least r Provenance Gc;
  at_most r Stage Nonportable;
  at_most r Provenance Gc;
  at_most r Locality Global;
  at_most r Access Writable;
  print (arrow ~curry:value_curry a Type.int r function_value);
  [%expect
    {|
    polar: int @ _ -> (int -> int) @ global
    exact: int @ _ -> (int -> int) @ global
    |}]
;;

let%expect_test "a function value result returned by a function of two \
                 arguments"
  =
  let a = var () in
  let b = var () in
  let partial = var () in
  let r = var () in
  ok_exn (Curried_capture.constrain partial ~captured:[ Var a ] reason);
  at_least r Stage Nonportable;
  at_least r Provenance Gc;
  print
    (arrow
       ~curry:(Fixed { Arrow_modes.default_const with locality = Local })
       a
       Type.int
       partial
       (arrow ~curry:value_curry b Type.int r function_value));
  [%expect
    {|
    polar: int @ _ -> int @ _ -> (int -> int) @ global
    exact: int @ _ -> int @ _ -> (int -> int) @ (>= nonportable gc)
    |}]
;;

let%expect_test "a partial application result is written without a mode only \
                 with the curry it reads back with"
  =
  let print_with ~curry =
    let a = var () in
    let partial = var () in
    ok_exn (Curried_capture.constrain partial ~captured:[ Var a ] reason);
    print
      (arrow
         ~curry:(Fixed { Arrow_modes.default_const with locality = curry })
         a
         Type.int
         partial
         (arrow (var ()) Type.int (var ()) Type.int))
  in
  print_with ~curry:Local;
  print_with ~curry:Regional;
  [%expect
    {|
    polar: int @ _ -> int @ _ -> int @ _
    exact: int @ _ -> int @ _ -> int @ _
    polar: int @ 'm0 -> (int @ _ -> int @ _) @ 'm1 with stage('m0) <= stage('m1) and provenance('m0) <= provenance('m1) and release(locality('m0)) <= locality('m1) and gc <= 'm1
    exact: int @ 'm0 -> (int @ _ -> int @ _) @ 'm1 with stage('m0) <= stage('m1) and provenance('m0) <= provenance('m1) and release(locality('m0)) <= locality('m1) and gc <= 'm1
    |}]
;;

let%expect_test "a non-bare curried arrow result keeps its mode even when \
                 curry is unconstrained"
  =
  let a = var () in
  let r = var () in
  at_least r Stage Nonportable;
  at_least r Provenance Gc;
  print (arrow ~curry:(Var (var ())) a Type.int r function_value);
  [%expect
    {|
    polar: int @ _ -> (int -> int) @ global
    exact: int @ _ -> @(>= nonportable gc) int -> int
    |}]
;;

let%expect_test "a tail-called callback prints as -> @(_) unless another \
                 variable constrains its curry"
  =
  let mk_cb () =
    let a = var () in
    let b = var () in
    let res = var () in
    let out = var () in
    let curry = var () in
    ok_exn (Mode.Var.submode_on res curry Locality reason);
    let inner = arrow b Type.string out Type.int in
    let cb = arrow ~curry:(Var curry) a Type.string res inner in
    cb, res, curry
  in
  let cb, _, _ = mk_cb () in
  print (arrow (var ()) cb (var ()) Type.int);
  let cb1, res1, curry1 = mk_cb () in
  let cb2, res2, curry2 = mk_cb () in
  ok_exn (Mode.Var.submode_on res1 curry2 Locality reason);
  ok_exn (Mode.Var.submode_on res2 curry1 Locality reason);
  print (arrow (var ()) cb1 (var ()) (arrow (var ()) cb2 (var ()) Type.int));
  [%expect
    {|
    polar: (string @ _ -> @(_) string @ _ -> int @ _) @ _ -> int @ _
    exact: (string @ _ -> @(_) string @ _ -> int @ _) @ _ -> int @ _
    polar: (string @ _ -> (string @ _ -> int @ _) @ (<= regional)) @ _ -> ((string @ _ -> (string @ _ -> int @ _) @ (<= regional)) @ _ -> int @ _) @ _
    exact: (string @ _ -> (string @ _ -> int @ _) @ (<= regional)) @ _ -> ((string @ _ -> (string @ _ -> int @ _) @ (<= regional)) @ _ -> int @ _) @ _
    |}]
;;
