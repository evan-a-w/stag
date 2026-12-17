open! Import
module Mode_printing = Stag_types.Mode_printing
module Curried_capture = Stag_types.Curried_capture
module Variance = Stag_types.Variance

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
  Mode_printing.count
    mp
    a
    ~side:`Arg
    ~reads_access:true
    ~polarity:Invariant
    ~bindable:true;
  Mode_printing.count
    mp
    b
    ~side:`Arg
    ~reads_access:true
    ~polarity:Invariant
    ~bindable:true;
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
  Mode_printing.count
    mp2
    a2
    ~side:`Arg
    ~reads_access:true
    ~polarity:Invariant
    ~bindable:true;
  Mode_printing.count
    mp2
    b2
    ~side:`Arg
    ~reads_access:true
    ~polarity:Invariant
    ~bindable:true;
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
    polar: string @ _[<= global] -> int @ _
    exact: string @ _[<= global] -> int @ _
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
    exact: int @ _ -> string @ _[>= nonportable gc]
    |}]
;;

let%expect_test "a result bounded from below by a non-default point" =
  let a = var () in
  let r = var () in
  at_least r Provenance Gc;
  print (arrow a Type.int r Type.string);
  [%expect
    {|
    polar: int @ _ -> string @ _[>= gc]
    exact: int @ _ -> string @ _[>= gc]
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
    polar: string @ 'm0[<= global] -> string @ ('m0 >= gc)
    exact: string @ 'm0[<= global] -> string @ ('m0 >= gc)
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
    polar: string @ 'm0[<= global] -> ((string @ 'm0 -> unit @ _) @ _ -> unit @ _) @ _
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
    polar: string @ 'm0 -> (string @ 'm1 -> string @ 'm2[>= 'm0, >= 'm1]) @ _ with release(locality('m0, 'm1)) <= locality('m2)
    exact: string @ 'm0 -> (string @ 'm1 -> string @ 'm2[>= 'm0, >= 'm1]) @ _ with release(locality('m0, 'm1)) <= locality('m2)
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
    exact: string @ ('m0 <= global) -> (string @ 'm1 -> string @ 'm0[>= 'm1]) @ _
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
    exact: string @ 'm0 -> (string @ 'm1 -> string @ 'm2[>= 'm0, >= 'm1]) @ _ with release(locality('m1)) <= locality('m2)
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
    polar: string @ 'm0 -> (string @ 'm1[>= 'm0] -> string @ 'm1) @ ('m0 >= portable)
    exact: string @ 'm0 -> (string @ 'm1 -> string @ _[>= 'm0, >= 'm1]) @ ('m0 >= portable)
    |}]
;;

let%expect_test "a variable both an argument and a result stays named" =
  let m = var () in
  at_most m Locality Global;
  print (arrow m Type.string m Type.string);
  [%expect
    {|
    polar: string @ 'm0[<= global] -> string @ 'm0
    exact: string @ 'm0[<= global] -> string @ 'm0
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
    polar: string @ '_m0[<= global] -> string @ _[>= '_m0]
    exact: string @ '_m0[<= global] -> string @ _[>= '_m0]
    |}]
;;

let%expect_test "a relation no inline mode writes stays in [with]" =
  (* [r -> a] is a covariant-to-contravariant edge, so polar submoding drops it
     while exact printing keeps it. *)
  let a = var () in
  let r = var () in
  via Mode.Morphism.release a r;
  relate r Mode.Morphism.const_is_static a;
  print (arrow a Type.string r Type.string);
  [%expect
    {|
    polar: string @ 'm0 -> string @ exclave('m0)
    exact: string @ 'm0 -> string @ 'm1[>= 'm0] with release(locality('m0)) <= locality('m1) and provenance('m1) <= static_if_const(stage('m0))
    |}];
  (* [a -> r] is contravariant-to-covariant, so even polar printing keeps it. *)
  let a = var () in
  let r = var () in
  via Mode.Morphism.release a r;
  relate a Mode.Morphism.runtime_is_gc r;
  print (arrow a Type.string r Type.string);
  [%expect
    {|
    polar: string @ 'm0 -> string @ 'm1[>= 'm0] with stage('m0) <= const_if_static(provenance('m1)) and release(locality('m0)) <= locality('m1)
    exact: string @ 'm0 -> string @ 'm1[>= 'm0] with stage('m0) <= const_if_static(provenance('m1)) and release(locality('m0)) <= locality('m1)
    |}];
  (* Only some axes. *)
  let a = var () in
  let r = var () in
  ok_exn (Mode.Var.submode_on a r Stage reason);
  print (arrow a Type.string r Type.string);
  [%expect
    {|
    polar: string @ 'm0 -> string @ _[>= stage('m0)]
    exact: string @ 'm0 -> string @ _[>= stage('m0)]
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
    exact: int @ _ -> (int -> int) @ _[>= nonportable gc]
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
    exact: int @ _ -> (int -> int) @ _[<= global gc writable, >= nonportable gc]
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
    exact: int @ _ -> int @ _ -> (int -> int) @ _[>= nonportable gc]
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
    polar: int @ 'm0 -> (int @ _ -> int @ _) @ 'm1[>= gc, >= stage('m0), >= provenance('m0)] with release(locality('m0)) <= locality('m1)
    exact: int @ 'm0 -> (int @ _ -> int @ _) @ 'm1[>= gc, >= stage('m0), >= provenance('m0)] with release(locality('m0)) <= locality('m1)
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
    exact: int @ _ -> @(_[>= nonportable gc]) int -> int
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
    polar: (string @ _ -> (string @ _ -> int @ _) @ _[<= regional]) @ _ -> ((string @ _ -> (string @ _ -> int @ _) @ _[<= regional]) @ _ -> int @ _) @ _
    exact: (string @ _ -> (string @ _ -> int @ _) @ _[<= regional]) @ _ -> ((string @ _ -> (string @ _ -> int @ _) @ _[<= regional]) @ _ -> int @ _) @ _
    |}]
;;

(* Checks whether scheme [from_scheme] is a polar submode of [to_scheme] via
   [Mode.Var.Generality]: every valid assignment to [to_scheme]'s variables has
   a valid witness assignment to [from_scheme]'s variables respecting
   [polarities]. *)
let polar_submode
  ~(polarities : Variance.t list)
  ~(from_scheme : Mode.Var.t list -> unit)
  ~(to_scheme : Mode.Var.t list -> unit)
  =
  let ids = Mode.Id_source.create () in
  let n = List.length polarities in
  let to_vars = List.init n ~f:(fun _ -> Mode.Var.create ids ~rank:1) in
  to_scheme to_vars;
  let taken = Mode.Var.Generality.take to_vars ~rank:1 in
  let from_vars = List.init n ~f:(fun _ -> Mode.Var.create ids ~rank:1) in
  from_scheme from_vars;
  let sub_res =
    List.fold_result
      (List.zip_exn polarities (List.zip_exn from_vars to_vars))
      ~init:()
      ~f:(fun () (pol, (f, t)) ->
        match pol with
        | Variance.Covariant -> Mode.Var.submode f t reason
        | Contravariant -> Mode.Var.submode t f reason
        | Invariant -> Mode.Var.equate f t reason
        | Bivariant -> Ok ())
  in
  match sub_res with
  | Error _ -> false
  | Ok () -> Result.is_ok (Mode.Var.Generality.check taken)
;;

let check_equiv ~polarities ~orig ~simp =
  let orig_le_simp =
    polar_submode ~polarities ~from_scheme:orig ~to_scheme:simp
  in
  let simp_le_orig =
    polar_submode ~polarities ~from_scheme:simp ~to_scheme:orig
  in
  print_s [%message (orig_le_simp : bool) (simp_le_orig : bool)]
;;

let%expect_test "polar Rule A: input lower bound dropped when absorbed by \
                 result floor (List.last)"
  =
  let m0 = var () in
  let m1 = var () in
  at_least m0 Stage Portable;
  via Mode.Morphism.release m0 m1;
  print (arrow m0 Type.string m1 Type.string);
  check_equiv
    ~polarities:[ Contravariant; Covariant ]
    ~orig:(function
      | [ m0; m1 ] ->
        at_least m0 Stage Portable;
        at_least m1 Stage Portable;
        via Mode.Morphism.release m0 m1
      | _ -> assert false)
    ~simp:(function
      | [ m0; m1 ] ->
        at_least m1 Stage Portable;
        via Mode.Morphism.release m0 m1
      | _ -> assert false);
  [%expect
    {|
    polar: string @ 'm0 -> string @ exclave('m0)
    exact: string @ 'm0[>= portable] -> string @ exclave('m0)
    ((orig_le_simp true) (simp_le_orig true))
    |}]
;;

let%expect_test "polar Rule A: List.exists callback bound dropped, list bound \
                 transferred to predicate arg (with soundness counterexample)"
  =
  let m0 = var () in
  let m1 = var () in
  let m2 = var () in
  let m3 = var () in
  let m4 = var () in
  at_least m0 Stage Portable;
  at_least m1 Stage Portable;
  via regional m1 m2;
  print
    (arrow
       m0
       (arrow m2 Type.string m3 Type.bool)
       (var ())
       (arrow m1 Type.string m4 Type.bool));
  (* Sound simplification: drop [portable <= m0] and transfer [portable <= m1]
     to [portable <= m2]. *)
  let orig = function
    | [ m0; m1; m2 ] ->
      at_least m0 Stage Portable;
      at_least m1 Stage Portable;
      via regional m1 m2
    | _ -> assert false
  in
  check_equiv
    ~polarities:[ Contravariant; Contravariant; Covariant ]
    ~orig
    ~simp:(function
    | [ _m0; m1; m2 ] ->
      at_least m2 Stage Portable;
      via regional m1 m2
    | _ -> assert false);
  (* Soundness counterexample: dropping [portable <= m1] WITHOUT moving
     [portable] onto [m2] fails [orig <= broken]. *)
  check_equiv
    ~polarities:[ Contravariant; Contravariant; Covariant ]
    ~orig
    ~simp:(function
    | [ _m0; m1; m2 ] -> via regional m1 m2
    | _ -> assert false);
  [%expect
    {|
    polar: (string @ ('m0 <= regional >= portable) -> bool @ _) @ _ -> (string @ 'm0 -> bool @ _) @ _
    exact: (string @ ('m0 <= regional) -> bool @ _) @ _[>= portable] -> (string @ 'm0[>= portable] -> bool @ _) @ _
    ((orig_le_simp true) (simp_le_orig true))
    ((orig_le_simp false) (simp_le_orig true))
    |}]
;;

let%expect_test "polar Rule B: output upper bound dropped or transferred to \
                 input (with soundness counterexample)"
  =
  (* Pure covariant upper bound drops completely. *)
  let a = var () in
  let r = var () in
  at_most r Locality Global;
  print (arrow a Type.unit r Type.string);
  check_equiv
    ~polarities:[ Contravariant; Covariant ]
    ~orig:(function
      | [ _a; r ] ->
        at_least r Stage Portable;
        at_most r Locality Global
      | _ -> assert false)
    ~simp:(function
      | [ _a; r ] -> at_least r Stage Portable
      | _ -> assert false);
  (* Covariant upper bound with incoming edge transfers to input, allowing the
     output to inline. *)
  let a = var () in
  let r = var () in
  a <= r;
  at_most r Locality Global;
  print (arrow a Type.string r Type.string);
  let orig = function
    | [ a; r ] ->
      at_least r Stage Portable;
      a <= r;
      at_most r Locality Global
    | _ -> assert false
  in
  check_equiv ~polarities:[ Contravariant; Covariant ] ~orig ~simp:(function
    | [ a; r ] ->
      at_least r Stage Portable;
      a <= r;
      at_most a Locality Global
    | _ -> assert false);
  (* Counterexample: dropping [r <= global] without keeping [a <= global] is
     unsound. *)
  check_equiv ~polarities:[ Contravariant; Covariant ] ~orig ~simp:(function
    | [ a; r ] ->
      at_least r Stage Portable;
      a <= r
    | _ -> assert false);
  [%expect
    {|
    polar: unit @ _ -> string @ _
    exact: unit @ _ -> string @ _[<= global]
    ((orig_le_simp true) (simp_le_orig true))
    polar: string @ 'm0[<= global] -> string @ ('m0 >= portable)
    exact: string @ 'm0 -> string @ _[<= global, >= 'm0]
    ((orig_le_simp true) (simp_le_orig true))
    ((orig_le_simp false) (simp_le_orig true))
    |}]
;;

let%expect_test "polar Rule C: self-release eliminated on input/output and \
                 transferred across edge (with soundness counterexample)"
  =
  (* Pure contravariant self-release + portable drops completely. *)
  let m0 = var () in
  let r = var () in
  at_least m0 Stage Portable;
  relate m0 Mode.Morphism.release m0;
  print (arrow m0 Type.string r Type.int);
  check_equiv
    ~polarities:[ Contravariant ]
    ~orig:(function
      | [ m0 ] ->
        at_least m0 Stage Portable;
        relate m0 Mode.Morphism.release m0
      | _ -> assert false)
    ~simp:(function
      | [ _m0 ] -> ()
      | _ -> assert false);
  (* [release(m0) <= m0], [m0 <= m1], [release(m1) <= m1] simplifies to
     [exclave(m0)], dropping both self-releases. *)
  let m0 = var () in
  let m1 = var () in
  relate m0 Mode.Morphism.release m0;
  m0 <= m1;
  relate m1 Mode.Morphism.release m1;
  print (arrow m0 Type.string m1 Type.string);
  let orig = function
    | [ m0; m1 ] ->
      at_least m1 Stage Portable;
      relate m0 Mode.Morphism.release m0;
      m0 <= m1;
      relate m1 Mode.Morphism.release m1
    | _ -> assert false
  in
  check_equiv ~polarities:[ Contravariant; Covariant ] ~orig ~simp:(function
    | [ m0; m1 ] ->
      at_least m1 Stage Portable;
      via Mode.Morphism.release m0 m1
    | _ -> assert false);
  (* Counterexample: dropping self-releases without keeping [release(m0) <= m1]
     is unsound. *)
  check_equiv ~polarities:[ Contravariant; Covariant ] ~orig ~simp:(function
    | [ m0; m1 ] ->
      at_least m1 Stage Portable;
      m0 <= m1
    | _ -> assert false);
  [%expect
    {|
    polar: string @ _ -> int @ _
    exact: string @ 'm0[>= portable] -> int @ _ with release(locality('m0)) <= locality('m0)
    ((orig_le_simp true) (simp_le_orig true))
    polar: string @ 'm0 -> string @ exclave('m0)
    exact: string @ 'm0 -> string @ 'm1[>= 'm0] with release(locality('m0)) <= locality('m0) and release(locality('m1)) <= locality('m1)
    ((orig_le_simp true) (simp_le_orig true))
    ((orig_le_simp false) (simp_le_orig true))
    |}]
;;

let%expect_test "polar soundness guards: invariant, weak, meets, elided \
                 partials, and TImplicit"
  =
  (* Invariant variable keeps lower bound, upper bound, and self-release. *)
  let m = var () in
  at_least m Stage Nonportable;
  at_most m Locality Regional;
  relate m Mode.Morphism.release m;
  print (arrow m Type.string m Type.string);
  (* Weak contravariant variable keeps its lower bound. *)
  let w = weak () in
  let r = var () in
  at_least w Stage Portable;
  print (arrow w Type.string r Type.int);
  (* Meet arguments stay invariant: neither [portable <= a] nor [x <= a] is
     dropped. *)
  let x = var () in
  let a = var () in
  let b = var () in
  let c = var () in
  x <= a;
  at_least a Stage Portable;
  ok_exn (Mode.Var.submode_meets a b c reason);
  print
    (arrow
       x
       Type.string
       (var ())
       (arrow a Type.string (var ()) (arrow b Type.string c Type.string)));
  (* Verify via Generality that dropping [x <= a] into a meet would be unsound. *)
  check_equiv
    ~polarities:[ Contravariant; Contravariant; Contravariant; Covariant ]
    ~orig:(function
      | [ x; a; b; c ] ->
        x <= a;
        ok_exn (Mode.Var.submode_meets a b c reason)
      | _ -> assert false)
    ~simp:(function
      | [ _x; a; b; c ] -> ok_exn (Mode.Var.submode_meets a b c reason)
      | _ -> assert false);
  (* Elided partial application: [portable <= m0] drops (absorbed by
     [Curried_capture.floor]), but [nonportable <= m0] and [regional <= m0] MUST
     stay because the elided partial captures [m0]. *)
  let print_curried constrain_a =
    let a = var () in
    let partial = var () in
    constrain_a a;
    ok_exn (Curried_capture.constrain partial ~captured:[ Var a ] reason);
    print
      (arrow
         ~curry:(Fixed { Arrow_modes.default_const with locality = Local })
         a
         Type.string
         partial
         (arrow (var ()) Type.int (var ()) Type.int))
  in
  print_curried (fun a -> at_least a Stage Portable);
  print_curried (fun a -> at_least a Stage Nonportable);
  print_curried (fun a -> at_least a Locality Regional);
  (* TImplicit: [body] is covariant so its arg lower bound drops; [param]
     ([with_types] / [inline_sig]) is invariant so its bounds stay. *)
  let show_cn = Canonical_name.toplevel "Show" in
  let m_body = var () in
  let m_body_res = var () in
  at_least m_body Stage Portable;
  let m_param_arg = var () in
  let m_param_res = var () in
  at_least m_param_arg Stage Portable;
  let param : Type.Implicit_sig.t =
    { param = "S"
    ; self = 1
    ; sig_name = Some show_cn
    ; named_sigs = Canonical_name.Set.singleton show_cn
    ; with_types =
        [ { module_path = []
          ; name = "t"
          ; params = []
          ; rhs = arrow m_param_arg Type.string m_param_res Type.int
          }
        ]
    ; sig_types = [ "t", None ]
    ; inline_sig = None
    }
  in
  print
    (Type.TImplicit
       { param; body = arrow m_body Type.string m_body_res Type.int });
  [%expect
    {|
    polar: string @ 'm0[<= global, >= nonportable] -> string @ 'm0
    exact: string @ 'm0[<= global, >= nonportable] -> string @ 'm0
    polar: string @ '_m0[>= portable] -> int @ _
    exact: string @ '_m0[>= portable] -> int @ _
    polar: string @ 'm0[>= portable] -> (string @ 'm0 -> (string @ 'm1 -> string @ 'm2) @ _) @ _ with meet('m0, 'm1) <= 'm2
    exact: string @ 'm0 -> (string @ 'm1[>= portable, >= 'm0] -> (string @ 'm2 -> string @ 'm3) @ _) @ _ with meet('m1, 'm2) <= 'm3
    ((orig_le_simp false) (simp_le_orig true))
    polar: string @ _ -> int @ _ -> int @ _
    exact: string @ _[>= portable] -> int @ _ -> int @ _
    polar: string @ _[>= nonportable] -> int @ _ -> int @ _
    exact: string @ _[>= nonportable] -> int @ _ -> int @ _
    polar: string @ _[>= regional] -> int @ _ -> int @ _
    exact: string @ _[>= regional] -> int @ _ -> int @ _
    polar: {S : Show with type t = string @ _[>= portable] -> int @ _} -> string @ _ -> int @ _
    exact: {S : Show with type t = string @ _[>= portable] -> int @ _} -> string @ _[>= portable] -> int @ _
    |}]
;;

let%expect_test "audit regression 1: contravariant elided partial preserves \
                 captured argument bounds"
  =
  (* Callback [(string @ m0 -> int @ _ -> int @ _) @ _ -> unit @ _] where the
     callback's elided partial [p_cb] is Contravariant and captures [m0] fixed
     at [Portable] and [Global] (so [Curried_capture.bounds ~held:known] bounds
     [p_cb <= global] on locality and [p_cb]'s curry as [regional]). *)
  let cb = var () in
  let m0 = var () in
  let p_cb = var () in
  let cb_arg2 = var () in
  let cb_res = var () in
  let out = var () in
  at_least m0 Stage Portable;
  at_most m0 Stage Portable;
  at_most m0 Locality Global;
  ok_exn (Curried_capture.constrain p_cb ~captured:[ Var m0 ] reason);
  let cb_ty =
    arrow
      ~curry:(Fixed Arrow_modes.default_curry_const)
      m0
      Type.string
      p_cb
      (arrow cb_arg2 Type.int cb_res Type.int)
  in
  print (arrow cb cb_ty out Type.unit);
  (* Verify via Generality that dropping [m0 <= global] (which un-fixes [m0] and
     relaxes [p_cb <= global] to [p_cb <= local] on read-back) breaks sealing
     ([orig_le_simp = false]). *)
  check_equiv
    ~polarities:[ Covariant; Contravariant ]
    ~orig:(function
      | [ m0; p_cb ] ->
        at_least m0 Stage Portable;
        at_most m0 Stage Portable;
        at_most m0 Locality Global;
        ok_exn (Curried_capture.constrain p_cb ~captured:[ Var m0 ] reason)
      | _ -> assert false)
    ~simp:(function
      | [ m0; p_cb ] ->
        at_least m0 Stage Portable;
        ok_exn (Curried_capture.constrain p_cb ~captured:[ Var m0 ] reason)
      | _ -> assert false);
  [%expect
    {|
    polar: (string @ _[<= global portable, >= portable] -> int @ _ -> int @ _) @ _ -> unit @ _
    exact: (string @ _[<= global portable, >= portable] -> int @ _ -> int @ _) @ _ -> unit @ _
    ((orig_le_simp false) (simp_le_orig true))
    |}]
;;

let%expect_test "audit regression 2: curried_callback_res keeps incoming \
                 locality edge"
  =
  (* [f : string @ x -> (string @ _ -> @(res) int @ _ -> int @ _) @ _ -> int @ _]
     with [locality(x) <= locality(res)] and [res <= curry] on Locality. [res]
     is a Contravariant callback result, but [-> @(res)] sets the Covariant
     [curry = join(regional, res)], so [locality(x) <= locality(res)] MUST be
     kept. *)
  let x = var () in
  let cb = var () in
  let cb_arg1 = var () in
  let res = var () in
  let curry = var () in
  let cb_arg2 = var () in
  let cb_out = var () in
  let partial = var () in
  let out = var () in
  ok_exn (Mode.Var.submode_on x res Locality reason);
  ok_exn (Mode.Var.submode_on res curry Locality reason);
  ok_exn (Curried_capture.constrain partial ~captured:[ Var x ] reason);
  let cb_ty =
    arrow
      ~curry:(Var curry)
      cb_arg1
      Type.string
      res
      (arrow cb_arg2 Type.int cb_out Type.int)
  in
  print
    (arrow
       ~curry:(Fixed { Arrow_modes.default_const with locality = Local })
       x
       Type.string
       partial
       (arrow cb cb_ty out Type.int));
  (* Verify via Generality that dropping [locality(x) <= locality(res)] breaks
     sealing ([orig_le_simp = false]) because [curry] is Covariant. *)
  check_equiv
    ~polarities:[ Contravariant; Contravariant; Covariant ]
    ~orig:(function
      | [ x; res; curry ] ->
        ok_exn (Mode.Var.submode_on x res Locality reason);
        ok_exn (Curried_capture.constrain_curry curry ~res reason)
      | _ -> assert false)
    ~simp:(function
      | [ _x; res; curry ] ->
        ok_exn (Curried_capture.constrain_curry curry ~res reason)
      | _ -> assert false);
  [%expect
    {|
    polar: string @ 'm0 -> (string @ _ -> @(_[>= locality('m0)]) int @ _ -> int @ _) @ _ -> int @ _
    exact: string @ 'm0 -> (string @ _ -> @(_[>= locality('m0)]) int @ _ -> int @ _) @ _ -> int @ _
    ((orig_le_simp false) (simp_le_orig true))
    |}]
;;

let%expect_test "audit regression 3: mode var shared with TCode.inner or a row \
                 bound stays invariant"
  =
  (* Shared between contravariant arg and [TCode.inner]: [TCode.inner] is
     Invariant, so [portable <= m0] must be kept. *)
  let m0 = var () in
  let r_inner = var () in
  let code_mode = var () in
  let r_out = var () in
  at_least m0 Stage Portable;
  let code_ty =
    Type.TCode
      { inner = arrow m0 Type.string r_inner Type.int
      ; context = REmpty
      ; mode = Arrow_modes.Side.Var code_mode
      }
  in
  print (arrow m0 Type.string r_out code_ty);
  (* Shared between contravariant arg and an [RVar] bound (which
     [side_variances] does not traverse, only [Printer.row_structure] does):
     threaded [~polarity:Invariant] catches it so [portable <= m1] stays. *)
  let m1 = var () in
  let r_bound = var () in
  let r_code = var () in
  let r_res = var () in
  at_least m1 Stage Portable;
  let bound_arrow = arrow m1 Type.string r_bound Type.int in
  let rvar = Type.Var.create 1000 Generic in
  let bound_row =
    Type.RExtend ("f", Present, Absent, None, bound_arrow, REmpty)
  in
  Type.Var.add_bound
    rvar
    { Type.row = bound_row
    ; shadowed = String.Set.empty
    ; locks = []
    ; loc = Loc.none
    ; viewpoint = None
    };
  let code_with_bound =
    Type.TCode
      { inner = Type.int
      ; context = RVar rvar
      ; mode = Arrow_modes.Side.Var r_code
      }
  in
  print (arrow m1 Type.string r_res code_with_bound);
  [%expect
    {|
    polar: string @ 'm0[>= portable] -> <(string @ 'm0 -> int @ _) @ _>{} @ _
    exact: string @ 'm0[>= portable] -> <(string @ 'm0 -> int @ _) @ _>{} @ _
    polar: string @ 'm0[>= portable] -> <int @ _>{..'a} @ _ where ..'a <= {f : immut string @ 'm0 -> int @ _}
    exact: string @ 'm0[>= portable] -> <int @ _>{..'a} @ _ where ..'a <= {f : immut string @ 'm0 -> int @ _}
    |}]
;;

let%expect_test "audit regression 4: polar_forms does not over-merge Upper \
                 classes or split elided-partial captures"
  =
  (* (a1) [choose] without elided partial: [m0 <= m2] and [m1 <= m2] must NOT
     merge BOTH [m0] and [m1] into [m2]. *)
  let m0 = var () in
  let m1 = var () in
  let m2 = var () in
  let mid = var () in
  m0 <= m2;
  m1 <= m2;
  print (arrow m0 Type.string mid (arrow m1 Type.string m2 Type.string));
  (* (a2) [choose] WITH an elided partial [p] capturing [m0]: [m0] must NOT be
     merged into [m2], because doing so forces [p >= m1]. *)
  let m0 = var () in
  let m1 = var () in
  let m2 = var () in
  let p = var () in
  m0 <= m2;
  m1 <= m2;
  ok_exn (Curried_capture.constrain p ~captured:[ Var m0 ] reason);
  print
    (arrow
       ~curry:(Fixed { Arrow_modes.default_const with locality = Local })
       m0
       Type.string
       p
       (arrow m1 Type.string m2 Type.string));
  (* Verify via Generality that merging captured [m0] into [m2] loses generality
     ([simp_le_orig = false]). *)
  check_equiv
    ~polarities:[ Contravariant; Contravariant; Covariant; Covariant ]
    ~orig:(function
      | [ m0; m1; p; m2 ] ->
        m0 <= m2;
        m1 <= m2;
        at_least m2 Stage Portable;
        ok_exn (Curried_capture.constrain p ~captured:[ Var m0 ] reason)
      | _ -> assert false)
    ~simp:(function
      | [ m0; m1; p; m2 ] ->
        (* Merged: [m0 = m2], [m1 <= m2], and [p] captures [m0 = m2]. *)
        ok_exn (Mode.Var.equate m0 m2 reason);
        m1 <= m2;
        at_least m2 Stage Portable;
        ok_exn (Curried_capture.constrain p ~captured:[ Var m0 ] reason)
      | _ -> assert false);
  (* (b) 2-arg curried function sharing [m0] across arg 1 and arg 2 where arg 1
     is captured by an elided partial [p]: [m0] must NOT be split into two
     separate inline/anonymous variables. *)
  let m0 = var () in
  let p = var () in
  let out = var () in
  at_most m0 Locality Global;
  ok_exn (Curried_capture.constrain p ~captured:[ Var m0 ] reason);
  print
    (arrow
       ~curry:(Fixed Arrow_modes.default_curry_const)
       m0
       Type.string
       p
       (arrow m0 Type.string out Type.int));
  (* Also when [m0] is completely unbounded: must NOT split into [_ -> _]. *)
  let m0 = var () in
  let p = var () in
  let out = var () in
  ok_exn (Curried_capture.constrain p ~captured:[ Var m0 ] reason);
  print
    (arrow
       ~curry:(Fixed { Arrow_modes.default_const with locality = Local })
       m0
       Type.string
       p
       (arrow m0 Type.string out Type.int));
  (* Verify via Generality that splitting shared [m0] into separate [a1], [a2]
     (with [p] only capturing [a1]) breaks sealing ([orig_le_simp = false]). *)
  check_equiv
    ~polarities:[ Contravariant; Contravariant; Covariant ]
    ~orig:(function
      | [ a1; a2; p ] ->
        ok_exn (Mode.Var.equate a1 a2 reason);
        ok_exn (Curried_capture.constrain p ~captured:[ Var a1 ] reason)
      | _ -> assert false)
    ~simp:(function
      | [ a1; _a2; p ] ->
        ok_exn (Curried_capture.constrain p ~captured:[ Var a1 ] reason)
      | _ -> assert false);
  [%expect
    {|
    polar: string @ 'm0 -> (string @ 'm1 -> string @ 'm0) @ _ with 'm1 <= 'm0
    exact: string @ 'm0 -> (string @ 'm1 -> string @ _[>= 'm0, >= 'm1]) @ _
    polar: string @ 'm0 -> string @ 'm1[>= 'm0] -> string @ 'm1
    exact: string @ 'm0 -> string @ 'm1 -> string @ _[>= 'm0, >= 'm1]
    ((orig_le_simp true) (simp_le_orig false))
    polar: string @ 'm0[<= global] -> string @ 'm0 -> int @ _
    exact: string @ 'm0[<= global] -> string @ 'm0 -> int @ _
    polar: string @ 'm0 -> string @ 'm0 -> int @ _
    exact: string @ 'm0 -> string @ 'm0 -> int @ _
    ((orig_le_simp false) (simp_le_orig true))
    |}]
;;

let%expect_test "step 3: inline bounds, anonymous bounds, projected joins and \
                 non-bindable sites"
  =
  (* 1. Invariant code value gets anonymous inline bounds
        [_ [>= nonportable gc]]. *)
  let m = var () in
  at_least m Stage Nonportable;
  at_least m Provenance Gc;
  let code_ty =
    Type.TCode { inner = Type.string; context = REmpty; mode = Var m }
  in
  print (arrow (var ()) Type.int (var ()) code_ty);
  (* 2. Projected join folded into anonymous result
     [_[>= gc, >= stage('m0, 'm1)]]. *)
  let a = var () in
  let b = var () in
  let r = var () in
  ok_exn (Mode.Var.submode_on a r Stage reason);
  ok_exn (Mode.Var.submode_on b r Stage reason);
  at_least r Provenance Gc;
  print (arrow a Type.string (var ()) (arrow b Type.string r Type.string));
  (* 3. Projected join stays in [with] when target appears before sources (no
     forward reference), grouped as [stage('m1, 'm2) <= stage('m0)]. *)
  let target = var () in
  let s1 = var () in
  let s2 = var () in
  ok_exn (Mode.Var.submode_on s1 target Stage reason);
  ok_exn (Mode.Var.submode_on s2 target Stage reason);
  print
    (arrow
       target
       Type.string
       (var ())
       (arrow s1 Type.string (var ()) (arrow s2 Type.string (var ()) Type.int)));
  (* 4. Non-bindable [Var_at] alone keeps its bounds in [with]. *)
  let v = var () in
  at_least v Provenance Gc;
  let var_at_arrow =
    Type.TArrow
      ( Type.string
      , Type.string
      , { arg = Var_at { var = v; locality = Local; why = reason }
        ; res = Var_at { var = v; locality = Local; why = reason }
        ; curry = Arrow_modes.default_curry
        } )
  in
  print var_at_arrow;
  (* 5. [Var_at] first, then bindable [Var]: bounds attach to the bindable site,
     never to [local 'm0]. *)
  let v2 = var () in
  at_least v2 Provenance Gc;
  let var_at_then_var =
    Type.TArrow
      ( Type.string
      , Type.string
      , { arg = Var_at { var = v2; locality = Local; why = reason }
        ; res = Var v2
        ; curry = Arrow_modes.default_curry
        } )
  in
  print var_at_then_var;
  (* 6. Guarded constraints with distinct guards are never merged across guard
     sets. *)
  let g_a = weak () in
  let g_b = weak () in
  let g_r = weak () in
  let l1 = Mode.Layout.create ids in
  let l2 = Mode.Layout.create ids in
  ok_exn
    (Mode.Var.submode_on
       ~crossing:(Mode.Crossing.while_pointer_free l1)
       g_a
       g_r
       Locality
       reason);
  ok_exn
    (Mode.Var.submode_on
       ~crossing:(Mode.Crossing.while_pointer_free l2)
       g_b
       g_r
       Locality
       reason);
  let ty_guarded =
    arrow g_a Type.string (var ()) (arrow g_b Type.string g_r Type.string)
  in
  let printer =
    Type.Printer.create ~modes:true ~signature:true ~polar:true ()
  in
  let line = Type.Printer.ty printer ty_guarded in
  print_endline ("guarded: " ^ line ^ Type.Printer.where printer);
  (* 7. Guarded constraints with the SAME guard set DO group as projected join. *)
  let g2_a = weak () in
  let g2_b = weak () in
  let g2_r = weak () in
  let l3 = Mode.Layout.create ids in
  ok_exn
    (Mode.Var.submode_on
       ~crossing:(Mode.Crossing.while_pointer_free l3)
       g2_a
       g2_r
       Locality
       reason);
  ok_exn
    (Mode.Var.submode_on
       ~crossing:(Mode.Crossing.while_pointer_free l3)
       g2_b
       g2_r
       Locality
       reason);
  let ty_guarded2 =
    arrow g2_a Type.string (var ()) (arrow g2_b Type.string g2_r Type.string)
  in
  let printer2 =
    Type.Printer.create ~modes:true ~signature:true ~polar:true ()
  in
  let line2 = Type.Printer.ty printer2 ty_guarded2 in
  print_endline ("guarded-same: " ^ line2 ^ Type.Printer.where printer2);
  [%expect
    {|
    polar: int @ _ -> <string @ _[>= nonportable gc]>{} @ _
    exact: int @ _ -> <string @ _[>= nonportable gc]>{} @ _
    polar: string @ 'm0 -> (string @ 'm1 -> string @ _[>= gc, >= stage('m0, 'm1)]) @ _
    exact: string @ 'm0 -> (string @ 'm1 -> string @ _[>= gc, >= stage('m0, 'm1)]) @ _
    polar: string @ _ -> (string @ _ -> (string @ _ -> int @ _) @ _) @ _
    exact: string @ 'm0 -> (string @ 'm1 -> (string @ 'm2 -> int @ _) @ _) @ _ with stage('m1, 'm2) <= stage('m0)
    polar: string @ local 'm0 -> string @ local 'm0 with gc <= 'm0
    exact: string @ local 'm0 -> string @ local 'm0 with gc <= 'm0
    polar: string @ local 'm0 -> string @ 'm0[>= gc]
    exact: string @ local 'm0 -> string @ 'm0[>= gc]
    guarded: string @ '_m0 -> (string @ '_m1 -> string @ '_m2) @ '_m3 with locality('_m0) <= locality('_m2) unless pointer_free('_a) and locality('_m1) <= locality('_m2) unless pointer_free('_b)
    guarded-same: string @ '_m0 -> (string @ '_m1 -> string @ '_m2) @ '_m3 with locality('_m0, '_m1) <= locality('_m2) unless pointer_free('_a)
    |}]
;;

let%expect_test "step 3 audit regressions: evaluation order, non-bindable \
                 mode_arg sites, and name_all"
  =
  let open Scheme in
  let print_label label ty =
    Queue.to_list vars |> Mode.Var.generalize ~rank:0;
    Queue.clear vars;
    let render ~polar =
      let p = Type.Printer.create ~modes:true ~signature:true ~polar () in
      let body = Type.Printer.ty p ty in
      body ^ Type.Printer.where p
    in
    printf "%s (polar): %s\n" label (render ~polar:true);
    printf "%s (exact): %s\n" label (render ~polar:false)
  in
  (* 1a. [ptr[(string @ 'b -> int) @@ 'a]] with ['a <= 'b] and ['b <= 'a]. *)
  let a1 = var () in
  let b1 = var () in
  ok_exn (Mode.Var.submode a1 b1 reason);
  print_label
    "ptr a<=b"
    (arrow
       (var ())
       (Type.ptr ~held:(Var a1) (arrow b1 Type.string (var ()) Type.int))
       (var ())
       Type.int);
  let a2 = var () in
  let b2 = var () in
  ok_exn (Mode.Var.submode b2 a2 reason);
  print_label
    "ptr b<=a"
    (arrow
       (var ())
       (Type.ptr ~held:(Var a2) (arrow b2 Type.string (var ()) Type.int))
       (var ())
       Type.int);
  (* 1b. [<(string @ 'b -> int) @ 'a>{}] with ['a <= 'b] and ['b <= 'a]. *)
  let a3 = var () in
  let b3 = var () in
  ok_exn (Mode.Var.submode a3 b3 reason);
  print_label
    "code a<=b"
    (arrow
       (var ())
       (Type.TCode
          { inner = arrow b3 Type.string (var ()) Type.int
          ; context = REmpty
          ; mode = Var a3
          })
       (var ())
       Type.int);
  let a4 = var () in
  let b4 = var () in
  ok_exn (Mode.Var.submode b4 a4 reason);
  print_label
    "code b<=a"
    (arrow
       (var ())
       (Type.TCode
          { inner = arrow b4 Type.string (var ()) Type.int
          ; context = REmpty
          ; mode = Var a4
          })
       (var ())
       Type.int);
  (* 1c. Code context entry [x : (string @ 'b -> int) @ 'a] with ['a <= 'b] and
     ['b <= 'a]. *)
  let a5 = var () in
  let b5 = var () in
  ok_exn (Mode.Var.submode a5 b5 reason);
  print_label
    "entry a<=b"
    (arrow
       (var ())
       (Type.TCode
          { inner = Type.int
          ; context =
              RExtend
                ( "x"
                , Present
                , Absent
                , Some { read = Var a5; write = Var a5 }
                , arrow b5 Type.string (var ()) Type.int
                , REmpty )
          ; mode = Fixed Mode.Const.min
          })
       (var ())
       Type.int);
  let a6 = var () in
  let b6 = var () in
  ok_exn (Mode.Var.submode b6 a6 reason);
  print_label
    "entry b<=a"
    (arrow
       (var ())
       (Type.TCode
          { inner = Type.int
          ; context =
              RExtend
                ( "x"
                , Present
                , Absent
                , Some { read = Var a6; write = Var a6 }
                , arrow b6 Type.string (var ()) Type.int
                , REmpty )
          ; mode = Fixed Mode.Const.min
          })
       (var ())
       Type.int);
  (* 2. Non-bindable declaration-parameter and member-modality sites never emit
     inline bounds on [type t['m : mode]] or [@@ 'm]. *)
  let m_pkg = var () in
  at_least m_pkg Provenance Gc;
  print_label
    "pkg decl"
    (Type.TPackage
       { self = Module_path.self 1 []
       ; items =
           [ PType
               { name = "t"
               ; params = [ AMode (Var m_pkg) ]
               ; kind = PRecord [ "f", Type.string, Param 0 ]
               }
           ]
       ; name = None
       });
  (* 1d. Higher-order argument [(string @ 'b -> int) @ 'a -> int]: argument
     inner type ['b] prints before its trailing mode ['a]. *)
  let a = var () in
  let b = var () in
  ok_exn (Mode.Var.submode a b reason);
  print_label
    "ho_arg a<=b"
    (arrow a (arrow b Type.string (var ()) Type.int) (var ()) Type.int);
  let a = var () in
  let b = var () in
  ok_exn (Mode.Var.submode b a reason);
  print_label
    "ho_arg b<=a"
    (arrow a (arrow b Type.string (var ()) Type.int) (var ()) Type.int);
  (* 3. [Mode_printing.create ~name_all:true ~inline:true] names base-less
     inline bounds instead of emitting [_[...]]. *)
  let u = var () in
  let l = var () in
  at_most u Locality Global;
  at_least l Provenance Gc;
  Queue.to_list vars |> Mode.Var.generalize ~rank:0;
  Queue.clear vars;
  let mp = Mode_printing.create ~name_all:true ~inline:true () in
  Mode_printing.count
    mp
    u
    ~side:`Arg
    ~reads_access:true
    ~polarity:Contravariant
    ~bindable:true;
  Mode_printing.count
    mp
    l
    ~side:`Res
    ~reads_access:true
    ~polarity:Covariant
    ~bindable:true;
  Mode_printing.settle mp;
  let show_side s =
    match s with
    | `Name s -> s
    | `Anonymous -> "_"
    | `Atoms _ -> "<atoms>"
    | `Inline _ -> "<inline>"
  in
  let arg = show_side (Mode_printing.side mp u ~bindable:true) in
  let res = show_side (Mode_printing.side mp l ~bindable:true) in
  printf
    "name_all inline: arg=%s res=%s constraints=%s\n"
    arg
    res
    (String.concat
       ~sep:" and "
       (Mode_printing.constraints mp ~layout_name:(fun _ -> "'_a")));
  [%expect
    {|
    ptr a<=b (polar): ptr[(string @ 'm0 -> int @ _) @@ 'm1] @ _ -> int @ _ with 'm1 <= 'm0
    ptr a<=b (exact): ptr[(string @ 'm0 -> int @ _) @@ 'm1] @ _ -> int @ _ with 'm1 <= 'm0
    ptr b<=a (polar): ptr[(string @ 'm0 -> int @ _) @@ _[>= 'm0]] @ _ -> int @ _
    ptr b<=a (exact): ptr[(string @ 'm0 -> int @ _) @@ _[>= 'm0]] @ _ -> int @ _
    code a<=b (polar): <(string @ 'm0 -> int @ _) @ 'm1>{} @ _ -> int @ _ with 'm1 <= 'm0
    code a<=b (exact): <(string @ 'm0 -> int @ _) @ 'm1>{} @ _ -> int @ _ with 'm1 <= 'm0
    code b<=a (polar): <(string @ 'm0 -> int @ _) @ _[>= 'm0]>{} @ _ -> int @ _
    code b<=a (exact): <(string @ 'm0 -> int @ _) @ _[>= 'm0]>{} @ _ -> int @ _
    entry a<=b (polar): <int @ const static>{x : immut (string @ 'm0 -> int @ _) @ 'm1} @ _ -> int @ _ with 'm1 <= 'm0
    entry a<=b (exact): <int @ const static>{x : immut (string @ 'm0 -> int @ _) @ 'm1} @ _ -> int @ _ with 'm1 <= 'm0
    entry b<=a (polar): <int @ const static>{x : immut (string @ 'm0 -> int @ _) @ _[>= 'm0]} @ _ -> int @ _
    entry b<=a (exact): <int @ const static>{x : immut (string @ 'm0 -> int @ _) @ _[>= 'm0]} @ _ -> int @ _
    pkg decl (polar): (module sig type t['m0 : mode] = { f : string @@ 'm0 } end) with gc <= 'm0
    pkg decl (exact): (module sig type t['m0 : mode] = { f : string @@ 'm0 } end) with gc <= 'm0
    ho_arg a<=b (polar): (string @ 'm0 -> int @ _) @ 'm0 -> int @ _
    ho_arg a<=b (exact): (string @ 'm0 -> int @ _) @ 'm1 -> int @ _ with 'm1 <= 'm0
    ho_arg b<=a (polar): (string @ _ -> int @ _) @ _ -> int @ _
    ho_arg b<=a (exact): (string @ 'm0 -> int @ _) @ _[>= 'm0] -> int @ _
    name_all inline: arg='m0[<= global] res='m1[>= gc] constraints=
    |}]
;;
