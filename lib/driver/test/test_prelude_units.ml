open! Import
module Prelude_units = Stag_typecheck.Prelude_units

(* A prelude whose [Core] has, besides the embedded modules, modules that can't
   be shared or that report errors. *)
let prelude ?(extra = []) () =
  let core =
    Prelude.Sources.embedded.core
    @ List.map extra ~f:(fun (name, contents) ->
      { Source_file.path = sprintf "<core>/%s.stag" name; contents })
  in
  match Prelude.parse { Prelude.Sources.embedded with core } with
  | Ok toplevels -> toplevels
  | Error error -> raise_s [%sexp (error : Source_file.Error.t)]
;;

let extra =
  [ ( "ordered"
    , {|
type t['a] = { compare : 'a @ local -> ('a @ local -> int) @ local external }
let empty {K : Ord} (_ : unit) : t[K.t] = {compare = K.compare}
let add t x = let y = t.compare x x in y
let singleton {K : Ord} (x : K.t) = add (empty ()) x
|}
    )
  ; "weak", {|
let r = Ptr.make []
let n = 1
|}
  ; "mut", {|
let mut count = 0
let get u = count
|}
  ; ( "bad"
    , {|
type bad = Foo of nonexistent
let succ x = Int.add x 1
let use_bad = Foo 1
let bad_v = Int.add 1 "a"
|}
    )
  ; ( "user"
    , {|
let f x = match x with Core.Bad.Foo y -> 1
let g (x : Core.Bad.bad) = 2
|}
    )
  ; ( "dup"
    , {|
let need (x @ const) = x
let a = let n @ portable = 1 in need n
let b = let n @ portable = 2 in need n
|}
    )
  ; ( "bad_exn"
    , {|
exception Bad of nonexistent
let raise_bad u = raise (Bad 1)
let catch f = match f () with x -> x | exception Bad _ -> 0
|}
    )
  ; "printing", {|
let p = .~(print_endline "evaluated"; .< 1 >.)
|}
  ; ( "exn_a"
    , {|
type bad = Foo of nonexistent
exception E of nonexistent
let ok x = x
|}
    )
  ; ( "exn_b"
    , {|
exception E2 of Core.Exn_a.bad
let ctok = .~(let z = Core.Exn_a.ok in .< 1 >.)
|}
    )
  ; ( "dup3"
    , {|
let c = let z = Core.Dup.a in let n @ portable = 3 in Core.Dup.need n
|}
    )
  ; ( "spliced"
    , {|
let three = .~(.< Int.add 1 2 >.)
let six = .~(let n = Core.Weak.n in .< Int.mul 6 n >.)
|}
    )
  ; ( "sealed"
    , {|
module type Counter = sig
  type t
  val make : int -> t
  val get : t -> int
  exception Over of t
end
module C : Counter = struct
  type t = int
  let make (n : int) = n
  let get (c : t) = c
  exception Over of t
end
module P : sig
  val id : 'a @ local -> 'a with 'a : pointer_free
end = struct
  let id x = x
end
|}
    )
  ; "leaky", {|
module L : sig val x : int end = struct let x = "a" end
|}
  ; ( "functors"
    , {|
module type ORD = sig
  type t
  val compare : t -> t -> int
end
module Int_ord = struct
  type t = int
  let compare (a : int) (b : int) = Int.sub a b
end
module Box (O : ORD) = struct
  type t = Box of O.t
  let get b = match b with Box x -> x
end
module Int_box = Box (Int_ord)
module Str_ord = struct
  type t = string
  let compare (a : string) (b : string) = 0
end
module Cell (O : ORD) = struct
  let mut r = None
  let set x = r <- Some x
  let get d = match r with None -> d | Some x -> x
end
module Str_cell = Cell (Str_ord)
module Sealed_box : sig
  module Make (O : ORD) : sig
    type t
    val make : O.t -> t
    val get : t -> O.t
  end
end = struct
  module Make (O : ORD) = struct
    type t = O.t
    let make x = x
    let get x = x
  end
end
module Int_sealed = Sealed_box.Make (Int_ord)
module type MAKER = sig
  module Make (O : ORD) : sig
    type t
    val make : O.t -> t
  end
end
module Named : MAKER = Sealed_box
module Bad : sig
  module Make (O : ORD) : sig
    val make : O.t -> string
  end
end = struct
  module Make (O : ORD) = struct
    let make x = x
  end
end
|}
    )
  ; ( "viewer"
    , {|
module V : sig
  module I : sig type t val get : t -> int end
end = struct
  module I = Core.Sealed.C
end
let read (c : Core.Sealed.C.t) = Core.Sealed.C.get c
|}
    )
  ; ( "probe_badsig"
    , {|
module B : sig val x : nonexistent  val y : int end = struct let x = 1 let y = 2 end
module B2 : Nope = struct let z = 1 end
let w = 3
let v = B.y
let u = B.x
|}
    )
  ; ( "probe_s"
    , {|
module S : sig type t val make : int -> t end = struct
  type t = int
  let make n = n
  let hidden = 1
end
let bad : int = S.make 1
|}
    )
  ; ( "probe_mty"
    , {|
module type Bad = sig val x : nonexistent3 end
module O = struct let y = 1 let q = 2 end
module J : sig val y : int val q : nonexistent4 end = O
let k = 1
|}
    )
  ; ( "r_hide2"
    , {|
module type T = sig val u : nope_l end
module T = struct let v = 1 end
module type U = sig val u : nope_m end
module U : sig val w : nope_n end = struct let w = 1 end
|}
    )
  ; ( "r_fwd"
    , {|
module type F = G
module type G = sig val x : int end
module W : F = struct let x = 1 end
|}
    )
  ; ( "r_cyc"
    , {|
module type C = D
module type D = C
module Z : C = struct let x = 1 end
|}
    )
  ; ( "r_cyc2"
    , {|
module A = struct module type S = B.T end
module B = struct module type T = A.S end
module X : A.S = struct let x = 1 end
|}
    )
  ; ( "r_drop"
    , {|
module Outer : sig module Inner2 : sig val bad : int end end = struct
  module Inner2 : sig val bad : nope_q end = struct let bad = 1 end
end
|}
    )
  ; ( "r_x"
    , {|
module S3 : sig end = struct module Hid = struct let h = 1 end end
|} )
  ; "r_hid", {|
module M = Core.R_x.S3.Hid
let k = 1
let j = M.h
|}
  ; ( "q_al"
    , {|
module type T = sig type t = M.t end
module M = Nope
module X : T = struct type t = int end
module Y : sig type u = M.t end = struct type u = int end
let ok = 1
|}
    )
  ; ( "nested_mty"
    , {|
module type Inner = sig val x : int end
module type Outer = sig module M : Inner end
|}
    )
  ; ( "bad_app"
    , {|
module type ORD = sig type t val compare : t -> t -> int end
module F (O : ORD) = struct type u = U of O.t end
module No_compare = struct type t = int end
module Applied = F (No_compare)
let ok = 1
|}
    )
  ; ( "bad_path"
    , {|
module type ORD = sig type t val compare : t -> t -> int end
module F (O : ORD) = struct type u = U of O.t end
module No_compare = struct type t = int end
let ok = 1
let f (x : F(No_compare).u) = x
|}
    )
  ; ( "good_path"
    , {|
module type S = sig type t end
module F (O : S) = struct type u = U of O.t end
module A = struct type t = int end
let f (x : F(A).u) = x
|}
    )
  ; ( "cross_path"
    , {|
module B = struct type t = string end
module FB = Core.Good_path.F (B)
let mk (s : string) : Core.Good_path.F(B).u = FB.U s
let get (x : Core.Good_path.F(B).u) = match x with FB.U s -> s
|}
    )
  ; ( "bad_nested_app"
    , {|
module type ORD = sig type t val compare : t -> t -> int end
module No_compare = struct type t = int end
module G (O : ORD) = struct type g = G of O.t end
module F (X : sig end) = struct
  module Bad = G (No_compare)
  type u = Bad.g
end
module Empty = struct end
let f (x : F(Empty).u) = x
|}
    )
  ; ( "bad_nested_type"
    , {|
module type ORD = sig type t val compare : t -> t -> int end
module No_compare = struct type t = int end
module G (O : ORD) = struct type g = G of O.t end
module F (X : sig end) = struct type u = G(No_compare).g end
module Empty = struct end
let f (x : F(Empty).u) = x
|}
    )
  ; ( "probe_sigty"
    , {|
module T : sig type t val mk : nonexistent2 -> t end = struct
  type t = int
  let mk (n : int) = n
end
|}
    )
  ]
;;

let custom = lazy (prelude ~extra ())

let check_once ?prelude_checking ~const_toplevels ~prelude source =
  let output = Buffer.create 64 in
  let print_string = Buffer.add_string output in
  let print_endline s = print_string (s ^ "\n") in
  let stamps = Stamp_counter.create () in
  let interpreter = Interpreter.create Treewalk.interpreter ~stamps in
  let typecheck =
    Typecheck.create
      ~stamps
      ~interpreter
      ~const_toplevels
      ~prelude
      ?prelude_checking
      ()
  in
  (match
     Typecheck.typecheck
       typecheck
       ~program:
         (Parser.program ~file:"a.stag" source
          |> Result.map_error ~f:(fun e ->
            Error.create_s [%sexp (e : Parser.Error.t)])
          |> Or_error.ok_exn)
   with
   | Ok checked -> print_string (Signature.to_string_hum checked.signature)
   | Error { errors; partial = _ } ->
     List.iter errors ~f:(fun error ->
       print_endline (Typecheck_error.message error)));
  Buffer.contents output
;;

(* Prints what checking [source] gives, and also what it gives with the prelude
   checked with the program if that differs. *)
let check ?(const_toplevels = false) ?(prelude = force custom) source =
  let units = check_once ~const_toplevels ~prelude source in
  let single =
    check_once ~prelude_checking:With_program ~const_toplevels ~prelude source
  in
  print_string units;
  if not (String.equal units single)
  then print_s [%message "With the prelude checked with the program" single]
;;

let%expect_test "specialising an imported template replays its implicit calls" =
  check {| let x = Core.Ordered.singleton 5 |};
  [%expect {| val x : int |}]
;;

let%expect_test "a weak toplevel of the prelude is fixed by each check alone" =
  check {| let x : ptr[list[int]] = Core.Weak.r |};
  check {| let y : ptr[list[string]] = Core.Weak.r |};
  check {| let z = Core.Weak.r |};
  [%expect
    {|
    val x : ptr[list[int]]
    val y : ptr[list[string]]
    val z : ptr[list['_a]]
    |}]
;;

let%expect_test "a mutable toplevel of the prelude" =
  check {| let x = Core.Mut.get 0  let set u = Core.Mut.count <- u |};
  check {| let y = Core.Mut.count |};
  [%expect {|
    val x : int
    val set : int -> unit
    val y : int
    |}]
;;

let%expect_test "a unit's errors are reported where what has them is used" =
  check {| let x = Core.Bad.succ 1 |};
  check {| let y = Core.Bad.use_bad |};
  check {| let z = Core.Bad.Foo 1 |};
  check {| let w = Core.Bad.succ 1 |};
  [%expect
    {|
    val x : int
    Unbound type nonexistent
    Unbound type nonexistent
    val w : int
    |}]
;;

let%expect_test "splices in the prelude" =
  check {| let x = Int.add Core.Spliced.three Core.Spliced.six |};
  check {| let y = Core.Spliced.six |};
  [%expect {|
    val x : int
    val y : int
    |}]
;;

let%expect_test "const toplevels" =
  check ~const_toplevels:true {| let x = Core.List.length [ 1 ] |};
  check {| let x = Core.List.length [ 1 ] |};
  check ~const_toplevels:true {| let y = Core.Weak.n |};
  [%expect
    {|
    This is portable, because it applies a function (at a.stag:1:9-31), but must be at most const, because x is a toplevel (at a.stag:1:9-31)
    val x : int
    val y : int
    |}]
;;

let%expect_test "errors of units first added in an isolated check" =
  check
    {|
let x = .~(let n = Stag.Code.run .< Core.Bad.use_bad >. in .< 1 >.)
let y = Core.Bad.use_bad
|};
  [%expect {| Unbound type nonexistent |}]
;;

let%expect_test "a failed toplevel used at compile time" =
  check {| let x = .~(let n = Core.Bad.bad_v in .< 1 >.) |};
  check {| let x = Core.Bad.bad_v |};
  [%expect
    {|
    This expression has type string but an expression was expected of type int
    This expression has type string but an expression was expected of type int
    |}]
;;

let%expect_test "declaration errors of a type used through another unit" =
  check {| let x = Core.User.f |};
  check {| let x = Core.User.g |};
  check {| let x = Core.User.f  let y = Core.Bad.Foo 1 |};
  [%expect
    {|
    Unbound type nonexistent
    Unbound type nonexistent
    Unbound type nonexistent
    |}]
;;

let%expect_test "errors shown once, across the prelude and the program" =
  check {| let x = Core.Dup.b |};
  check {| let x = Core.Dup.a  let y = Core.Dup.b |};
  check {| let x = Core.Dup.need (let n @ portable = 1 in n) |};
  [%expect
    {|
    This is portable, because it is annotated portable (at <core>/dup.stag:4:16-24), then n is used (at <core>/dup.stag:4:37-38), then it is passed to a function (at <core>/dup.stag:4:32-38), but must be at most const, because it is annotated const (at <core>/dup.stag:2:14-19)
    This is portable, because it is annotated portable (at <core>/dup.stag:3:16-24), then n is used (at <core>/dup.stag:3:37-38), then it is passed to a function (at <core>/dup.stag:3:32-38), but must be at most const, because it is annotated const (at <core>/dup.stag:2:14-19)
    This is portable, because it is annotated portable (at a.stag:1:32-40), then n is used (at a.stag:1:48-49), then it is passed to a function (at a.stag:1:9-50), but must be at most const, because it is annotated const (at <core>/dup.stag:2:14-19)
    |}]
;;

let%expect_test "an exception whose arguments don't check" =
  check {| let x = Core.Bad_exn.Bad 1  let y = Core.Bad_exn.Bad 2 |};
  check {| let x = Core.Bad_exn.raise_bad |};
  check {| let x = Core.Bad_exn.catch (fun u -> 1) |};
  check
    {| let f e = match e with Core.Bad_exn.Bad _ -> 1 | _ -> 2  let g = Core.Bad_exn.catch |};
  [%expect
    {|
    Unbound type nonexistent
    Unbound type nonexistent
    Unbound type nonexistent
    Unbound type nonexistent
    |}]
;;

let%expect_test "only the prelude's toplevels print without their stamps" =
  let stamps = Stamp_counter.create () in
  let name = Canonical_name.prelude [ "Core"; "Bad" ] "succ" in
  let unmarked = Typed.Toplevel_ident.fresh stamps name in
  let toplevel = Typed.Toplevel_ident.fresh stamps name in
  Typed.Toplevel_ident.mark_prelude_toplevel toplevel;
  print_s
    [%sexp
      (unmarked : Typed.Toplevel_ident.t)
      , (toplevel : Typed.Toplevel_ident.t)
      , (Typed.Toplevel_ident.to_ident toplevel : Typed.Ident.t)];
  [%expect
    {| (prelude.Core.Bad.succ/0 prelude.Core.Bad.succ prelude.Core.Bad.succ) |}]
;;

let%expect_test "the prelude's splices run once, their output dropped" =
  let check_twice ?prelude_checking () =
    List.iter [ "x"; "y" ] ~f:(fun name ->
      print_string
        (check_once
           ?prelude_checking
           ~const_toplevels:false
           ~prelude:(force custom)
           (sprintf "let %s = Core.Printing.p" name)))
  in
  print_endline "Units:";
  check_twice ();
  print_endline "With the prelude checked with the program:";
  check_twice ~prelude_checking:With_program ();
  [%expect
    {|
    Units:
    val x : int
    val y : int
    With the prelude checked with the program:
    evaluated
    val x : int
    evaluated
    val y : int
    |}]
;;

let%expect_test "failed declarations used only through another unit's \
                 unrelated toplevel"
  =
  check {| let x = Core.Exn_b.ctok |};
  check {| let x = Core.Exn_b.E2 (Core.Exn_a.Foo 1) |};
  [%expect {|
    val x : int
    Unbound type nonexistent
    |}]
;;

let%expect_test "errors of what a toplevel uses, in the order checking it gives"
  =
  check {| let x = Core.Dup3.c |};
  [%expect
    {| This is portable, because it is annotated portable (at <core>/dup.stag:3:16-24), then n is used (at <core>/dup.stag:3:37-38), then it is passed to a function (at <core>/dup.stag:3:32-38), but must be at most const, because it is annotated const (at <core>/dup.stag:2:14-19) |}]
;;

let%expect_test "a declaration first checked by code run at compile time" =
  check
    {|
let x = .~(let n = Stag.Code.run .< fun (y : t) -> 1 >. in .< 1 >.)
type t = Foo of nonexistent
|};
  check
    {|
let x = .~(let n = Stag.Code.run .< fun y -> match y with E _ -> 1 | _ -> 2 >. in .< 1 >.)
exception E of nonexistent
|};
  check
    {|
let x = .~(let n = Stag.Code.run .< fun y -> match y with Core.Bad_exn.Bad _ -> 1 | _ -> 2 >. in .< 1 >.)
|};
  [%expect
    {|
    Unbound type nonexistent
    Unbound type nonexistent
    Unbound type nonexistent
    |}]
;;

let%expect_test "declarations' errors outlive [isolated]" =
  let module Program_env = Stag_typecheck.Program_env in
  let module Type_env = Stag_typecheck.Type_env in
  let stamps = Stamp_counter.create () in
  let fresh = Fresh.create () in
  let program =
    Program_env.create
      ~type_env:(fun program ->
        Type_env.create
          fresh
          ~report:(fun error ->
            Program_env.report_declaration (force program) error)
          ~evaluate_splice:(fun _ _ ~loc:_ -> assert false)
          ~on_type_decl:(fun ~name:_ ~decl:_ -> ()))
      ~stamps
      ~modes:(Fresh.modes fresh)
      ~const_toplevels:false
      ~compile_time_c_calls:Compile_time_c_calls.none
      (Interpreter.create Stag_runtime_eval.interpreter ~stamps)
  in
  let error name =
    Typecheck_error.create
      ~loc:Loc.none
      (Duplicate_toplevel (Canonical_name.toplevel name))
  in
  let (_ : Stag_typecheck.Error_sink.Reported.t), isolated =
    Program_env.isolated program ~f:(fun () ->
      ignore
        (Program_env.report program (error "of the isolated code")
         : Stag_typecheck.Error_sink.Reported.t);
      Program_env.report_declaration program (error "of a declaration"))
  in
  print_s
    [%sexp
      { isolated : Typecheck_error.t list
      ; kept : Typecheck_error.t list = Program_env.errors program
      }];
  [%expect
    {|
    ((isolated
      ((Duplicate_toplevel "of a declaration")
       (Duplicate_toplevel "of the isolated code")))
     (kept ((Duplicate_toplevel "of a declaration"))))
    |}]
;;

let raises f =
  match f () with
  | (_ : string) -> print_endline "did not raise"
  | exception exn -> print_s [%sexp (exn : exn)]
;;

let%expect_test "ids beyond a unit's or a program's block" =
  let with_block block source =
    raises (fun () ->
      check_once
        ~prelude_checking:(Units { shared = false; id_block = Some block })
        ~const_toplevels:false
        ~prelude:(force custom)
        source)
  in
  with_block 1_000 {| let x = Core.Sexp.to_string (Core.Sexp.Atom "a") |};
  with_block
    100_000
    (String.concat
       (List.init 6_000 ~f:(fun i ->
          sprintf "let f%d x = Core.List.map (fun y -> (x, y)) [ x ]\n" i)));
  [%expect
    {|
    ("The prelude unit prelude takes more type variables than it can be given"
     (limit 2000))
    ("The program takes more type variables than it can be given" (limit 100000))
    |}]
;;

let%expect_test "seals, module types and views in the prelude" =
  check {| let c = Core.Sealed.C.make 1 let n = Core.Sealed.C.get c |};
  check {| let k (x : int @ local) = Core.Sealed.P.id x |};
  check {| module D : Core.Sealed.Counter = Core.Sealed.C |};
  check {| let r (c : Core.Sealed.C.t) = Core.Viewer.read c |};
  check {| let r (c : Core.Sealed.C.t) : Core.Viewer.V.I.t = c |};
  check {| let forged : Core.Sealed.C.t = 1 |};
  check {| let leak = Core.Leaky.L.x |};
  check
    {| let f (c : Core.Sealed.C.t) = match raise (Core.Sealed.C.Over c) with x -> x |};
  [%expect
    {|
    val c : Core.Sealed.C.t
    val n : int
    val k : int @ local -> int
    module D : sig
      type t
      val make : int -> t
      val get : t -> int
      exception Over of t
    end
    val r : Core.Sealed.C.t -> int
    This expression has type Core.Sealed.C.t but an expression was expected of type Core.Viewer.V.I.t
    This expression has type int but an expression was expected of type Core.Sealed.C.t
    The value x has type string, which is not as general as the type int of the signature
    val f : Core.Sealed.C.t -> 'a
    |}]
;;

let%expect_test "functors in the prelude" =
  check
    {| let b = Core.Functors.Int_box.Box 1 let n = Core.Functors.Int_box.get b |};
  check
    {| module B = Core.Functors.Box (Core.Functors.Int_ord)
let same (b : B.t) : Core.Functors.Int_box.t = b |};
  check {| let forged : Core.Functors.Int_box.t = 1 |};
  [%expect
    {|
    val b : Core.Functors.Box(Core.Functors.Int_ord).t
    val n : Core.Functors.Int_ord.t
    module B = Core.Functors.Box(Core.Functors.Int_ord)
    val same : Core.Functors.Box(Core.Functors.Int_ord).t -> Core.Functors.Box(Core.Functors.Int_ord).t
    This expression has type int but an expression was expected of type Core.Functors.Box(Core.Functors.Int_ord).t
    |}]
;;

let%expect_test "errors of a seal in the prelude, where its module is used" =
  check {| let a = Core.Probe_badsig.w |};
  check {| let a = Core.Probe_badsig.B.y |};
  check {| let a = Core.Probe_badsig.B.x |};
  check {| let a = Core.Probe_badsig.B2.z |};
  check {| let a = Core.Probe_badsig.v |};
  check {| let a = Core.Probe_badsig.u |};
  check {| let f (x : Core.Probe_sigty.T.t) = x |};
  [%expect
    {|
    val a : int
    Unbound type nonexistent
    Unbound type nonexistent
    Unbound module type Nope
    Unbound type nonexistent
    Unbound type nonexistent
    Unbound type nonexistent2
    |}]
;;

let%expect_test "the prelude's names in errors of a seal" =
  check {| let a = Core.Probe_s.S.hidden |};
  check {| let a : int = Core.Probe_s.S.make 1 |};
  check {| let a = Core.Probe_s.bad |};
  [%expect
    {|
    Unbound value Core.Probe_s.S.hidden (the signature of Core.Probe_s.S hides it)
    This expression has type Core.Probe_s.S.t but an expression was expected of type int
    This expression has type Core.Probe_s.S.t but an expression was expected of type int
    |}]
;;

let%expect_test "errors of a module type in the prelude, where a seal uses it" =
  check {| let a = Core.Probe_mty.k |};
  check {| let a = Core.Probe_mty.J.y |};
  check {| let a = Core.Probe_mty.J.q |};
  check {| let a = Core.Probe_mty.O.q |};
  check {| let a = 1 |};
  [%expect
    {|
    val a : int
    Unbound type nonexistent4
    Unbound type nonexistent4
    val a : int
    val a : int
    |}]
;;

let%expect_test "a module type and a module of the same name" =
  check {| let a = Core.R_hide2.T.v |};
  check {| module M : Core.R_hide2.T = struct let u = 1 end |};
  check {| let a = Core.R_hide2.U.w |};
  check {| module M : Core.R_hide2.U = struct let u = 1 end |};
  [%expect
    {|
    val a : int
    Unbound type nope_l
    Unbound type nope_n
    Unbound type nope_m
    |}]
;;

let%expect_test "module types in the prelude see later ones, and cycles are \
                 errors"
  =
  check {| let a = Core.R_fwd.W.x |};
  check
    {|
module type F = G
module type G = sig val x : int end
module W : F = struct let x = 1 end
let a = W.x
|};
  check {| let a = Core.R_cyc2.X.x |};
  check
    {|
module A = struct module type S = B.T end
module B = struct module type T = A.S end
module X : A.S = struct let x = 1 end
let a = X.x
|};
  check {| let a = Core.R_cyc.Z.x |};
  check
    {|
module type C = D
module type D = C
module Z : C = struct let x = 1 end
let a = Z.x
|};
  [%expect
    {|
    val a : int
    module type F = sig
      val x : int
    end
    module type G = sig
      val x : int
    end
    module W : sig
      val x : int
    end
    val a : int
    Unbound module B
    Unbound module B
    The module type prelude.Core.R_cyc.C is defined in terms of itself
    The module type C is defined in terms of itself
    |}]
;;

let%expect_test "a signature item that failed to elaborate isn't missing" =
  check {| let a = Core.R_drop.Outer.Inner2.bad |};
  check
    {|
module Outer : sig
  module I : sig type t = int exception E of int module type T = sig end end
  module J : sig val z : int end
end = struct
  module I : sig
    type t = nope_r
    exception E of nope_s
    module type T = sig val v : nope_t end
  end = struct
    type t = int
    exception E of int
    module type T = sig end
  end
  module J : Nope_mty = struct let z = 1 end
end
|};
  check
    {|
module Outer : sig module Inner2 : sig val bad : int end end = struct
  module Inner2 : sig val bad : nope_q end = struct let bad = 1 end
end
|};
  [%expect
    {|
    Unbound type nope_q
    Unbound type nope_r
    Unbound type nope_s
    Unbound type nope_t
    Unbound module type Nope_mty
    Unbound type nope_q
    |}]
;;

let%expect_test "aliases of the prelude's modules" =
  check {| module M = Core.List |};
  check {| let a = Core.R_hid.k |};
  check {| let a = Core.R_hid.M.h |};
  check {| let a = Core.R_hid.j |};
  check {| module M = Core.R_x.S3.Hid |};
  [%expect
    {|
    module M = Core.List
    val a : int
    Unbound module Core.R_x.S3.Hid
    Unbound module Core.R_x.S3.Hid
    Unbound module Core.R_x.S3.Hid
    |}]
;;

let%expect_test "an alias that fails to resolve, used through types and seals" =
  check {| let v = Core.Q_al.ok |};
  check {| let v : Core.Q_al.M.t = 1 |};
  check {| type a = Core.Q_al.M.t |};
  check {| module K = Core.Q_al.Y |};
  check {| let v : Core.Q_al.Y.u = "s" |};
  check {| type a = Core.Q_al.X.t let v : a = 1 |};
  check {| type a = Core.Q_al.Y.u |};
  check {| let v (x : Core.Q_al.Y.u) = x |};
  check {| module K : sig end = Core.Q_al.Y |};
  check
    {|
module type T = sig type t = M.t end
module M = Nope
module X : T = struct type t = int end
|};
  check
    {|
module type T = sig type t = M.t end
module M = Nope
module X : T = struct type t = int end
module Y : sig type u = M.t end = struct type u = int end
|};
  check
    {|
module M = Nope
module Y : sig type u = M.t end = struct type u = int end
let v : Y.u = "s"
|};
  check
    {|
module O : sig module M : sig val y : int end end = struct module M = Nope end
|};
  [%expect
    {|
    val v : int
    Unbound module Nope
    Unbound module Nope
    Unbound module Nope
    Unbound module Nope
    Unbound module M
    Unbound module Nope
    Unbound module Nope
    Unbound module Nope
    Unbound module M
    Unbound module Nope
    Unbound module M
    Unbound module Nope
    Unbound module Nope
    Unbound module Nope
    |}]
;;

let%expect_test "a module type naming a later one of its own module, which \
                 shadows an outer one, is refused"
  =
  check
    {|
module type S = sig val x : int end
module M = struct
  module type X = sig include S end
  module type S = sig val y : int end
end
|};
  [%expect
    {| The module type S here is the one declared after it (at a.stag:5:14-15), not S: rename one of them |}]
;;

let%expect_test "a program applies a prelude functor to its own modules" =
  let my =
    {| module My = struct type t = int let compare (a : int) (b : int) = Int.sub a b end
module B = Core.Functors.Box (My)
let b = B.Box 1
let n = B.get b |}
  in
  let struct_arg =
    {| module B = Core.Functors.Box (struct type t = string let compare (a : string) (b : string) = 0 end)
let b = B.Box "x"
let s : string = B.get b |}
  in
  let unbound = {| let b : Core.Functors.Box(My).t = 1 |} in
  check my;
  check struct_arg;
  check unbound;
  check my;
  check struct_arg;
  [%expect
    {|
    module My : sig
      type t = int
      val compare : int -> int -> int
    end
    module B = Core.Functors.Box(My)
    val b : Core.Functors.Box(My).t
    val n : My.t
    module B : sig
      type t = Box of string
      val get : t -> string
    end
    val b : Core.Functors.Box(B#1).t
    val s : string
    Unbound module My
    module My : sig
      type t = int
      val compare : int -> int -> int
    end
    module B = Core.Functors.Box(My)
    val b : Core.Functors.Box(My).t
    val n : My.t
    module B : sig
      type t = Box of string
      val get : t -> string
    end
    val b : Core.Functors.Box(B#1).t
    val s : string
    |}]
;;

let%expect_test "uses of an instance of a prelude functor change no other check"
  =
  let shared = "Core.Functors.Str_cell" in
  let own = {| module C = Core.Functors.Cell (Core.Functors.Str_ord) |} in
  List.iter
    [ shared, ""; "C", own ]
    ~f:(fun (cell, prefix) ->
      let check source =
        check
          (prefix ^ String.substr_replace_all source ~pattern:"CELL" ~with_:cell)
      in
      check {| let set (p : ptr[int] @ read_only) = CELL.set p |};
      check
        {| let write u = match CELL.r with Some p -> p.* <- 1 | None -> () |};
      check
        {| let set (p : ptr[int] @ read_only) = CELL.set p
let write u = match CELL.r with Some p -> p.* <- 1 | None -> () |};
      check
        {| let fill (y : int) = let p = stack_ (Ptr.make y) in CELL.set p [@nontail] |};
      check {| let fill (y : int) = CELL.set (Ptr.make y) |};
      check {| let s = CELL.set "x" |});
  [%expect
    {|
    val set : ptr[int] @ read_only -> unit
    val write : 'a -> unit
    This is read_only, because it is annotated read_only (at a.stag:1:25-34), then p is passed to the function (at a.stag:1:38-66), then p is used (at a.stag:1:65-66), then it is passed to a function (at a.stag:1:38-66), then x is passed to the function (at <core>/functors.stag:21:14-25), then x is used (at <core>/functors.stag:21:24-25), then it is held (at <core>/functors.stag:21:24-25), then it is assigned to prelude.Core.Functors.Cell(prelude.Core.Functors.Str_ord).r (at <core>/functors.stag:21:14-25), then its type turned out to be ptr[int], which has pointers, then prelude.Core.Functors.Cell(prelude.Core.Functors.Str_ord).r is used (at a.stag:2:20-44), then p is used (at a.stag:2:60-61), then it is read from a pointer's cell, which may hold it (at a.stag:2:60-63), then it is dereferenced (at a.stag:2:60-63), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at a.stag:2:60-63)
    This is local, because it is allocated by [stack_] (at a.stag:1:30-49), then it is part of the value (at a.stag:1:30-49), then p is used (at a.stag:1:80-81), then it is passed to a function (at a.stag:1:53-81), but must be at most global, because prelude.Core.Functors.Cell(prelude.Core.Functors.Str_ord).r is a toplevel (at <core>/functors.stag:20:14-18), then its type turned out to be ptr[int], which has pointers, then prelude.Core.Functors.Cell(prelude.Core.Functors.Str_ord).r holds it (at <core>/functors.stag:20:14-18), then it is assigned to prelude.Core.Functors.Cell(prelude.Core.Functors.Str_ord).r (at <core>/functors.stag:21:14-25), then it is held (at <core>/functors.stag:21:24-25), then x is used (at <core>/functors.stag:21:24-25), then x is passed to the function (at <core>/functors.stag:21:14-25)
    val fill : int -> unit
    val s : unit
    module C = Core.Functors.Cell(Core.Functors.Str_ord)
    val set : ptr[int] @ read_only -> unit
    module C = Core.Functors.Cell(Core.Functors.Str_ord)
    val write : 'a -> unit
    This is read_only, because it is annotated read_only (at a.stag:1:80-89), then p is passed to the function (at a.stag:1:93-100), then p is used (at a.stag:1:99-100), then it is passed to a function (at a.stag:1:93-100), then x is passed to the function (at <core>/functors.stag:21:14-25), then x is used (at <core>/functors.stag:21:24-25), then it is held (at <core>/functors.stag:21:24-25), then it is assigned to prelude.Core.Functors.Cell(prelude.Core.Functors.Str_ord).r (at <core>/functors.stag:21:14-25), then its type turned out to be ptr[int], which has pointers, then prelude.Core.Functors.Cell(prelude.Core.Functors.Str_ord).r is used (at a.stag:2:20-23), then p is used (at a.stag:2:39-40), then it is read from a pointer's cell, which may hold it (at a.stag:2:39-42), then it is dereferenced (at a.stag:2:39-42), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at a.stag:2:39-42)
    This is local, because it is allocated by [stack_] (at a.stag:1:85-104), then it is part of the value (at a.stag:1:85-104), then p is used (at a.stag:1:114-115), then it is passed to a function (at a.stag:1:108-115), but must be at most global, because prelude.Core.Functors.Cell(prelude.Core.Functors.Str_ord).r is a toplevel (at <core>/functors.stag:20:14-18), then its type turned out to be ptr[int], which has pointers, then prelude.Core.Functors.Cell(prelude.Core.Functors.Str_ord).r holds it (at <core>/functors.stag:20:14-18), then it is assigned to prelude.Core.Functors.Cell(prelude.Core.Functors.Str_ord).r (at <core>/functors.stag:21:14-25), then it is held (at <core>/functors.stag:21:24-25), then x is used (at <core>/functors.stag:21:24-25), then x is passed to the function (at <core>/functors.stag:21:14-25)
    module C = Core.Functors.Cell(Core.Functors.Str_ord)
    val fill : int -> unit
    module C = Core.Functors.Cell(Core.Functors.Str_ord)
    val s : unit
    |}]
;;

let%expect_test "a program's instances of prelude modules are its own" =
  let set =
    {| module C = Core.Functors.Cell (Core.Functors.Str_ord)
let u = C.set "a" |}
  in
  let read =
    {| module C = Core.Functors.Cell (Core.Functors.Str_ord)
let x = C.r |}
  in
  let set_int =
    {| module C = Core.Functors.Cell (Core.Functors.Str_ord)
let u = C.set 1  let x = C.r |}
  in
  check read;
  check set;
  check read;
  check set_int;
  check read;
  check
    {| module S = Core.Functors.Sealed_box.Make (Core.Functors.Str_ord)
let a : string = S.get (S.make "x") |};
  check
    {| module B = Core.Functors.Box (Core.Functors.Int_ord)
let b : Core.Functors.Int_box.t = B.Box 1 |};
  [%expect
    {|
    module C = Core.Functors.Cell(Core.Functors.Str_ord)
    val x : option['_a]
    module C = Core.Functors.Cell(Core.Functors.Str_ord)
    val u : unit
    module C = Core.Functors.Cell(Core.Functors.Str_ord)
    val x : option['_a]
    module C = Core.Functors.Cell(Core.Functors.Str_ord)
    val u : unit
    val x : option[int]
    module C = Core.Functors.Cell(Core.Functors.Str_ord)
    val x : option['_a]
    module S = Core.Functors.Sealed_box.Make(Core.Functors.Str_ord)
    val a : string
    module B = Core.Functors.Box(Core.Functors.Int_ord)
    val b : Core.Functors.Box(Core.Functors.Int_ord).t
    |}]
;;

let%expect_test "signatures' functor items in the prelude" =
  check
    {| let a = Core.Functors.Int_sealed.get (Core.Functors.Int_sealed.make 3) |};
  check {| let a : int = Core.Functors.Int_sealed.make 3 |};
  check
    {| module N = Core.Functors.Named.Make (Core.Functors.Str_ord)
let a = N.make "x" |};
  check
    {| module N = Core.Functors.Bad.Make (Core.Functors.Str_ord)
let a = N.make "x" |};
  [%expect
    {|
    val a : Core.Functors.Int_ord.t
    This expression has type Core.Functors.Sealed_box.Make(Core.Functors.Int_ord).t but an expression was expected of type int
    module N = Core.Functors.Named.Make(Core.Functors.Str_ord)
    val a : Core.Functors.Named.Make(Core.Functors.Str_ord).t
    The functor Make does not match its declaration in the signature: its result does not match the signature's: The value make has type 'a -> 'a, which is not as general as the type O.t -> string of the signature
    |}]
;;

let%expect_test "a program re-seals a prelude module with a functor" =
  let reseal =
    {| module type M2 = sig
  module Make (O : Core.Functors.ORD) : sig
    type t
    val make : O.t -> t
  end
end
module X : M2 = Core.Functors.Sealed_box
module N = X.Make (Core.Functors.Str_ord)
let a = N.make "x" |}
  in
  let wider =
    {| module type M2 = sig
  module Make (O : sig type t end) : sig
    type t
  end
end
module X : M2 = Core.Functors.Sealed_box |}
  in
  check reseal;
  check wider;
  check reseal;
  [%expect
    {|
    module type M2 = sig
      module Make (O : sig
        type t
        val compare : t -> t -> int
      end) : sig
        type t
        val make : O.t -> t
      end
    end
    module X : sig
      module Make (O : sig
        type t
        val compare : t -> t -> int
      end) : sig
        type t
        val make : O.t -> t
      end
    end
    module N = X.Make(Core.Functors.Str_ord)
    val a : N.t
    The functor Make does not match its declaration in the signature: its parameter O must accept every module the signature's parameter O accepts, but O does not match O's signature: The value compare of the signature is not defined by the module
    module type M2 = sig
      module Make (O : sig
        type t
        val compare : t -> t -> int
      end) : sig
        type t
        val make : O.t -> t
      end
    end
    module X : sig
      module Make (O : sig
        type t
        val compare : t -> t -> int
      end) : sig
        type t
        val make : O.t -> t
      end
    end
    module N = X.Make(Core.Functors.Str_ord)
    val a : N.t
    |}]
;;

(* Checks and runs [source] on the treewalk interpreter, in both modes. *)
let run source =
  let run_once ?prelude_checking () =
    let output = Buffer.create 64 in
    let program =
      Parser.program ~file:"a.stag" source
      |> Result.map_error ~f:(fun e ->
        Error.create_s [%sexp (e : Parser.Error.t)])
      |> Or_error.ok_exn
    in
    (match
       Driver.check
         ~output:(Buffer.add_string output)
         ~prelude:(force custom)
         ?prelude_checking
         program
     with
     | Error { errors; partial = _ } ->
       List.iter errors ~f:(fun error ->
         Buffer.add_string output (Typecheck_error.message error ^ "\n"))
     | Ok driver ->
       (match Driver.eval driver with
        | Ok () -> ()
        | Error error -> Buffer.add_string output (Error.to_string_hum error)));
    Buffer.contents output
  in
  let units = run_once () in
  let single = run_once ~prelude_checking:With_program () in
  print_endline units;
  if not (String.equal units single)
  then print_s [%message "With the prelude checked with the program" single]
;;

let%expect_test "running instances of prelude functors" =
  let program =
    {| module My = struct type t = int let compare (a : int) (b : int) = Int.sub a b end
module B = Core.Functors.Box (My)
module C = Core.Functors.Cell (Core.Functors.Str_ord)
module S = Core.Functors.Sealed_box.Make (Core.Functors.Int_ord)
let main =
  print_int (B.get (B.Box 41));
  print_int (Core.Functors.Int_box.get (Core.Functors.Int_box.Box 2));
  C.set "cell";
  print_string (C.get "none");
  print_int (Core.Functors.Int_sealed.get (Core.Functors.Int_sealed.make 3));
  print_int (S.get (S.make 4)) |}
  in
  run program;
  run program;
  [%expect {|
    412cell34
    412cell34
    |}]
;;

let%expect_test "a program's expansions of the prelude's module types are its \
                 own"
  =
  let stamps = Stamp_counter.create () in
  let units =
    Prelude_units.find
      (force custom)
      ~const_toplevels:false
      ~interpreter:(Interpreter.create Treewalk.interpreter ~stamps)
      ~settings:Prelude_units.Settings.default
  in
  let count () =
    print_s
      [%message
        "" ~instances:(Prelude_units.Private.instance_count units : int)]
  in
  check {| let x = 1 |};
  count ();
  List.iter [ "X"; "Y"; "Z" ] ~f:(fun name ->
    check
      [%string
        {| module %{name} : Core.Nested_mty.Outer = struct module M = struct let x = 1 end end |}];
    count ());
  [%expect
    {|
    val x : int
    (instances 0)
    module X : sig
      module M : sig
        val x : int
      end
    end
    (instances 0)
    module Y : sig
      module M : sig
        val x : int
      end
    end
    (instances 0)
    module Z : sig
      module M : sig
        val x : int
      end
    end
    (instances 0)
    |}]
;;

let%expect_test "a bad application in a prelude unit, reported where it's used" =
  check {| let a = Core.Weak.n |};
  check {| let a = Core.Bad_app.ok |};
  check {| let a = Core.Bad_app.Applied.U 1 |};
  check {| let a = Core.Bad_path.ok |};
  check {| let a = Core.Bad_path.f |};
  [%expect
    {|
    val a : int
    val a : int
    The argument for the parameter O of prelude.Core.Bad_app.F does not match its signature: The value compare of the signature is not defined by the module
    val a : int
    The argument for the parameter O of prelude.Core.Bad_path.F does not match its signature: The value compare of the signature is not defined by the module
    |}]
;;

let%expect_test "a reflected path roots the arguments of a prelude functor's \
                 application"
  =
  run
    {| module My = struct type t = int let compare (a : int) (b : int) = Int.sub a b end
module B = Core.Functors.Box (My)
let rooted ty =
  match Stag.Type.expr ty with
  | Stag.Type_expr.Con (Stag.Path.Ref r, _) ->
    (match Stag.Type_ref.path r with
     | Stag.Type_ref.Path.Program names -> Core.String.concat "" ["."; Core.String.concat "." names]
     | Stag.Type_ref.Path.Prelude names -> Core.String.concat "" ["."; Core.String.concat "." names])
  | _ -> "?"
let main =
  print_endline .~(Stag.Expr.string (rooted (type B.t)));
  print_endline .~(Stag.Expr.string (rooted (type Core.Functors.Int_box.t)))
module Q = struct
  module My = struct end
  module Core = struct end
  let x : .~(Stag.Type_expr.con (rooted (type B.t)) []) = B.Box 1
  let y : .~(Stag.Type_expr.con (rooted (type .Core.Functors.Int_box.t)) []) =
    .Core.Functors.Int_box.Box 2
  let z = print_int (.Core.Functors.Int_box.get y)
end |};
  [%expect
    {|
    .Core.Functors.Box(.My).t
    .Core.Functors.Box(.Core.Functors.Int_ord).t
    2
    |}]
;;

let%expect_test "a program names an instance a prelude unit's types use" =
  check
    {| let g (x : Core.Good_path.F(Core.Good_path.A).u) = Core.Good_path.f x |};
  check {| let h = Core.Good_path.f |};
  [%expect
    {|
    val g : Core.Good_path.F(Core.Good_path.A).u -> Core.Good_path.F(Core.Good_path.A).u
    val h : Core.Good_path.F(Core.Good_path.A).u -> Core.Good_path.F(Core.Good_path.A).u
    |}]
;;

let%expect_test "a prelude unit's instance of another unit's functor" =
  check {| let s = Core.Cross_path.get (Core.Cross_path.mk "a") |};
  check
    {| let s = Core.Cross_path.mk "a" let t = match s with Core.Cross_path.FB.U s -> s |};
  check
    {| let g (x : Core.Good_path.F(Core.Cross_path.B).u) = Core.Cross_path.get x |};
  check {| let t = match Core.Cross_path.mk "a" with U s -> s |};
  check {| let s = Core.Cross_path.mk "a" let t = Core.Good_path.f s |};
  [%expect
    {|
    val s : Core.Cross_path.B.t
    val s : Core.Good_path.F(Core.Cross_path.B).u
    val t : Core.Cross_path.B.t
    val g : Core.Good_path.F(Core.Cross_path.B).u -> Core.Cross_path.B.t
    val t : Core.Cross_path.B.t
    This expression has type Core.Good_path.F(Core.Cross_path.B).u but an expression was expected of type Core.Good_path.F(Core.Good_path.A).u
    |}]
;;

let%expect_test "a program's applications of a prelude functor are its own" =
  let stamps = Stamp_counter.create () in
  let units =
    Prelude_units.find
      (force custom)
      ~const_toplevels:false
      ~interpreter:(Interpreter.create Treewalk.interpreter ~stamps)
      ~settings:Prelude_units.Settings.default
  in
  let count () =
    print_s
      [%message
        "" ~instances:(Prelude_units.Private.instance_count units : int)]
  in
  check {| let x = 1 |};
  count ();
  List.iter [ "A1"; "A2"; "A3" ] ~f:(fun name ->
    check
      [%string
        {| module %{name} = struct type t = int let compare (a : int) (b : int) = Int.sub a b end
module B = Core.Functors.Box (%{name})
let b = B.Box 1 |}];
    count ());
  [%expect
    {|
    val x : int
    (instances 0)
    module A1 : sig
      type t = int
      val compare : int -> int -> int
    end
    module B = Core.Functors.Box(A1)
    val b : Core.Functors.Box(A1).t
    (instances 0)
    module A2 : sig
      type t = int
      val compare : int -> int -> int
    end
    module B = Core.Functors.Box(A2)
    val b : Core.Functors.Box(A2).t
    (instances 0)
    module A3 : sig
      type t = int
      val compare : int -> int -> int
    end
    module B = Core.Functors.Box(A3)
    val b : Core.Functors.Box(A3).t
    (instances 0)
    |}]
;;

let%expect_test "a bad application in a prelude functor's instance" =
  check {| let a = Core.Bad_nested_app.f |};
  check {| let a = Core.Bad_nested_type.f |};
  [%expect
    {|
    The argument for the parameter O of prelude.Core.Bad_nested_app.G does not match its signature: The value compare of the signature is not defined by the module
    The argument for the parameter O of prelude.Core.Bad_nested_type.G does not match its signature: The value compare of the signature is not defined by the module
    |}]
;;

let%expect_test "a functor declared directly inside Core is resolved as its \
                 own prelude unit"
  =
  let direct_functor =
    match
      Parser.program
        ~file:"<core>/direct_box.stag"
        {|
module Direct_box (O : sig type t  val x : t end) = struct
  type t = Box of O.t
  let v = Box O.x
end
|}
    with
    | Ok toplevels -> toplevels
    | Error error -> raise_s [%sexp (error : Parser.Error.t)]
  in
  let prelude_toplevels =
    List.map (prelude ()) ~f:(fun (toplevel : Syntax.Toplevel.t) ->
      match toplevel.txt with
      | Syntax.Toplevel.Module (name, items) when String.equal name.txt "Core"
        ->
        { toplevel with
          txt = Syntax.Toplevel.Module (name, items @ direct_functor)
        }
      | _ -> toplevel)
  in
  let check source =
    let toplevels =
      match Parser.program ~file:"a.stag" source with
      | Ok toplevels -> toplevels
      | Error error -> raise_s [%sexp (error : Parser.Error.t)]
    in
    let stamps = Stamp_counter.create () in
    let tc =
      Typecheck.create
        ~stamps
        ~prelude:prelude_toplevels
        ~interpreter:(Interpreter.create Stag_treewalk.interpreter ~stamps)
        ()
    in
    match Typecheck.typecheck tc ~program:toplevels with
    | Ok checked -> print_endline (Signature.to_string_hum checked.signature)
    | Error { errors; _ } ->
      List.iter errors ~f:(fun error ->
        print_endline (Typecheck_error.message error))
  in
  check
    {|
module A = struct type t = int  let x = 42 end
module B = Core.Direct_box (A)
let z = B.v
|};
  [%expect
    {|
    module A : sig
      type t = int
      val x : int
    end
    module B = Core.Direct_box(A)
    val z : Core.Direct_box(A).t
    |}]
;;

let%expect_test "Core modules are sealed in signature dependency order" =
  (* [Alpha] comes before [Zeta] alphabetically, yet [alpha.stagi] refers to
     [Zeta.t] and hides [Alpha.secret]. *)
  let core =
    Prelude.Sources.embedded.core
    @ [ { Source_file.path = "<core>/alpha.stag"
        ; contents =
            {|module Zeta = struct type s = string end
type t = { z : Core.Zeta.t; z2 : .Core.Zeta.t; local_s : Zeta.s }
let make (z : Core.Zeta.t) = { z = z; z2 = z; local_s = "ok" }
let secret = 42|}
        }
      ; { Source_file.path = "<core>/zeta.stag"
        ; contents = {|type t = int
let zero : t = 0|}
        }
      ]
  in
  let interfaces =
    Prelude.Sources.embedded.interfaces
    @ [ { Source_file.path = "<core>/alpha.stagi"
        ; contents =
            {|module Zeta : sig type s = string end
type t = { z : Core.Zeta.t; z2 : .Core.Zeta.t; local_s : Zeta.s }
val make : Core.Zeta.t -> t @@ const|}
        }
      ; { Source_file.path = "<core>/zeta.stagi"
        ; contents = {|type t = int
val zero : t @@ const|}
        }
      ]
  in
  let prelude =
    match Prelude.parse { Prelude.Sources.embedded with core; interfaces } with
    | Ok toplevels -> toplevels
    | Error error -> raise_s [%sexp (error : Source_file.Error.t)]
  in
  check ~prelude {|let v = Core.Alpha.make Core.Zeta.zero|};
  check ~prelude {|let v = Core.Alpha.secret|};
  [%expect
    {|
    val v : Core.Alpha.t
    Unbound value Core.Alpha.secret (the signature of Core.Alpha hides it)
    |}]
;;
