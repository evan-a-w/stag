open! Import
open Test_helpers

let jit_lib = "../../jit/runner/stag_jit_runner.so"

let diff_source ?(runtime_codegen = false) source =
  let tw_out, tw_err = run_treewalk_source source in
  (match tw_err with
   | None -> ()
   | Some err -> raise_s [%message "Treewalk failed" (err : Error.t)]);
  let re_out, re_err = run_runtime_eval_source source in
  (match re_err with
   | None -> ()
   | Some err -> raise_s [%message "Runtime_eval failed" (err : Error.t)]);
  if not (String.equal tw_out re_out)
  then
    raise_s
      [%message
        "Treewalk vs Runtime_eval stdout mismatch"
          (tw_out : string)
          (re_out : string)];
  let prog =
    if not runtime_codegen
    then lower_source_exn source
    else (
      let source_file = { Source_file.path = "test.stag"; contents = source } in
      let prog_src =
        Stag_jit.Program_source.create ~expect_tests:true [ source_file ]
      in
      let rt_driver =
        match
          Driver.check_files
            ~interpreter:Runtime_eval.interpreter
            [ source_file ]
        with
        | Ok d -> d
        | Error errors ->
          raise_s [%message "Check_files error" (errors : Driver.Error.t list)]
      in
      let rt = Runtime_eval.of_interpreter (Driver.interpreter rt_driver) in
      let prog =
        Exn.protect
          ~finally:(fun () -> Runtime_eval.destroy rt)
          ~f:(fun () ->
            let toplevels = Driver.eval_order rt_driver in
            let extra_exprs =
              Stag_jit.Program_source.extra_exprs prog_src rt_driver
            in
            Core_ir.Lower.of_lower
              (Runtime_eval.lower rt)
              ~state:(Runtime_eval.runtime_state rt)
              ~toplevels
              ~extra_exprs
              ~runtime_codegen:
                { Core_ir.Runtime_codegen.program =
                    Stag_jit.Program_source.to_string prog_src
                ; lib = Filename_unix.realpath jit_lib
                }
              ()
            |> Or_error.ok_exn)
      in
      Or_error.ok_exn (Core_ir.Verify.check_program prog);
      prog)
  in
  let c_res = compile_and_run_program ~runtime_codegen prog in
  if c_res.exit_code <> 0 || not (String.is_empty c_res.stderr)
  then raise_s [%message "Native (C runtime) failed" (c_res : Run_result.t)];
  let stag_res =
    compile_and_run_program
      ~runtime_codegen
      ~rt_archive:Stag_runtime_archive.content
      prog
  in
  if not (Run_result.equal c_res stag_res)
  then
    raise_s
      [%message
        "C runtime vs Stag runtime mismatch"
          (c_res : Run_result.t)
          (stag_res : Run_result.t)];
  if not (String.equal tw_out c_res.stdout)
  then
    raise_s
      [%message
        "Treewalk vs Native stdout mismatch"
          (tw_out : string)
          ~native:(c_res.stdout : string)];
  print_string tw_out
;;

let%expect_test "pack named modules, functors, inline structs with captures, \
                 and type-directed pack/unpack"
  =
  diff_source
    {|
module type MATH = sig
  val base : int
  val add_base : int -> int
end

module M1 = struct
  let base = 10
  let add_base x = Int.add x base
end

module Make (A : sig val n : int end) = struct
  let base = Int.mul A.n 2
  let add_base x = Int.add x base
end

module Two = struct
  let n = 7
end

let apply_math (p : (module MATH)) x =
  let module M = (val p) in
  Int.add M.base (M.add_base x)

let make_inline k =
  let offset = Int.add k 1 in
  (module struct
    let base = offset
    let add_base x = Int.add x (Int.mul offset 2)
  end : MATH)

let _ =
  let p1 : (module MATH) = (module M1) in
  let p2 : (module MATH) = (module Make(Two)) in
  let p3 = make_inline 5 in
  print_int (apply_math p1 3);
  print_endline "";
  print_int (apply_math p2 3);
  print_endline "";
  print_int (apply_math p3 3);
  print_endline ""
|};
  [%expect {|
    23
    31
    21
    |}]
;;

let%expect_test "abstract types behind box, ptr, and Stag.Type.t" =
  diff_source
    {|
module type DYN = sig
  type t
  val ty : Stag.Type.t[t]
  val value : box[t]
  val cell : ptr[t]
  val show : box[t] -> string
  val show_cell : ptr[t] -> string
  val bump : ptr[t] -> unit
end

module Int_dyn = struct
  type t = int
  let ty = type int
  let value = Box.make 42
  let cell = Ptr.make 100
  let show (b : box[t]) = Int.to_string b.*
  let show_cell (p : ptr[t]) = Int.to_string p.*
  let bump (p : ptr[t]) = p.* <- Int.add p.* 1
end

module Str_dyn = struct
  type t = string
  let ty = type string
  let value = Box.make "hello"
  let cell = Ptr.make "world"
  let show (b : box[t]) = b.*
  let show_cell (p : ptr[t]) = p.*
  let bump (p : ptr[t]) = p.* <- String.append p.* "!"
end

let use_dyn (p : (module DYN)) =
  let module D = (val p) in
  print_endline (D.show D.value);
  D.bump D.cell;
  print_endline (D.show_cell D.cell);
  match Stag.Type.expr D.ty with
  | Stag.Type_expr.Con (Stag.Path.Ref r, []) ->
    print_endline (String.append "type: " (Stag.Type_ref.name r))
  | _ ->
    print_endline "other"

let _ =
  use_dyn (module Int_dyn : DYN);
  use_dyn (module Str_dyn : DYN)
|};
  [%expect
    {|
    42
    101
    type: int
    hello
    world!
    type: string
    |}]
;;

let%expect_test "with type constraints, polymorphic functions, and \
                 heterogeneous lists"
  =
  diff_source
    {|
module type SHOW = sig
  type t
  val x : box[t]
  val show : box[t] -> string
end

module type OPS = sig
  type t
  val zero : t
  val combine : t -> t -> t
  val to_string : t -> string
end

module Int_ops = struct
  type t = int
  let zero = 0
  let combine a b = Int.add a b
  let to_string n = Int.to_string n
end

module Str_ops = struct
  type t = string
  let zero = ""
  let combine a b = String.append a b
  let to_string s = s
end

let fold_ops (ops : (module OPS with type t = 'a)) (xs : list['a]) : string =
  let module O = (val ops) in
  let go acc ys =
    match ys with
    | Nil -> O.to_string acc
    | Cons * (h, t) -> go (O.combine acc h) t
  in
  go O.zero xs

let show_all (items : list[(module SHOW)]) =
  let go (ys : list[(module SHOW)]) =
    match ys with
    | Nil -> ()
    | Cons * (p, rest) ->
      let module S = (val p) in
      print_endline (S.show S.x);
      go rest
  in
  go items

let _ =
  print_endline (fold_ops (module Int_ops : OPS with type t = int) [1; 2; 3; 4]);
  print_endline (fold_ops (module Str_ops : OPS with type t = string) ["a"; "b"; "c"]);
  let s1 : (module SHOW) =
    (module struct
      type t = int
      let x = Box.make 99
      let show (b : box[t]) = Int.to_string b.*
    end)
  in
  let s2 : (module SHOW) =
    (module struct
      type t = string
      let x = Box.make "stag"
      let show (b : box[t]) = b.*
    end)
  in
  show_all [s1; s2]
|};
  [%expect {|
    10
    abc
    99
    stag
    |}]
;;

let%expect_test "val mut aliasing both local let mut and toplevel let mut" =
  diff_source
    {|
type pair = { a : int; b : int }

module type COUNTER = sig
  val mut count : int
  val mut pair : pair
  val inc : unit -> unit
  val get : unit -> int
end

module Top_counter = struct
  let mut count = 10
  let mut pair = { a = 1; b = 2 }
  let inc (_ : unit) = count <- Int.add count 1
  let get (_ : unit) = count
end

let make_local_counter init =
  let mut count = init in
  (module struct
    let mut count = count
    let mut pair = { a = 3; b = 4 }
    let inc (_ : unit) = count <- Int.add count 1
    let get (_ : unit) = count
  end : COUNTER)

let exercise (p : (module COUNTER)) =
  let module C = (val p) in
  print_int C.count;
  print_string " ";
  C.inc ();
  print_int C.count;
  print_string " ";
  C.count <- Int.add C.count 5;
  print_int (C.get ());
  print_string " ";
  let r = &C.count in
  r.* <- Int.add r.* 100;
  print_int C.count;
  print_string " ";
  print_int (C.get ());
  print_string " ";
  let pp = &C.pair in
  pp.*.b <- Int.add pp.*.b 10;
  let pa = &C.pair.a in
  pa.* <- Int.add pa.* 20;
  print_int C.pair.a;
  print_string ":";
  print_int C.pair.b;
  print_endline ""

let _ =
  let top_pkg : (module COUNTER) = (module Top_counter) in
  exercise top_pkg;
  print_int Top_counter.count;
  print_string " ";
  print_int Top_counter.pair.a;
  print_string ":";
  print_int Top_counter.pair.b;
  print_endline "";
  Top_counter.inc ();
  let module T = (val top_pkg) in
  print_int T.count;
  print_endline "";
  let loc_pkg = make_local_counter 20 in
  exercise loc_pkg
|};
  [%expect
    {|
    10 11 16 116 116 21:12
    116 21:12
    117
    20 21 26 126 126 23:14
    |}]
;;

let%expect_test "exception items in packages: raise, catch, distinguish, and \
                 capture in closures"
  =
  diff_source
    {|
module type FAIL = sig
  exception Boom of int
  val fail_with : int -> int
end

module F1 = struct
  exception Boom of int
  let fail_with n = raise (Boom n)
end

module F2 = struct
  exception Boom of int
  let fail_with n = raise (Boom (Int.mul n 10))
end

let run_catch (p1 : (module FAIL)) (p2 : (module FAIL)) =
  let module A = (val p1) in
  let module B = (val p2) in
  (* Catch own exception *)
  let r1 =
    match A.fail_with 7 with
    | v -> v
    | exception A.Boom n -> n
    | exception B.Boom _ -> -1
  in
  (* Distinguish two packages' exceptions *)
  let r2 =
    match B.fail_with 7 with
    | v -> v
    | exception A.Boom _ -> -1
    | exception B.Boom n -> n
  in
  (* Raise via package, catch statically via F1.Boom *)
  let r3 =
    match raise (A.Boom 55) with
    | v -> v
    | exception F1.Boom n -> n
  in
  (* Raise statically via F1.Boom, catch via package A.Boom *)
  let r4 =
    match raise (F1.Boom 66) with
    | v -> v
    | exception A.Boom n -> n
  in
  (* Catch inside a closure capturing A *)
  let catcher = fun f ->
    match f () with
    | v -> v
    | exception A.Boom n -> Int.add n 1000
  in
  let r5 = catcher (fun (_ : unit) -> raise (A.Boom 9)) in
  print_int r1; print_string " ";
  print_int r2; print_string " ";
  print_int r3; print_string " ";
  print_int r4; print_string " ";
  print_int r5; print_endline ""

let _ =
  run_catch (module F1 : FAIL) (module F2 : FAIL)
|};
  [%expect {|
    7 70 55 66 1009
    |}]
;;

let%expect_test "nested modules in packages and repacking to smaller signature" =
  diff_source
    {|
module type SMALL = sig
  val mut x : int
  exception E of string
end

module type BIG = sig
  val label : string
  module Inner : SMALL
end

module Impl = struct
  let label = "outer"
  module Inner = struct
    let mut x = 5
    exception E of string
  end
end

let _ =
  let big : (module BIG) = (module Impl) in
  let module B = (val big) in
  print_endline B.label;
  let small : (module SMALL) = (module B.Inner) in
  let module S = (val small) in
  S.x <- 42;
  print_int B.Inner.x;
  print_string " ";
  print_int Impl.Inner.x;
  print_endline "";
  match raise (S.E "repacked") with
  | () -> ()
  | exception B.Inner.E msg -> print_endline msg
|};
  [%expect {|
    outer
    42 42
    repacked
    |}]
;;

let%expect_test "stack-allocated package inside region_ and empty packages" =
  diff_source
    {|
module type EMPTY = sig
  type t
end

module type ADDER = sig
  val add : int -> int
end

let use_empty (p : (module EMPTY)) =
  let module E = (val p) in
  123

let run_regional x =
  region_ (
    let local_box = stack_ (Box.make x) in
    let p : (module ADDER) @ local =
      stack_ (module struct
        let add y = Int.add local_box.* y
      end : ADDER)
    in
    let module A = (val p) in
    A.add 30
  )

let _ =
  let e : (module EMPTY) = (module struct type t = int end) in
  print_int (use_empty e);
  print_string " ";
  print_int (run_regional 12);
  print_endline ""
|};
  [%expect {|
    123 42
    |}]
;;

let%expect_test "staging: quotes with pack/unpack, Code.run, and persistent \
                 compile-time packages"
  =
  diff_source
    ~runtime_codegen:true
    {|
module type S_PORTABLE = sig
  val x : int
  val f : int -> int
  exception Boom of int
end

module type S_MUT = sig
  val x : int
  val mut c : int
  val f : int -> int
  exception Boom of int
end

module M = struct
  let x = 10
  let f y = Int.add y 5
  exception Boom of int
end

let ct_pkg : (module S_PORTABLE) =
  .~(
    let p : (module S_PORTABLE) =
      (module struct
        let x = M.x
        let f = M.f
        exception Boom of int
      end : S_PORTABLE)
    in
    .< p >.)

let _ =
  (* Persistent compile-time package lifted into native code (val, closure, exn) *)
  let module P = (val ct_pkg) in
  print_int P.x;
  print_string " ";
  print_int (P.f 7);
  print_string " ";
  let caught =
    match raise (P.Boom 88) with
    | v -> v
    | exception P.Boom n -> n
  in
  print_int caught;
  print_endline "";
  (* Runtime quote containing pack, unpack, val mut, and exception + Code.run *)
  let c1 = .<
    let p = (module struct
      let x = 100
      let mut c = 3
      let f y = Int.add y c
      exception Boom of int
    end : S_MUT) in
    let module R = (val p) in
    R.c <- Int.add R.c 1;
    let a = R.f R.x in
    let b =
      match raise (R.Boom a) with
      | v -> v
      | exception R.Boom n -> n
    in
    b
  >. in
  print_int (Stag.Code.run c1);
  print_string " ";
  (* Runtime quote catching exception from a persistent outer package *)
  let c2 = .<
    let module Q = (val ct_pkg) in
    match raise (Q.Boom 77) with
    | v -> v
    | exception Q.Boom n -> n
  >. in
  print_int (Stag.Code.run c2);
  print_endline ""
|};
  [%expect {|
    10 12 88
    104 77
    |}]
;;

let%expect_test "Blocking #1: generative local exceptions do not cross-catch \
                 across calls"
  =
  diff_source
    {|
module type T = sig
  type a
  val v : box[a]
  val measure : box[a] -> int
end

module type EXN_PKG = sig
  exception E of int
  val throw : int -> int
end

let bool_str b =
  match b with
  | true -> "true"
  | false -> "false"

let make_exn_pair (p : (module T)) =
  let module M = (val p) in
  let module E = struct
    exception Boom of box[M.a]
  end in
  let throw (_ : unit) : unit = raise (E.Boom M.v) in
  let catch (f : unit -> unit) : int =
    match f () with
    | () -> 0
    | exception E.Boom b -> M.measure b
  in
  throw, catch

let make_exn_pkg (k : int) : (module EXN_PKG) =
  (module struct
    exception E of int
    let throw x = raise (E (Int.add x k))
  end : EXN_PKG)

let _ =
  let p_int : (module T) =
    (module struct
      type a = int
      let v = Box.make 42
      let measure (b : box[int]) = b.*
    end : T)
  in
  let p_str : (module T) =
    (module struct
      type a = string
      let v = Box.make "hello"
      let measure (b : box[string]) = String.length b.*
    end : T)
  in
  match make_exn_pair p_int with
  | throw_int, catch_int ->
    (match make_exn_pair p_str with
     | throw_str, catch_str ->
       print_int (catch_int throw_int);
       print_string " ";
       print_int (catch_str throw_str);
       print_endline "";
       (* Second call must NOT catch first call's Boom (would segfault calling String.length on 42!) *)
       let cross_caught =
         match catch_str throw_int with
         | _ -> true
         | exception _ -> false
       in
       print_endline (bool_str cross_caught);
       (* First call still catches its own Boom after second call fails to match it *)
       let nested =
         catch_int (fun (_ : unit) ->
           let _ = catch_str throw_int in
           ())
       in
       print_int nested;
       print_endline "";
       (* Packed generative exceptions from two calls are distinct *)
       let ep1 = make_exn_pkg 10 in
       let ep2 = make_exn_pkg 20 in
       let module A = (val ep1) in
       let module B = (val ep2) in
       let r1 =
         match A.throw 5 with
         | v -> v
         | exception B.E _ -> -1
         | exception A.E n -> n
       in
       let r2 =
         match B.throw 5 with
         | v -> v
         | exception A.E _ -> -1
         | exception B.E n -> n
       in
       print_int r1;
       print_string " ";
       print_int r2;
       print_endline "")
|};
  [%expect {|
    42 5
    false
    42
    15 25
    |}]
;;

let%expect_test "Blocking #7: CSP of unpacked stage-0 package inside quotes \
                 and Code.run"
  =
  diff_source
    ~runtime_codegen:true
    {|
module type S = sig
  val x : int
  exception E of int
end

let ct_pkg : (module S) =
  (module struct
    let x = 33
    exception E of int
  end : S)

let csp_val (p : (module S) @ portable) =
  let module M = (val p) in
  .< M.x >.

let csp_exn (p : (module S) @ portable) =
  let module M = (val p) in
  .< match raise (M.E 99) with
     | v -> v
     | exception M.E n -> n >.

let ct_val = .~(csp_val ct_pkg)
let ct_exn = .~(csp_exn ct_pkg)

let _ =
  print_int ct_val;
  print_string " ";
  print_int ct_exn;
  print_string " ";
  print_int (Stag.Code.run (csp_val ct_pkg));
  print_string " ";
  print_int (Stag.Code.run (csp_exn ct_pkg));
  print_endline ""
|};
  [%expect {|
    33 99 33 99
    |}]
;;

let%expect_test "Blocking #8: using toplevel let mut in earlier splice/SCC \
                 before packing in later SCC"
  =
  diff_source
    ~runtime_codegen:true
    {|
module type COUNTER = sig
  val mut c : int
end

module M = struct
  let mut c = 10
end

let bump_and_read (_ : unit) =
  M.c <- Int.add M.c 5;
  M.c

(* Earlier splice builds code referencing bump_and_read (and thus M.c)
   before the later SCC packs M (aliasing M.c) into a module package. *)
let earlier_fn =
  .~(
    let c = .< bump_and_read () >. in
    .< fun (_ : unit) -> .~c >.)

let packed : (module COUNTER) = (module M)

let _ =
  print_int (earlier_fn ());
  print_string " ";
  print_int M.c;
  print_string " ";
  let module C = (val packed) in
  C.c <- Int.add C.c 100;
  print_int M.c;
  print_string " ";
  M.c <- Int.add M.c 7;
  print_int C.c;
  print_string " ";
  print_int (Stag.Code.run .< M.c >.);
  print_endline ""
|};
  [%expect {|
    15 15 115 122 122
    |}]
;;

let%expect_test "splicing quotes with Pack, Package_addr_mut, \
                 Dynamic_exception, and stack_ (module ...)"
  =
  diff_source
    ~runtime_codegen:true
    {|
module type MUT_EXN = sig
  val mut n : int
  exception E of int
end

module type EXN_ONLY = sig
  exception E of int
end

module type ADDER = sig
  val add : int -> int
end

let outer_pkg : (module EXN_ONLY) =
  (module struct
    exception E of int
  end : EXN_ONLY)

let make_splice_code (p : (module EXN_ONLY) @ portable) =
  let module Outer = (val p) in
  let inner = .<
    let lp = (module struct
      let mut n = 40
      exception E of int
    end : MUT_EXN) in
    let module L = (val lp) in
    let r = &L.n in
    r.* <- Int.add r.* 2;
    let from_outer =
      match raise (Outer.E 7) with
      | v -> v
      | exception Outer.E k -> k
    in
    let from_stack =
      region_ (
        let b = stack_ (Box.make 10) in
        let sp : (module ADDER) @ local =
          stack_ (module struct
            let add y = Int.add b.* y
          end : ADDER)
        in
        let module A = (val sp) in
        A.add 5
      )
    in
    Int.add (Int.add L.n from_outer) from_stack
  >. in
  .< .~inner >.

let ct_result = .~(make_splice_code outer_pkg)

let _ =
  print_int ct_result;
  print_string " ";
  print_int (Stag.Code.run (make_splice_code outer_pkg));
  print_endline ""
|};
  [%expect {|
    64 64
    |}]
;;

let%expect_test "concrete local module sealed with abstract type across all \
                 backends"
  =
  diff_source
    {|
let run (_ : unit) =
  let module M : sig
    type t
    val x : t
    val f : t -> t
    val to_int : t -> int
  end = struct
    type t = int
    let x = 41
    let f y = Int.add y 1
    let to_int y = y
  end in
  M.to_int (M.f M.x)

let _ =
  print_int (run ());
  print_endline ""
|};
  [%expect {|
    42
    |}]
;;

let%expect_test "intra-package PModule_alias and aliased submodule packed into \
                 package"
  =
  diff_source
    {|
module type INTRA = sig
  module A : sig
    type t = int
    val x : t
  end
  module B = A
end

module Impl = struct
  module A = struct
    type t = int
    let x = 21
  end
  module B = A
end

module Other = struct
  type t = int
  let v = Box.make 55
end

module type WITH_SUB = sig
  module Sub : sig
    type t
    val v : box[t]
  end
end

let use_intra (p : (module INTRA)) =
  let module M = (val p) in
  Int.add M.A.x M.B.x

let pack_aliased (_ : unit) : (module WITH_SUB) =
  (module struct
    module Sub = Other
  end : WITH_SUB)

let _ =
  let p : (module INTRA) = (module Impl) in
  print_int (use_intra p);
  print_string " ";
  let q = pack_aliased () in
  let module Q = (val q) in
  let _ = Q.Sub.v in
  print_int Other.v.*;
  print_endline ""
|};
  [%expect {|
    42 55
    |}]
;;

let%expect_test "Blocking #6: Pack with data-stack pointers in \
                 mode-polymorphic function is GC-safe"
  =
  diff_source
    {|
module type BOX_HOLDER = sig
  val b : box[int]
end

let gc_churn n =
  let loop i acc =
    match Int.le i 0 with
    | true -> acc
    | false ->
      let a = Array.make 64 i in
      loop (Int.sub i 1) (Int.add acc a.[0])
  in
  loop n 0

let pack_and_read (x : box[int]) =
  let p =
    (module struct
      let b = x
    end : BOX_HOLDER)
  in
  let _ = gc_churn 50 in
  let module H = (val p) in
  H.b.*

let _ =
  (* Heap call *)
  let hb = Box.make 10 in
  print_int (pack_and_read hb);
  print_string " ";
  (* Local / data-stack call inside region_ *)
  let local_res =
    region_ (
      let sb = stack_ (Box.make 77) in
      pack_and_read sb
    )
  in
  print_int local_res;
  print_endline ""
|};
  [%expect {|
    10 77
    |}]
;;

let%expect_test "Round 2 #1: sealing val mut package slot to immutable val \
                 executes safely across all backends"
  =
  diff_source
    {|
module type S_MUT = sig
  val mut x : int
end

let run (_ : unit) =
  let p : (module S_MUT) =
    (module struct
      let mut x = 10
    end : S_MUT)
  in
  let module W = (val p) in
  W.x <- 42;
  let module M : sig val x : int end = (val p) in
  let a = M.x in
  W.x <- 99;
  Int.add a M.x

let _ =
  print_int (run ());
  print_endline ""
|};
  [%expect {|
    141
    |}]
;;

let%expect_test "Round 2 #2: spliced Pack_ir, Package_set_mut, and \
                 Dynamic_exn_construct do not leak data-stack pointers"
  =
  diff_source
    ~runtime_codegen:true
    {|
module type BOX_VAL = sig
  val b : box[int]
end

module type BOX_MUT = sig
  val mut b : box[int]
end

module type BOX_EXN = sig
  exception Boom of box[int]
end

let gc_churn n =
  let loop i acc =
    match Int.le i 0 with
    | true -> acc
    | false ->
      let a = Array.make 64 i in
      loop (Int.sub i 1) (Int.add acc a.[0])
  in
  loop n 0

let make_spliced (_ : unit) =
  let inner = .<
    let make_pkg (n : int) : (module BOX_VAL) =
      (module struct
        let b = Box.make n
      end : BOX_VAL)
    in
    let p = make_pkg 42 in
    let _ = gc_churn 50 in
    let module V = (val p) in
    let r1 = V.b.* in

    let mp : (module BOX_MUT) =
      (module struct
        let mut b = Box.make 0
      end : BOX_MUT)
    in
    let store_in_fn (q : (module BOX_MUT)) (n : int) : unit =
      let module M = (val q) in
      M.b <- Box.make n
    in
    store_in_fn mp 77;
    let _ = gc_churn 50 in
    let module M = (val mp) in
    let r2 = M.b.* in

    let ep : (module BOX_EXN) =
      (module struct
        exception Boom of box[int]
      end : BOX_EXN)
    in
    let raise_in_fn (q : (module BOX_EXN)) (n : int) : int =
      let module E = (val q) in
      raise (E.Boom (Box.make n))
    in
    let r3 =
      let module E = (val ep) in
      match raise_in_fn ep 99 with
      | v -> v
      | exception E.Boom b ->
        let _ = gc_churn 50 in
        b.*
    in
    Int.add (Int.add r1 r2) r3
  >. in
  .< .~inner >.

let ct_res = .~(make_spliced ())

let _ =
  print_int ct_res;
  print_string " ";
  print_int (Stag.Code.run (make_spliced ()));
  print_endline ""
|};
  [%expect {|
    218 218
    |}]
;;

let%expect_test "Round 2 #5 & NB #2: submodule Sub.t referenced by sibling and \
                 outer local PModule_alias across all backends"
  =
  diff_source
    {|
module type S = sig
  module Sub : sig
    type t
    val make : int -> box[t]
  end
  val get : box[Sub.t] -> int
end

let run_sub (_ : unit) =
  let p : (module S) =
    (module struct
      module Sub = struct
        type t = int
        let make n = Box.make (Int.add n 1)
      end
      let get (b : box[Sub.t]) = Int.mul b.* 2
    end : S)
  in
  let module U = (val p) in
  let a = U.get (U.Sub.make 20) in
  let module M : S = struct
    module Sub = struct
      type t = int
      let make n = Box.make (Int.add n 10)
    end
    let get (b : box[Sub.t]) = Int.mul b.* 3
  end in
  let b = M.get (M.Sub.make 5) in
  Int.add a b

let run_outer_alias (_ : unit) =
  let module Outer = struct
    let x = 13
  end in
  let module Inner : sig
    module B = Outer
  end = struct
    module B = Outer
  end in
  Inner.B.x

let _ =
  print_int (run_sub ());
  print_string " ";
  print_int (run_outer_alias ());
  print_endline ""
|};
  [%expect {|
    87 13
    |}]
;;

let%expect_test "Round 2 #6: Mono_type.Key distinguishes packages with \
                 different PType variant/record definitions"
  =
  diff_source
    {|
module type INT_V = sig
  type t = A of int
  val x : t
end

module type STR_V = sig
  type t = A of string
  val x : t
end

let id (p : 'a) : 'a = p

let _ =
  let p1 : (module INT_V) =
    id
      (module struct
        type t = A of int
        let x = A 42
      end : INT_V)
  in
  let p2 : (module STR_V) =
    id
      (module struct
        type t = A of string
        let x = A "hello"
      end : STR_V)
  in
  let module M1 = (val p1) in
  let module M2 = (val p2) in
  (match M1.x with
   | M1.A n -> print_int n);
  print_string " ";
  (match M2.x with
   | M2.A s -> print_endline s)
|};
  [%expect {|
    42 hello
    |}]
;;

let%expect_test "Round 3 #2: generative exception tags lifted across closures, \
                 partials, static and dynamic envs"
  =
  diff_source
    {|
let res_static_closure =
  .~(let module M = struct
       exception E of int
       let mk x = E x
     end in
     .< match raise (M.mk 42) with
        | exception M.E n -> n
        | _ -> -1 >.)

let res_static_partial =
  .~(let module M = struct
       exception E of int
       let mk2 a b = E (Int.add a b)
       let f = mk2 10
     end in
     .< match raise (M.f 32) with
        | exception M.E n -> n
        | _ -> -1 >.)

let res_dyn_closure =
  .~(let module M = struct
       exception E of int
       let k = .< 5 >.
       let mk x =
         let _ = k in
         E x
     end in
     .< match raise (M.mk 42) with
        | exception M.E n -> n
        | _ -> -1 >.)

let res_dyn_partial =
  .~(let module M = struct
       exception E of int
       let k = .< 2 >.
       let mk2 a b =
         let _ = k in
         E (Int.add a b)
       let f = mk2 10
     end in
     .< match raise (M.f 32) with
        | exception M.E n -> n
        | _ -> -1 >.)

let _ =
  print_int res_static_closure;
  print_string " ";
  print_int res_static_partial;
  print_string " ";
  print_int res_dyn_closure;
  print_string " ";
  print_int res_dyn_partial;
  print_endline ""
|};
  [%expect {|
    42 42 42 42
    |}]
;;

let%expect_test "Round 3 #4: sibling and nested packages with polymorphic \
                 records and variants across all backends"
  =
  diff_source
    {|
module type S1 = sig
  val r : { `a : int }
  val v : [ `A of int | `B of string ]
end

module type S2 = sig
  val r : { `b : string }
  val v : [ `C of bool ]
end

module type OUTER = sig
  val r : { `a : int }
  val v : [ `A of int | `B of string ]
  val inner : (module S2)
end

let id (x : 'a) : 'a = x

let _ =
  let p1 : (module S1) =
    (module struct
      let r = { `a = 42 }
      let v : [ `A of int | `B of string ] = `A 7
    end : S1)
  in
  let p2 : (module S2) =
    (module struct
      let r = { `b = "hi" }
      let v : [ `C of bool ] = `C true
    end : S2)
  in
  let pair = id (p1, p2) in
  match pair with
  | (q1, q2) ->
    let module M1 = (val q1) in
    let module M2 = (val q2) in
    let n1 =
      match M1.v with
      | `A k -> Int.add M1.r.`a k
      | `B _ -> 0
    in
    let s2 =
      match M2.v with
      | `C true -> M2.r.`b
      | `C false -> "no"
    in
    let outer : (module OUTER) =
      id
        (module struct
          let r = { `a = 100 }
          let v : [ `A of int | `B of string ] = `B "ok"
          let inner = p2
        end : OUTER)
    in
    let module O = (val outer) in
    let module I = (val O.inner) in
    let os =
      match O.v with
      | `A _ -> "bad"
      | `B s -> s
    in
    print_int n1;
    print_string " ";
    print_string s2;
    print_string " ";
    print_int O.r.`a;
    print_string " ";
    print_string os;
    print_string " ";
    print_endline I.r.`b
|};
  [%expect {|
    49 hi 100 ok hi
    |}]
;;

let%expect_test "a package type constrained by its enclosing signature's type" =
  diff_source
    {|
module type OPS = sig
  type k : unsized
  val step : ptr[(unit =[int]=> bool)[k]] @ local -> step[int, bool]
end

module type R = sig
  type k : unsized
  val ops : (module OPS with type k = k)
  val mut co : (unit =[int]=> bool)[k]
end

let make_ops (_ : ptr[(unit =[int]=> bool)['k]] @ local) =
  (module struct
    let step (p : ptr[(unit =[int]=> bool)['k]] @ local) = resume p ()
  end : OPS with type k = 'k)

let make (c : (unit =[int]=> bool)['k]) : (module R) =
  (module struct
    let mut co = c
    let ops = make_ops (&co)
  end : R)

let show (s : step[int, bool]) =
  match s with
  | Yield n -> print_endline (Int.to_string n)
  | Return true -> print_endline "true"
  | Return false -> print_endline "false"

let _ =
  let r = make (fun (_ : unit) => yield 1; yield 2; true) in
  let module M = (val r : R) in
  let module O = (val M.ops : OPS with type k = M.k) in
  show (O.step (&M.co));
  show (O.step (&M.co));
  show (O.step (&M.co))
|};
  [%expect {|
    1
    2
    true
    |}]
;;
