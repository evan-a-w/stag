open! Import
open Test_helpers

let jit_lib = "../../jit/runner/stag_jit_runner.so"

let diff_source ?(runtime_codegen = false) ?(test_o2 = true) source =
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
  let opt_levels =
    if test_o2 then [ Llvm.Opt_level.O0; Llvm.Opt_level.O2 ] else [ O0 ]
  in
  List.iter opt_levels ~f:(fun opt_level ->
    let c_res = compile_and_run_program ~opt_level ~runtime_codegen prog in
    if c_res.exit_code <> 0 || not (String.is_empty c_res.stderr)
    then
      raise_s
        [%message
          "Native (C runtime) failed"
            (opt_level : Llvm.Opt_level.t)
            (c_res : Run_result.t)];
    let stag_res =
      compile_and_run_program
        ~opt_level
        ~runtime_codegen
        ~rt_archive:Stag_runtime_archive.content
        prog
    in
    if not (Run_result.equal c_res stag_res)
    then
      raise_s
        [%message
          "C runtime vs Stag runtime mismatch"
            (opt_level : Llvm.Opt_level.t)
            (c_res : Run_result.t)
            (stag_res : Run_result.t)];
    if not (String.equal tw_out c_res.stdout)
    then
      raise_s
        [%message
          "Treewalk vs Native stdout mismatch"
            (opt_level : Llvm.Opt_level.t)
            (tw_out : string)
            ~native:(c_res.stdout : string)]);
  print_string tw_out
;;

let diff_runtime_error_source ~expected_substring source =
  let check_contains ~backend msg =
    if not (String.is_substring msg ~substring:expected_substring)
    then
      raise_s
        [%message
          "Runtime error message mismatch"
            (backend : string)
            (expected_substring : string)
            (msg : string)]
  in
  let _tw_out, tw_err = run_treewalk_source source in
  (match tw_err with
   | None -> raise_s [%message "Treewalk unexpectedly succeeded"]
   | Some err -> check_contains ~backend:"treewalk" (Error.to_string_hum err));
  let _re_out, re_err = run_runtime_eval_source source in
  (match re_err with
   | None -> raise_s [%message "Runtime_eval unexpectedly succeeded"]
   | Some err ->
     check_contains ~backend:"runtime_eval" (Error.to_string_hum err));
  let prog = lower_source_exn source in
  List.iter [ Llvm.Opt_level.O0; Llvm.Opt_level.O2 ] ~f:(fun opt_level ->
    let c_res = compile_and_run_program ~opt_level prog in
    if c_res.exit_code = 0
    then
      raise_s
        [%message
          "Native (C runtime) unexpectedly succeeded"
            (opt_level : Llvm.Opt_level.t)
            (c_res : Run_result.t)];
    check_contains ~backend:"c_runtime" c_res.stderr;
    let stag_res =
      compile_and_run_program
        ~opt_level
        ~rt_archive:Stag_runtime_archive.content
        prog
    in
    if stag_res.exit_code = 0
    then
      raise_s
        [%message
          "Native (Stag runtime) unexpectedly succeeded"
            (opt_level : Llvm.Opt_level.t)
            (stag_res : Run_result.t)];
    check_contains ~backend:"stag_runtime" stag_res.stderr);
  printf "matched runtime error across all backends: %s\n" expected_substring
;;

let diff_persisted_source ~persisted_prefix source =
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
  let program =
    match Parser.program ~file:"test.stag" source with
    | Ok p -> p
    | Error err -> raise_s [%message "Parse error" (err : Parser.Error.t)]
  in
  let driver =
    match Driver.check ~interpreter:Runtime_eval.interpreter program with
    | Ok d -> d
    | Error failed ->
      raise_s
        [%message
          "Typecheck error"
            (failed.errors : Stag_typecheck.Typecheck_error.t list)]
  in
  let rt = Runtime_eval.of_interpreter (Driver.interpreter driver) in
  let prog =
    Exn.protect
      ~finally:(fun () -> Runtime_eval.destroy rt)
      ~f:(fun () ->
        Or_error.ok_exn (Driver.eval driver);
        let checked = Driver.checked driver in
        let lower = Runtime_eval.lower rt in
        let p_idents =
          Driver.eval_order driver
          |> List.filter ~f:(fun ident ->
            String.is_prefix
              (Typed.Toplevel_ident.name ident).name
              ~prefix:persisted_prefix)
        in
        let stamps = Stag_common.Stamp_counter.create ~first:1_000_000 () in
        let persist_map =
          List.fold
            p_idents
            ~init:Typed.Toplevel_ident.Map.empty
            ~f:(fun acc ident ->
              let toplevel = Typed.Toplevel_ident.to_ident ident in
              let fresh =
                Typed.Ident.refresh
                  stamps
                  toplevel
                  ~info:(Or_error.ok_exn (Typed.Ident.info toplevel))
              in
              Map.set acc ~key:ident ~data:fresh)
        in
        let rooted_vals =
          List.map p_idents ~f:(fun ident ->
            let fresh = Map.find_exn persist_map ident in
            let v =
              Or_error.ok_exn
                (Runtime_eval.find
                   rt
                   ~ident:(Typed.Toplevel_ident.to_ident ident))
            in
            let snap = Runtime_eval.Value.snapshot v in
            Runtime_eval.Lower.add_persistent
              lower
              ~ident:fresh
              ~entry:
                (Value
                   { snap
                   ; capture_ty = snap.ty
                   ; capture_modes = Stag_eval.Captures.Modes.compile_time
                   });
            v)
        in
        let rec rewrite_expr (e : Typed.Expr.t) : Typed.Expr.t =
          let e =
            match e.desc with
            | Var (Bound (Toplevel ident), views)
            | Var (Persistent (Toplevel ident), views)
            | Var (By_symbol ident, views) ->
              (match Map.find persist_map ident with
               | Some fresh ->
                 { e with desc = Var (Persistent (Local fresh), views) }
               | None -> e)
            | _ -> e
          in
          Typed.Expr.map_children e ~f:(fun _ child -> rewrite_expr child)
        in
        let extra_exprs =
          List.mapi checked.program.expect_tests ~f:(fun i t ->
            sprintf "expect_%d" i, rewrite_expr t.body)
        in
        let prog =
          Core_ir.Lower.of_lower
            lower
            ~state:(Runtime_eval.runtime_state rt)
            ~toplevels:[]
            ~extra_exprs
            ()
          |> Or_error.ok_exn
        in
        ignore (Sys.opaque_identity rooted_vals : Runtime_eval.Value.t list);
        Or_error.ok_exn (Core_ir.Verify.check_program prog);
        prog)
  in
  List.iter [ Llvm.Opt_level.O0; Llvm.Opt_level.O2 ] ~f:(fun opt_level ->
    let c_res = compile_and_run_program ~opt_level prog in
    if c_res.exit_code <> 0 || not (String.is_empty c_res.stderr)
    then
      raise_s
        [%message
          "Persistent C runtime failed"
            (opt_level : Llvm.Opt_level.t)
            (c_res : Run_result.t)];
    let stag_res =
      compile_and_run_program
        ~opt_level
        ~rt_archive:Stag_runtime_archive.content
        prog
    in
    if not (Run_result.equal c_res stag_res)
    then
      raise_s
        [%message
          "Persistent C vs Stag mismatch"
            (opt_level : Llvm.Opt_level.t)
            (c_res : Run_result.t)
            (stag_res : Run_result.t)];
    if not (String.equal tw_out c_res.stdout)
    then
      raise_s
        [%message
          "Persistent Treewalk vs Native mismatch"
            (opt_level : Llvm.Opt_level.t)
            (tw_out : string)
            ~native:(c_res.stdout : string)]);
  print_string tw_out
;;

let run_native_gc_source source =
  let prog = lower_source_exn source in
  let out = ref None in
  List.iter [ Llvm.Opt_level.O0; Llvm.Opt_level.O2 ] ~f:(fun opt_level ->
    let c_res = compile_and_run_program ~opt_level prog in
    if c_res.exit_code <> 0 || not (String.is_empty c_res.stderr)
    then
      raise_s
        [%message
          "Native GC (C runtime) failed"
            (opt_level : Llvm.Opt_level.t)
            (c_res : Run_result.t)];
    let stag_res =
      compile_and_run_program
        ~opt_level
        ~rt_archive:Stag_runtime_archive.content
        prog
    in
    if not (Run_result.equal c_res stag_res)
    then
      raise_s
        [%message
          "Native GC C vs Stag mismatch"
            (opt_level : Llvm.Opt_level.t)
            (c_res : Run_result.t)
            (stag_res : Run_result.t)];
    match !out with
    | None -> out := Some c_res.stdout
    | Some prev ->
      if not (String.equal prev c_res.stdout)
      then
        raise_s
          [%message
            "Native GC O0 vs O2 mismatch"
              (prev : string)
              ~o2:(c_res.stdout : string)]);
  print_string (Option.value_exn !out)
;;

let%expect_test "1. single and two hidden unsized payloads with nested vtable \
                 package (RUNNER / RUNNER_OPS)"
  =
  diff_source
    {|
module type RUNNER_OPS = sig
  type t : unsized
  val step : ptr[t] -> int
  val peek : ptr[t] @ read_only -> int
  val reset : ptr[t] -> ptr[t] @ read_only -> unit
end

module type RUNNER = sig
  type t : unsized
  val mut co : t
  val fresh : t
  val ops : (module RUNNER_OPS with type t = t)
end

type small_co = { count : int; stride : int }
type big_co = { a : int; b : string; c : int; d : box[int] }

let make_small_runner (init : int) (stride : int) : (module RUNNER) =
  (module struct
    type t = small_co
    let mut co = { count = init; stride = stride }
    let fresh = { count = init; stride = stride }
    let ops : (module RUNNER_OPS with type t = small_co) =
      (module struct
        type t = small_co
        let step (p : ptr[t]) =
          let v = p.*.count in
          p.* <- { count = Int.add v p.*.stride; stride = p.*.stride };
          v
        let peek (p : ptr[t] @ read_only) = p.*.count
        let reset (dst : ptr[t]) (src : ptr[t] @ read_only) =
          dst.* <- src.*
      end : RUNNER_OPS with type t = small_co)
  end : RUNNER)

let make_big_runner (init : int) (label : string) : (module RUNNER) =
  (module struct
    type t = big_co
    let mut co = { a = init; b = label; c = String.length label; d = Box.make init }
    let fresh = { a = init; b = label; c = String.length label; d = Box.make init }
    let ops : (module RUNNER_OPS with type t = big_co) =
      (module struct
        type t = big_co
        let step (p : ptr[t]) =
          let cur = p.* in
          let out = Int.add cur.a (Int.add cur.c cur.d.*) in
          p.* <- { a = Int.add cur.a 10; b = cur.b; c = cur.c; d = Box.make (Int.add cur.d.* 1) };
          out
        let peek (p : ptr[t] @ read_only) =
          Int.add p.*.a p.*.d.*
        let reset (dst : ptr[t]) (src : ptr[t] @ read_only) =
          dst.* <- src.*
      end : RUNNER_OPS with type t = big_co)
  end : RUNNER)

let drive (r : (module RUNNER)) =
  let module R = (val r) in
  let module O = (val R.ops) in
  let s1 = O.step (&R.co) in
  let s2 = O.step (&R.co) in
  let p1 = O.peek (&R.co) in
  let pf = O.peek (&R.fresh) in
  O.reset (&R.co) (&R.fresh);
  let p2 = O.peek (&R.co) in
  let s3 = O.step (&R.co) in
  print_int s1; print_string " ";
  print_int s2; print_string " ";
  print_int p1; print_string " ";
  print_int pf; print_string " ";
  print_int p2; print_string " ";
  print_int s3; print_endline ""

let iter_list f xs =
  let go l =
    match l with
    | Nil -> ()
    | Cons b ->
      match b.* with
      | (x, rest) -> f x; go rest
  in
  go xs

let _ =
  let runners = [ make_small_runner 10 3; make_big_runner 100 "hello" ] in
  iter_list drive runners
|};
  [%expect {|
    10 13 16 10 10 10
    205 216 222 200 200 205
    |}]
;;

let%expect_test "2 & 3. zero-sized (unit) and mixed scalar+pointer unsized \
                 payloads under GC stress with only &S.x rooted"
  =
  run_native_gc_source
    {|
external gc_collect : unit -> unit = "stag_gc_collect"

module type UNIT_ONLY = sig
  type t : unsized
  val x : t
end

module type UNIT_WITH_FN = sig
  type t : unsized
  val x : t
  val tag : int
  val check : ptr[t] @ read_only -> int
end

type mixed_payload =
  | Empty
  | Pair of int * string * box[int]

module type MIXED_UNSIZED = sig
  type t : unsized
  val payload : t
  val mut acc : t
  val inspect : ptr[t] @ read_only -> int
  val bump : ptr[t] -> int
end

let alloc_garbage n =
  let loop i acc =
    match Int.le i 0 with
    | true -> acc
    | false ->
      let b = Box.make (i, "garbage") in
      match b.* with
      | (k, _) -> loop (Int.sub i 1) (Int.add acc k)
  in
  loop n 0

let make_unit_only (_ : unit) : (module UNIT_ONLY) =
  (module struct
    type t = unit
    let x = ()
  end : UNIT_ONLY)

let make_unit_with_fn (t_val : int) : (module UNIT_WITH_FN) =
  let captured = Box.make t_val in
  (module struct
    type t = unit
    let x = ()
    let tag = t_val
    let check (_ : ptr[t] @ read_only) = captured.*
  end : UNIT_WITH_FN)

let make_mixed (n : int) (s : string) : (module MIXED_UNSIZED) =
  (module struct
    type t = mixed_payload
    let payload = Pair (n, s, Box.make (Int.mul n 2))
    let mut acc = Pair (Int.add n 1, String.append s "!", Box.make (Int.mul n 3))
    let inspect (p : ptr[t] @ read_only) =
      match p.* with
      | Empty -> 0
      | Pair (a, str, bx) -> Int.add a (Int.add (String.length str) bx.*)
    let bump (p : ptr[t]) =
      match p.* with
      | Empty -> 0
      | Pair (a, str, bx) ->
        let next = Int.add a 1 in
        p.* <- Pair (next, str, Box.make (Int.add bx.* 10));
        Int.add next (Int.add (String.length str) bx.*)
  end : MIXED_UNSIZED)

let test_unit_gc (_ : unit) =
  let module U0 = (val make_unit_only ()) in
  let p0 = &U0.x in
  let module U1 = (val make_unit_with_fn 99) in
  let p1 = &U1.x in
  let check_fn = U1.check in
  let _ = alloc_garbage 500 in
  gc_collect ();
  let _ = alloc_garbage 500 in
  gc_collect ();
  let _ = p0 in
  check_fn p1

let test_mixed_gc (_ : unit) =
  let module M = (val make_mixed 10 "stag") in
  let p_val = &M.payload in
  let p_mut = &M.acc in
  let inspect = M.inspect in
  let bump = M.bump in
  let _ = alloc_garbage 500 in
  gc_collect ();
  let r1 = inspect p_val in
  let r2 = bump p_mut in
  let _ = alloc_garbage 500 in
  gc_collect ();
  let r3 = inspect p_val in
  let r4 = inspect p_mut in
  print_int r1; print_string " ";
  print_int r2; print_string " ";
  print_int r3; print_string " ";
  print_int r4; print_endline ""

let _ =
  print_int (test_unit_gc ());
  print_endline "";
  test_mixed_gc ()
|};
  [%expect {|
    99
    34 47 34 57
    |}]
;;

let%expect_test "4. local / stack_ packages with inline unsized val and val mut"
  =
  diff_source
    {|
module type LOCAL_CELL = sig
  type t : unsized
  val mut cur : t
  val base_tag : int
  val add_and_get : ptr[t] @ local -> int -> int
end

type pair_s = { x : int; y : string }

let run_in_region (base : int) (s : string) : int =
  region_ (
    let local_box = stack_ (Box.make base) in
    let p =
      stack_ (module struct
        type t = pair_s
        let mut cur = { x = local_box.*; y = s }
        let base_tag = Int.add local_box.* 100
        let add_and_get (p : ptr[t] @ local) (d : int) =
          let next = Int.add p.*.x d in
          p.* <- { x = next; y = p.*.y };
          Int.add next (String.length p.*.y)
      end : LOCAL_CELL)
    in
    let module L = (val p) in
    let a = L.add_and_get (&L.cur) 5 in
    let b = L.add_and_get (&L.cur) 7 in
    let p_tag = &L.base_tag in
    Int.add a (Int.add b p_tag.*)
  )

let _ =
  print_int (run_in_region 10 "abc");
  print_endline "";
  print_int (run_in_region 1 "hello");
  print_endline ""
|};
  [%expect {|
    153
    130
    |}]
;;

let%expect_test "5. repacking: val mut aliasing, val sharing, existing module \
                 let mut aliasing vs snapshot-on-seal"
  =
  diff_source
    {|
module type FULL = sig
  type t : unsized
  val x : t
  val mut y : t
  val get : ptr[t] @ read_only -> int
  val set : ptr[t] -> int -> unit
end

module type VIEW = sig
  type t : unsized
  val x : t
  val mut y : t
  val get : ptr[t] @ read_only -> int
  val set : ptr[t] -> int -> unit
end

module type SNAPSHOT = sig
  type t : unsized
  val y : t
  val get : ptr[t] @ read_only -> int
end

type box_int = { v : int; tag : string }

let repack_view (p : (module FULL)) : (module VIEW) =
  let module M = (val p) in
  (module M : VIEW)

module Existing = struct
  type t = box_int
  let x = { v = 10; tag = "ex" }
  let mut y = { v = 20; tag = "ey" }
  let get (p : ptr[t] @ read_only) = Int.add p.*.v (String.length p.*.tag)
  let set (p : ptr[t]) (n : int) = p.* <- { v = n; tag = p.*.tag }
end

let _ =
  let p1 : (module FULL) =
    (module struct
      type t = box_int
      let x = { v = 1; tag = "a" }
      let mut y = { v = 2; tag = "bb" }
      let get (p : ptr[t] @ read_only) = Int.add p.*.v (String.length p.*.tag)
      let set (p : ptr[t]) (n : int) = p.* <- { v = n; tag = p.*.tag }
    end : FULL)
  in
  let p2 = repack_view p1 in
  let module M1 = (val p1) in
  let module M2 = (val p2) in
  print_int (M1.get (&M1.x)); print_string " ";
  print_int (M2.get (&M2.x)); print_string " ";
  print_int (M1.get (&M1.y)); print_string " ";
  M1.set (&M1.y) 50;
  print_int (M2.get (&M2.y)); print_string " ";
  M2.set (&M2.y) 75;
  print_int (M1.get (&M1.y)); print_endline "";

  let p_alias : (module FULL) = (module Existing : FULL) in
  let p_snap : (module SNAPSHOT) = (module Existing : SNAPSHOT) in
  let module A = (val p_alias) in
  let module S = (val p_snap) in
  print_int (A.get (&A.y)); print_string " ";
  print_int (S.get (&S.y)); print_string " ";
  Existing.y <- { v = 99; tag = "changed" };
  print_int (A.get (&A.y)); print_string " ";
  print_int (S.get (&S.y)); print_string " ";
  A.set (&A.y) 200;
  print_int Existing.y.v; print_endline "";

  let module L = struct
    type t = box_int
    let x = { v = 5; tag = "l" }
    let mut y = { v = 6; tag = "ll" }
    let get (p : ptr[t] @ read_only) = p.*.v
    let set (p : ptr[t]) (n : int) = p.* <- { v = n; tag = p.*.tag }
  end in
  let q1 : (module FULL) = (module L : FULL) in
  let q2 : (module FULL) = (module L : FULL) in
  let module Q1 = (val q1) in
  let module Q2 = (val q2) in
  Q1.set (&Q1.y) 333;
  print_int (Q2.get (&Q2.y)); print_endline ""
|};
  [%expect {|
    2 2 4 52 77
    22 22 106 22 200
    333
    |}]
;;

let%expect_test "6a. compile-time (const / persistent) immutable packages with \
                 inline unsized fields, unit unsized, repack, box[Self.t], and \
                 captured &M.x"
  =
  diff_source
    {|
module type STATIC_PKG = sig
  type t : unsized
  val x : t @@ portable
  val b : box[t] @@ portable
  val read : ptr[t @@ portable] @ read_only -> int @@ portable
  val read_box : box[t] -> int @@ portable
end

module type STATIC_VIEW = sig
  type t : unsized
  val x : t @@ portable
  val read : ptr[t @@ portable] @ read_only -> int @@ portable
end

type entry = { k : int; msg : string }

let make_static_pkg (k : int) (msg : string) : (module STATIC_PKG) =
  (module struct
    type t = entry
    let x = { k = k; msg = msg }
    let b = Box.make { k = Int.add k 100; msg = msg }
    let read (p : ptr[t @@ portable] @ read_only) =
      Int.add p.*.k (String.length p.*.msg)
    let read_box (bx : box[t]) = Int.add bx.*.k (String.length bx.*.msg)
  end : STATIC_PKG)

let ct_static : (module STATIC_PKG) = make_static_pkg 42 "const"

let ct_unit : (module STATIC_VIEW) =
  (module struct
    type t = unit
    let x = ()
    let read (_ : ptr[t @@ portable] @ read_only) = 77
  end : STATIC_VIEW)

let ct_repack : (module STATIC_VIEW) =
  let module M = (val ct_static) in
  (module M : STATIC_VIEW)

let ct_captured_ptr : unit -> int =
  let module M = (val ct_static) in
  let p = &M.x in
  fun (_ : unit) -> M.read p

let lift_all (p_s : (module STATIC_PKG) @ portable)
    (p_u : (module STATIC_VIEW) @ portable)
    (p_r : (module STATIC_VIEW) @ portable)
    (f_p : (unit -> int) @ portable) =
  .<
    let module S = (val p_s) in
    let a = S.read (&S.x) in
    let b = S.read_box S.b in
    let module U = (val p_u) in
    let u = U.read (&U.x) in
    let module R = (val p_r) in
    let r = R.read (&R.x) in
    let c = f_p () in
    print_int a; print_string " ";
    print_int b; print_string " ";
    print_int u; print_string " ";
    print_int r; print_string " ";
    print_int c; print_endline ""
  >.

let _ = .~(lift_all ct_static ct_unit ct_repack ct_captured_ptr)
|};
  [%expect {| 47 147 77 47 47 |}]
;;

let%expect_test "6b. dynamic persistent lifting of compile-time mutable \
                 unsized packages (Mut_inline + repacked aliasing + Exn)"
  =
  diff_persisted_source
    ~persisted_prefix:"p_"
    {|
module type MUT_PKG = sig
  type t : unsized
  val mut state : t
  val fresh : t
  exception Boom of int
  val bump : ptr[t] -> int
  val peek : ptr[t] @ read_only -> int
end

type entry = { k : int; msg : string }

let p_mut : (module MUT_PKG) =
  (module struct
    type t = entry
    let mut state = { k = 10; msg = "mut" }
    let fresh = { k = 10; msg = "mut" }
    exception Boom of int
    let bump (p : ptr[t]) =
      let v = p.*.k in
      p.* <- { k = Int.add v 1; msg = p.*.msg };
      Int.add v (String.length p.*.msg)
    let peek (p : ptr[t] @ read_only) = Int.add p.*.k (String.length p.*.msg)
  end : MUT_PKG)

let p_repack : (module MUT_PKG) =
  let module M = (val p_mut) in
  (module M : MUT_PKG)

let%expect_test "persisted_mut_unsized" =
  let module M1 = (val p_mut) in
  let module M2 = (val p_repack) in
  let a = M1.bump (&M1.state) in
  let b = M2.bump (&M2.state) in
  let c = M1.peek (&M1.state) in
  let d = M2.peek (&M2.fresh) in
  let e =
    match raise (M1.Boom 88) with
    | v -> v
    | exception M2.Boom n -> n
  in
  print_int a; print_string " ";
  print_int b; print_string " ";
  print_int c; print_string " ";
  print_int d; print_string " ";
  print_int e; print_endline ""
|};
  [%expect {| 13 14 15 13 88 |}]
;;

let%expect_test "7 & 8. generics over 'a : unsized (ptr, box, list[box], \
                 Stag.Type.expr, &(b.*)) and sized val &S.x"
  =
  diff_source
    {|
module type SHOW_BOX = sig
  type t : unsized
  val tag : int
  val x : t
  val b1 : box[t]
  val b2 : box[t]
  val ty : Stag.Type.t[t]
  val show : ptr[t] @ read_only -> int
  val show_box : box[t] -> int
end

let id_ptr (p : ptr['a] @ 'm) : ptr['a] @ 'm with 'a : unsized = p

let addr_of_box (b : box['a]) : box['a] with 'a : unsized = &(b.*)

let is_con_type (ty : Stag.Type.t['a]) : int with 'a : unsized =
  match Stag.Type.expr ty with
  | Stag.Type_expr.Con (_, _) -> 1
  | _ -> 0

let count_boxes (xs : list[box['a]]) : int with 'a : unsized =
  let go acc l =
    match l with
    | Nil -> acc
    | Cons cell ->
      match cell.* with
      | (_, rest) -> go (Int.add acc 1) rest
  in
  go 0 xs

let apply_all (f : box['a] -> int) (xs : list[box['a]]) : int
    with 'a : unsized =
  let go acc l =
    match l with
    | Nil -> acc
    | Cons cell ->
      match cell.* with
      | (b, rest) -> go (Int.add acc (f (addr_of_box b))) rest
  in
  go 0 xs

type show_rec = { v : int; s : string }

let make_show (tag_val : int) : (module SHOW_BOX) =
  (module struct
    type t = show_rec
    let tag = tag_val
    let x = { v = tag_val; s = "ok" }
    let b1 = Box.make { v = Int.add tag_val 1; s = "one" }
    let b2 = Box.make { v = Int.add tag_val 2; s = "two!" }
    let ty = type show_rec
    let show (p : ptr[t] @ read_only) = Int.add p.*.v (String.length p.*.s)
    let show_box (b : box[t]) = Int.add b.*.v (String.length b.*.s)
  end : SHOW_BOX)

let _ =
  let p = make_show 10 in
  let module M = (val p) in
  let p_tag : ptr[int] @ read_only = &M.tag in
  let p_x = id_ptr (&M.x) in
  let xs = [ M.b1; M.b2 ] in
  let ty_is_con = is_con_type M.ty in
  print_int p_tag.*; print_string " ";
  print_int (M.show p_x); print_string " ";
  print_int (M.show_box (addr_of_box M.b1)); print_string " ";
  print_int (count_boxes xs); print_string " ";
  print_int (apply_all M.show_box xs); print_string " ";
  print_int ty_is_con; print_endline ""
|};
  [%expect {| 10 12 14 2 30 1 |}]
;;

let%expect_test "9. Stag.Code.run (JIT) with unsized packages and 'a : unsized" =
  diff_source
    ~runtime_codegen:true
    {|
module type JIT_UNSIZED = sig
  type t : unsized
  val mut st : t
  val init : t
  val step : ptr[t] -> int
  val peek : ptr[t] @ read_only -> int
end

type jit_rec = { n : int; label : string }

let id_ptr (p : ptr['a] @ 'm) : ptr['a] @ 'm with 'a : unsized = p

let make_code (base : int) =
  .<
    let p : (module JIT_UNSIZED) =
      (module struct
        type t = jit_rec
        let mut st = { n = base; label = "jit" }
        let init = { n = Int.add base 100; label = "init" }
        let step (r : ptr[t]) =
          let cur = r.* in
          r.* <- { n = Int.add cur.n 5; label = cur.label };
          Int.add cur.n (String.length cur.label)
        let peek (r : ptr[t] @ read_only) =
          Int.add r.*.n (String.length r.*.label)
      end : JIT_UNSIZED)
    in
    let p2 : (module JIT_UNSIZED) =
      (module struct
        type t = int
        let mut st = Int.add base 1
        let init = 2
        let step (r : ptr[t]) =
          let v = r.* in
          r.* <- Int.add v 1;
          v
        let peek (r : ptr[t] @ read_only) = r.*
      end : JIT_UNSIZED)
    in
    let module M = (val p) in
    let module N = (val p2) in
    let a = M.step (id_ptr (&M.st)) in
    let b = M.step (id_ptr (&M.st)) in
    let c = M.peek (id_ptr (&M.init)) in
    let d = Int.add (N.step (&N.st)) (N.peek (&N.init)) in
    Int.add (Int.add a (Int.add b c)) d
  >.

let _ =
  print_int (Stag.Code.run (make_code 10));
  print_endline "";
  print_int (Stag.Code.run (make_code 20));
  print_endline ""
|};
  [%expect {|
    158
    198
    |}]
;;

let%expect_test "10. captured let mut as unsized val mut + persisted &M.state \
                 in closure (Finding 1a)"
  =
  diff_persisted_source
    ~persisted_prefix:"ct_"
    {|
module type CAPTURED_MUT = sig
  type t : unsized
  val mut state : t
  val bump_internal : unit -> int
  val bump_ptr : ptr[t] -> int
  val read : ptr[t] @ read_only -> int
end

type cap_rec = { n : int; tag : string }

let ct_pkg : (module CAPTURED_MUT) =
  (module struct
    type t = cap_rec
    let mut state = { n = 10; tag = "cap" }
    let bump_internal (_ : unit) =
      let cur = state in
      state <- { n = Int.add cur.n 1; tag = cur.tag };
      Int.add state.n (String.length state.tag)
    let bump_ptr (p : ptr[t]) =
      let cur = p.* in
      p.* <- { n = Int.add cur.n 10; tag = cur.tag };
      Int.add p.*.n (String.length p.*.tag)
    let read (p : ptr[t] @ read_only) =
      Int.add p.*.n (String.length p.*.tag)
  end : CAPTURED_MUT)

let ct_closure : unit -> int =
  let module M = (val ct_pkg) in
  let p = &M.state in
  let _ = M.bump_internal () in
  fun (_ : unit) ->
    let a = M.read p in
    let b = M.bump_ptr p in
    let c = M.bump_internal () in
    Int.add a (Int.add b c)

let%expect_test "persisted_captured_mut" =
  let r1 = ct_closure () in
  let module M = (val ct_pkg) in
  let r2 = M.read (&M.state) in
  let r3 = M.bump_internal () in
  let r4 = M.bump_ptr (&M.state) in
  print_int r1; print_string " ";
  print_int r2; print_string " ";
  print_int r3; print_string " ";
  print_int r4; print_endline ""
|};
  [%expect {| 63 25 26 36 |}]
;;

let%expect_test "11. local module sealing unsized val mut as immutable val \
                 preserves live aliasing"
  =
  diff_source
    {|
module type RW_UNSIZED = sig
  type t : unsized
  val mut x : t
  val set : ptr[t] -> int -> unit
  val read : ptr[t] @ read_only -> int
end

module type RO_UNSIZED = sig
  type t : unsized
  val x : t
  val read : ptr[t] @ read_only -> int
end

type box_rec = { v : int; s : string }

let make_rw (init : int) : (module RW_UNSIZED) =
  (module struct
    type t = box_rec
    let mut x = { v = init; s = "alias" }
    let set (p : ptr[t]) (k : int) =
      p.* <- { v = k; s = p.*.s }
    let read (p : ptr[t] @ read_only) =
      Int.add p.*.v (String.length p.*.s)
  end : RW_UNSIZED)

let _ =
  let p = make_rw 10 in
  let module M = (val p) in
  let module N : RO_UNSIZED = M in
  let a = N.read (&N.x) in
  M.set (&M.x) 40;
  let b = N.read (&N.x) in
  M.set (&M.x) 95;
  let c = N.read (&N.x) in
  print_int a; print_string " ";
  print_int b; print_string " ";
  print_int c; print_endline ""
|};
  [%expect {| 15 45 100 |}]
;;

let%expect_test "12. persisted closure capturing box[M.t] + Some M.b, and \
                 stack_->Heap repacked package (Findings 1b & 1c)"
  =
  diff_persisted_source
    ~persisted_prefix:"ct_"
    {|
module type BOX_MOD = sig
  type t : unsized
  val b : box[t]
  val show : box[t] -> int
end

module type STACK_SRC = sig
  type t : unsized
  val mut b : box[t]
  val mut show : box[t] -> int
end

module type HEAP_DST = sig
  type t : unsized
  val b : box[t]
  val show : box[t] -> int
end

type item = { a : int; label : string }

let ct_box_pkg : (module BOX_MOD) =
  (module struct
    type t = item
    let b = Box.make { a = 30; label = "boxed" }
    let show (x : box[t]) = Int.add x.*.a (String.length x.*.label)
  end : BOX_MOD)

let ct_read_box_closure : unit -> int =
  let module M = (val ct_box_pkg) in
  let opt_b = Some M.b in
  let direct_b = M.b in
  fun (_ : unit) ->
    let v1 = M.show direct_b in
    let v2 =
      match opt_b with
      | None -> 0
      | Some bx -> M.show bx
    in
    Int.add v1 v2

let ct_repacked_from_stack : (module HEAP_DST) =
  let make_heap (_ : unit) =
    region_ (
      let s_pkg =
        stack_ (module struct
          type t = item
          let mut b = Box.make { a = 50; label = "stk" }
          let mut show =
            fun (x : box[t]) -> Int.add x.*.a (String.length x.*.label)
        end : STACK_SRC)
      in
      let module S = (val s_pkg) in
      let h : (module HEAP_DST) =
        (module struct
          type t = S.t
          let b = S.b
          let show = S.show
        end : HEAP_DST)
      in
      h
    )
  in
  make_heap ()

let%expect_test "persisted_1b_1c" =
  let r1 = ct_read_box_closure () in
  let module H = (val ct_repacked_from_stack) in
  let r2 = H.show H.b in
  print_int r1; print_string " ";
  print_int r2; print_endline ""
|};
  [%expect {| 70 53 |}]
;;

let%expect_test "13. cyclic persisted unsized package" =
  diff_persisted_source
    ~persisted_prefix:"ct_"
    {|
module type CYC_UNSIZED = sig
  type t : unsized
  val mut hook : unit -> int
  val mut payload : t
  val read : ptr[t] @ read_only -> int
  val set_k : ptr[t] -> int -> unit
  val set_self_fn : ptr[t] -> (unit -> int) -> unit
  val call_self_fn : ptr[t] @ read_only -> int
end

type cyc_data = { k : int; name : string; self_fn : unit -> int }

let ct_cyclic : (module CYC_UNSIZED) =
  let p : (module CYC_UNSIZED) =
    (module struct
      type t = cyc_data
      let mut hook = fun (_ : unit) -> 0
      let mut payload =
        { k = 40; name = "cycle"; self_fn = fun (_ : unit) -> 0 }
      let read (r : ptr[t] @ read_only) = Int.add r.*.k (String.length r.*.name)
      let set_k (r : ptr[t]) (v : int) =
        let c = r.* in
        r.* <- { k = v; name = c.name; self_fn = c.self_fn }
      let set_self_fn (r : ptr[t]) (f : unit -> int) =
        let c = r.* in
        r.* <- { k = c.k; name = c.name; self_fn = f }
      let call_self_fn (r : ptr[t] @ read_only) = r.*.self_fn ()
    end : CYC_UNSIZED)
  in
  let module R = (val p) in
  let call_back (_ : unit) =
    let module R2 = (val p) in
    R2.read (&R2.payload)
  in
  R.hook <- call_back;
  R.set_self_fn (&R.payload) call_back;
  p

let%expect_test "persisted_cyclic" =
  let module R = (val ct_cyclic) in
  let a = R.read (&R.payload) in
  let b = R.hook () in
  let d = R.call_self_fn (&R.payload) in
  R.set_k (&R.payload) 90;
  let c = R.hook () in
  let e = R.call_self_fn (&R.payload) in
  print_int a; print_string " ";
  print_int b; print_string " ";
  print_int d; print_string " ";
  print_int c; print_string " ";
  print_int e; print_endline ""
|};
  [%expect {| 45 45 45 95 95 |}]
;;

let%expect_test "14. persisted unsized package with exn_tag inside trailing \
                 inline unsized payload"
  =
  diff_persisted_source
    ~persisted_prefix:"ct_"
    {|
module type HAS_EXN = sig
  exception Boom of int
  val mk : int -> exn
end

module type STATIC_EXN_UNSIZED = sig
  type t : unsized
  val payload : t
  val run_throw : ptr[t] @ read_only -> int -> int
end

module type DYN_EXN_UNSIZED = sig
  type t : unsized
  val mut payload : t
  val run_throw : ptr[t] @ read_only -> int -> int
end

type exn_bundle =
  { throw_it : int -> int
  ; catch_it : (unit -> int) -> int
  ; tag_pkg : (module HAS_EXN)
  ; bonus : int
  }

let make_bundle (bonus : int) : exn_bundle =
  let module E = struct
    exception Local_boom of int
    let throw_it (k : int) : int = raise (Local_boom k)
    let catch_it (f : unit -> int) : int =
      match f () with
      | v -> v
      | exception Local_boom k -> Int.add k bonus
  end in
  let tag_pkg : (module HAS_EXN) =
    (module struct
      exception Boom of int
      let mk (k : int) = Boom k
    end : HAS_EXN)
  in
  { throw_it = E.throw_it
  ; catch_it = E.catch_it
  ; tag_pkg = tag_pkg
  ; bonus = bonus
  }

let ct_static_exn : (module STATIC_EXN_UNSIZED) =
  (module struct
    type t = exn_bundle
    let payload = make_bundle 5
    let run_throw (p : ptr[t] @ read_only) (x : int) =
      let a = p.*.catch_it (fun (_ : unit) -> p.*.throw_it x) in
      let module H = (val p.*.tag_pkg) in
      let b =
        match raise (H.mk (Int.add x 10)) with
        | _ -> 0
        | exception H.Boom k -> k
      in
      Int.add a b
  end : STATIC_EXN_UNSIZED)

let ct_dyn_exn : (module DYN_EXN_UNSIZED) =
  (module struct
    type t = exn_bundle
    let mut payload = make_bundle 20
    let run_throw (p : ptr[t] @ read_only) (x : int) =
      let a = p.*.catch_it (fun (_ : unit) -> p.*.throw_it x) in
      let module H = (val p.*.tag_pkg) in
      let b =
        match raise (H.mk (Int.add x 100)) with
        | _ -> 0
        | exception H.Boom k -> k
      in
      Int.add a b
  end : DYN_EXN_UNSIZED)

let%expect_test "persisted_exn_unsized" =
  let module S = (val ct_static_exn) in
  let module D = (val ct_dyn_exn) in
  print_int (S.run_throw (&S.payload) 7); print_string " ";
  print_int (D.run_throw (&D.payload) 7); print_endline ""
|};
  [%expect {| 29 134 |}]
;;

let%expect_test "15. persisted zero-sized Mut_inline, repacked zero-sized \
                 Unsized_val_inline, and zero-sized box[M.t]"
  =
  diff_persisted_source
    ~persisted_prefix:"ct_"
    {|
module type UNIT_MUT = sig
  type t : unsized
  val mut x : t
  val touch : ptr[t] -> int
end

module type UNIT_VAL = sig
  type t : unsized
  val x : t
  val b : box[t]
  val read : ptr[t] @ read_only -> int
  val read_box : box[t] -> int
end

module type UNIT_REPACK = sig
  type t : unsized
  val x : t
  val read : ptr[t] @ read_only -> int
end

let ct_unit_mut : (module UNIT_MUT) =
  (module struct
    type t = unit
    let mut x = ()
    let touch (p : ptr[t]) =
      p.* <- ();
      11
  end : UNIT_MUT)

let ct_unit_val : (module UNIT_VAL) =
  (module struct
    type t = unit
    let x = ()
    let b = Box.make ()
    let read (_ : ptr[t] @ read_only) = 22
    let read_box (_ : box[t]) = 33
  end : UNIT_VAL)

let ct_unit_repack : (module UNIT_REPACK) =
  let module U = (val ct_unit_val) in
  (module U : UNIT_REPACK)

let ct_unit_box_fn : unit -> int =
  let module U = (val ct_unit_val) in
  let bx = U.b in
  fun (_ : unit) -> U.read_box bx

let%expect_test "persisted_units" =
  let module M = (val ct_unit_mut) in
  let module R = (val ct_unit_repack) in
  print_int (M.touch (&M.x)); print_string " ";
  print_int (R.read (&R.x)); print_string " ";
  print_int (ct_unit_box_fn ()); print_endline ""
|};
  [%expect {| 11 22 33 |}]
;;

let%expect_test "16. Stag.Type_ref.path parity error on local/package Type_ref \
                 (Finding 2)"
  =
  diff_runtime_error_source
    ~expected_substring:
      "Stag.Type_ref.path: local or package type has no global path"
    {|
module type HIDDEN = sig
  type t : unsized
  val x : t
end

let check_type_expr (te : Stag.Type_expr.t) : bool =
  let check_arg (a : Stag.Type_expr.Arg.t) : bool =
    match a with
    | Stag.Type_expr.Arg.Ty inner -> check_type_expr inner
    | _ -> false
  in
  let check_args (args : list[Stag.Type_expr.Arg.t]) : bool =
    match args with
    | Nil -> false
    | Cons cell ->
      match cell.* with
      | (a, rest) ->
        match check_arg a with
        | true -> true
        | false -> check_args rest
  in
  match te with
  | Stag.Type_expr.Con (Stag.Path.Ref r, args) ->
    (match String.equal (Stag.Type_ref.name r) "t" with
     | true ->
       let _ = Stag.Type_ref.path r in
       true
     | false -> check_args args)
  | Stag.Type_expr.Moded cell ->
    (match cell.* with
     | (inner, _) -> check_type_expr inner)
  | _ -> false

let check_annot (a : Stag.Annot.t) : bool =
  match a.`ty with
  | Some te -> check_type_expr te
  | None -> false

let check_bindings (bs : list[Stag.Binding.t]) : bool =
  match bs with
  | Nil -> false
  | Cons cell ->
    (match cell.* with
     | (b, rest) ->
       (match b with
        | (_, annot) ->
          (match check_annot annot with
           | true -> true
           | false -> check_bindings rest)))

let check_expr (e : Stag.Expr.t) : bool =
  match e with
  | Stag.Expr.Fun cell ->
    (match cell.* with
     | (_, bindings, body) ->
       (match check_bindings bindings with
        | true -> true
        | false -> check_expr body))
  | _ -> false

let _ =
  let p : (module HIDDEN) =
    (module struct
      type t = int
      let x = 1
    end : HIDDEN)
  in
  let module M = (val p) in
  let q = .< fun (r : ptr[M.t] @ read_only) -> r >. in
  let found = check_expr (Stag.Code.erase q) in
  match found with
  | true -> ()
  | false -> raise (Failure "did not find local Type_ref t")
|};
  [%expect
    {| matched runtime error across all backends: Stag.Type_ref.path: local or package type has no global path |}]
;;
