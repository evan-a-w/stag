open! Import
open Test_helpers

let%expect_test "compile-time splices and Var_ref.Persistent lifting (ADTs, \
                 closures, offsets, packages, coroutines, partial prims)"
  =
  check_same
    {|
type box_val = Pair of int * string
type inner_r = { a : int; b : int }
type outer_r = { inner : inner_r; tag : string }

module type S = sig
  val x : int
  exception E of int
end

(* Lift ADT, closure, recursive closure, partial prim, nominal & poly offsets,
   package with generative Exn, and coroutine! *)
let lifted_adt : box_val =
  .~(let v = Pair (42, "staged") in .< v >.)

let lifted_closure : int -> int =
  .~(let base = 100 in
     let f x = Int.add base x in
     .< f >.)

let lifted_rec_closure : int -> int =
  .~(let fact n =
       match Int.le n 1 with
       | true -> 1
       | false -> Int.mul n (fact (Int.sub n 1))
     in
     .< fact >.)

let lifted_partial_prim : int -> int =
  .~(let add10 = Int.add 10 in .< add10 >.)

let lifted_nom_off : offset[outer_r, int] =
  .~(let o : offset[outer_r, int] = Offset.compose (.inner) (.b) in .< o >.)

let lifted_poly_off : offset[{ `a : { `x : int; `b : int }; `y : int }, int] =
  .~(let o : offset[{ `a : { `x : int; `b : int }; `y : int }, int] =
       Offset.compose (.`a) (.`b)
     in
     .< o >.)

let lifted_pkg : (module S) =
  .~(let module M = struct
       let x = 7
       exception E of int
     end in
     let p : (module S) = (module M : S) in
     .< p >.)

let lifted_co =
  .~(let k = 10 in
     .< fun (a : int) =>
       let b = yield (Int.add a k) in
       Int.add (Int.add a b) k >.)

let _ =
  (match lifted_adt with
   | Pair (n, s) -> print_endline (String.append s (Int.to_string n)));
  print_endline (Int.to_string (lifted_closure 23));
  print_endline (Int.to_string (lifted_rec_closure 6));
  print_endline (Int.to_string (lifted_partial_prim 32));
  let p_nom = Ptr.make { inner = { a = 1; b = 55 }; tag = "t" } in
  print_endline (Int.to_string p_nom.*.@lifted_nom_off);
  let p_poly = Ptr.make { `a = { `x = 1; `b = 66 }; `y = 2 } in
  print_endline (Int.to_string p_poly.*.@lifted_poly_off);
  let module M = (val lifted_pkg : S) in
  print_endline (Int.to_string M.x);
  (match raise (M.E 5) with
   | _ -> ()
   | exception M.E n -> print_endline (String.append "exn:" (Int.to_string n)));
  let mut c = lifted_co in
  (match resume (&c) 5 with
   | Yield n -> print_endline (String.append "co_y:" (Int.to_string n))
   | Return _ -> ());
  (match resume (&c) 7 with
   | Yield _ -> ()
   | Return n -> print_endline (String.append "co_r:" (Int.to_string n)))
|};
  [%expect
    {|
    staged42
    123
    720
    42
    55
    66
    7
    exn:5
    co_y:15
    co_r:22
    |}]
;;

let run_with_persistent_locals source =
  let driver = check_source source in
  let tw = Treewalk.of_interpreter (Driver.interpreter driver) in
  let checked = Driver.checked driver in
  let all_tids = Driver.eval_order driver in
  let is_p tid =
    let cn = Stag_ir.Typed.Toplevel_ident.name tid in
    String.is_prefix cn.name ~prefix:"p_"
    || String.is_prefix
         (Stag_types.Canonical_name.to_string_hum cn)
         ~prefix:"P_"
  in
  let p_tids, rest_tids = List.partition_tf all_tids ~f:is_p in
  List.iter p_tids ~f:(fun ident ->
    Or_error.ok_exn (Treewalk.eval_toplevel tw ~ident));
  let p_set = Stag_ir.Typed.Toplevel_ident.Set.of_list p_tids in
  let rec rewrite_expr (e : Stag_ir.Typed.Expr.t) : Stag_ir.Typed.Expr.t =
    let desc =
      match e.desc with
      | Var
          ((Bound (Toplevel tid) | Persistent (Toplevel tid) | By_symbol tid), v)
        when Set.mem p_set tid ->
        Stag_ir.Typed.Expr.Desc.Var
          (Persistent (Local (Stag_ir.Typed.Toplevel_ident.to_ident tid)), v)
      | Assign
          ( (Bound (Toplevel tid) | Persistent (Toplevel tid) | By_symbol tid)
          , v
          , rhs )
        when Set.mem p_set tid ->
        Assign
          ( Persistent (Local (Stag_ir.Typed.Toplevel_ident.to_ident tid))
          , v
          , rhs )
      | Pack { slots; slot_kinds } ->
        let slots =
          List.map slots ~f:(function
            | Stag_ir.Typed.Expr.Pack_slot.Mut (Toplevel tid)
              when Set.mem p_set tid ->
              Stag_ir.Typed.Expr.Pack_slot.Mut
                (Local (Stag_ir.Typed.Toplevel_ident.to_ident tid))
            | other -> other)
        in
        Pack { slots; slot_kinds }
      | other -> other
    in
    Stag_ir.Typed.Expr.map_children { e with desc } ~f:(fun _ child ->
      rewrite_expr child)
  in
  let sccs =
    List.map checked.program.sccs ~f:(fun (scc : Stag_ir.Typed.Scc.t) ->
      { Stag_ir.Typed.Scc.members =
          List.map scc.members ~f:(fun top ->
            { top with body = rewrite_expr top.body })
      })
  in
  let program = { checked.program with sccs } in
  let body_stmts, (_ : string Stag_common.Located.t list) =
    Stag_js.Emit.emit_program
      ~program
      ~eval_order:rest_tids
      ~treewalk:tw
      ~runtime_types:(Treewalk.runtime_types tw)
      ()
    |> Or_error.ok_exn
  in
  let js =
    Js_print.program_to_string
      (Runtime.prelude_stmts ~extern_imports:[] @ body_stmts)
  in
  let res = run_node js in
  if res.exit_code <> 0 || not (String.is_empty res.stderr)
  then print_s [%sexp (res : Run_result.t)]
  else print_string res.stdout
;;

let%expect_test "persistent lifting of nonportable runtime values: arrays, \
                 shared pointers, mutable packages, suspended coroutines"
  =
  (* Evaluate compile-time values [p_*] in Treewalk, then rewrite references to
     them in [main] into [Var_ref.Persistent (Local _)] and compile + run in
     Node! *)
  run_with_persistent_locals
    {|
module type Mut_pkg = sig
  val mut v : int
  exception E of int
end

let p_arr : array[int] =
  let a = [| 10; 20; 30 |] in
  Array.push a 40;
  a

let p_ptr_pair : ptr[int] * ptr[int] =
  let p = Ptr.make 55 in
  (p, p)

let p_pkg : (module Mut_pkg) =
  let module M = struct
    let mut v = 100
    exception E of int
  end in
  M.v <- 101;
  (module M : Mut_pkg)

let p_susp_co =
  let mut c = (fun (a : int) =>
    let mut acc = a in
    let b = yield (Int.add acc 1) in
    acc <- Int.add acc b;
    acc)
  in
  let _ = resume (&c) 10 in
  c

let main =
  print_endline (Int.to_string (Array.length p_arr));
  print_endline (Int.to_string p_arr.[3]);
  (match p_ptr_pair with
   | (p1, p2) ->
     p1.* <- 123;
     print_endline (Int.to_string p2.*));
  let module M = (val p_pkg : Mut_pkg) in
  print_endline (Int.to_string M.v);
  M.v <- 202;
  print_endline (Int.to_string M.v);
  (match raise (M.E 9) with
   | _ -> ()
   | exception M.E n -> print_endline (String.append "pkg_exn:" (Int.to_string n)));
  let mut c = p_susp_co in
  (match resume (&c) 32 with
   | Yield _ -> print_endline "WRONG"
   | Return n -> print_endline (String.append "susp_co:" (Int.to_string n)))
|};
  [%expect
    {|
    4
    40
    123
    101
    202
    pkg_exn:9
    susp_co:42
    |}]
;;

let%expect_test "macros: %apply Core.Sexp.derive_decl" =
  check_same
    {|
module M = struct
  type%apply.Core.Sexp.derive_decl color = Red | Green | Blue
  type%apply.Core.Sexp.derive_decl item = { name : string; count : int; color : color }
end

let _ =
  let x = { M.name = "apple"; count = 3; color = M.Green } in
  let s = M.sexp_of_item x in
  let txt = Core.Sexp_printer.to_string s in
  print_endline txt;
  match Core.Sexp_parser.one txt with
  | Error _ -> print_endline "parse_err"
  | Ok parsed ->
    match M.item_of_sexp parsed with
    | Error _ -> print_endline "decode_err"
    | Ok decoded ->
      print_endline (String.append decoded.name (Int.to_string decoded.count))
|};
  [%expect {|
    ((name apple)(count 3)(color Green))
    apple3
    |}]
;;

let%expect_test "Stag.Layout.size_of (monomorphic and polymorphic via \
                 Stag.Type.t)"
  =
  check_each
    {|
type pair = { a : int; b : bool }

let sz_of (t : Stag.Type.t['a]) : int = Stag.Layout.size_of t

let _ =
  print_endline (Int.to_string (Stag.Layout.size_of (type int)));
  print_endline (Int.to_string (Stag.Layout.size_of (type bool)));
  print_endline (Int.to_string (Stag.Layout.size_of (type unit)));
  print_endline (Int.to_string (Stag.Layout.size_of (type pair)));
  print_endline (Int.to_string (sz_of (type (int * int))));
  print_endline (Int.to_string (sz_of (type char)))
|};
  [%expect
    {|
    treewalk:
    8
    1
    0
    16
    16
    1
    js:
    8
    8
    8
    40
    40
    8
    |}]
;;

let%expect_test "persistent cells for Pack Mut, field Addr, and field Store \
                 (Bug #5)"
  =
  let source =
    {|
type pt = { x : int; y : int }

module type Cell_s = sig
  val mut v : int
end

let mut p_rec = { x = 1; y = 2 }
let mut p_rec2 = { x = 10; y = 20 }

module P_box = struct
  let mut v = 50
end

let main =
  let mut r1 = { x = 0; y = 0 } in
  let mut r2 = { x = 0; y = 0 } in
  (* Rewritten below to Store (Field (Var (Persistent (Local p_rec)), x), 99) *)
  (&r1).*.x <- 99;
  print_endline (Int.to_string r1.x);
  print_endline (Int.to_string r1.y);
  (* Rewritten below to Addr (Field (Var (Persistent (Local p_rec2)), y)) *)
  let pf = &(r2.y) in
  pf.* <- 77;
  print_endline (Int.to_string r2.x);
  print_endline (Int.to_string r2.y);
  (* Pack persistent local as Mut slot into runtime package *)
  let pkg : (module Cell_s) = (module P_box : Cell_s) in
  let module U = (val pkg : Cell_s) in
  print_endline (Int.to_string U.v);
  U.v <- 88;
  print_endline (Int.to_string P_box.v);
  P_box.v <- 123;
  print_endline (Int.to_string U.v)
|}
  in
  let driver = check_source source in
  let tw = Treewalk.of_interpreter (Driver.interpreter driver) in
  let checked = Driver.checked driver in
  let all_tids = Driver.eval_order driver in
  let is_p tid =
    let cn = Stag_ir.Typed.Toplevel_ident.name tid in
    String.is_prefix cn.name ~prefix:"p_"
    || String.is_prefix
         (Stag_types.Canonical_name.to_string_hum cn)
         ~prefix:"P_"
  in
  let p_tids, rest_tids = List.partition_tf all_tids ~f:is_p in
  List.iter p_tids ~f:(fun ident ->
    Or_error.ok_exn (Treewalk.eval_toplevel tw ~ident));
  let find_p name =
    List.find_exn p_tids ~f:(fun tid ->
      String.equal (Stag_ir.Typed.Toplevel_ident.name tid).name name)
    |> Stag_ir.Typed.Toplevel_ident.to_ident
  in
  let p_rec_id = find_p "p_rec" in
  let p_rec2_id = find_p "p_rec2" in
  let p_set = Stag_ir.Typed.Toplevel_ident.Set.of_list p_tids in
  let local_remap = ref Stag_ir.Typed.Ident.Map.empty in
  let rec rewrite_expr (e : Stag_ir.Typed.Expr.t) : Stag_ir.Typed.Expr.t =
    match e.desc with
    | Let_mut { ident; in_; _ }
      when String.equal (Stag_ir.Typed.Ident.to_string ident) "r1" ->
      local_remap := Map.set !local_remap ~key:ident ~data:p_rec_id;
      rewrite_expr in_
    | Let_mut { ident; in_; _ }
      when String.equal (Stag_ir.Typed.Ident.to_string ident) "r2" ->
      local_remap := Map.set !local_remap ~key:ident ~data:p_rec2_id;
      rewrite_expr in_
    | Store
        ( ({ desc = Field ({ desc = Deref { desc = Addr inner; _ }; _ }, field)
           ; _
           } as f_expr)
        , rhs ) ->
      let inner' = rewrite_expr inner in
      let rhs' = rewrite_expr rhs in
      { e with
        desc = Store ({ f_expr with desc = Field (inner', field) }, rhs')
      }
    | _ ->
      let desc =
        match e.desc with
        | Var (Bound (Local id), v) when Map.mem !local_remap id ->
          Stag_ir.Typed.Expr.Desc.Var
            (Persistent (Local (Map.find_exn !local_remap id)), v)
        | Var
            ( (Bound (Toplevel tid) | Persistent (Toplevel tid) | By_symbol tid)
            , v )
          when Set.mem p_set tid ->
          Var (Persistent (Local (Stag_ir.Typed.Toplevel_ident.to_ident tid)), v)
        | Assign
            ( (Bound (Toplevel tid) | Persistent (Toplevel tid) | By_symbol tid)
            , v
            , rhs )
          when Set.mem p_set tid ->
          Assign
            ( Persistent (Local (Stag_ir.Typed.Toplevel_ident.to_ident tid))
            , v
            , rhs )
        | Pack { slots; slot_kinds } ->
          let slots =
            List.map slots ~f:(function
              | Stag_ir.Typed.Expr.Pack_slot.Mut (Toplevel tid)
                when Set.mem p_set tid ->
                Stag_ir.Typed.Expr.Pack_slot.Mut
                  (Local (Stag_ir.Typed.Toplevel_ident.to_ident tid))
              | other -> other)
          in
          Pack { slots; slot_kinds }
        | other -> other
      in
      Stag_ir.Typed.Expr.map_children { e with desc } ~f:(fun _ child ->
        rewrite_expr child)
  in
  let sccs =
    List.map checked.program.sccs ~f:(fun (scc : Stag_ir.Typed.Scc.t) ->
      { Stag_ir.Typed.Scc.members =
          List.map scc.members ~f:(fun top ->
            { top with body = rewrite_expr top.body })
      })
  in
  let program = { checked.program with sccs } in
  let body_stmts, (_ : string Stag_common.Located.t list) =
    Stag_js.Emit.emit_program
      ~program
      ~eval_order:rest_tids
      ~treewalk:tw
      ~runtime_types:(Treewalk.runtime_types tw)
      ()
    |> Or_error.ok_exn
  in
  let js =
    Js_print.program_to_string
      (Runtime.prelude_stmts ~extern_imports:[] @ body_stmts)
  in
  let res = run_node js in
  if res.exit_code <> 0 || not (String.is_empty res.stderr)
  then print_s [%sexp (res : Run_result.t)]
  else print_string res.stdout;
  [%expect {|
    99
    2
    10
    77
    50
    88
    123
    |}]
;;

let%expect_test "persistent Array + Ptr (Element) aliasing ptr-before-array \
                 and popped/cleared slots (Bug #6)"
  =
  run_with_persistent_locals
    {|
let p_ptr_first : ptr[int] * array[int] =
  let a = [| 10; 20; 30 |] in
  let p = &(a.[1]) in
  (p, a)

let p_popped : ptr[int] * array[int] =
  let a = [| 100; 200; 300 |] in
  let p = &(a.[2]) in
  let _ = Array.pop a in
  (p, a)

let p_cleared : ptr[int] * array[int] =
  let a = [| 5; 6 |] in
  let p = &(a.[1]) in
  Array.clear a;
  (p, a)

let main =
  (match p_ptr_first with
   | (p, a) ->
     p.* <- 222;
     print_endline (Int.to_string a.[1]);
     a.[1] <- 333;
     print_endline (Int.to_string p.*));
  (match p_popped with
   | (p, a) ->
     print_endline (Int.to_string (Array.length a));
     print_endline (Int.to_string p.*);
     Array.push a 999;
     print_endline (Int.to_string p.*));
  (match p_cleared with
   | (p, a) ->
     print_endline (Int.to_string (Array.length a));
     print_endline (Int.to_string p.*))
|};
  [%expect {|
    222
    333
    2
    300
    999
    0
    6
    |}]
;;

let%expect_test "persistent Type values inside composites, parameterized \
                 record Offsets, and Layout_size_of side effects (Bugs #7, #8, \
                 #11)"
  =
  check_each
    {|
type pt = { x : int; y : int }
type wrap['a] = { inner : 'a; tag : string }

let lifted_types : Stag.Type.t[unit] * Stag.Type.t[int * int] =
  .~(let pair = (type unit, type (int * int)) in .< pair >.)

let lifted_param_off : offset[wrap[pt], int] =
  .~(let o : offset[wrap[pt], int] = Offset.compose (.inner) (.x) in .< o >.)

let lifted_nested_off : offset[wrap[pt], int] * int =
  .~(let o : offset[wrap[pt], int] = Offset.compose (.inner) (.y) in
     let pair = (o, 7) in
     .< pair >.)

let mk_pair_type _ =
  print_endline "mk_pair_type_side_effect";
  type (int * int)

let _ =
  (match lifted_types with
   | (tu, tp) ->
     print_endline (Int.to_string (Stag.Layout.size_of tu));
     print_endline (Int.to_string (Stag.Layout.size_of tp)));
  let p = Ptr.make { inner = { x = 41; y = 42 }; tag = "ok" } in
  print_endline (Int.to_string p.*.@lifted_param_off);
  (match lifted_nested_off with
   | (o, k) ->
     print_endline (Int.to_string (Int.add p.*.@o k)));
  print_endline (Int.to_string (Stag.Layout.size_of (mk_pair_type ())))
|};
  [%expect
    {|
    treewalk:
    0
    16
    41
    49
    mk_pair_type_side_effect
    16
    js:
    8
    40
    41
    49
    mk_pair_type_side_effect
    40
    |}]
;;

let%expect_test "persistent suspended coroutine with immutable live local and \
                 live read-only &x (Bug #9)"
  =
  run_with_persistent_locals
    {|
let p_susp_ro =
  let mut c = (fun (a : int) =>
    let x = Int.add a 5 in
    let p : ptr[int] = Unsafe.assume_global (&x) in
    let b = yield (Int.add p.* x) in
    Int.add (Int.add p.* x) b)
  in
  let _ = resume (&c) 10 in
  c

let main =
  let mut c = p_susp_ro in
  match resume (&c) 7 with
  | Yield _ -> print_endline "WRONG"
  | Return n -> print_endline (Int.to_string n)
|};
  [%expect {| 37 |}]
;;

let%expect_test "cyclic persistent closure (Landin's knot) and cyclic \
                 coroutines (capture and live cell cycles)"
  =
  run_with_persistent_locals
    {|
module type Dyn_co = sig
  type k : unsized
  val step_co : ptr[k] @ local -> int -> int
  val state : ptr[k]
end

let pack_co {C : Coroutine with type arg = int with type ret = int}
  (init : ptr[C.t]) : (module Dyn_co) =
  (module struct
    type k = C.t
    let step_co (p : ptr[k] @ local) (a : int) : int =
      match C.resume p a with
      | Yield _ -> -1
      | Return r -> r
    let state = init
  end : Dyn_co)

let p_knot : int -> int =
  let p = Ptr.make (fun (x : int) -> x) in
  let f n =
    match Int.le n 1 with
    | true -> 1
    | false -> Int.mul n (p.* (Int.sub n 1))
  in
  p.* <- f;
  f

let p_cyc_cap_co =
  let mut box_co : option[(module Dyn_co)] = None in
  let mut c = (fun (a : int) =>
    let b = yield a in
    match box_co with
    | None -> b
    | Some inner ->
      box_co <- None;
      let module D = (val inner : Dyn_co) in
      Int.add (D.step_co D.state (Int.add a b)) 100)
  in
  let _ = resume (&c) 10 in
  box_co <- Some (pack_co (Ptr.make c));
  c

let p_cyc_live_co =
  let mut c = (fun (a : int) =>
    let mut cell : option[(module Dyn_co)] = None in
    let b = yield (Unsafe.assume_global (&cell)) in
    match cell with
    | None -> b
    | Some inner ->
      cell <- None;
      let module D = (val inner : Dyn_co) in
      Int.add (D.step_co D.state (Int.add a b)) 200)
  in
  match resume (&c) 10 with
  | Yield p_cell ->
    p_cell.* <- Some (pack_co (Ptr.make c));
    c
  | Return _ -> c

let p_mut_type_cap : unit -> int =
  let mut ty : Stag.Type.t[unit] = type unit in
  let f _ =
    let s = Stag.Layout.size_of ty in
    ty <- type unit;
    s
  in
  f

let p_co_mut_type_cap =
  let mut ty : Stag.Type.t[unit] = type unit in
  let c = (fun (_ : unit) =>
    let s = Stag.Layout.size_of ty in
    ty <- type unit;
    yield s;
    Stag.Layout.size_of ty)
  in
  c

let main =
  print_endline (Int.to_string (p_knot 6));
  let mut c1 = p_cyc_cap_co in
  (match resume (&c1) 5 with
   | Yield _ -> print_endline "WRONG"
   | Return n -> print_endline (Int.to_string n));
  let mut c2 = p_cyc_live_co in
  (match resume (&c2) 7 with
   | Yield _ -> print_endline "WRONG"
   | Return n -> print_endline (Int.to_string n));
  print_endline (Int.to_string (p_mut_type_cap ()));
  let mut c3 = p_co_mut_type_cap in
  (match resume (&c3) () with
   | Yield n -> print_endline (Int.to_string n)
   | Return _ -> print_endline "WRONG")
|};
  [%expect {|
    720
    115
    217
    8
    8
    |}]
;;

let%expect_test "reachability scans cleared and popped backing-array elements \
                 lifted by Persistent"
  =
  run_with_persistent_locals
    {|
let unused_helper_clear x = Int.add x 100
let unused_helper_pop x = Int.mul x 3

let p_cleared_fn_arr : array[int -> int] =
  let a = [| (fun x -> unused_helper_clear x) |] in
  Array.clear a;
  a

let p_popped_fn_arr : array[int -> int] =
  let a = [| (fun x -> unused_helper_pop x) |] in
  let _ = Array.pop a in
  a

let main =
  print_endline (Int.to_string (Array.length p_cleared_fn_arr));
  print_endline (Int.to_string (Array.length p_popped_fn_arr))
|};
  [%expect {|
    0
    0
    |}]
;;
