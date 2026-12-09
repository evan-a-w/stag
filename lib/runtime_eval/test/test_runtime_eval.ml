open! Import

let parse source =
  match Parser.program ~file:"test.stag" source with
  | Ok p -> p
  | Error error -> raise_s [%message "Parse failed" (error : Parser.Error.t)]
;;

let check_with ~interpreter ?limits ?output source =
  let program = parse source in
  match Driver.check ~interpreter ?limits ?output program with
  | Ok d -> d
  | Error failed ->
    raise_s
      [%message "Typecheck failed" (failed.errors : Typecheck_error.t list)]
;;

let find_top (driver : Driver.t) name =
  let checked = Driver.checked driver in
  List.find_map_exn checked.program.sccs ~f:(fun scc ->
    List.find_map scc.members ~f:(fun top ->
      Option.some_if
        (Canonical_name.equal
           (Typed.Toplevel_ident.name top.ident)
           (Canonical_name.toplevel name))
        top.ident))
;;

let format_eval_error err =
  match Runtime_error.of_error err with
  | Some re -> Runtime_error.message re
  | None -> Error.to_string_hum err
;;

(* Runs [source] on both [Stag_runtime_eval] and [Stag_treewalk], verifies
   agreement on every named toplevel and stdout output, checks GC invariants,
   and returns the printed toplevel values along with [Data_stack] segments
   made. *)
let run_diff_with_segments ?limits ~tops source =
  let rt_out = Buffer.create 64 in
  let tw_out = Buffer.create 64 in
  let rt_driver =
    check_with
      ~interpreter:Runtime_eval.interpreter
      ?limits
      ~output:(Buffer.add_string rt_out)
      source
  in
  let tw_driver =
    check_with
      ~interpreter:Treewalk.interpreter
      ?limits
      ~output:(Buffer.add_string tw_out)
      source
  in
  let rt_eval = Driver.eval ?limits rt_driver in
  let tw_eval = Driver.eval ?limits tw_driver in
  let rt = Runtime_eval.of_interpreter (Driver.interpreter rt_driver) in
  let invariants = Runtime_eval.check_invariants rt in
  let depth = Runtime_eval.shadow_stack_depth rt in
  let segments_made =
    Rt.data_stack_segment_count
      (Runtime_state.rt (Runtime_eval.runtime_state rt))
  in
  (match invariants with
   | Ok () -> ()
   | Error err -> raise_s [%message "GC invariants failed" (err : Error.t)]);
  if depth <> 0
  then raise_s [%message "Non-zero shadow_stack_depth after eval" (depth : int)];
  let result =
    match rt_eval, tw_eval with
    | Ok (), Ok () ->
      let rt_vals =
        List.map tops ~f:(fun name ->
          let ident = find_top rt_driver name in
          let v =
            Runtime_eval.find rt ~ident:(Typed.Toplevel_ident.to_ident ident)
            |> Or_error.ok_exn
          in
          let s = Value.to_string_hum v in
          Value.release v;
          name, s)
      in
      let tw_vals =
        List.map tops ~f:(fun name ->
          let ident = find_top tw_driver name in
          let v =
            Interpreter.find
              (Driver.interpreter tw_driver)
              ~ident:(Typed.Toplevel_ident.to_ident ident)
            |> Or_error.ok_exn
          in
          name, Interpreter.Value.to_string_hum v)
      in
      if not ([%equal: (string * string) list] rt_vals tw_vals)
      then
        raise_s
          [%message
            "Differential mismatch between Runtime_eval and Treewalk"
              (rt_vals : (string * string) list)
              (tw_vals : (string * string) list)];
      let rt_s = Buffer.contents rt_out in
      let tw_s = Buffer.contents tw_out in
      if not (String.equal rt_s tw_s)
      then
        raise_s
          [%message
            "Output mismatch between Runtime_eval and Treewalk"
              (rt_s : string)
              (tw_s : string)];
      let _stats = Runtime_eval.collect rt in
      Or_error.ok_exn (Runtime_eval.check_invariants rt);
      `Ok (rt_vals, rt_s)
    | Error rt_err, Error tw_err ->
      let rt_msg = format_eval_error rt_err in
      let tw_msg = format_eval_error tw_err in
      if not (String.equal rt_msg tw_msg)
      then
        raise_s
          [%message
            "Error message mismatch between Runtime_eval and Treewalk"
              (rt_msg : string)
              (tw_msg : string)];
      `Error rt_msg
    | Ok (), Error tw_err ->
      raise_s
        [%message
          "Runtime_eval succeeded while Treewalk failed"
            ~tw_err:(format_eval_error tw_err : string)]
    | Error rt_err, Ok () ->
      raise_s
        [%message
          "Runtime_eval failed while Treewalk succeeded"
            ~rt_err:(format_eval_error rt_err : string)]
  in
  Runtime_eval.destroy rt;
  result, segments_made
;;

let run_diff ?limits ~tops source =
  fst (run_diff_with_segments ?limits ~tops source)
;;

let%expect_test "arithmetic, prims, curried prims, recursion, and mutual \
                 recursion"
  =
  let source =
    {|
let a = Int.add (Int.mul 6 7) (Int.neg 2)
let b = Int.div 17 5
let c = Int.rem 17 5
let d = String.concat "" ["hello"; " "; "world"]
let e = String.length d
let ch = String.get d 6

let add10 = Int.add 10
let curried_prim =
  let f = Int.sub in
  let g = f 50 in
  Int.add (add10 5) (g 8)

let fact (n : int) : int =
  match Int.le n 1 with
  | true -> 1
  | false -> Int.mul n (fact (Int.sub n 1))

let even (n : int) : bool =
  match Int.equal n 0 with
  | true -> true
  | false -> odd (Int.sub n 1)

let odd (n : int) : bool =
  match Int.equal n 0 with
  | true -> false
  | false -> even (Int.sub n 1)

let f6 = fact 6
let ev10 = even 10
let od10 = odd 10
let _print = print_string "ok"
|}
  in
  let res =
    run_diff
      ~tops:
        [ "a"; "b"; "c"; "d"; "e"; "ch"; "curried_prim"; "f6"; "ev10"; "od10" ]
      source
  in
  print_s
    [%sexp
      (res : [ `Ok of (string * string) list * string | `Error of string ])];
  [%expect
    {|
    (Ok
     (((a 40) (b 3) (c 2) (d "\"hello world\"") (e 11) (ch 'w') (curried_prim 57)
       (f6 720) (ev10 true) (od10 false))
      ok))
    |}]
;;

let%expect_test "O(1) tail calls: 100k steps with max_depth=100 (direct, \
                 mutual, closure, partial, match-with-exn)"
  =
  let source =
    {|
let sum_down (n : int) (acc : int) : int =
  match Int.equal n 0 with
  | true -> acc
  | false -> sum_down (Int.sub n 1) (Int.add acc n)

let ping (n : int) (acc : int) : int =
  match Int.equal n 0 with
  | true -> acc
  | false -> pong (Int.sub n 1) (Int.add acc 1)

let pong (n : int) (acc : int) : int =
  match Int.equal n 0 with
  | true -> acc
  | false -> ping (Int.sub n 1) (Int.add acc 2)

let closure_tail (base : int) (n : int) : int =
  let go (k : int) (acc : int) : int =
    match Int.equal k 0 with
    | true -> Int.add acc base
    | false -> go (Int.sub k 1) (Int.add acc 1)
  in
  let step = go in
  step n 0

let partial_self_tail (base : int) (n : int) : int =
  let go (k : int) (acc : int) : int =
    match Int.equal k 0 with
    | true -> Int.add acc base
    | false ->
      let p = go (Int.sub k 1) in
      p (Int.add acc 1)
  in
  let f = go n in
  f 0

exception Boom

let match_exn_tail (n : int) (acc : int) : int =
  match n with
  | 0 -> acc
  | k -> match_exn_tail (Int.sub k 1) (Int.add acc 1)
  | exception Boom -> -1

let r_direct = sum_down 100000 0
let r_mutual = ping 100000 0
let r_closure = closure_tail 7 100000
let r_partial = partial_self_tail 9 100000
let r_match = match_exn_tail 100000 0
|}
  in
  let limits = { Limits.unlimited with max_depth = Some 100 } in
  let driver =
    check_with ~interpreter:Runtime_eval.interpreter ~limits source
  in
  Or_error.ok_exn (Driver.eval ~limits driver);
  let rt = Runtime_eval.of_interpreter (Driver.interpreter driver) in
  let results =
    List.map
      [ "r_direct"; "r_mutual"; "r_closure"; "r_partial"; "r_match" ]
      ~f:(fun name ->
        let v =
          Runtime_eval.find
            rt
            ~ident:(Typed.Toplevel_ident.to_ident (find_top driver name))
          |> Or_error.ok_exn
        in
        let s = Value.to_string_hum v in
        Value.release v;
        name, s)
  in
  Or_error.ok_exn (Runtime_eval.check_invariants rt);
  let depth = Runtime_eval.shadow_stack_depth rt in
  let roots = Runtime_eval.live_root_count rt in
  Runtime_eval.destroy rt;
  print_s
    [%message (results : (string * string) list) (depth : int) (roots : int)];
  [%expect
    {|
    ((results
      ((r_direct 5000050000) (r_mutual 150000) (r_closure 100007)
       (r_partial 100009) (r_match 100000)))
     (depth 0) (roots 0))
    |}]
;;

let%expect_test "budget limits: max_depth catches non-tail recursion and fuel \
                 catches loops"
  =
  let non_tail =
    {|
let f (n : int) : int =
  match Int.equal n 0 with
  | true -> 0
  | false -> Int.add 1 (f (Int.sub n 1))
let res = f 200
|}
  in
  let tail_loop =
    {|
let loop (n : int) : int = loop (Int.add n 1)
let res = loop 0
|}
  in
  let d1 =
    check_with
      ~interpreter:Runtime_eval.interpreter
      ~limits:{ Limits.unlimited with max_depth = Some 50 }
      non_tail
  in
  let err1 =
    Driver.eval ~limits:{ Limits.unlimited with max_depth = Some 50 } d1
    |> Result.error
    |> Option.value_exn
    |> format_eval_error
  in
  let rt1 = Runtime_eval.of_interpreter (Driver.interpreter d1) in
  Or_error.ok_exn (Runtime_eval.check_invariants rt1);
  let depth1 = Runtime_eval.shadow_stack_depth rt1 in
  Runtime_eval.destroy rt1;
  let d2 =
    check_with
      ~interpreter:Runtime_eval.interpreter
      ~limits:{ Limits.unlimited with fuel = Some 100 }
      tail_loop
  in
  let err2 =
    Driver.eval ~limits:{ Limits.unlimited with fuel = Some 100 } d2
    |> Result.error
    |> Option.value_exn
    |> format_eval_error
  in
  let rt2 = Runtime_eval.of_interpreter (Driver.interpreter d2) in
  Or_error.ok_exn (Runtime_eval.check_invariants rt2);
  let depth2 = Runtime_eval.shadow_stack_depth rt2 in
  Runtime_eval.destroy rt2;
  print_s
    [%message (err1 : string) (depth1 : int) (err2 : string) (depth2 : int)];
  [%expect
    {|
    ((err1 "Stack depth exceeded: evaluation nested more than 50 steps deep")
     (depth1 0) (err2 "Out of fuel: evaluation took more than 100 steps")
     (depth2 0))
    |}]
;;

let%expect_test "closures, partials, mutable locals/cells/globals, and nested \
                 Ptr stores"
  =
  let source =
    {|
type inner = { x : int; label : string }
type outer = { inner : inner; tag : int }

let mut g_count : int = 10

let add3 (a : int) (b : int) (c : int) : int = Int.add a (Int.add b c)

let partial_reuse =
  let p1 = add3 100 in
  let p2 = p1 20 in
  (p2 3, p2 4, p1 5 6)

let mut_local_and_cell =
  let mut uncaptured = 1 in
  uncaptured <- Int.add uncaptured 41;
  let mut captured = "start" in
  let set_s (s : string) = captured <- s in
  let get_s (_ : unit) = captured in
  set_s (String.concat "-" [get_s (); "end"]);
  g_count <- Int.add g_count uncaptured;
  (uncaptured, get_s (), g_count)

let single_field_store =
  let p = Ptr.make { x = 1; label = "a" } in
  p.*.x <- 99;
  p.*.label <- String.concat "" ["b"; "c"];
  (p.*.x, p.*.label)
|}
  in
  let res =
    run_diff
      ~tops:
        [ "partial_reuse"
        ; "mut_local_and_cell"
        ; "single_field_store"
        ; "g_count"
        ]
      source
  in
  let nested_source =
    {|
type inner = { x : int; label : string }
type outer = { inner : inner; tag : int }
let nested_store =
  let p = Ptr.make { inner = { x = 1; label = "a" }; tag = 9 } in
  p.*.inner.x <- 99;
  p.*.inner.label <- String.concat "" ["b"; "c"];
  (p.*.inner.x, p.*.inner.label, p.*.tag)
|}
  in
  let d_nested =
    check_with ~interpreter:Runtime_eval.interpreter nested_source
  in
  Or_error.ok_exn (Driver.eval d_nested);
  let rt_nested = Runtime_eval.of_interpreter (Driver.interpreter d_nested) in
  let nested_val =
    let v =
      Runtime_eval.find
        rt_nested
        ~ident:
          (Typed.Toplevel_ident.to_ident (find_top d_nested "nested_store"))
      |> Or_error.ok_exn
    in
    let s = Value.to_string_hum v in
    Value.release v;
    s
  in
  Or_error.ok_exn (Runtime_eval.check_invariants rt_nested);
  Runtime_eval.destroy rt_nested;
  print_s
    [%message
      (res : [ `Ok of (string * string) list * string | `Error of string ])
        (nested_val : string)];
  [%expect
    {|
    ((res
      (Ok
       (((partial_reuse "(123, 124, 111)")
         (mut_local_and_cell "(42, \"start-end\", 52)")
         (single_field_store "(99, \"bc\")") (g_count 52))
        "")))
     (nested_val "(99, \"bc\", 9)"))
    |}]
;;

let%expect_test "variants, records, poly records, poly variants narrowing, \
                 or-patterns, and deref patterns"
  =
  let source =
    {|
type pt = { x : int; y : string }
type tree =
  | Leaf of int
  | Node of box[tree] * box[tree]

let tree_sum (t : tree) : int =
  match t with
  | Leaf n -> n
  | Node ( *l, *r) -> Int.add (tree_sum l) (tree_sum r)

let t_val =
  tree_sum (Node (Box.make (Leaf 10), Box.make (Node (Box.make (Leaf 20), Box.make (Leaf 12)))))

let r_upd =
  let p = { x = 1; y = "hi" } in
  { p with x = 2 }

let poly_rec =
  let r = { `a = 1; `b = "two"; `c = true } in
  let r2 = { `d = 4 | r } in
  let r3 = r2 \ `c in
  match r3 with
  | { `a = x; ..rest } -> (x, rest.`b, rest.`d)

let narrow (v : [`A of int | `B of string | `C]) =
  match v with
  | `A n -> String.concat ":" ["A"; Int.to_string n]
  | other ->
    match other with
    | `B s -> String.concat ":" ["B"; s]
    | `C -> "C"

let poly_var = (narrow (`A 7), narrow (`B "ok"), narrow `C)

let or_pat (x : option[string] * int) =
  match x with
  | (Some s, 1) | (Some s, 2) -> s
  | (None, n) | (Some _, n) -> Int.to_string n

let or_res = (or_pat (Some "yes", 2), or_pat (Some "no", 9), or_pat (None, 3))
|}
  in
  let res =
    run_diff ~tops:[ "t_val"; "r_upd"; "poly_rec"; "poly_var"; "or_res" ] source
  in
  print_s
    [%sexp
      (res : [ `Ok of (string * string) list * string | `Error of string ])];
  [%expect
    {|
    (Ok
     (((t_val 42) (r_upd "{x = 2; y = \"hi\"}") (poly_rec "(1, \"two\", 4)")
       (poly_var "(\"A:7\", \"B:ok\", \"C\")")
       (or_res "(\"yes\", \"9\", \"3\")"))
      ""))
    |}]
;;

let%expect_test "regions, exclave_, local closures/partials, and GC stress" =
  let source =
    {|
let make_local_box (n : int) : box[int] @ local =
  let _tmp = stack_ (Box.make (Int.add n 100)) in
  exclave_ (Box.make n)

let region_exclave_test =
  region_ (
    let b = make_local_box 42 in
    let local_f = stack_ (fun (a : int) (c : int) -> Int.add (Int.add b.* a) c) in
    let local_p = local_f 10 in
    local_p 5
  )

let inner_region_exclave =
  region_ (
    let b =
      region_ (
        let _dead = stack_ (Box.make 999) in
        exclave_ (Box.make 77)
      )
    in
    b.*
  )

let build_list (n : int) (acc : list[string]) : list[string] =
  match Int.le n 0 with
  | true -> acc
  | false ->
    build_list
      (Int.sub n 1)
      (Cons (Box.make (String.concat "" ["item-"; Int.to_string n], acc)))

let list_len (xs : list[string]) (acc : int) : int =
  match xs with
  | Nil -> acc
  | Cons *(_, tl) -> list_len tl (Int.add acc 1)

let gc_stress = list_len (build_list 2000 Nil) 0
|}
  in
  let res =
    run_diff
      ~tops:[ "region_exclave_test"; "inner_region_exclave"; "gc_stress" ]
      source
  in
  print_s
    [%sexp
      (res : [ `Ok of (string * string) list * string | `Error of string ])];
  [%expect
    {|
    (Ok
     (((region_exclave_test 57) (inner_region_exclave 77) (gc_stress 2000)) ""))
    |}]
;;

let%expect_test "exceptions, match exception cases, prim exns, failed globals, \
                 match failure on local, and exit"
  =
  let exn_source =
    {|
exception My_err of int * string
exception Empty_err

let caught_custom =
  match
    region_ (
      let _x = stack_ (Box.make 123) in
      raise (My_err (7, String.concat "" ["bad"; "!"]))
    )
  with
  | _ -> "nope"
  | exception Empty_err -> "empty"
  | exception My_err (n, s) -> String.concat ":" [Int.to_string n; s]

let caught_prim =
  let a =
    match Int.div 10 0 with
    | n -> Int.to_string n
    | exception Division_by_zero -> "div0"
  in
  let b =
    match String.get "hi" 9 with
    | _ -> "ok"
    | exception Invalid_argument msg -> msg
  in
  (a, b)

let reraise_test =
  match
    match raise Empty_err with
    | _ -> 0
    | exception My_err (_, _) -> 1
  with
  | n -> n
  | exception Empty_err -> 42
|}
  in
  let res1 =
    run_diff ~tops:[ "caught_custom"; "caught_prim"; "reraise_test" ] exn_source
  in
  print_s
    [%sexp
      (res1 : [ `Ok of (string * string) list * string | `Error of string ])];
  (* Uncatchable global init failure *)
  let bad_global =
    {|
exception Init_boom of string
let bad : int = raise (Init_boom "kaboom")
let try_use =
  match bad with
  | n -> n
  | exception Init_boom _ -> 0
|}
  in
  let d = check_with ~interpreter:Runtime_eval.interpreter bad_global in
  let rt = Runtime_eval.of_interpreter (Driver.interpreter d) in
  let bad_err =
    Runtime_eval.eval_toplevel rt ~ident:(find_top d "bad")
    |> Result.error
    |> Option.value_exn
    |> format_eval_error
  in
  let use_err =
    Runtime_eval.eval_toplevel rt ~ident:(find_top d "try_use")
    |> Result.error
    |> Option.value_exn
    |> format_eval_error
  in
  Or_error.ok_exn (Runtime_eval.check_invariants rt);
  Runtime_eval.destroy rt;
  print_s [%message (bad_err : string) (use_err : string)];
  (* Match failure on local_ value *)
  let local_match_fail =
    {|
[@@@warning "-non-exhaustive"]
let f (_ : unit) =
  region_ (
    let b = stack_ (Box.make 99) in
    match b with
    | *0 -> 0
  )
let x = f ()
|}
  in
  let res_local = run_diff ~tops:[ "x" ] local_match_fail in
  print_s
    [%sexp
      (res_local
       : [ `Ok of (string * string) list * string | `Error of string ])];
  (* Exit code *)
  let exit_src = {| let x : int = exit 42 |} in
  let d_exit = check_with ~interpreter:Runtime_eval.interpreter exit_src in
  let exit_err =
    Driver.eval d_exit
    |> Result.error
    |> Option.value_exn
    |> Runtime_error.of_error
    |> Option.value_exn
  in
  let rt_exit = Runtime_eval.of_interpreter (Driver.interpreter d_exit) in
  Or_error.ok_exn (Runtime_eval.check_invariants rt_exit);
  Runtime_eval.destroy rt_exit;
  print_s [%message (exit_err.kind : Runtime_error.Kind.t)];
  [%expect
    {|
    (Ok
     (((caught_custom "\"7:bad!\"")
       (caught_prim
        "(\"div0\", \"String.get: index 9 out of bounds of a string of length 2\")")
       (reraise_test 42))
      ""))
    ((bad_err "Uncaught exception Init_boom \"kaboom\"")
     (use_err "Initialization of bad raised Init_boom \"kaboom\""))
    (Error "Match failure: no case matches the value Box.make 99")
    (exit_err.kind (Exited 42))
    |}]
;;

let%expect_test "quotes, splices, persistent values across GC, Poly_fn \
                 re-specialization, and intrinsics"
  =
  let source =
    {|
let spliced_poly_and_persistent =
  .~(
    let xs @ portable = Cons (Box.make (10, Cons (Box.make (20, Nil)))) in
    let id x = x in
    .< (id 42, id "ok", id xs) >.
  )

let nested_splice =
  .~(
    let mk (e : <int>{}) = .< Int.add .~e 10 >. in
    mk .< 32 >.
  )

type sample = { first : int; second : string }

let reflected_field_names =
  .~(
    match Stag.Type.expr (type sample) with
    | Con (Ref r, _) ->
      let name = Stag.Type_ref.name r in
      let kind_tag =
        match Stag.Type.decl r with
        | Some d ->
          (match d.kind with
           | Record _ -> "record"
           | Variant _ -> "variant"
           | Alias _ -> "alias")
        | None -> "none"
      in
      let is_ok =
        match String.equal name "sample" with
        | true -> String.equal kind_tag "record"
        | false -> false
      in
      .< is_ok >.
    | _ -> .< false >.
  )

let erased_expr =
  match Stag.Code.erase .< Int.add 1 2 >. with
  | App _ -> "app"
  | _ -> "other"

let type_decl_at_runtime =
  match Stag.Type.expr (type sample) with
  | Con (Ref r, _) ->
    (match Stag.Type.decl r with
     | Some _ -> "some"
     | None -> "none")
  | _ -> "other"
|}
  in
  (* Check compile-time splice + force GC BEFORE runtime eval to verify
     persistent roots stay alive! *)
  let d = check_with ~interpreter:Runtime_eval.interpreter source in
  let rt = Runtime_eval.of_interpreter (Driver.interpreter d) in
  let _ = Runtime_eval.collect rt in
  Or_error.ok_exn (Runtime_eval.check_invariants rt);
  let eval_and_show name =
    match Runtime_eval.eval_toplevel rt ~ident:(find_top d name) with
    | Ok () ->
      let v =
        Runtime_eval.find
          rt
          ~ident:(Typed.Toplevel_ident.to_ident (find_top d name))
        |> Or_error.ok_exn
      in
      let s = Value.to_string_hum v in
      Value.release v;
      name, `Ok s
    | Error err -> name, `Error (format_eval_error err)
  in
  let results =
    List.map
      [ "spliced_poly_and_persistent"
      ; "nested_splice"
      ; "reflected_field_names"
      ; "erased_expr"
      ; "type_decl_at_runtime"
      ]
      ~f:eval_and_show
  in
  Or_error.ok_exn (Runtime_eval.check_invariants rt);
  Runtime_eval.destroy rt;
  print_s
    [%sexp (results : (string * [ `Ok of string | `Error of string ]) list)];
  [%expect
    {|
    ((spliced_poly_and_persistent
      (Ok "(42, \"ok\", Cons (Box.make (10, Cons (Box.make (20, Nil)))))"))
     (nested_splice (Ok 42)) (reflected_field_names (Ok true))
     (erased_expr (Ok "\"app\""))
     (type_decl_at_runtime
      (Error "Stag.Type.decl is only available at compile time")))
    |}]
;;

let%expect_test "run_expect_test and eval_expr with bindings & cache reuse" =
  let source =
    {stag|
let mult (a : int) (b : int) : int = Int.mul a b

let%expect_test "printing" =
  print_string "hello from runtime_eval";
  [%expect {| hello from runtime_eval |}]
|stag}
  in
  let d = check_with ~interpreter:Runtime_eval.interpreter source in
  Or_error.ok_exn (Driver.eval d);
  let rt = Runtime_eval.of_interpreter (Driver.interpreter d) in
  let checked = Driver.checked d in
  let captured = Buffer.create 32 in
  let seen_expects = Queue.create () in
  List.iter checked.program.expect_tests ~f:(fun test ->
    Runtime_eval.with_output rt (Buffer.add_string captured) ~f:(fun () ->
      Runtime_eval.run_expect_test rt test ~on_expect:(fun expected ->
        Queue.enqueue seen_expects (Buffer.contents captured, expected.txt);
        Buffer.clear captured)
      |> Or_error.ok_exn));
  (* Now test eval_expr with bindings, called multiple times to hit cache *)
  let mult_ident = find_top d "mult" in
  let mult_val =
    Runtime_eval.find rt ~ident:(Typed.Toplevel_ident.to_ident mult_ident)
    |> Or_error.ok_exn
  in
  let x_ident =
    Typed.Ident.fresh
      (Stamp_counter.create ())
      "x"
      ~info:{ ty = Type.int; level = 0; mode = None }
  in
  let mk desc ty : Typed.Expr.t =
    { desc; ty; loc = Loc.none; made = Typed.Expr.Made.none }
  in
  let expr =
    mk
      (App
         ( mk
             (App
                ( mk
                    (Var (Bound (Toplevel mult_ident), []))
                    (Type.TArrow
                       ( Type.int
                       , Type.TArrow (Type.int, Type.int, Arrow_modes.default)
                       , Arrow_modes.default ))
                , mk (Var (Bound (Local x_ident), [])) Type.int ))
             (Type.TArrow (Type.int, Type.int, Arrow_modes.default))
         , mk (Lit (Int 6L)) Type.int ))
      Type.int
  in
  let eval_with n =
    let arg =
      Runtime_state.with_temp_value
        (Runtime_eval.runtime_state rt)
        (Type_layout_util.layout_of_ty_exn
           (Lower.runtime_types (Lower.create ()))
           Type.int)
        ~f:(fun ~scalars ~ptrs ->
          Memory.store_64 scalars (Int64_u.of_int n);
          Value.of_memory
            ~state:(Runtime_eval.runtime_state rt)
            ~runtime_types:(Lower.runtime_types (Lower.create ()))
            ~ty:Type.int
            ~layout:
              (Type_layout_util.layout_of_ty_exn
                 (Lower.runtime_types (Lower.create ()))
                 Type.int)
            ~src_s:scalars
            ~src_p:ptrs)
    in
    let out =
      Runtime_eval.eval_expr rt ~bindings:[ x_ident, arg ] expr
      |> Or_error.ok_exn
    in
    let s = Value.to_string_hum out in
    Value.release arg;
    Value.release out;
    s
  in
  let eval_results = [ eval_with 3; eval_with 7; eval_with 10 ] in
  Value.release mult_val;
  let _ = Runtime_eval.collect rt in
  Or_error.ok_exn (Runtime_eval.check_invariants rt);
  let depth = Runtime_eval.shadow_stack_depth rt in
  let roots = Runtime_eval.live_root_count rt in
  Runtime_eval.destroy rt;
  let expects = Queue.to_list seen_expects in
  print_s
    [%message
      (expects : (string * string) list)
        (eval_results : string list)
        (depth : int)
        (roots : int)];
  [%expect
    {|
    ((expects (("hello from runtime_eval" " hello from runtime_eval ")))
     (eval_results (18 42 60)) (depth 0) (roots 0))
    |}]
;;

let%expect_test "edge cases: first-class intrinsics, exn in quote splice, \
                 local closure tail+exclave, Type_ref.path"
  =
  let source =
    {|
exception Splice_boom of string

let apply_maker f x = f x

let fc_box_ptr =
  let b = apply_maker Box.make "boxed" in
  let p = apply_maker Ptr.make 10 in
  p.* <- Int.add p.* 5;
  (b.*, p.*)

let fc_raise =
  let r = raise in
  match r (Splice_boom "fc") with
  | _ -> "nope"
  | exception Splice_boom s -> s

let quote_splice_exn =
  match .< Int.add 1 .~(raise (Splice_boom "in-splice")) >. with
  | _ -> "nope"
  | exception Splice_boom s -> s

let local_closure_tail_exclave =
  region_ (
    let b = stack_ (Box.make 100) in
    let go (k : int) (acc : int) : box[int] @ local =
      match Int.equal k 0 with
      | true -> exclave_ (Box.make (Int.add acc b.*))
      | false -> go (Int.sub k 1) (Int.add acc 1)
    in
    let res = go 50 0 in
    res.*
  )

type local_ty = { v : int }

let type_ref_path_test =
  match Stag.Type.expr (type local_ty) with
  | Con (Ref r, _) -> Stag.Type_ref.path r
  | _ -> Stag.Type_ref.Path.Program Nil
|}
  in
  let res =
    run_diff
      ~tops:
        [ "fc_box_ptr"
        ; "fc_raise"
        ; "quote_splice_exn"
        ; "local_closure_tail_exclave"
        ; "type_ref_path_test"
        ]
      source
  in
  print_s
    [%sexp
      (res : [ `Ok of (string * string) list * string | `Error of string ])];
  [%expect
    {|
    (Ok
     (((fc_box_ptr "(\"boxed\", 15)") (fc_raise "\"fc\"")
       (quote_splice_exn "\"in-splice\"") (local_closure_tail_exclave 150)
       (type_ref_path_test
        "Stag.Type_ref.Path.Prelude (Cons (Box.make (\"local_ty\", Nil)))"))
      ""))
    |}]
;;

let%expect_test "regression: first-class Box.make on local value inside region_"
  =
  let rejected =
    {|
let apply_local
  (f : box[int] @ local -> box[box[int]] @ local)
  (x : box[int] @ local)
  : box[box[int]] @ local
  =
  f x

let fc_box_local_direct =
  region_ (
    let inner = stack_ (Box.make 42) in
    let f = Box.make in
    let outer = f inner in
    (outer.*).*
  )

let fc_box_local_tail =
  region_ (
    let inner = stack_ (Box.make 99) in
    let outer = apply_local Box.make inner in
    (outer.*).*
  )
|}
  in
  (match
     Driver.check ~interpreter:Runtime_eval.interpreter (parse rejected)
   with
   | Ok _ -> print_endline "unexpectedly accepted"
   | Error failed ->
     List.iter failed.errors ~f:(fun error ->
       print_endline (Typecheck_error.message error)));
  let source =
    {|
let apply_local
  (f : box[int] @ local -> box[box[int]] @ local)
  (x : box[int] @ local)
  : box[box[int]] @ local
  =
  f x

let apply_global
  (f : box[int] -> box[box[int]])
  (x : box[int])
  : box[box[int]]
  =
  f x

let mk_box (x : box[int] @ local) : box[box[int]] @ local =
  exclave_ (Box.make x)

let fc_exclave_direct =
  region_ (
    let inner = stack_ (Box.make 42) in
    let f = mk_box in
    let outer = f inner in
    (outer.*).*
  )

let fc_exclave_tail =
  region_ (
    let inner = stack_ (Box.make 99) in
    let outer = apply_local mk_box inner in
    (outer.*).*
  )

let fc_assume_global_direct =
  region_ (
    let inner = stack_ (Box.make 42) in
    let f = Box.make in
    let outer = f (Unsafe.assume_global inner) in
    (outer.*).*
  )

let fc_assume_global_tail =
  region_ (
    let inner = stack_ (Box.make 99) in
    let outer = apply_global Box.make (Unsafe.assume_global inner) in
    (outer.*).*
  )
|}
  in
  let res =
    run_diff
      ~tops:
        [ "fc_exclave_direct"
        ; "fc_exclave_tail"
        ; "fc_assume_global_direct"
        ; "fc_assume_global_tail"
        ]
      source
  in
  print_s
    [%sexp
      (res : [ `Ok of (string * string) list * string | `Error of string ])];
  [%expect
    {|
    This is local, because it is allocated by [stack_] (at test.stag:11:16-36), then it is part of the value (at test.stag:11:16-36), then inner is used (at test.stag:13:18-23), then it is passed to a function (at test.stag:13:16-23), but must be at most global, because it is made by a function used as a value (at test.stag:12:12-20)
    This expression has type box[int] -> box[box[int]] but an expression was expected of type box[int] @ local -> box[box[int]] @ local
    Their modes differ: This is local, because it is annotated local (at test.stag:3:18-23), but must be at most global, because it is made by a function used as a value (at test.stag:20:28-36), then its type turned out to be box[int], which has pointers
    (Ok
     (((fc_exclave_direct 42) (fc_exclave_tail 99) (fc_assume_global_direct 42)
       (fc_assume_global_tail 99))
      ""))
    |}]
;;

let%expect_test "regression: non-tail caller with no prior local allocs \
                 calling Caller_region callee in a loop"
  =
  let source =
    {|
let make_in_caller (n : int) : box[int] @ local =
  let tmp = stack_ (Box.make (Int.add n 1)) in
  let v = tmp.* in
  exclave_ (Box.make v)

let make_partial_from_arg (b : box[int] @ local) (n : int)
  : (int -> int) @ local
  =
  let tmp = stack_ (Box.make n) in
  let v = tmp.* in
  exclave_ (
    let add_b (x : int) (y : int) : int = Int.add (Int.add b.* x) y in
    add_b v
  )

let loop_exclave (k : int) (acc : int) : int =
  match Int.equal k 0 with
  | true -> acc
  | false ->
    let b = make_in_caller k in
    loop_exclave (Int.sub k 1) (Int.add acc b.*)

let loop_partial (b : box[int] @ local) (k : int) (acc : int) : int =
  match Int.equal k 0 with
  | true -> acc
  | false ->
    let f = make_partial_from_arg b k in
    loop_partial b (Int.sub k 1) (Int.add acc (f 2))

let sum_exclave = loop_exclave 5000 0

let sum_partial =
  region_ (
    let b = stack_ (Box.make 3) in
    loop_partial b 5000 0
  )
|}
  in
  let res, segments_made =
    run_diff_with_segments ~tops:[ "sum_exclave"; "sum_partial" ] source
  in
  print_s
    [%message
      (res : [ `Ok of (string * string) list * string | `Error of string ])
        (segments_made : int)];
  [%expect
    {|
    ((res (Ok (((sum_exclave 12507500) (sum_partial 12527500)) "")))
     (segments_made 1))
    |}]
;;

let%expect_test "regression: Self_closure via stack_ partial escapes region_ \
                 and quotes"
  =
  let source =
    {|
type self_fn = | Self_fn of (int -> int -> self_fn * int)

let escaped_self_with_global_capture =
  let k = Box.make 10 in
  let go (a : int) (b : int) : self_fn * int =
    (Self_fn go, Int.add (Int.add a b) k.*)
  in
  let pair =
    region_ (
      let p : (int -> self_fn * int) @ local = go 3 in
      p 4
    )
  in
  match pair with
  | (Self_fn f, first) ->
    (match f 5 6 with
     | (_, second) -> (first, second))

let top_self (a : int) (b : int) : self_fn * int =
  (Self_fn top_self, Int.add a b)

let escaped_top_self =
  let pair =
    region_ (
      let p : (int -> self_fn * int) @ local = top_self 10 in
      p 20
    )
  in
  match pair with
  | (Self_fn f, first) ->
    (match f 30 40 with
     | (_, second) -> (first, second))

let escaped_wrapper_capturing_self =
  let k = Box.make 7 in
  let go (a : int) (b : int) : (int -> int) * int =
    let wrapper (x : int) : int =
      match Int.equal x 0 with
      | true -> Int.add (Int.add a b) k.*
      | false ->
        (match go a (Int.add b x) with
         | (_, n) -> n)
    in
    (wrapper, Int.add (Int.add a b) k.*)
  in
  let pair =
    region_ (
      let p : (int -> (int -> int) * int) @ local = go 1 in
      p 2
    )
  in
  match pair with
  | (fn, first) -> (first, fn 4)

type local_self =
  | Local_self of (int -> (int -> (local_self * int) @ local) @ local)

let local_self_exclave =
  let run (b : box[int] @ local) : int =
    let go (a : int) (c : int) : (local_self * int) @ local =
      let _tmp = stack_ (Box.make 999) in
      exclave_ (Local_self go, Int.add (Int.add a c) b.*)
    in
    let p : (int -> (local_self * int) @ local) @ local = go 10 in
    let pair = p 20 in
    match pair with
    | (Local_self f, first) ->
      (match f 1 2 with
       | (_, second) -> Int.add first second)
  in
  region_ (
    let b = stack_ (Box.make 5) in
    run b
  )
|}
  in
  let res =
    run_diff
      ~tops:
        [ "escaped_self_with_global_capture"
        ; "escaped_top_self"
        ; "escaped_wrapper_capturing_self"
        ; "local_self_exclave"
        ]
      source
  in
  print_s
    [%sexp
      (res : [ `Ok of (string * string) list * string | `Error of string ])];
  [%expect
    {|
    (Ok
     (((escaped_self_with_global_capture "(17, 21)")
       (escaped_top_self "(30, 70)") (escaped_wrapper_capturing_self "(10, 14)")
       (local_self_exclave 43))
      ""))
    |}]
;;

let%expect_test "regression: partial_self_tail loop with local capture uses \
                 O(1) Data_stack"
  =
  let source =
    {|
let partial_self_tail_local =
  region_ (
    let b = stack_ (Box.make 3) in
    let go (k : int) (acc : int) : int =
      match Int.equal k 0 with
      | true -> acc
      | false -> go (Int.sub k 1) (Int.add acc b.*)
    in
    go 10000 0
  )
|}
  in
  let res, segments_made =
    run_diff_with_segments ~tops:[ "partial_self_tail_local" ] source
  in
  print_s
    [%message
      (res : [ `Ok of (string * string) list * string | `Error of string ])
        (segments_made : int)];
  [%expect
    {| ((res (Ok (((partial_self_tail_local 30000)) ""))) (segments_made 1)) |}]
;;

let%expect_test "regression: Assign_global on previously failed global raises \
                 uncatchable"
  =
  let source =
    {|
exception Init_boom

let mut broken : int = raise Init_boom

let assign_broken =
  match broken <- 1 with
  | () -> "assigned"
  | exception Init_boom -> "caught"
|}
  in
  let driver = check_with ~interpreter:Runtime_eval.interpreter source in
  let rt = Runtime_eval.of_interpreter (Driver.interpreter driver) in
  let broken_id = find_top driver "broken" in
  let assign_id = find_top driver "assign_broken" in
  let first_err =
    match Runtime_eval.eval_toplevel rt ~ident:broken_id with
    | Ok () -> "ok"
    | Error err -> format_eval_error err
  in
  let second_err =
    match Runtime_eval.eval_toplevel rt ~ident:assign_id with
    | Ok () -> "ok"
    | Error err -> format_eval_error err
  in
  Or_error.ok_exn (Runtime_eval.check_invariants rt);
  let depth = Runtime_eval.shadow_stack_depth rt in
  Runtime_eval.destroy rt;
  print_s [%message (first_err : string) (second_err : string) (depth : int)];
  [%expect
    {|
    ((first_err "Uncaught exception Init_boom")
     (second_err "Initialization of broken raised Init_boom") (depth 0))
    |}]
;;

let%expect_test "Stag.Code.run: embedded values don't outlive the run; \
                 closures it returns survive collections"
  =
  let source =
    {|
let run = Stag.Code.run

let runs (n : int) : int =
  let go n acc =
    match Int.equal n 0 with
    | true -> acc
    | false ->
      let xs = [n; 1] in
      go (Int.sub n 1) (Int.add acc (run .< match xs with | Cons * (_, Cons * (b, _)) -> b | _ -> 0 >.))
  in
  go n 0

let make_adder (k : list[int] @ portable) =
  run .< fun x -> match k with | Cons * (a, Cons * (b, _)) -> Int.add x (Int.add a b) | _ -> 0 >.

let warm = runs 5
let many = runs 200
let adder = make_adder [40; 2]
let garbage = runs 100
let added = adder 0
|}
  in
  let driver = check_with ~interpreter:Runtime_eval.interpreter source in
  let rt = Runtime_eval.of_interpreter (Driver.interpreter driver) in
  let eval name =
    Or_error.ok_exn
      (Runtime_eval.eval_toplevel rt ~ident:(find_top driver name));
    let _ = Runtime_eval.collect rt in
    let v =
      Runtime_eval.find
        rt
        ~ident:(Typed.Toplevel_ident.to_ident (find_top driver name))
      |> Or_error.ok_exn
    in
    let s = Value.to_string_hum v in
    Value.release v;
    let roots = Runtime_eval.live_root_count rt in
    print_s [%message name s (roots : int)]
  in
  List.iter [ "warm"; "many"; "adder"; "garbage"; "added" ] ~f:eval;
  Or_error.ok_exn (Runtime_eval.check_invariants rt);
  Runtime_eval.destroy rt;
  [%expect
    {|
    (warm 5 (roots 0))
    (many 200 (roots 0))
    (adder <fun> (roots 0))
    (garbage 100 (roots 0))
    (added 42 (roots 0))
    |}]
;;

let%expect_test "[&] of a part with both scalars and pointers fails to lower, \
                 once monomorphised"
  =
  let eval source =
    let driver = check_with ~interpreter:Runtime_eval.interpreter source in
    (match Driver.eval driver with
     | Ok () -> print_endline "ok"
     | Error error ->
       let loc =
         Option.value_map
           (Runtime_error.of_error error)
           ~default:"?"
           ~f:(fun error -> Loc.to_string error.loc)
       in
       printf "%s: %s\n" loc (format_eval_error error));
    Runtime_eval.destroy
      (Runtime_eval.of_interpreter (Driver.interpreter driver))
  in
  let source ~at =
    sprintf
      {|
type inner = { c : int; d : string }
type r['a] = { a : int; b : 'a }
let field (p : ptr[r['a]]) = &p.*.b
let read = (field (Ptr.make { a = 1; b = %s })).*
|}
      at
  in
  eval (source ~at:"2");
  eval (source ~at:"\"s\"");
  eval (source ~at:"{ c = 2; d = \"\" }");
  eval
    {|
type inner = { c : int; d : string }
let whole = let mut x = { c = 1; d = "" } in (&x).*.c
let part = let mut x = { c = 1; d = "" } in (&x.d).*
type o = { n : int; i : inner }
let mixed = let mut x = { n = 1; i = { c = 1; d = "" } } in (&x.i).*.c
|};
  [%expect
    {|
    ok
    ok
    test.stag:4:29-35: This has no address to take: its type inner has both scalars and pointers, which are stored apart
    test.stag:6:60-66: This has no address to take: its type inner has both scalars and pointers, which are stored apart
    |}]
;;

let%expect_test "an offset to a part with both scalars and pointers fails to \
                 lower, once monomorphised"
  =
  let eval source =
    let driver = check_with ~interpreter:Runtime_eval.interpreter source in
    (match Driver.eval driver with
     | Ok () -> print_endline "ok"
     | Error error ->
       let loc =
         Option.value_map
           (Runtime_error.of_error error)
           ~default:"?"
           ~f:(fun error -> Loc.to_string error.loc)
       in
       printf "%s: %s\n" loc (format_eval_error error));
    Runtime_eval.destroy
      (Runtime_eval.of_interpreter (Driver.interpreter driver))
  in
  let source ~at =
    sprintf
      {|
type inner = { c : int; d : string }
type r['a] = { a : int; b : 'a }
let field (p : ptr[r['a]]) = p.*.@(.b)
let read = field (Ptr.make { a = 1; b = %s })
|}
      at
  in
  eval (source ~at:"2");
  eval (source ~at:"\"s\"");
  eval (source ~at:"{ c = 2; d = \"\" }");
  eval
    {|
type inner = { c : int; d : string }
type o = { n : int; i : inner }
let scalar = (Ptr.make { n = 1; i = { c = 2; d = "" } }).*.@(.i.c)
let mixed = (Ptr.make { n = 1; i = { c = 2; d = "" } }).*.@(.i)
|};
  [%expect
    {|
    ok
    ok
    test.stag:4:34-38: This offset is to no address: its part's type inner has both scalars and pointers, which are stored apart
    test.stag:5:59-63: This offset is to no address: its part's type inner has both scalars and pointers, which are stored apart
    |}]
;;

let%expect_test "interior pointers keep their block alive, and pass the GC's \
                 invariants, even to a zero-size part at its end"
  =
  let source =
    {|
type r = { a : int; u : unit; s : string }
external gc_collect : unit -> unit = "stag_gc_collect"
let make (n : int) = Ptr.make { a = n; u = (); s = String.concat "" ["s"; Int.to_string n] }
let a = &(make 1).*.a
let u = &(make 2).*.u
let s = &(make 3).*.s
let e = let arr = [| 4; 5 |] in &arr.[1]
let us = let arr = [| (); () |] in &arr.[1]
type z = { b : int; z : unit }
let z = &(Ptr.make { b = 6; z = () }).*.z
let read = (a.*, u.*, s.*, e.*, us.*, z.*)
|}
  in
  print_s
    [%sexp
      (run_diff ~tops:[ "read" ] source
       : [ `Ok of (string * string) list * string | `Error of string ])];
  [%expect {| (Ok (((read "(1, (), \"s3\", 5, (), ())")) "")) |}]
;;

let%expect_test "global init cycles, assign-during-init, and failed \
                 initializers match across treewalk and runtime_eval"
  =
  let run_both source =
    let tw_driver = check_with ~interpreter:Treewalk.interpreter source in
    let tw_res =
      match Driver.eval tw_driver with
      | Ok () -> "Ok"
      | Error err -> format_eval_error err
    in
    let rt_driver = check_with ~interpreter:Runtime_eval.interpreter source in
    let rt = Runtime_eval.of_interpreter (Driver.interpreter rt_driver) in
    let rt_res =
      match Driver.eval rt_driver with
      | Ok () -> "Ok"
      | Error err -> format_eval_error err
    in
    Or_error.ok_exn (Runtime_eval.check_invariants rt);
    let depth = Runtime_eval.shadow_stack_depth rt in
    let _stats = Runtime_eval.collect rt in
    Or_error.ok_exn (Runtime_eval.check_invariants rt);
    Runtime_eval.destroy rt;
    let matches = String.equal tw_res rt_res in
    print_s [%message (matches : bool) (rt_res : string) (depth : int)]
  in
  (* 1. Read during own init inside catch-all Failure handler: uncatchable. *)
  run_both
    {|
let hook : ptr[unit -> int] = Ptr.make (fun (_ : unit) -> 0)
let read_g (_ : unit) =
  match g with
  | n -> n
  | exception Failure _ -> 99
let install : unit = hook.* <- read_g
let g : int = hook.* ()
|};
  (* 2. Assign to mutable global during own init (bare and inside handler):
     uncatchable. *)
  run_both
    {|
let hook : ptr[unit -> unit] = Ptr.make (fun (_ : unit) -> ())
let write_g (_ : unit) = g <- 10
let install : unit = hook.* <- write_g
let mut g : int = hook.* (); 20
|};
  run_both
    {|
let hook : ptr[unit -> unit] = Ptr.make (fun (_ : unit) -> ())
let write_g (_ : unit) =
  match g <- "early" with
  | () -> ()
  | exception Failure _ -> ()
let install : unit = hook.* <- write_g
let mut g : string = hook.* (); "final"
|};
  (* 3. User read or assign forcing a global whose initializer raises:
     uncatchable. *)
  run_both
    {|
let caller =
  match bad with
  | n -> n
  | exception Failure _ -> 99
let bad : int = raise (Failure "boom")
|};
  run_both
    {|
let caller =
  match bad <- "ok" with
  | () -> 0
  | exception Failure _ -> 99
let mut bad : string = raise (Failure "boom")
|};
  (* 4. Direct eval_toplevel fails with Failure "boom", then subsequent read and assign fail fatally. *)
  let seq_source =
    {|
let mut bad : string = raise (Failure "boom")
let try_read =
  match bad with
  | s -> s
  | exception Failure _ -> "caught"
let try_assign =
  match bad <- "ok" with
  | () -> "assigned"
  | exception Failure _ -> "caught"
|}
  in
  let eval_seq ~interpreter =
    let d = check_with ~interpreter seq_source in
    let interp = Driver.interpreter d in
    let eval_top name =
      match Interpreter.eval_toplevel interp ~ident:(find_top d name) with
      | Ok () -> "Ok"
      | Error err -> format_eval_error err
    in
    let r1 = eval_top "bad" in
    let r2 = eval_top "try_read" in
    let r3 = eval_top "try_assign" in
    if phys_equal interpreter Runtime_eval.interpreter
    then (
      let rt = Runtime_eval.of_interpreter interp in
      Or_error.ok_exn (Runtime_eval.check_invariants rt);
      let _ = Runtime_eval.collect rt in
      Or_error.ok_exn (Runtime_eval.check_invariants rt);
      Runtime_eval.destroy rt);
    r1, r2, r3
  in
  let tw_seq = eval_seq ~interpreter:Treewalk.interpreter in
  let rt_seq = eval_seq ~interpreter:Runtime_eval.interpreter in
  let seq_matches = [%equal: string * string * string] tw_seq rt_seq in
  print_s [%message (seq_matches : bool) (rt_seq : string * string * string)];
  [%expect
    {|
    ((matches true)
     (rt_res
      "g is used before its value is defined (a value may not depend on itself)")
     (depth 0))
    ((matches true)
     (rt_res
      "g is used before its value is defined (a value may not depend on itself)")
     (depth 0))
    ((matches true)
     (rt_res
      "g is used before its value is defined (a value may not depend on itself)")
     (depth 0))
    ((matches true) (rt_res "Initialization of bad raised Failure \"boom\"")
     (depth 0))
    ((matches true) (rt_res "Initialization of bad raised Failure \"boom\"")
     (depth 0))
    ((seq_matches true)
     (rt_seq
      ("Uncaught exception Failure \"boom\""
       "Initialization of bad raised Failure \"boom\""
       "Initialization of bad raised Failure \"boom\"")))
    |}]
;;

let%expect_test "each engine memoises what it finds of a definition apart" =
  let driver =
    check_with
      ~interpreter:Stag_runtime_eval.interpreter
      {|
let g (u : unit) = .< 1 >.
let f (u : unit) = g ()
|}
  in
  let checked = Driver.checked driver in
  let body ident =
    List.find_map checked.program.sccs ~f:(fun scc ->
      List.find_map scc.members ~f:(fun (top : Typed.Toplevel.t) ->
        Option.some_if (Typed.Toplevel_ident.equal top.ident ident) top.body))
  in
  let f = find_top driver "f" in
  let observes ~memo ~toplevel =
    Stag_eval.Observes_modes.observes
      (Typed.Toplevel_ident.to_ident f)
      ~memo
      ~body:(Option.value_exn (body f))
      ~context:()
      ~toplevel
      ~local:(fun _ () -> None)
  in
  (* One engine finds [g]'s body, which builds code; the other finds no
     definition of [g]. *)
  let finds = Stag_eval.Observes_modes.Memo.create () in
  let blind = Stag_eval.Observes_modes.Memo.create () in
  let ask () =
    [%message
      ""
        ~finds:(observes ~memo:finds ~toplevel:body : bool)
        ~blind:(observes ~memo:blind ~toplevel:(fun _ -> None) : bool)]
  in
  print_s (ask ());
  print_s (ask ());
  [%expect
    {|
    ((finds true) (blind false))
    ((finds true) (blind false))
    |}]
;;
