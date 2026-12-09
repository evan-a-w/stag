open! Import
open Source_helpers

(* The captures of each closure in [source]: its toplevel functions and the
   local functions within them. *)
let print source =
  Option.iter (typecheck source) ~f:(fun t ->
    let interpreter = Treewalk.of_interpreter (Driver.interpreter (driver t)) in
    let print_captures ~ident ~args ~body =
      let captures =
        Treewalk.captures interpreter ~ident ~args ~body
        |> Hash_set.to_list
        |> List.sort ~compare:Typed.Ident.compare
      in
      print_s [%sexp (ident : Typed.Ident.t), (captures : Typed.Ident.t list)]
    in
    let rec locals (expr : Typed.Expr.t) =
      (match expr.desc with
       | Let { ident; args = _ :: _ as args; body; _ } ->
         print_captures ~ident ~args ~body
       | _ -> ());
      List.iter (Typed.Expr.sub_exprs expr) ~f:locals
    in
    List.iter (members t) ~f:(fun (member : Typed.Toplevel.t) ->
      (match member.kind with
       | Function args ->
         print_captures
           ~ident:(Typed.Toplevel_ident.to_ident member.ident)
           ~args:(Nonempty_list.to_list args)
           ~body:member.body
       | Value | Mut -> ());
      locals member.body))
;;

let%expect_test "arguments, locals and toplevels" =
  print
    {|
let k = 1
let g a b =
  let f x = add x a in
  let unused = b in
  let h y = add (f y) k in
  0
|};
  [%expect
    {|
    (g/5 (add/0 k/4))
    (f/17 (a/14 add/0))
    (h/20 (f/17 add/0 k/4))
    |}]
;;

let%expect_test "recursion" =
  print
    {|
let loop x = loop x
let even x = odd x
let odd x = even x
let local n = let go x = go n in go
|};
  [%expect
    {|
    (loop/4 (loop/4))
    (even/5 (odd/6))
    (odd/6 (even/5))
    (local/7 ())
    (go/21 (go/21 n/19))
    |}]
;;

let%expect_test "pattern binders are not captures" =
  print
    {|
let f p c =
  let g q = match q with (x, _) -> add x c in
  let h r = match r with {`a = a; ..rest} -> (a, rest, p) in
  let v w = match w with `A z -> z | other -> c in
  0
|};
  [%expect
    {|
    (f/4 (add/0))
    (g/16 (c/14 add/0))
    (h/19 (p/13))
    (v/23 (c/14))
    |}]
;;

let%expect_test "poly records and variants" =
  print
    {|
let f r s x =
  let g u = ({`a = x | r}, {s with `b = u}, r \ `c, s.`d, {`e = x}, `T x) in
  0
|};
  [%expect {|
    (f/4 ())
    (g/17 (r/13 s/14 x/15))
    |}]
;;

let%expect_test "quotes and splices" =
  print
    {|
let q c = .<let inner z = add z .~c in 0>.
let h u = .<let w = 1 in .~u>.
let build c = let mk x = forget x in .<add .~c x>. in 0
let persistent n = let k y = y in .<let g x = k x in g 1>.
let explicit c d = let e x = .<.~c.{y = .~d}>. in 0
|};
  [%expect
    {|
    (q/4 ())
    (inner/19 (inner/19 add/0))
    (h/5 ())
    (build/6 ())
    (mk/24 (c/22))
    (persistent/7 ())
    (k/27 ())
    (g/29 (k/27))
    (explicit/8 ())
    (e/33 (c/30 d/31))
    |}]
;;

let%expect_test "toplevel splices" =
  print {|
let n = 3
let f x = let g y = .~(.<add x y>.) in 0
|};
  [%expect {|
    (f/5 (add/0))
    (g/16 (x/14 add/0))
    |}]
;;

let%expect_test "env slots" =
  let stamps = Stamp_counter.create () in
  let f = Typed.Ident.fresh stamps "f" in
  let x = Typed.Ident.fresh stamps "x" in
  let unbound = Typed.Ident.fresh stamps "unbound" in
  let env = Treewalk.Env.create ~scope:(Treewalk.Scope.root ()) in
  let show env ident =
    print_s [%sexp (Treewalk.Env.lookup env ~ident : int Or_error.t)]
  in
  show env unbound;
  Treewalk.Env.declare env ~ident:f;
  Treewalk.Env.set env ~ident:x ~value:1;
  show env f;
  show env x;
  let closure =
    Treewalk.Env.of_captures
      env
      ~fallback:(Treewalk.Env.create ~scope:(Treewalk.Scope.root ()))
      ~captures:(Typed.Ident.Hash_set.of_list [ f ])
    |> Or_error.ok_exn
  in
  Treewalk.Env.set env ~ident:f ~value:2;
  show closure f;
  show closure x;
  print_s
    [%sexp
      (Treewalk.Env.of_captures
         env
         ~fallback:(Treewalk.Env.create ~scope:(Treewalk.Scope.root ()))
         ~captures:(Typed.Ident.Hash_set.of_list [ unbound ])
       |> Or_error.map ~f:(fun _ -> ())
       : unit Or_error.t)];
  [%expect
    {|
    (Error ("Unbound ident" (ident unbound/2)))
    (Error
     ("Used value before it was defined (eg. because of recursion on values)"
      (ident f/0)))
    (Ok 1)
    (Ok 2)
    (Error ("Unbound ident" (ident x/1)))
    (Error ("Captured ident not in scope" (ident unbound/2)))
    |}]
;;

let%expect_test "extended envs" =
  let stamps = Stamp_counter.create () in
  let ident name = Typed.Ident.fresh stamps name in
  let captured = ident "captured" in
  let param = ident "param" in
  let local = ident "local" in
  let toplevel = ident "toplevel" in
  let fallback = Treewalk.Env.create ~scope:(Treewalk.Scope.root ()) in
  Treewalk.Env.set fallback ~ident:toplevel ~value:0;
  let closure = Treewalk.Env.create ~scope:(Treewalk.Scope.root ()) in
  Treewalk.Env.set closure ~ident:captured ~value:1;
  let first = Treewalk.Env.extend closure in
  let second = Treewalk.Env.extend closure in
  Treewalk.Env.set first ~ident:param ~value:2;
  Treewalk.Env.set second ~ident:param ~value:3;
  Treewalk.Env.declare first ~ident:local;
  Treewalk.Env.set first ~ident:captured ~value:4;
  let show name env =
    print_s
      [%sexp
        (name : string)
        , (List.map [ captured; param; local; toplevel ] ~f:(fun ident ->
             ( ident
             , Treewalk.Env.mem env ident
             , Treewalk.Env.lookup env ~fallback ~ident
               |> Result.map_error ~f:(fun _ -> ()) ))
           : (Typed.Ident.t * bool * (int, unit) Result.t) list)]
  in
  show "closure" closure;
  show "first" first;
  show "second" second;
  [%expect
    {|
    (closure
     ((captured/0 true (Ok 4)) (param/1 false (Error ()))
      (local/2 false (Error ())) (toplevel/3 false (Ok 0))))
    (first
     ((captured/0 true (Ok 4)) (param/1 true (Ok 2)) (local/2 true (Error ()))
      (toplevel/3 false (Ok 0))))
    (second
     ((captured/0 true (Ok 4)) (param/1 true (Ok 3)) (local/2 false (Error ()))
      (toplevel/3 false (Ok 0))))
    |}]
;;

let%expect_test "binding in an extended env raises" =
  let stamps = Stamp_counter.create () in
  let ident name = Typed.Ident.fresh stamps name in
  let bound = ident "bound" in
  let later = ident "later" in
  let env = Treewalk.Env.create ~scope:(Treewalk.Scope.root ()) in
  Treewalk.Env.set env ~ident:bound ~value:0;
  let extended = Treewalk.Env.extend env in
  let attempt name f =
    print_s [%sexp (name : string), (Or_error.try_with f : unit Or_error.t)]
  in
  attempt "set bound" (fun () -> Treewalk.Env.set env ~ident:bound ~value:1);
  attempt "set later" (fun () -> Treewalk.Env.set env ~ident:later ~value:2);
  attempt "declare later" (fun () -> Treewalk.Env.declare env ~ident:later);
  attempt "set later in extension" (fun () ->
    Treewalk.Env.set extended ~ident:later ~value:3);
  print_s
    [%sexp
      (Treewalk.Env.lookup extended ~ident:bound : int Or_error.t)
      , (Treewalk.Env.lookup env ~ident:later : int Or_error.t)];
  [%expect
    {|
    ("set bound" (Ok ()))
    ("set later"
     (Error ("Env: binding in an env already extended" (ident later/1))))
    ("declare later"
     (Error ("Env: binding in an env already extended" (ident later/1))))
    ("set later in extension" (Ok ()))
    ((Ok 1) (Error ("Unbound ident" (ident later/1))))
    |}]
;;

let%expect_test "a shared stamp counter" =
  let stamps = Stamp_counter.create () in
  let interpreter = Treewalk.create ~stamps () in
  let idents program =
    match
      Typecheck.typecheck
        (Typecheck.create
           ~stamps
           ~interpreter:(Treewalk.to_interpreter interpreter)
           ())
        ~program
    with
    | Error error ->
      raise_s
        [%sexp ((error : Typecheck.Failed.t).errors : Typecheck_error.t list)]
    | Ok { program; _ } -> Map.keys program.ident_info
  in
  print_s [%sexp (idents (parse_exn "let f x = x") : Typed.Ident.t list)];
  print_s [%sexp (idents (parse_exn "let g y = y") : Typed.Ident.t list)];
  print_s [%sexp (Typed.Ident.fresh stamps "minted" : Typed.Ident.t)];
  [%expect {|
    (x/1 f/0)
    (y/3 g/2)
    minted/4
    |}]
;;

let%expect_test "with_output restores the previous output" =
  let eval_printing_to ~f =
    let t = Option.value_exn (typecheck {|let x = print_string "hello"|}) in
    let interpreter = Treewalk.of_interpreter (Driver.interpreter (driver t)) in
    let buffers = String.Table.create () in
    let to_ name =
      Buffer.add_string
        (Hashtbl.find_or_add buffers name ~default:(fun () -> Buffer.create 16))
    in
    Treewalk.set_output interpreter (to_ "outer");
    f interpreter ~to_ ~eval:(fun () -> ok_exn (Driver.eval (driver t)));
    print_s
      [%sexp (Hashtbl.map buffers ~f:Buffer.contents : string String.Table.t)]
  in
  eval_printing_to ~f:(fun interpreter ~to_ ~eval ->
    Treewalk.with_output interpreter (to_ "inner") ~f:(fun () ->
      Treewalk.with_output interpreter (to_ "innermost") ~f:Fn.id;
      eval ()));
  [%expect {| ((inner hello) (innermost "") (outer "")) |}];
  eval_printing_to ~f:(fun interpreter ~to_ ~eval ->
    (match
       Treewalk.with_output interpreter (to_ "raising") ~f:(fun () ->
         raise_s [%message "boom"])
     with
     | () -> ()
     | exception exn -> print_s [%sexp (exn : exn)]);
    eval ());
  [%expect {|
    boom
    ((outer hello) (raising ""))
    |}]
;;

let%expect_test "a toplevel whose evaluation an exception abandons is \
                 evaluated again when next used"
  =
  let t =
    Option.value_exn
      (typecheck
         {|[@@@warning "-non-exhaustive"]
let head ty =
  match Stag.Type.expr ty with
  | Stag.Type_expr.Con (Stag.Path.Ref r, _) -> r
let x = print_endline "evaluating x"; Stag.Type.decl (head (type int))
let y = x
|})
  in
  let interpreter = Driver.interpreter (driver t) in
  let ident name =
    List.find_map_exn (members t) ~f:(fun { ident; _ } ->
      Option.some_if
        (Canonical_name.equal ident.name (Canonical_name.toplevel name))
        ident)
  in
  let y = ident "y" in
  let use_y =
    { Typed.Expr.desc = Var (Bound (Toplevel y), [])
    ; ty = Type.error
    ; loc = Loc.none
    ; made = Typed.Expr.Made.none
    }
  in
  print_s
    [%sexp
      (Or_error.try_with (fun () ->
         Interpreter.run
           interpreter
           use_y
           ~level:0
           ~reflect:
             { decl = (fun _ -> raise_s [%message "abandoned"])
             ; type_path = Stag_syntax.Decl_ref.root_path
             })
       : Interpreter.Value.t Or_error.t Or_error.t)];
  print_s
    [%sexp
      (Interpreter.eval_toplevel interpreter ~ident:(ident "x")
       : unit Or_error.t)];
  print_s
    [%sexp (Interpreter.eval_toplevel interpreter ~ident:y : unit Or_error.t)];
  [%expect
    {|
    evaluating x
    (Error abandoned)
    evaluating x
    (Error ("Stag.Type.decl is only available at compile time" @ t.stag:5:38-70))
    (Error ("Stag.Type.decl is only available at compile time" @ t.stag:5:38-70))
    |}]
;;

let%expect_test "an expect test run within another leaves the outer one running"
  =
  let contents =
    {x|
let%expect_test "t" = [%expect {|first|}]; [%expect {|second|}]
|x}
  in
  match
    Driver.check_files
      ~interpreter:Treewalk.interpreter
      [ { Source_file.path = "t.stag"; contents } ]
  with
  | Error errors -> print_s [%sexp (errors : Driver.Error.t list)]
  | Ok driver ->
    Driver.eval driver |> ok_exn;
    let interpreter = Driver.interpreter driver in
    let test = List.hd_exn (Driver.checked driver).program.expect_tests in
    let nested = ref false in
    let rec run name =
      Interpreter.run_expect_test
        interpreter
        test
        ~on_expect:(fun (expected : string Located.t) ->
          printf "%s: %s\n" name expected.txt;
          if not !nested
          then (
            nested := true;
            print_s [%sexp (run "inner" : unit Or_error.t)]))
    in
    print_s [%sexp (run "outer" : unit Or_error.t)];
    [%expect
      {|
      outer: first
      inner: first
      inner: second
      (Ok ())
      outer: second
      (Ok ())
      |}]
;;

let%expect_test "code embedding a pointer to a closure, or a cyclic one, \
                 captures only the pointer"
  =
  let contents =
    {|
type node = { v : int; next : option[ptr[node]]; f : int -> int }

let mk_ptr (n : int) =
  let f = fun (y : int) -> Int.add n y in
  Ptr.make f

let mk_cyclic (k : int) =
  let fn = fun (y : int) -> Int.add k y in
  let p = Ptr.make { v = 7; next = None; f = fn } in
  p.* <- { v = 7; next = Some p; f = fn };
  p

let build_ptr =
  let p = mk_ptr 30 in
  p

let build_cyclic =
  let c = mk_cyclic 10 in
  c
|}
  in
  let driver =
    match
      Driver.check_files
        ~interpreter:Treewalk.interpreter
        [ { Source_file.path = "t.stag"; contents } ]
    with
    | Ok d -> d
    | Error errors ->
      raise_s [%message "Check failed" (errors : Driver.Error.t list)]
  in
  let tw = Treewalk.of_interpreter (Driver.interpreter driver) in
  let all_toplevels =
    List.concat_map
      (Driver.checked driver).program.sccs
      ~f:(fun (scc : Typed.Scc.t) -> scc.members)
  in
  let quote_local_let name =
    let tl =
      List.find_exn all_toplevels ~f:(fun (tl : Typed.Toplevel.t) ->
        String.equal tl.ident.name.name name)
    in
    match tl.body.desc with
    | Let ({ ident; in_; _ } as let_) ->
      let quoted_var =
        { in_ with
          desc =
            Quote
              { body = { in_ with desc = Var (Persistent (Local ident), []) }
              ; viewpoint = Stag_types.Module_path.program [ Name "T" ]
              }
        }
      in
      let expr = { tl.body with desc = Let { let_ with in_ = quoted_var } } in
      (match Treewalk.eval_expr tw expr |> ok_exn with
       | Code code ->
         let names =
           List.map
             (Captures.to_list (Treewalk.Value.captures code.persistent))
             ~f:(fun { ident; _ } -> ident.name)
           |> List.sort ~compare:Value_name.compare
         in
         print_s [%message name (names : Value_name.t list)]
       | other -> raise_s [%message "Expected Code" (other : Treewalk.Value.t)])
    | _ -> raise_s [%message "Expected Let" (tl.body : Typed.Expr.t)]
  in
  quote_local_let "build_ptr";
  quote_local_let "build_cyclic";
  [%expect {|
    (build_ptr (names (p)))
    (build_cyclic (names (c)))
    |}]
;;

let%expect_test "In_viewpoint and Marked wrappers around places work in \
                 Treewalk and Runtime_eval"
  =
  let contents =
    {|
type r = { a : int; b : int }

let run_places =
  let mut x : r = { a = 1; b = 2 } in
  let pa = &x.a in
  pa.* <- 10;
  let p = Ptr.make { a = 20; b = 30 } in
  p.*.b <- 40;
  Int.add x.a p.*.b
|}
  in
  let wrap_places (expr : Typed.Expr.t) =
    let vp = Stag_types.Module_path.program [ Name "T" ] in
    let wrap_vp e =
      { e with
        Typed.Expr.desc =
          In_viewpoint { viewpoint = vp; sealed_ty = None; expr = e }
      }
    in
    let wrap_marked e = { e with Typed.Expr.desc = Marked (Stack, e) } in
    let rec go (e : Typed.Expr.t) : Typed.Expr.t =
      let e = Typed.Expr.map_children e ~f:(fun _ child -> go child) in
      match e.desc with
      | Addr place ->
        let wrapped_place =
          match place.desc with
          | Field (inner, field) ->
            wrap_vp
              { place with desc = Field (wrap_marked (wrap_vp inner), field) }
          | _ -> wrap_vp place
        in
        { e with desc = Addr wrapped_place }
      | Store (target, value) ->
        let wrapped_target =
          match target.desc with
          | Field (inner, field) ->
            wrap_vp
              { target with desc = Field (wrap_marked (wrap_vp inner), field) }
          | _ -> wrap_vp target
        in
        { e with desc = Store (wrapped_target, value) }
      | _ -> e
    in
    go expr
  in
  List.iter
    [ "treewalk", Treewalk.interpreter
    ; "runtime_eval", Stag_runtime_eval.interpreter
    ]
    ~f:(fun (name, interpreter) ->
      let driver =
        match
          Driver.check_files
            ~interpreter
            [ { Source_file.path = "t.stag"; contents } ]
        with
        | Ok d -> d
        | Error errors ->
          raise_s [%message "Check failed" (errors : Driver.Error.t list)]
      in
      let all_toplevels =
        List.concat_map
          (Driver.checked driver).program.sccs
          ~f:(fun (scc : Typed.Scc.t) -> scc.members)
      in
      let tl =
        List.find_exn all_toplevels ~f:(fun (tl : Typed.Toplevel.t) ->
          String.equal tl.ident.name.name "run_places")
      in
      let wrapped = wrap_places tl.body in
      let v =
        Interpreter.run
          (Driver.interpreter driver)
          wrapped
          ~level:0
          ~reflect:
            { decl = (fun _ -> Or_error.error_string "unexpected reflect")
            ; type_path = Stag_syntax.Decl_ref.root_path
            }
        |> ok_exn
      in
      print_s [%message name (v : Interpreter.Value.t)]);
  [%expect {|
    (treewalk (v 50))
    (runtime_eval (v 50))
    |}]
;;

let%expect_test "Type_subst mints non-negative, cross-instance disjoint type \
                 ids valid for Id_pair"
  =
  let contents =
    {|
let make_code (r : { `a : 'a } @ portable) = .< r.`a >.
let c = make_code { `a = 1 }
|}
  in
  let driver =
    match
      Driver.check_files
        ~interpreter:Treewalk.interpreter
        [ { Source_file.path = "t.stag"; contents } ]
    with
    | Ok d -> d
    | Error errors ->
      raise_s [%message "Check failed" (errors : Driver.Error.t list)]
  in
  let checked = Driver.checked driver in
  let c_tl =
    List.concat_map checked.program.sccs ~f:(fun scc -> scc.members)
    |> List.find_exn ~f:(fun (tl : Typed.Toplevel.t) ->
      String.equal tl.ident.name.name "c")
  in
  let record_id_of_code (value : Treewalk.Value.t) =
    match value with
    | Code code ->
      List.find_map_exn
        (Captures.to_list (Treewalk.Value.captures code.persistent))
        ~f:(fun { ty; _ } ->
          match Type.canonical_ty ty with
          | TRecord { id; _ } -> Some (id, ty)
          | _ -> None)
    | other -> raise_s [%message "Expected Code" (other : Treewalk.Value.t)]
  in
  let eval_on_fresh_treewalk ~first_id =
    let stamps = Stamp_counter.create ~first:first_id () in
    let tw = Treewalk.create ~stamps () in
    Map.iteri checked.program.ident_info ~f:(fun ~key:ident ~data:info ->
      Treewalk.add_ident_info tw ~ident ~info);
    List.iter checked.program.sccs ~f:(fun scc ->
      Treewalk.add_scc tw scc ~allocations:[]);
    Treewalk.eval_toplevel tw ~ident:c_tl.ident |> ok_exn;
    Treewalk.find tw ~ident:(Typed.Toplevel_ident.to_ident c_tl.ident)
    |> ok_exn
    |> record_id_of_code
  in
  let tw_checked = Treewalk.of_interpreter (Driver.interpreter driver) in
  Treewalk.eval_toplevel tw_checked ~ident:c_tl.ident |> ok_exn;
  let checked_id, checked_ty =
    Treewalk.find tw_checked ~ident:(Typed.Toplevel_ident.to_ident c_tl.ident)
    |> ok_exn
    |> record_id_of_code
  in
  let id1, ty1 = eval_on_fresh_treewalk ~first_id:100_000 in
  let id2, ty2 = eval_on_fresh_treewalk ~first_id:200_000 in
  ignore (Stag_types.Id_pair.create checked_id id1 : Stag_types.Id_pair.t);
  ignore (Stag_types.Id_pair.create id1 id2 : Stag_types.Id_pair.t);
  let same_1_2 = Type.same_ty ty1 ty2 in
  let same_checked_1 = Type.same_ty checked_ty ty1 in
  print_s
    [%message
      ""
        ~checked_non_negative:(checked_id >= 0 : bool)
        (id1 : int)
        (id2 : int)
        ~disjoint:(id1 <> id2 : bool)
        (same_1_2 : bool)
        (same_checked_1 : bool)];
  [%expect
    {|
    ((checked_non_negative true) (id1 100000) (id2 200000) (disjoint true)
     (same_1_2 false) (same_checked_1 false))
    |}]
;;
