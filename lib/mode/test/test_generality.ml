open! Import

let reason = Reason.create
let layouts = Id_source.create ()

let ok result =
  match result with
  | Ok () -> ()
  | Error error -> print_s [%message "unexpected" (error : Error.t)]
;;

let of_const ids ~rank const =
  match Var.of_const ids ~rank const with
  | Ok var -> var
  | Error error -> raise_s [%sexp (error : Error.t)]
;;

(* A signature's variables [m] and [n] at rank 1, taken, then constrained by
   [f], with [ids] for any more variables it makes. *)
let check f =
  let ids = Id_source.create () in
  let m = Var.create ids ~rank:1
  and n = Var.create ids ~rank:1 in
  let taken = Var.Generality.take [ m; n ] ~rank:1 in
  f ids m n;
  print_s
    [%sexp
      (Var.Generality.check taken : (unit, Var.Generality.Lost.t) Result.t)]
;;

let%expect_test "constraints through variables of the same rank" =
  check (fun _ _ _ -> ());
  [%expect {| (Ok ()) |}];
  (* [m <= i <= n], through an implementation's variable. *)
  check (fun ids m n ->
    let i = Var.create ids ~rank:1 in
    ok (Var.submode m i (reason "m is i"));
    ok (Var.submode i n (reason "i is n")));
  [%expect
    {|
    (Error
     (Counterexample (target m1.stage) (required Portable)
      (assignment (m0.stage Portable) (m0.provenance Static) (m0.locality Global)
       (m0.access Writable) (m0.ownership Owned) (m1.stage Const)
       (m1.provenance Static) (m1.locality Global) (m1.access Writable)
       (m1.ownership Owned))))
    |}];
  check (fun ids m _ ->
    let i = Var.create ids ~rank:1 in
    ok (Var.submode m i (reason "m is i"));
    ok (Var.submode i m (reason "i is m")));
  [%expect {| (Ok ()) |}];
  check (fun _ m _ -> ok (Var.at_most m Locality Global (reason "global")));
  [%expect
    {|
    (Error
     (Counterexample (target m0.locality) (required Regional)
      (assignment (m0.stage Const) (m0.provenance Static) (m0.locality Regional)
       (m0.access Writable) (m0.ownership Owned) (m1.stage Const)
       (m1.provenance Static) (m1.locality Global) (m1.access Writable)
       (m1.ownership Owned))))
    |}]
;;

let%expect_test "constraints already implied add nothing" =
  let ids = Id_source.create () in
  let m = Var.create ids ~rank:1
  and n = Var.create ids ~rank:1 in
  ok (Var.submode m n (reason "m is n"));
  let taken = Var.Generality.take [ m; n ] ~rank:1 in
  let i = Var.create ids ~rank:1 in
  ok (Var.submode m i (reason "m is i"));
  ok (Var.submode i n (reason "i is n"));
  (* Only on stage: weaker than [m <= n]. *)
  ok (Var.submode_on m n Stage (reason "stages"));
  print_s
    [%sexp
      (Var.Generality.check taken : (unit, Var.Generality.Lost.t) Result.t)];
  [%expect {| (Ok ()) |}]
;;

let%expect_test "meets: exact semantic entailment (C1, S1.1)" =
  (* Unconstrained internal [i]: [meet(m, i) <= n] is always satisfiable by
     choosing [i = min]. *)
  check (fun ids m n ->
    let i = Var.create ids ~rank:1 in
    ok (Var.submode_meets m i n (reason "meet(m, i) <= n")));
  [%expect {| (Ok ()) |}];
  (* Constrained internal [i >= Nonportable]: [meet(m, i) <= n] forces [m <= n]
     on stage. *)
  check (fun ids m n ->
    let i = Var.create ids ~rank:1 in
    ok (Var.at_least i Stage Nonportable (reason "i nonportable"));
    ok (Var.submode_meets_on m i n Stage (reason "meet(m, i) <= n")));
  [%expect
    {|
    (Error
     (Counterexample (target m1.stage) (required Portable)
      (assignment (m0.stage Portable) (m0.provenance Static) (m0.locality Global)
       (m0.access Writable) (m0.ownership Owned) (m1.stage Const)
       (m1.provenance Static) (m1.locality Global) (m1.access Writable)
       (m1.ownership Owned))))
    |}];
  (* C1: signature has [meet(m, n) <= o], implementation has [m <= o]. Must be
     rejected: [m = Read_only, n = Writable, o = Writable] satisfies the
     signature but violates [m <= o]. *)
  (let ids = Id_source.create () in
   let m = Var.create ids ~rank:1
   and n = Var.create ids ~rank:1
   and o = Var.create ids ~rank:1 in
   ok (Var.submode_meets_on m n o Access (reason "sig meet"));
   let taken = Var.Generality.take [ m; n; o ] ~rank:1 in
   ok (Var.submode_on m o Access (reason "impl m <= o"));
   print_s
     [%sexp
       (Var.Generality.check taken : (unit, Var.Generality.Lost.t) Result.t)]);
  [%expect
    {|
    (Error
     (Counterexample (target m2.access) (required Read_only)
      (assignment (m0.stage Const) (m0.provenance Static) (m0.locality Global)
       (m0.access Read_only) (m0.ownership Owned) (m1.stage Const)
       (m1.provenance Static) (m1.locality Global) (m1.access Writable)
       (m1.ownership Owned) (m2.stage Const) (m2.provenance Static)
       (m2.locality Global) (m2.access Writable) (m2.ownership Owned))))
    |}];
  (* S1.1: signature has [meet(m, n) <= o], implementation has an internal
     [cell] with [meet(m, n) <= cell <= o]. Must be accepted. *)
  (let ids = Id_source.create () in
   let m = Var.create ids ~rank:1
   and n = Var.create ids ~rank:1
   and o = Var.create ids ~rank:1 in
   ok (Var.submode_meets m n o (reason "sig meet"));
   let taken = Var.Generality.take [ m; n; o ] ~rank:1 in
   let cell = Var.create ids ~rank:1 in
   ok (Var.submode_meets m n cell (reason "Ptr.at"));
   ok (Var.submode cell o (reason "deref"));
   print_s
     [%sexp
       (Var.Generality.check taken : (unit, Var.Generality.Lost.t) Result.t)]);
  [%expect {| (Ok ()) |}];
  (* Multi-argument meet in signature via internal [p] vs implementation's [q]. *)
  (let ids = Id_source.create () in
   let a = Var.create ids ~rank:1
   and b = Var.create ids ~rank:1
   and c = Var.create ids ~rank:1
   and d = Var.create ids ~rank:1 in
   let p = Var.create ids ~rank:1 in
   ok (Var.submode_meets_on a b p Provenance (reason "sig meet1"));
   ok (Var.submode_meets_on p c d Provenance (reason "sig meet2"));
   let taken = Var.Generality.take [ a; b; c; d ] ~rank:1 in
   let q = Var.create ids ~rank:1 in
   ok (Var.submode_meets_on b c q Provenance (reason "impl meet1"));
   ok (Var.submode_meets_on a q d Provenance (reason "impl meet2"));
   print_s
     [%sexp
       (Var.Generality.check taken : (unit, Var.Generality.Lost.t) Result.t)]);
  [%expect {| (Ok ()) |}];
  (* Sibling goals passing through the same internal node [i1]: [m <= i1],
     [i1 <= i2], [meet(i1, i2) <= n] is equivalent to [m <= n]. *)
  check (fun ids m n ->
    let i1 = Var.create ids ~rank:1
    and i2 = Var.create ids ~rank:1 in
    ok (Var.submode_on m i1 Provenance (reason "m <= i1"));
    ok (Var.submode_on i1 i2 Provenance (reason "i1 <= i2"));
    ok (Var.submode_meets_on i1 i2 n Provenance (reason "meet(i1, i2) <= n")));
  [%expect
    {|
    (Error
     (Counterexample (target m1.provenance) (required Gc)
      (assignment (m0.stage Portable) (m0.provenance Gc) (m0.locality Global)
       (m0.access Writable) (m0.ownership Owned) (m1.stage Const)
       (m1.provenance Static) (m1.locality Global) (m1.access Writable)
       (m1.ownership Owned))))
    |}]
;;

let%expect_test "a guarded constraint among them" =
  check (fun _ m n ->
    let layout = Layout.create layouts in
    ok
      (Var.submode_on
         ~crossing:(Crossing.while_pointer_free layout)
         m
         n
         Locality
         (reason "m is n")));
  [%expect
    {|
    (Error
     (Counterexample (target m1.locality) (required Regional)
      (assignment (m0.stage Const) (m0.provenance Static) (m0.locality Regional)
       (m0.access Writable) (m0.ownership Owned) (m1.stage Const)
       (m1.provenance Static) (m1.locality Global) (m1.access Writable)
       (m1.ownership Owned))
      (guards (l0 true))))
    |}]
;;

let%expect_test "cross-axis and non-inflationary constraints" =
  (* [allocated m] adds [stage(m) <= runtime_is_gc(provenance(m))]. *)
  check (fun _ m _ -> ok (Var.allocated m (reason "allocated")));
  [%expect
    {|
    (Error
     (Counterexample (target m0.provenance) (required Gc)
      (assignment (m0.stage Portable) (m0.provenance Static) (m0.locality Global)
       (m0.access Writable) (m0.ownership Owned) (m1.stage Const)
       (m1.provenance Static) (m1.locality Global) (m1.access Writable)
       (m1.ownership Owned))))
    |}];
  (* [release(locality(m)) <= locality(m)] forbids [m.locality = Regional]. *)
  check (fun _ m _ -> ok (Var.relate m Morphism.release m (reason "release")));
  [%expect
    {|
    (Error
     (Counterexample (target m0.locality) (required Local)
      (assignment (m0.stage Const) (m0.provenance Static) (m0.locality Regional)
       (m0.access Writable) (m0.ownership Owned) (m1.stage Const)
       (m1.provenance Static) (m1.locality Global) (m1.access Writable)
       (m1.ownership Owned))))
    |}]
;;

let%expect_test "outer variables and fixed points (C5, S1.2)" =
  (* Lowered: unified with one. *)
  check (fun _ m _ -> Var.lower_rank m ~rank:0);
  [%expect {| (Error (Lowered m0.stage)) |}];
  (* Below one, through a variable of the same rank. *)
  check (fun ids m _ ->
    let weak = Var.create ids ~rank:0 in
    let i = Var.create ids ~rank:1 in
    ok (Var.submode m i (reason "m is i"));
    ok (Var.submode i weak (reason "i is weak")));
  [%expect
    {|
    (Error
     (Counterexample (target m2.stage) (required Portable)
      (assignment (m0.stage Portable) (m0.provenance Static) (m0.locality Global)
       (m0.access Writable) (m0.ownership Owned) (m1.stage Const)
       (m1.provenance Static) (m1.locality Global) (m1.access Writable)
       (m1.ownership Owned) (m2.stage Const) (m2.provenance Static)
       (m2.locality Global) (m2.access Writable) (m2.ownership Owned))))
    |}];
  (* Above one. *)
  check (fun ids _ n ->
    let weak = Var.create ids ~rank:0 in
    ok (Var.submode weak n (reason "weak is n")));
  [%expect
    {|
    (Error
     (Counterexample (target m1.stage) (required Portable)
      (assignment (m0.stage Const) (m0.provenance Static) (m0.locality Global)
       (m0.access Writable) (m0.ownership Owned) (m1.stage Const)
       (m1.provenance Static) (m1.locality Global) (m1.access Writable)
       (m1.ownership Owned) (m2.stage Portable) (m2.provenance Static)
       (m2.locality Global) (m2.access Writable) (m2.ownership Owned))))
    |}];
  (* Through a guarded constraint. *)
  check (fun ids m _ ->
    let weak = Var.create ids ~rank:0 in
    let layout = Layout.create layouts in
    ok
      (Var.submode_on
         ~crossing:(Crossing.while_pointer_free layout)
         m
         weak
         Locality
         (reason "m is weak")));
  [%expect
    {|
    (Error
     (Counterexample (target m2.locality) (required Regional)
      (assignment (m0.stage Const) (m0.provenance Static) (m0.locality Regional)
       (m0.access Writable) (m0.ownership Owned) (m1.stage Const)
       (m1.provenance Static) (m1.locality Global) (m1.access Writable)
       (m1.ownership Owned) (m2.locality Global))
      (guards (l1 true))))
    |}];
  (* C5: [meet(m, weak) <= gc] couples [m] to an unfixed outer [weak]. Must be
     rejected: [m = External, weak = External] fails [meet <= gc]. *)
  check (fun ids m _ ->
    let weak = Var.create ids ~rank:0 in
    let c = Var.create ids ~rank:1 in
    ok (Var.at_most c Provenance Gc (reason "gc"));
    ok (Var.submode_meets_on m weak c Provenance (reason "meet(m, weak) <= c")));
  [%expect
    {|
    (Error
     (Counterexample (target m3.provenance) (required External)
      (assignment (m0.stage Portable) (m0.provenance External)
       (m0.locality Global) (m0.access Writable) (m0.ownership Owned)
       (m1.stage Const) (m1.provenance Static) (m1.locality Global)
       (m1.access Writable) (m1.ownership Owned) (m2.stage Portable)
       (m2.provenance External))))
    |}];
  (* C5 with [c] fixed to [Gc]: still must be rejected. *)
  check (fun ids m _ ->
    let weak = Var.create ids ~rank:0 in
    let c =
      of_const
        ids
        ~rank:1
        { stage = Nonportable
        ; provenance = Gc
        ; locality = Global
        ; access = Writable
        ; ownership = Owned
        }
    in
    ok (Var.submode_meets_on m weak c Provenance (reason "meet(m, weak) <= gc")));
  [%expect
    {|
    (Error
     (Counterexample (target m3.provenance) (required External)
      (assignment (m0.stage Portable) (m0.provenance External)
       (m0.locality Global) (m0.access Writable) (m0.ownership Owned)
       (m1.stage Const) (m1.provenance Static) (m1.locality Global)
       (m1.access Writable) (m1.ownership Owned) (m2.stage Portable)
       (m2.provenance External))))
    |}];
  (* S1.2: a fixed lower-rank constant [global nonportable gc] flowing into [n]
     that already has [nonportable gc <= n] adds no constraint. *)
  (let ids = Id_source.create () in
   let m = Var.create ids ~rank:1
   and n = Var.create ids ~rank:1 in
   ok (Var.submode m n (reason "m <= n"));
   ok (Var.at_least n Stage Nonportable (reason "nonportable"));
   ok (Var.at_least n Provenance Gc (reason "gc"));
   let taken = Var.Generality.take [ m; n ] ~rank:1 in
   let fixed_outer =
     of_const
       ids
       ~rank:0
       { stage = Nonportable
       ; provenance = Gc
       ; locality = Global
       ; access = Writable
       ; ownership = Owned
       }
   in
   ok (Var.submode fixed_outer n (reason "fixed outer <= n"));
   print_s
     [%sexp
       (Var.Generality.check taken : (unit, Var.Generality.Lost.t) Result.t)]);
  [%expect {| (Ok ()) |}];
  (* A fixed lower-rank constant that exceeds [n]'s signature lower bound IS
     rejected. *)
  check (fun ids _ n ->
    let fixed_outer =
      of_const
        ids
        ~rank:0
        { stage = Nonportable
        ; provenance = External
        ; locality = Global
        ; access = Writable
        ; ownership = Owned
        }
    in
    ok (Var.submode fixed_outer n (reason "fixed external <= n")));
  [%expect
    {|
    (Error
     (Counterexample (target m1.stage) (required Nonportable)
      (assignment (m0.stage Const) (m0.provenance Static) (m0.locality Global)
       (m0.access Writable) (m0.ownership Owned) (m1.stage Const)
       (m1.provenance Static) (m1.locality Global) (m1.access Writable)
       (m1.ownership Owned))))
    |}];
  (* Not through a point, which relates nothing. *)
  check (fun ids m n ->
    let point =
      Var.of_const ids ~rank:1 Const.max
      |> function
      | Ok var -> var
      | Error error -> raise_s [%sexp (error : Error.t)]
    in
    let weak = Var.create ids ~rank:0 in
    ok (Var.submode_on m point Locality (reason "m is point"));
    ok (Var.submode_on weak point Locality (reason "weak is point"));
    ignore n);
  [%expect {| (Ok ()) |}];
  (* Unrelated to the signature's variables, it changes nothing. *)
  check (fun ids _ _ ->
    let weak = Var.create ids ~rank:0 in
    let i = Var.create ids ~rank:1 in
    ok (Var.submode i weak (reason "i is weak")));
  [%expect {| (Ok ()) |}]
;;

let%expect_test "guard-fixed universal node receiving an edge from another \
                 universal node"
  =
  let ids = Id_source.create () in
  let m = Var.create ids ~rank:1
  and n = Var.create ids ~rank:1 in
  let layout = Layout.create layouts in
  (* In signature: when [layout] has pointers, [n.locality] is forced to
     [Regional] (both lower and upper = Regional). *)
  ok (Var.at_least n Locality Regional (reason "n >= regional"));
  ok
    (Var.at_most
       ~crossing:(Crossing.while_pointer_free layout)
       n
       Locality
       Regional
       (reason "n <= regional when ptr"));
  let taken = Var.Generality.take [ m; n ] ~rank:1 in
  (* Implementation adds [m <= n] on locality guarded by [layout]: when
     [layout = true], [n] is fixed at [Regional] while [m] can be [Local],
     violating [m <= n]. *)
  ok
    (Var.submode_on
       ~crossing:(Crossing.while_pointer_free layout)
       m
       n
       Locality
       (reason "m <= n when ptr"));
  print_s
    [%sexp
      (Var.Generality.check taken : (unit, Var.Generality.Lost.t) Result.t)];
  [%expect
    {|
    (Error
     (Counterexample (target m1.locality) (required Local)
      (assignment (m0.stage Const) (m0.provenance Static) (m0.locality Local)
       (m0.access Writable) (m0.ownership Owned) (m1.stage Const)
       (m1.provenance Static) (m1.locality Regional) (m1.access Writable)
       (m1.ownership Owned))
      (guards (l2 true))))
    |}]
;;

let%expect_test "large meet-free diamond alongside a meet stays within budget" =
  let ids = Id_source.create () in
  let x = Var.create ids ~rank:1
  and y = Var.create ids ~rank:1
  and a = Var.create ids ~rank:1
  and b = Var.create ids ~rank:1
  and c = Var.create ids ~rank:1 in
  (* Signature already has [x <= y] and [meet(a, b) <= c]. *)
  ok (Var.submode x y (reason "sig x <= y"));
  ok (Var.submode_meets a b c (reason "sig meet(a, b) <= c"));
  let taken = Var.Generality.take [ x; y; a; b; c ] ~rank:1 in
  (* Implementation connects [x] to [y] through a 25-stage diamond of internal
     nodes (2^25 distinct paths): AND-OR path search would blow through
     [max_steps], but [y]'s backward cone contains no meet so it uses O(|V|+|E|)
     BFS, while [c] uses AND-OR only on its own small cone. *)
  let rec diamond cur depth =
    if depth = 0
    then cur
    else (
      let l = Var.create ids ~rank:1
      and r = Var.create ids ~rank:1
      and next = Var.create ids ~rank:1 in
      ok (Var.submode cur l (reason "l"));
      ok (Var.submode cur r (reason "r"));
      ok (Var.submode l next (reason "l->next"));
      ok (Var.submode r next (reason "r->next"));
      diamond next (depth - 1))
  in
  let end_ = diamond x 25 in
  ok (Var.submode end_ y (reason "end <= y"));
  let cell = Var.create ids ~rank:1 in
  ok (Var.submode_meets a b cell (reason "meet(a, b) <= cell"));
  ok (Var.submode cell c (reason "cell <= c"));
  print_s
    [%sexp
      (Var.Generality.check taken : (unit, Var.Generality.Lost.t) Result.t)];
  [%expect {| (Ok ()) |}]
;;

let%expect_test "outer node reached at take uses current permanent bounds" =
  let ids = Id_source.create () in
  let outer = Var.create ids ~rank:0 in
  let m = Var.create ids ~rank:1 in
  (* Signature already relates [m <= outer] at take time. *)
  ok (Var.submode_on m outer Provenance (reason "sig m <= outer"));
  let taken = Var.Generality.take [ m ] ~rank:1 in
  (* Suppose outer's bound tightens permanently (e.g., from a guard firing):
     both [base] and [impl] see outer's current permanent bound, so no spurious
     counterexample arises from stale take-time bounds on [outer]. *)
  ok (Var.at_least outer Provenance Gc (reason "outer >= gc"));
  print_s
    [%sexp
      (Var.Generality.check taken : (unit, Var.Generality.Lost.t) Result.t)];
  [%expect {| (Ok ()) |}]
;;
