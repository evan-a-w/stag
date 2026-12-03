open! Import

let reason = Reason.create
let layouts = Id_source.create ()

let ok result =
  match result with
  | Ok () -> ()
  | Error error -> print_s [%message "unexpected" (error : Error.t)]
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
  [%expect {| (Error (Related m0.stage <= m1.stage)) |}];
  check (fun ids m _ ->
    let i = Var.create ids ~rank:1 in
    ok (Var.submode m i (reason "m is i"));
    ok (Var.submode i m (reason "i is m")));
  [%expect {| (Ok ()) |}];
  check (fun _ m _ -> ok (Var.at_most m Locality Global (reason "global")));
  [%expect {| (Error (Bounds (m0.locality Global))) |}]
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

let%expect_test "a meet relates each side to what is above it" =
  check (fun ids m n ->
    let i = Var.create ids ~rank:1 in
    ok (Var.submode_meets m i n (reason "meet(m, i) <= n")));
  [%expect {| (Error (Related m0.stage <= m1.stage)) |}]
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
  [%expect {| (Error Guarded) |}]
;;

let%expect_test "a variable of a lower rank, above, below, or through others" =
  (* Lowered: unified with one. *)
  check (fun _ m _ -> Var.lower_rank m ~rank:0);
  [%expect {| (Error (Lowered m0.stage)) |}];
  (* Below one, through a variable of the same rank. *)
  check (fun ids m _ ->
    let weak = Var.create ids ~rank:0 in
    let i = Var.create ids ~rank:1 in
    ok (Var.submode m i (reason "m is i"));
    ok (Var.submode i weak (reason "i is weak")));
  [%expect {| (Error (Reaches_outer m0.stage m2.stage)) |}];
  (* Above one. *)
  check (fun ids _ n ->
    let weak = Var.create ids ~rank:0 in
    ok (Var.submode weak n (reason "weak is n")));
  [%expect {| (Error (Reaches_outer m1.stage m2.provenance)) |}];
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
  [%expect {| (Error (Reaches_outer m0.locality m2.locality)) |}];
  (* Through a meet. *)
  check (fun ids m _ ->
    let weak = Var.create ids ~rank:0 in
    let i = Var.create ids ~rank:1 in
    ok (Var.submode_meets m i weak (reason "meet(m, i) <= weak")));
  [%expect {| (Error (Reaches_outer m0.stage m2.stage)) |}];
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
