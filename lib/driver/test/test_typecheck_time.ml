open! Import
open Mode_helpers

let growth ~small ~large source =
  Work.Private.growth ~net_of:1 ~small ~large (fun n ->
    snd
      (Work.Private.measure (fun () ->
         assert (Result.is_ok (checked (source n))))))
;;

let print_growth name ~small ~large source =
  print_s
    [%message
      name
        ~growth:
          (growth ~small ~large source : Work.Private.Growth.t String.Map.t)]
;;

let names n = List.init n ~f:(sprintf "x%d")

let%expect_test "many parameters take at most quadratic time" =
  (* The signature's constraints are quadratic in the parameters. *)
  let first n = sprintf "let f %s = x0" (String.concat ~sep:" " (names n)) in
  let tuple n =
    sprintf
      "let f %s = (%s)"
      (String.concat ~sep:" " (names n))
      (String.concat ~sep:", " (names n))
  in
  let curried n =
    sprintf
      "let f = %s x0"
      (String.concat (List.map (names n) ~f:(sprintf "fun %s ->")))
  in
  List.iter
    [ "first", first; "tuple", tuple; "curried", curried ]
    ~f:(fun (name, source) -> print_growth name ~small:50 ~large:200 source);
  [%expect
    {|
    (first
     (growth
      ((allocated_words Quadratic) (mode.graph Quadratic) (syntax.format Linear)
       (typecheck.types Linear) (types.traversal Linear))))
    (tuple
     (growth
      ((allocated_words Quadratic) (mode.graph Quadratic) (syntax.format Linear)
       (typecheck.types Linear) (types.traversal Linear))))
    (curried
     (growth
      ((allocated_words Quadratic) (mode.graph Quadratic) (syntax.format Linear)
       (typecheck.types Linear) (types.traversal Linear))))
    |}]
;;

let%expect_test "a chain of lets takes linear time" =
  let chain n =
    sprintf
      "let g a0 =\n%s a%d"
      (String.concat
         (List.init n ~f:(fun i -> sprintf "let a%d = a%d in\n" (i + 1) i)))
      n
  in
  print_growth "let" ~small:500 ~large:2000 chain;
  [%expect
    {|
    (let
     (growth
      ((allocated_words Linear) (mode.graph Linear) (typecheck.types Linear)
       (types.traversal Linear) (types.unify Linear))))
    |}]
;;

let chain ~prelude ~step n =
  sprintf
    "%slet g a0 =\n%s a%d"
    prelude
    (String.concat
       (List.init n ~f:(fun i -> sprintf "let a%d = %s in\n" (i + 1) (step i))))
    n
;;

let%expect_test "chains of values each holding the one before take linear time" =
  List.iter
    [ "tuple", "", sprintf "(a%d, 1)"
    ; ("list", "", fun i -> sprintf "Cons (Box.make (1, a%d))" i)
    ]
    ~f:(fun (name, prelude, step) ->
      print_growth name ~small:200 ~large:800 (chain ~prelude ~step));
  [%expect
    {|
    (tuple
     (growth
      ((allocated_words Linear) (mode.graph Linear) (typecheck.types Linear)
       (types.traversal Linear) (types.unify Linear))))
    (list
     (growth
      ((allocated_words Linear) (mode.graph Linear) (typecheck.types Linear)
       (types.traversal Linear) (types.unify Linear))))
    |}]
;;

let%expect_test "chains of records and closures take at most quadratic time" =
  List.iter
    [ ( "record"
      , "type r['a] = { x : 'a; y : int }\n"
      , fun i -> sprintf "{ x = a%d; y = 1 }" i )
    ; "closure", "", sprintf "fun (u : unit) -> a%d"
    ]
    ~f:(fun (name, prelude, step) ->
      print_growth name ~small:50 ~large:200 (chain ~prelude ~step));
  [%expect
    {|
    (record
     (growth
      ((allocated_words Quadratic) (mode.graph Linear) (syntax.format Linear)
       (typecheck.types Quadratic) (types.traversal Quadratic)
       (types.unify Quadratic))))
    (closure
     (growth
      ((allocated_words Quadratic) (mode.graph Quadratic) (syntax.format Linear)
       (typecheck.types Linear) (types.traversal Quadratic) (types.unify Linear))))
    |}]
;;

let%expect_test "printing the modes of a signature with meets takes at most \
                 quadratic time"
  =
  (* [n] pairs of variables, each below one of [meet]'s arguments, named in the
     type or not. *)
  let pairs ~meet ~named n =
    let vars = List.init n ~f:(fun i -> sprintf "'x%d" i, sprintf "'y%d" i) in
    let args =
      List.concat_map vars ~f:(fun (x, y) -> [ x; y ])
      @ if named then [ "'n"; "'m" ] else []
    in
    let constraints =
      List.concat_map vars ~f:(fun (x, y) ->
        [ sprintf "%s <= 'n" x; sprintf "%s <= 'm" y ])
      @ if meet then [ "meet('n, 'm) <= 'o" ] else [ "'n <= 'o"; "'m <= 'o" ]
    in
    sprintf
      "let diverge (u : unit) = diverge u\n\
       let f : %s -> 'a @ 'o with %s = fun %s -> diverge ()"
      (String.concat
         ~sep:" -> "
         (List.map args ~f:(fun var -> sprintf "'a @ %s" var)))
      (String.concat ~sep:" and " constraints)
      (String.concat ~sep:" " (List.mapi args ~f:(fun i _ -> sprintf "v%d" i)))
  in
  List.iter
    [ "no meet", pairs ~meet:false ~named:true
    ; "named", pairs ~meet:true ~named:true
    ; "unnamed", pairs ~meet:true ~named:false
    ]
    ~f:(fun (name, source) ->
      print_s
        [%message
          name
            ~growth:
              (Work.Private.growth ~net_of:1 ~small:10 ~large:40 (fun n ->
                 snd
                   (Work.Private.measure (fun () ->
                      assert (Result.is_ok (signature (source n))))))
               : Work.Private.Growth.t String.Map.t)]);
  [%expect
    {|
    ("no meet"
     (growth
      ((allocated_words Quadratic) (mode.graph Quadratic) (syntax.format Linear)
       (typecheck.types Linear) (types.mode_model Linear)
       (types.traversal Linear) (types.unify Linear))))
    (named
     (growth
      ((allocated_words Quadratic) (mode.graph Quadratic) (syntax.format Linear)
       (typecheck.types Linear) (types.mode_model Linear)
       (types.traversal Linear) (types.unify Linear))))
    (unnamed
     (growth
      ((allocated_words Linear) (mode.graph Linear) (syntax.format Linear)
       (typecheck.types Linear) (types.mode_meets Linear)
       (types.mode_model Quadratic) (types.traversal Linear)
       (types.unify Linear))))
    |}]
;;

let%expect_test "printing the modes of a deep chain of meets takes at most \
                 quadratic time"
  =
  (* Each link meets the one before, so the meets' premises grow along the
     chain, as far as eliminating them allows. *)
  let chain ~step n =
    let os = List.init n ~f:(sprintf "o%d") in
    sprintf
      "let f p %s = %s"
      (String.concat ~sep:" " os)
      (List.fold os ~init:"p" ~f:step)
  in
  List.iter
    [ ( "compose"
      , fun acc o ->
          if String.equal acc "p"
          then o
          else sprintf "Offset.compose (%s) %s" acc o )
    ; "ptr", sprintf "Ptr.at (%s) %s"
    ]
    ~f:(fun (name, step) ->
      print_s
        [%message
          name
            ~growth:
              (Work.Private.growth ~net_of:1 ~small:5 ~large:20 (fun n ->
                 snd
                   (Work.Private.measure (fun () ->
                      assert (Result.is_ok (signature (chain ~step n))))))
               : Work.Private.Growth.t String.Map.t)]);
  [%expect
    {|
    (compose
     (growth
      ((allocated_words Quadratic) (mode.graph Quadratic)
       (syntax.format Quadratic) (typecheck.types Linear)
       (types.mode_meets Quadratic) (types.mode_model Quadratic)
       (types.traversal Linear) (types.unify Linear))))
    (ptr
     (growth
      ((allocated_words Quadratic) (mode.graph Quadratic)
       (syntax.format Quadratic) (typecheck.types Linear)
       (types.mode_meets Quadratic) (types.mode_model Quadratic)
       (types.traversal Linear) (types.unify Linear))))
    |}]
;;
