open! Import
open Mode_helpers

let check source =
  match signature source with
  | Ok text -> print_string text
  | Error errors -> List.iter errors ~f:print_endline
;;

let%expect_test "_exn unwrappers on stack-allocated lists and elements" =
  check
    {|
let local_last (l : list[box[int]] @ local) = exclave_ Core.List.last_exn l
let local_nth (l : list[box[int]] @ local) n = exclave_ Core.List.nth_exn l n
let local_find (l : list[box[int]] @ local) =
  exclave_ Core.List.find_exn (fun (b : box[int] @ local) -> Int.gt b.* 1) l
let local_assoc (l : list[int * box[int]] @ local) k =
  exclave_ Core.List.assoc_exn Int.equal k l
|};
  [%expect
    {|
    val local_last : list[box[int]] @ 'm0 -> box[int] @ 'm1 with local <= 'm0 and 'm0 <= 'm1 and nonportable gc <= 'm1
    val local_nth : list[box[int]] @ 'm0 -> int @ _ -> box[int] @ 'm1 with local <= 'm0 and 'm0 <= 'm1 and nonportable gc <= 'm1
    val local_find : list[box[int]] @ 'm0 -> box[int] @ 'm1 with local <= 'm0 and 'm0 <= 'm1 and nonportable gc <= 'm1
    val local_assoc : list[int * box[int]] @ 'm0 -> int @ _ -> box[int] @ 'm1 with local <= 'm0 and 'm0 <= 'm1 and nonportable gc <= 'm1
    |}];
  (* Escaping an unwrapped local element into a global cell is still rejected. *)
  List.iter
    ~f:check
    [ {|
let kept : ptr[box[int]] = Ptr.make (Box.make 0)
let bad (u : unit) =
  let b = stack_ (Box.make 1) in
  let l = Cons (stack_ (Box.make (b, []))) in
  kept.* <- Core.List.last_exn l
|}
    ; {|
let kept : ptr[box[int]] = Ptr.make (Box.make 0)
let bad (u : unit) =
  let b = stack_ (Box.make 1) in
  let l = Cons (stack_ (Box.make (b, []))) in
  kept.* <- Core.List.nth_exn l 0
|}
    ; {|
let kept : ptr[box[int]] = Ptr.make (Box.make 0)
let bad (u : unit) =
  let b = stack_ (Box.make 1) in
  let l = Cons (stack_ (Box.make (b, []))) in
  kept.* <- Core.List.find_exn (fun (x : box[int] @ local) -> Int.gt x.* 0) l
|}
    ; {|
let kept : ptr[box[int]] = Ptr.make (Box.make 0)
let bad (u : unit) =
  let b = stack_ (Box.make 1) in
  let l = Cons (stack_ (Box.make ((1, b), []))) in
  kept.* <- Core.List.assoc_exn Int.equal 1 l
|}
    ];
  [%expect
    {|
    This is local, because it is allocated by [stack_] (at t.stag:4:10-29), then it is part of the value (at t.stag:4:10-29), then b is used (at t.stag:5:34-35), then it is held (at t.stag:5:34-35), then it is passed to a function (at t.stag:5:23-41), then Box.make holds it, then the function returns it (at t.stag:5:23-41), then it is part of the value (at t.stag:5:15-42), then it is held (at t.stag:5:15-42), then l is used (at t.stag:6:31-32), then it is passed to a function (at t.stag:6:12-32), then it is annotated (exclave('m0) >= nonportable gc) (at <core>/list.stagi:10:38-70), then the function returns it (at t.stag:6:12-32), but must be at most global, because it is stored through a pointer, which may outlive any region (at t.stag:6:12-32)
    This is local, because it is allocated by [stack_] (at t.stag:4:10-29), then it is part of the value (at t.stag:4:10-29), then b is used (at t.stag:5:34-35), then it is held (at t.stag:5:34-35), then it is passed to a function (at t.stag:5:23-41), then Box.make holds it, then the function returns it (at t.stag:5:23-41), then it is part of the value (at t.stag:5:15-42), then it is held (at t.stag:5:15-42), then l is used (at t.stag:6:30-31), then it is passed to a function (at t.stag:6:12-31), then it is annotated (exclave('m0) >= nonportable gc) (at <core>/list.stagi:12:48-80), then the function returns it (at t.stag:6:12-33), but must be at most global, because it is stored through a pointer, which may outlive any region (at t.stag:6:12-33)
    This is local, because it is allocated by [stack_] (at t.stag:4:10-29), then it is part of the value (at t.stag:4:10-29), then b is used (at t.stag:5:34-35), then it is held (at t.stag:5:34-35), then it is passed to a function (at t.stag:5:23-41), then Box.make holds it, then the function returns it (at t.stag:5:23-41), then it is part of the value (at t.stag:5:15-42), then it is held (at t.stag:5:15-42), then l is used (at t.stag:6:76-77), then it is passed to a function (at t.stag:6:12-77), then it is annotated (exclave('m0) >= nonportable gc) (at <core>/list.stagi:31:94-126), then the function returns it (at t.stag:6:12-77), but must be at most global, because it is stored through a pointer, which may outlive any region (at t.stag:6:12-77)
    This is local, because it is allocated by [stack_] (at t.stag:4:10-29), then it is part of the value (at t.stag:4:10-29), then b is used (at t.stag:5:38-39), then it is held (at t.stag:5:38-39), then it is held (at t.stag:5:34-40), then it is passed to a function (at t.stag:5:23-46), then Box.make holds it, then the function returns it (at t.stag:5:23-46), then it is part of the value (at t.stag:5:15-47), then it is held (at t.stag:5:15-47), then l is used (at t.stag:6:44-45), then it is passed to a function (at t.stag:6:12-45), then it is annotated (exclave('m1) >= nonportable gc) (at <core>/list.stagi:50:156-188), then the function returns it (at t.stag:6:12-45), but must be at most global, because it is stored through a pointer, which may outlive any region (at t.stag:6:12-45)
    |}];
  Source_helpers.run
    {|
let show_failure f =
  match f () with
  | x -> Core.Int.to_string x
  | exception Failure msg -> Core.String.append "Failure: " msg

let results =
  let b1 = stack_ (Box.make 10) in
  let b2 = stack_ (Box.make 20) in
  let b3 = stack_ (Box.make 30) in
  let l =
    Cons (stack_ (Box.make (b1,
    Cons (stack_ (Box.make (b2,
    Cons (stack_ (Box.make (b3, [])))))))))
  in
  let empty : list[box[int]] @ local = [] in
  let assoc_l =
    Cons (stack_ (Box.make ((1, b1),
    Cons (stack_ (Box.make ((2, b2),
    Cons (stack_ (Box.make ((3, b3), [])))))))))
  in
  let nth_of_l = Core.List.nth_exn l in
  [ show_failure (fun _ -> (Core.List.last_exn l).*)
  ; show_failure (fun _ -> (Core.List.last_exn empty).*)
  ; show_failure (fun _ -> (Core.List.nth_exn l 1).*)
  ; show_failure (fun _ -> (nth_of_l 2).*)
  ; show_failure (fun _ -> (Core.List.nth_exn l 5).*)
  ; show_failure (fun _ -> (Core.List.nth_exn l (-1)).*)
  ; show_failure (fun _ -> (Core.List.find_exn (fun (b : box[int] @ local) -> Core.Int.gt b.* 15) l).*)
  ; show_failure (fun _ -> (Core.List.find_exn (fun (b : box[int] @ local) -> Core.Int.gt b.* 99) l).*)
  ; show_failure (fun _ -> (Core.List.assoc_exn Core.Int.equal 2 assoc_l).*)
  ; show_failure (fun _ -> (Core.List.assoc_exn Core.Int.equal 9 assoc_l).*)
  ]
|};
  [%expect
    {|
    val show_failure : (unit -> int) -> string
    val results : list[string]
    -- evaluated at compile time
    -- evaluated
    (show_failure <fun>)
    (results
     (Cons (String 30)
      (Cons (String "Failure: List.last_exn: empty list")
       (Cons (String 20)
        (Cons (String 30)
         (Cons (String "Failure: List.nth_exn: no element 5")
          (Cons (String "Failure: List.nth_exn: no element -1")
           (Cons (String 20)
            (Cons (String "Failure: List.find_exn: not found")
             (Cons (String 20)
              (Cons (String "Failure: List.assoc_exn: not found") (Nil))))))))))))
    |}]
;;

let%expect_test "iter, iteri, iter2 with local, read_only, external lists and \
                 local closures"
  =
  check
    {|
let use_modes (l_ro : list[ptr[int]] @ read_only) (l_ext : list[string] @ external) =
  let b1 = stack_ (Box.make 10) in
  let b2 = stack_ (Box.make 20) in
  let l_loc = Cons (stack_ (Box.make (b1, Cons (stack_ (Box.make (b2, [])))))) in
  let sum = stack_ (Ptr.make 0) in
  let f_loc = stack_ (fun (b : box[int] @ local) -> sum.* <- Core.Int.add sum.* b.*) in
  Core.List.iter f_loc l_loc;
  let p_iter = Core.List.iter f_loc in
  p_iter l_loc;
  let fi_loc =
    stack_ (fun i (b : box[int] @ local) -> sum.* <- Core.Int.add sum.* (Core.Int.mul i b.*))
  in
  Core.List.iteri fi_loc l_loc;
  let p_iteri = Core.List.iteri fi_loc in
  p_iteri l_loc;
  let f2_loc =
    stack_ (fun (a : box[int] @ local) (b : box[int] @ local) ->
      sum.* <- Core.Int.add sum.* (Core.Int.add a.* b.*))
  in
  let _ = Core.List.iter2 f2_loc l_loc l_loc in
  let p_iter2 = Core.List.iter2 f2_loc l_loc in
  let _ = p_iter2 l_loc in
  Core.List.iter (fun (p : ptr[int] @ read_only) -> sum.* <- Core.Int.add sum.* p.*) l_ro;
  Core.List.iteri (fun i (p : ptr[int] @ read_only) -> sum.* <- Core.Int.add sum.* (Core.Int.add i p.*)) l_ro;
  let _ =
    Core.List.iter2
      (fun (p : ptr[int] @ read_only) (q : ptr[int] @ read_only) ->
        sum.* <- Core.Int.add sum.* (Core.Int.add p.* q.*))
      l_ro
      l_ro
  in
  Core.List.iter (fun (s : string @ external) -> sum.* <- Core.Int.add sum.* (Core.String.length s)) l_ext;
  sum.*
|};
  [%expect
    {| val use_modes : list[ptr[int]] @ 'm0 -> list[string] @ 'm1 -> int @ _ with read_only <= 'm0 and external <= 'm1 |}];
  (* Non-unit callbacks, mutating through read_only, and escaping local elements
     are rejected. *)
  List.iter
    ~f:check
    [ {|let bad = Core.List.iter (fun x -> Int.add x 1) [1; 2]|}
    ; {|let bad = Core.List.iteri (fun i x -> Int.add i x) [1; 2]|}
    ; {|let bad = Core.List.iter2 (fun x y -> Int.add x y) [1] [2]|}
    ; {|let bad (l : list[ptr[int]] @ read_only) = Core.List.iter (fun p -> p.* <- 1) l|}
    ; {|
let kept : ptr[box[int]] = Ptr.make (Box.make 0)
let bad (u : unit) =
  let b = stack_ (Box.make 1) in
  let l = Cons (stack_ (Box.make (b, []))) in
  Core.List.iter (fun x -> kept.* <- x) l [@nontail]
|}
    ];
  [%expect
    {|
    This expression has type int but an expression was expected of type unit
    This expression has type int but an expression was expected of type unit
    This expression has type int but an expression was expected of type unit
    This is read_only, because it is annotated read_only (at t.stag:1:30-39), then l is passed to the function (at t.stag:1:43-79), then l is used (at t.stag:1:78-79), then it is passed to a function (at t.stag:1:43-79), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:1:68-71), then it is dereferenced (at t.stag:1:68-71), then it is read from a pointer's cell, which may hold it (at t.stag:1:68-71), then its type turned out to be ptr['_a], which has pointers, then p is used (at t.stag:1:68-69), then p is passed to the function (at t.stag:1:58-77), then it is annotated ('m0 <= regional >= portable) (at <core>/list.stagi:22:17-46)
    This is local, because it is allocated by [stack_] (at t.stag:4:10-29), then it is part of the value (at t.stag:4:10-29), then b is used (at t.stag:5:34-35), then it is held (at t.stag:5:34-35), then it is passed to a function (at t.stag:5:23-41), then Box.make holds it, then the function returns it (at t.stag:5:23-41), then it is part of the value (at t.stag:5:15-42), then it is held (at t.stag:5:15-42), then l is used (at t.stag:6:40-41), then it is passed to a function (at t.stag:6:2-41), but must be at most global, because it is stored through a pointer, which may outlive any region (at t.stag:6:37-38), then its type turned out to be box[int], which has pointers, then x is used (at t.stag:6:37-38), then x is passed to the function (at t.stag:6:17-39), then it is annotated ('m0 <= regional >= portable) (at <core>/list.stagi:22:17-46)
    |}];
  Source_helpers.run
    {|
let total =
  let b1 = stack_ (Box.make 10) in
  let b2 = stack_ (Box.make 20) in
  let l_loc = Cons (stack_ (Box.make (b1, Cons (stack_ (Box.make (b2, [])))))) in
  let p1 = Ptr.make 5 in
  let p2 = Ptr.make 7 in
  let l_ro : list[ptr[int]] @ read_only = [p1; p2] in
  let sum = stack_ (Ptr.make 0) in
  let f_loc = stack_ (fun (b : box[int] @ local) -> sum.* <- Core.Int.add sum.* b.*) in
  Core.List.iter f_loc l_loc;
  let p_iter = Core.List.iter f_loc in
  p_iter l_loc;
  let fi_loc =
    stack_ (fun i (b : box[int] @ local) -> sum.* <- Core.Int.add sum.* (Core.Int.mul i b.*))
  in
  Core.List.iteri fi_loc l_loc;
  let f2_loc =
    stack_ (fun (a : box[int] @ local) (b : box[int] @ local) ->
      sum.* <- Core.Int.add sum.* (Core.Int.add a.* b.*))
  in
  let p_iter2 = Core.List.iter2 f2_loc l_loc in
  let _ = p_iter2 l_loc in
  Core.List.iter (fun (p : ptr[int] @ read_only) -> sum.* <- Core.Int.add sum.* p.*) l_ro;
  Core.List.iteri (fun i (p : ptr[int] @ read_only) -> sum.* <- Core.Int.add sum.* (Core.Int.add i p.*)) l_ro;
  sum.*
|};
  [%expect
    {|
    val total : int
    -- evaluated at compile time
    -- evaluated
    (total 165)
    |}]
;;

let%expect_test "max_elt, min_elt, singleton, fold_right, map2, sort, dedup \
                 with local modes"
  =
  Source_helpers.run
    {|
let summary =
  let b1 = stack_ (Box.make 30) in
  let b2 = stack_ (Box.make 10) in
  let b3 = stack_ (Box.make 20) in
  let l_loc =
    Cons (stack_ (Box.make (b1,
    Cons (stack_ (Box.make (b2,
    Cons (stack_ (Box.make (b3, [])))))))))
  in
  let cmp_box =
    stack_ (fun (a : box[int] @ local) (b : box[int] @ local) -> Core.Int.compare a.* b.*)
  in
  let max_v = match Core.List.max_elt cmp_box l_loc with Some b -> b.* | None -> -1 in
  let min_v = match Core.List.min_elt cmp_box l_loc with Some b -> b.* | None -> -1 in
  let single = Core.List.singleton b2 in
  let single_v = (Core.List.hd_exn single).* in
  let acc_init = stack_ (Box.make 0) in
  let fr_box =
    Core.List.fold_right
      (fun x (acc : box[int] @ local) -> Box.make (Core.Int.add x acc.*))
      [1; 2; 3]
      acc_init
  in
  let offset = stack_ (Ptr.make 100) in
  let add_off = stack_ (fun x y -> Core.Int.add offset.* (Core.Int.add x y)) in
  let m2 = Core.List.map2_exn add_off [1; 2] [3; 4] in
  let rev_cmp = stack_ (fun a b -> Core.Int.neg (Core.Int.compare a b)) in
  let sorted = Core.List.sort rev_cmp [3; 1; 2; 1] in
  let deduped = Core.List.dedup rev_cmp [3; 1; 2; 1] in
  (max_v, min_v, single_v, fr_box.*, m2, sorted, deduped)
|};
  [%expect
    {|
    val summary : int * int * int * int * list[int] * list[int] * list[int]
    -- evaluated at compile time
    -- evaluated
    (summary
     (Tuple 30 10 10 6 (Cons 104 (Cons 106 (Nil)))
      (Cons 3 (Cons 2 (Cons 1 (Cons 1 (Nil))))) (Cons 3 (Cons 2 (Cons 1 (Nil))))))
    |}]
;;

let%expect_test "region check of exclave_ list operations on stack-allocated \
                 lists"
  =
  let run entry =
    print_s
      [%sexp
        (Region_check.run
           {|
let use_exn (u : unit) =
  let b1 = stack_ (Box.make 10) in
  let b2 = stack_ (Box.make 20) in
  let l = Cons (stack_ (Box.make (b1, Cons (stack_ (Box.make (b2, [])))))) in
  let al = Cons (stack_ (Box.make ((1, b1), Cons (stack_ (Box.make ((2, b2), [])))))) in
  let a = (Core.List.last_exn l).* in
  let b = (Core.List.nth_exn l 0).* in
  let c = (Core.List.find_exn (fun (x : box[int] @ local) -> Core.Int.gt x.* 15) l).* in
  let d = (Core.List.assoc_exn Core.Int.equal 2 al).* in
  let s = Core.List.singleton b1 in
  let e = (Core.List.hd_exn s).* in
  let cmp = stack_ (fun (x : box[int] @ local) (y : box[int] @ local) -> Core.Int.compare x.* y.*) in
  let f = match Core.List.max_elt cmp l with Some x -> x.* | None -> 0 in
  let g = match Core.List.min_elt cmp l with Some x -> x.* | None -> 0 in
  Core.Int.add a (Core.Int.add b (Core.Int.add c (Core.Int.add d (Core.Int.add e (Core.Int.add f g)))))
|}
           ~entry
         : Region_check.Outcome.t)]
  in
  run "use_exn";
  [%expect {| (Returned (value 110) (on_heap 2) (in_regions 10)) |}]
;;
