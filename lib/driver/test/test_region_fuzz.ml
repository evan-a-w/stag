open! Import
open Region_fuzz

(* The same programs, with what follows a side made as if the side were always
   [local]: what the review found the placements did. *)
let%expect_test "with placements that ignore their instance, some are" =
  let override (allocation : Typed.Allocation.t) =
    match allocation.follows with
    | Some { if_local; _ } ->
      { allocation with placement = if_local; follows = None }
    | None -> allocation
  in
  let failures, outcomes, _ = fuzz ~override ~seed:7 ~runs:300 () in
  print_s [%message (outcomes : (string * int) list)];
  print_endline (Option.value_exn (Queue.peek failures));
  [%expect
    {|
    (outcomes
     (("heap to region" 84) (ran 495) (rejected 792) ("use after free" 129)))

    let keep : ptr[box[int]] = Ptr.make (Box.make 0)
    let keepc : ptr[int -> box[int]] = Ptr.make (fun (y : int) -> Box.make y)
    let sum (b : box[int]) = match b with *n -> n
    let mk2 (a : int) (b : int) = Box.make (Int.add a b)
    let wrap (x : int) = Box.make x
    let via (x : int) = wrap x
    let count (n : int) (x : int) =
      match Int.equal n 0 with true -> Box.make x | false -> count (Int.sub n 1) (Int.add x 1)
    let pick (n : int) (b : box[int]) =
      match Int.equal n 0 with true -> b | false -> pick (Int.sub n 1) b
    let ev (n : int) = match Int.equal n 0 with true -> Box.make 1 | false -> od (Int.sub n 1)
    let od (n : int) = match Int.equal n 0 with true -> Box.make 0 | false -> ev (Int.sub n 1)
    let h (y : int) = Box.make y
    let k (j : int -> box[int]) = sum (j 1)
    let m (a : int) (b : int) = Box.make (Int.add a b)
    let t1 (a : int) (b : int) = ((match `A (m (Int.add a b)) with `A g2 -> g2 (Int.add b b)))
    let f h k m (x : int) = (Box.make (k (fun (z : int) -> (h 1))))
    let s (u : unit) = let r @ local = f (fun (y : int) -> let b = Box.make y in keep.* <- b; b) (fun j -> keepc.* <- j; 0) (fun (a : int) -> keepc.* <- mk2 a; fun (b : int) -> Box.make b) 1 in sum r [@nontail]
    a pointer, from the Pointer at t.stag:3:35-73 on the heap, to the Closure at t.stag:18:37-61, made in the region of a call of toplevel f
    |}]
;;
