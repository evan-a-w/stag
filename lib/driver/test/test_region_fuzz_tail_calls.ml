open! Import
open Region_fuzz

(* The same programs, run as if a tail call didn't end the region of the
   function making it: what the callee makes in its caller's region is then
   freed when that function returns. *)
let%expect_test "with tail calls not ending their region" =
  let failures, outcomes, _ =
    fuzz ~tail_calls_end_regions:false ~seed:7 ~runs:300 ()
  in
  print_s [%message (outcomes : (string * int) list)];
  Option.iter (Queue.peek failures) ~f:print_endline;
  [%expect
    {|
    (outcomes ((ran 650) (rejected 792) ("use after free" 58)))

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
    let t (u : unit) = let r @ local = f (fun (y : int) -> exclave_ Box.make y) (fun j -> let b @ local = j 1 in sum b [@nontail]) (fun (a : int) -> exclave_ fun (b : int) -> exclave_ Box.make (Int.add a b)) 1 in sum r [@nontail]
    a reference, from the result of a call of Closure at t.stag:18:37-61, of the Box at t.stag:19:64-74, made in the region of a call of Closure at t.stag:18:37-61, after it ended
    |}]
;;
