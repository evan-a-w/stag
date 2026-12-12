open! Import
open Test_mixed_layout

let rows =
  {|
type row = { key : int; text : string; checksum : int }
type rows = { left : row; right : row }

let make_row (n : int) : row =
  { key = n
  ; text = String.append "row" (Int.to_string n)
  ; checksum = Int.add n 100
  }

let show_row (r : row) =
  print_int r.key; print_string ":";
  print_string r.text; print_string ":";
  print_int r.checksum

let show (r : rows) =
  show_row r.left; print_string " "; show_row r.right; print_endline ""
|}
;;

let%expect_test "mixed transfers: self-assignment, projections and parallel \
                 tail arguments"
  =
  let _ : Core_ir.Program.t =
    diff_source
      (rows
       ^ {|
let swap (n : int) (a : row) (b : row) : rows =
  match Int.equal n 0 with
  | true -> { left = a; right = b }
  | false -> swap (Int.sub n 1) b a

let main =
  let mut r = { left = make_row 1; right = make_row 2 } in
  r <- r;
  show r;
  r <- { left = r.right; right = r.left };
  show r;
  let p = Ptr.make r in
  let l = Ptr.at p (.left) in
  let alias = Ptr.at p (.left) in
  l.* <- alias.*;
  show p.*;
  p.* <- swap 101 p.*.left p.*.right;
  show p.*;
  l.* <- p.*.right;
  show p.*
|}
      )
  in
  [%expect
    {|
    1:row1:101 2:row2:102
    2:row2:102 1:row1:101
    2:row2:102 1:row1:101
    1:row1:101 2:row2:102
    2:row2:102 2:row2:102
    |}]
;;

(* Each partial escapes its producer before collection, so the producer's
   argument slots cannot accidentally keep the strings alive. *)
let%expect_test "mixed transfers: captured environment, curried arguments and \
                 indirect result across collections"
  =
  let _ : Core_ir.Program.t =
    run_native_both
      (rows
       ^ {|
external gc_collect : unit -> unit = "stag_gc_collect"

let first (seed : int) =
  let env = make_row seed in
  let combine (a : row) (b : row) (delta : int) : rows =
    gc_collect ();
    let joined = String.append env.text a.text in
    gc_collect ();
    { left =
        { key = Int.add env.key a.key
        ; text = joined
        ; checksum = Int.add env.checksum a.checksum
        }
    ; right =
        { key = Int.add b.key delta
        ; text = String.append b.text (Int.to_string delta)
        ; checksum = Int.add b.checksum delta
        }
    }
  in
  combine (make_row (Int.add seed 1))

let second (seed : int) =
  let f = first seed in
  gc_collect ();
  f (make_row (Int.add seed 2))

let forward (f : int -> rows) (delta : int) : rows = f delta

let main =
  let f = second 10 in
  gc_collect ();
  let x = forward f 3 in
  gc_collect ();
  let y = forward f 7 in
  gc_collect ();
  show x;
  show y
|}
      )
  in
  [%expect
    {|
    21:row10row11:221 15:row123:115
    21:row10row11:221 19:row127:119
    |}]
;;
