open! Import
open Test_helpers

(* From an independent review: [yield_from]'s local instance closing over the
   coroutine's own state is not shared by the frame's copies. *)

let%expect_test "a copy of a frame whose local instance closes over the \
                 coroutine's own [let mut]"
  =
  diff_source
    ~js:true
    {|
type once = { v : string }
let mk (prefix : string) =
  fun (_ : unit) =>
    let mut seen = 0 in
    let implicit module C : Coroutine with type t = once with type arg = unit
        with type yield = int with type ret = string = struct
      type t = once
      type arg = unit
      type yield = int
      type ret = string
      let resume (c : ptr[t] @ local) (_ : unit) : step[int, string] =
        seen <- Int.add seen 1;
        match Int.lt seen 3 with
        | true -> Yield seen
        | false -> Return (String.append prefix c.*.v)
    end in
    let s = yield_from { v = "x" } () in
    String.append s (Int.to_string seen)
let drain (name : string) (c : ptr[(unit =[int]=> string)[_]] @ local) =
  match resume c () with
  | Yield n -> (print_endline (String.append name (Int.to_string n)); drain name c)
  | Return s -> print_endline (String.append name s)
let _ =
  let mut a = mk "pre-" in
  (match resume (&a) () with Yield n -> print_endline (Int.to_string n) | Return s -> print_endline s);
  let mut b = copy a in
  free a;
  drain "b " (&b);
  free b
|};
  [%expect {|
    1
    b 2
    b pre-x3
    |}]
;;
