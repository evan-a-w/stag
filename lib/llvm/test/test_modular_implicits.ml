open! Import
open Test_helpers

let jit_lib = "../../jit/runner/stag_jit_runner.so"

let diff_source ?(runtime_codegen = false) ?(test_o2 = true) source =
  let tw_out, tw_err = run_treewalk_source source in
  (match tw_err with
   | None -> ()
   | Some err -> raise_s [%message "Treewalk failed" (err : Error.t)]);
  let re_out, re_err = run_runtime_eval_source source in
  (match re_err with
   | None -> ()
   | Some err -> raise_s [%message "Runtime_eval failed" (err : Error.t)]);
  if not (String.equal tw_out re_out)
  then
    raise_s
      [%message
        "Treewalk vs Runtime_eval stdout mismatch"
          (tw_out : string)
          (re_out : string)];
  let prog =
    if not runtime_codegen
    then lower_source_exn source
    else (
      let source_file = { Source_file.path = "test.stag"; contents = source } in
      let prog_src =
        Stag_jit.Program_source.create ~expect_tests:true [ source_file ]
      in
      let rt_driver =
        match
          Driver.check_files
            ~interpreter:Runtime_eval.interpreter
            [ source_file ]
        with
        | Ok d -> d
        | Error errors ->
          raise_s [%message "Check_files error" (errors : Driver.Error.t list)]
      in
      let rt = Runtime_eval.of_interpreter (Driver.interpreter rt_driver) in
      let prog =
        Exn.protect
          ~finally:(fun () -> Runtime_eval.destroy rt)
          ~f:(fun () ->
            let toplevels = Driver.eval_order rt_driver in
            let extra_exprs =
              Stag_jit.Program_source.extra_exprs prog_src rt_driver
            in
            Core_ir.Lower.of_lower
              (Runtime_eval.lower rt)
              ~state:(Runtime_eval.runtime_state rt)
              ~toplevels
              ~extra_exprs
              ~runtime_codegen:
                { Core_ir.Runtime_codegen.program =
                    Stag_jit.Program_source.to_string prog_src
                ; lib = Filename_unix.realpath jit_lib
                }
              ()
            |> Or_error.ok_exn)
      in
      Or_error.ok_exn (Core_ir.Verify.check_program prog);
      prog)
  in
  let opt_levels =
    if test_o2 then [ Llvm.Opt_level.O0; Llvm.Opt_level.O2 ] else [ O0 ]
  in
  List.iter opt_levels ~f:(fun opt_level ->
    let c_res = compile_and_run_program ~opt_level ~runtime_codegen prog in
    if c_res.exit_code <> 0 || not (String.is_empty c_res.stderr)
    then
      raise_s
        [%message
          "Native (C runtime) failed"
            (opt_level : Llvm.Opt_level.t)
            (c_res : Run_result.t)];
    let stag_res =
      compile_and_run_program
        ~opt_level
        ~runtime_codegen
        ~rt_archive:Stag_runtime_archive.content
        prog
    in
    if not (Run_result.equal c_res stag_res)
    then
      raise_s
        [%message
          "C runtime vs Stag runtime mismatch"
            (opt_level : Llvm.Opt_level.t)
            (c_res : Run_result.t)
            (stag_res : Run_result.t)];
    if not (String.equal tw_out c_res.stdout)
    then
      raise_s
        [%message
          "Treewalk vs Native stdout mismatch"
            (opt_level : Llvm.Opt_level.t)
            (tw_out : string)
            ~native:(c_res.stdout : string)]);
  print_string tw_out
;;

let%expect_test "ground, implicit functors, sub-signatures, overrides, \
                 default, multi-constraint, first-class"
  =
  diff_source
    {|
module type Eq = sig
  type t
  val eq : t -> t -> bool
end

module type Ord = sig
  include Eq
  val lt : t -> t -> bool
end

module type Show = sig
  type t
  val show : t -> string
end

module type Default = sig
  type t
  val default : t
end

implicit module Int_ord : Ord with type t = int = struct
  type t = int
  let eq (x : int) (y : int) = Int.equal x y
  let lt (x : int) (y : int) = Int.lt x y
end

implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : int) = Int.to_string x
end

implicit module Bool_show : Show with type t = bool = struct
  type t = bool
  let show (b : bool) = match b with | true -> "true" | false -> "false"
end

implicit module Int_default : Default with type t = int = struct
  type t = int
  let default = 42
end

implicit module Pair_show {A : Show} {B : Show} : Show with type t = A.t * B.t = struct
  type t = A.t * B.t
  let show (p : A.t * B.t) =
    match p with
    | (a, b) ->
      String.append "(" (String.append (A.show a) (String.append ", " (String.append (B.show b) ")")))
end

implicit module List_show {E : Show} : Show with type t = list[E.t] = struct
  type t = list[E.t]
  let join (xs : list[E.t]) : string =
    match xs with
    | Nil -> ""
    | Cons *(hd, Nil) -> E.show hd
    | Cons *(hd, tl) -> String.append (E.show hd) (String.append "; " (join tl))
  let show (xs : list[E.t]) =
    String.append "[" (String.append (join xs) "]")
end

module Tagged_int : Show with type t = int = struct
  type t = int
  let show (x : int) = String.append "#" (Int.to_string x)
end

module Alt = struct
  implicit module Bracket_list {E : Show} : Show with type t = list[E.t] = struct
    type t = list[E.t]
    let join (xs : list[E.t]) : string =
      match xs with
      | Nil -> ""
      | Cons *(hd, Nil) -> E.show hd
      | Cons *(hd, tl) -> String.append (E.show hd) (String.append ", " (join tl))
    let show (xs : list[E.t]) =
      String.append "<" (String.append (join xs) ">")
  end
end

let eq {E : Eq} (x : E.t) (y : E.t) = E.eq x y
let lt_or_eq {O : Ord} (x : O.t) (y : O.t) =
  match O.lt x y with
  | true -> true
  | false -> eq x y

let show {S : Show} (x : S.t) = S.show x
let default {D : Default} = D.default

let eq_and_show {E : Eq} {S : Show with type t = E.t} (x : E.t) (y : E.t) =
  match E.eq x y with
  | true -> String.append "same:" (S.show x)
  | false -> "diff"

let eq_and_show_tvar {E : Eq with type t = 'a} {S : Show with type t = 'a} (x : 'a) (y : 'a) =
  match E.eq x y with
  | true -> String.append "eq:" (S.show x)
  | false -> "neq"

let pipe x f = f x

let map_list f xs =
  match xs with
  | Nil -> Nil
  | Cons *(hd, tl) -> Cons (Box.make (f hd, map_list f tl))

let _ =
  let d : int = default in
  print_endline (show d);
  print_endline (show (lt_or_eq 3 5));
  print_endline (show (lt_or_eq 5 5));
  print_endline (show (lt_or_eq 6 5));
  print_endline (show [ (1, true); (2, false) ]);
  print_endline (show {Tagged_int} 7);
  print_endline (show {Alt.Bracket_list} [ 1; 2; 3 ]);
  print_endline (show {Alt.Bracket_list(Tagged_int)} [ 4; 5 ]);
  print_endline (eq_and_show 9 9);
  print_endline (eq_and_show_tvar 9 10);
  print_endline (pipe 123 show);
  let mapped = map_list show [ 10; 20; 30 ] in
  print_endline (String.concat "/" mapped)
|};
  [%expect
    {|
    42
    true
    true
    false
    [(1, true); (2, false)]
    #7
    <1, 2, 3>
    <#4, #5>
    same:9
    neq
    123
    10/20/30
    |}]
;;

let%expect_test "type-parameterised ['a], companion lookup, capturing local \
                 implicits, shadowing, mutual recursion"
  =
  diff_source
    {|
module type Copy = sig
  type t
  val copy : t -> t
end

module type Show = sig
  type t
  val show : t -> string
end

type shared['a] = Shared of 'a

implicit module Shared_copy ['a] : Copy with type t = shared['a] = struct
  type t = shared['a]
  let copy (x : shared['a]) = x
end

let copy {C : Copy} (x : C.t) = C.copy x
let dup_shared (x : shared['a]) = copy x

module Point = struct
  type t = { x : int; y : int }
  implicit module Show : Show with type t = t = struct
    type nonrec t = t
    let show (p : t) =
      String.append "(" (String.append (Int.to_string p.x) (String.append "," (String.append (Int.to_string p.y) ")")))
  end
end

implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : int) = Int.to_string x
end

implicit module List_show {E : Show} : Show with type t = list[E.t] = struct
  type t = list[E.t]
  let join (xs : list[E.t]) : string =
    match xs with
    | Nil -> ""
    | Cons *(hd, Nil) -> E.show hd
    | Cons *(hd, tl) -> String.append (E.show hd) (String.append "," (join tl))
  let show (xs : list[E.t]) =
    String.append "[" (String.append (join xs) "]")
end

let show {S : Show} (x : S.t) = S.show x

let even_show {S : Show} (n : int) (x : S.t) : string =
  match Int.equal n 0 with
  | true -> String.append "E:" (S.show x)
  | false -> odd_show (Int.sub n 1) x

let odd_show {S : Show} (n : int) (x : S.t) : string =
  match Int.equal n 0 with
  | true -> String.append "O:" (S.show x)
  | false -> even_show (Int.sub n 1) x

let with_prefix (prefix : string) (xs : list[int]) =
  let implicit module Local : Show with type t = int = struct
    type t = int
    let show (x : int) = String.append prefix (Int.to_string x)
  end in
  let local_rep {S : Show} (n : int) (x : S.t) : string =
    match Int.equal n 0 with
    | true -> ""
    | false -> String.append (S.show x) (local_rep (Int.sub n 1) x)
  in
  let a =
    let implicit module Same : Show with type t = int = struct
      type t = int
      let show (x : int) = String.append "A:" (Int.to_string x)
    end in
    local_rep 2 1
  in
  let b =
    let implicit module Same : Show with type t = int = struct
      type t = int
      let show (x : int) = String.append "B:" (Int.to_string x)
    end in
    local_rep 2 1
  in
  String.append
    (show xs)
    (String.append " | " (String.append a (String.append " | " b)))

let shadow_companion (p : Point.t) =
  let implicit module Custom_pt : Show with type t = Point.t = struct
    type t = Point.t
    let show (q : Point.t) = Int.to_string (Int.add q.x q.y)
  end in
  show p

let _ =
  (match dup_shared (Shared 77) with | Shared n -> print_endline (Int.to_string n));
  (match dup_shared (Shared "ok") with | Shared s -> print_endline s);
  let pt = { Point.x = 3; y = 4 } in
  print_endline (show pt);
  print_endline (shadow_companion pt);
  print_endline (even_show 4 pt);
  print_endline (even_show 3 9);
  print_endline (with_prefix "p=" [ 1; 2 ])
|};
  [%expect
    {|
    77
    ok
    (3,4)
    7
    E:(3,4)
    O:9
    [p=1,p=2] | A:1A:1 | B:1B:1
    |}]
;;

let%expect_test "functor body and instance coherence" =
  diff_source
    {|
module type Show = sig
  type t
  val show : t -> string
end

module type Has_show = sig
  type t
  val sample : t
  implicit module X_show : Show with type t = t
end

implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : int) = String.append "lexical-int:" (Int.to_string x)
end

let show {S : Show} (x : S.t) = S.show x

module F (X : Has_show) = struct
  let shown = show X.sample
  let spliced = .~(let c = .< show 7 >. in c)
end

module Test = struct
  type t = int
  let sample = 7
  implicit module X_show : Show with type t = int = struct
    type t = int
    let show (x : int) = String.append "Test.X_show:" (Int.to_string x)
  end
  implicit module Extra_show : Show with type t = int = struct
    type t = int
    let show (_ : int) = "Test.Extra_show"
  end
end

module M = F (Test)

let _ =
  print_endline M.shown;
  print_endline M.spliced;
  print_endline (show 7)
|};
  [%expect {|
    Test.X_show:7
    lexical-int:7
    lexical-int:7
    |}]
;;

let%expect_test "staging and JIT Stag.Code.run with modular implicits" =
  diff_source
    ~runtime_codegen:true
    {|
module type Show = sig
  type t
  val show : t -> string
end

implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : int) = Int.to_string x
end

implicit module List_show {E : Show} : Show with type t = list[E.t] = struct
  type t = list[E.t]
  let join (xs : list[E.t]) : string =
    match xs with
    | Nil -> ""
    | Cons *(hd, Nil) -> E.show hd
    | Cons *(hd, tl) -> String.append (E.show hd) (String.append "," (join tl))
  let show (xs : list[E.t]) =
    String.append "[" (String.append (join xs) "]")
end

let show {S : Show} (x : S.t) = S.show x

let code_val = .< show [ 1; 2; 3 ] >.
let gen_show (n : int) = .< show n >.
let spliced = .~(gen_show 42)

let _ =
  print_endline spliced;
  print_endline (Stag.Code.run code_val);
  let f = Stag.Code.run .< fun (xs : list[int]) -> show xs >. in
  print_endline (f [ 7; 8; 9 ])
|};
  [%expect {|
    42
    [1,2,3]
    [7,8,9]
    |}]
;;

let%expect_test "Phase 4a differential: prelude Copy/Free, Shared/Owned, \
                 structural rows, open rows, Eq/Ord/Show, and JIT"
  =
  diff_source
    ~runtime_codegen:true
    {|
let mut freed = 0

module Res = struct
  type t = { id : int }

  implicit module Copy : Copy with type t = t = struct
    type nonrec t = t
    let free (_ : t @ local) : unit = freed <- Int.add freed 1
    let copy (r : t) : t = { id = Int.add r.id 100 }
  end
end

let dup_rec (r : {`a : array[int]; ..'r}) = copy r
let dup_var (v : [`A of array[int]; ..'r]) = copy v

let _ =
  (* Deep copy array[array[int]] *)
  let m = [| [| 1; 2 |]; [| 3; 4 |] |] in
  let m2 = copy m in
  m2.[0].[0] <- 99;
  print_int m.[0].[0];
  print_string " ";
  print_int m2.[0].[0];
  print_endline "";

  (* Box[array[int]] deep copy *)
  let b = Box.make [| 5; 6 |] in
  let b2 = copy b in
  b2.*.[1] <- 66;
  print_int b.*.[1];
  print_string " ";
  print_int b2.*.[1];
  print_endline "";

  (* Shared vs Owned in same record *)
  let sh = Shared.make 10 in
  let ow = Owned.make { Res.id = 7 } in
  let rec1 = {`a = [| 1 |]; `sh = sh; `ow = ow} in
  let rec2 = dup_rec rec1 in
  rec2.`a.[0] <- 88;
  Shared.set rec2.`sh 20;
  print_int rec1.`a.[0];
  print_string " ";
  print_int rec2.`a.[0];
  print_string " ";
  print_int (Shared.get rec1.`sh);
  print_string " ";
  print_int (Owned.get rec1.`ow).id;
  print_string " ";
  print_int (Owned.get rec2.`ow).id;
  print_endline "";

  free rec2;
  print_int freed;
  print_endline "";

  (* Open polymorphic variant *)
  let v1 : [`A of array[int] | `B of int] = `A [| 3; 4 |] in
  let v2 = dup_var v1 in
  (match v2 with
   | `A a -> a.[0] <- 33
   | `B _ -> ());
  (match (v1, v2) with
   | `A a1, `A a2 ->
     print_int a1.[0];
     print_string " ";
     print_int a2.[0];
     print_endline ""
   | _, _ -> ());

  (* Prelude Eq / Ord / Show + JIT Stag.Code.run *)
  print_endline (show ([| 1; 2 |], Some "ok"));
  print_string (show (equal [ 1; 2 ] [ 1; 2 ]));
  print_string " ";
  print_int (compare (1, "a") (1, "b"));
  print_endline "";
  let jit_str = Stag.Code.run .< show (copy [| 7; 8 |]) >. in
  print_endline jit_str
|};
  [%expect
    {|
    1 99
    6 66
    1 88 20 7 107
    1
    3 33
    ([|1; 2|], Some("ok"))
    true -1
    [|7; 8|]
    |}]
;;

let%expect_test "Phase 4b native: Core.Sexp, Core.Lru, Core.Map, \
                 Core.Copy.derive, Core.Free.derive"
  =
  (* [diff_source] checks a root, not a file. Derived types belong to a program
     module; the root is reserved for builtin types. *)
  diff_source
    {|
module Example = struct
let mut freed = 0

module Res = struct
  type t = { tag : int }

  implicit module Copy : Copy with type t = t = struct
    type nonrec t = t
    let free (_ : t @ local) : unit = freed <- Int.add freed 1
    let copy (x : t) : t = { tag = Int.add x.tag 10 }
  end
end

type tree['a] = Leaf | Node of box[tree['a]] * 'a * box[tree['a]]
include .~(Core.Sexp.derive (type tree['a]))
include .~(Core.Copy.derive (type tree['a]))

type bag['a] = { items : array['a]; sh : Shared.t[int] }
include .~(Core.Copy.derive (type bag['a]))

type drop_only = { r : Res.t }
include .~(Core.Free.derive (type drop_only))

let main =
  (* Core.Sexp implicits *)
  let t = Node (Box.make Leaf, 42, Box.make (Node (Box.make Leaf, 7, Box.make Leaf))) in
  let s = Core.Sexp.encode t in
  print_endline (Core.Sexp.to_string s);
  let t2 : tree[int] = Core.Sexp.decode_exn s in
  print_endline (Core.Sexp.to_string (Core.Sexp.encode t2));

  (* Core.Copy.derive on bag[Res.t] *)
  let b1 = { items = [| { Res.tag = 1 }; { Res.tag = 2 } |]; sh = Shared.make 9 } in
  let b2 = copy b1 in
  Shared.set b2.sh 99;
  print_int b1.items.[0].Res.tag;
  print_string " ";
  print_int b2.items.[0].Res.tag;
  print_string " ";
  print_int (Shared.get b1.sh);
  print_endline "";
  free b2;
  print_int freed;
  print_endline "";

  (* Core.Copy.derive on recursive tree[array[int]] *)
  let ta = Node (Box.make Leaf, [| 5 |], Box.make Leaf) in
  let tb = copy ta in
  (match tb with Node (_, a, _) -> a.[0] <- 55 | Leaf -> ());
  (match ta, tb with
   | Node (_, a1, _), Node (_, a2, _) ->
     print_int a1.[0];
     print_string " ";
     print_int a2.[0];
     print_endline ""
   | _ -> ());

  (* Core.Lru & Core.Map deep copy & free *)
  let lru = Core.Lru.create 2 Int.compare in
  Core.Lru.add lru 1 [| 10 |];
  let lru2 = copy lru in
  (match Core.Lru.find lru2 1 with Some a -> a.[0] <- 88 | None -> ());
  (match Core.Lru.find lru 1, Core.Lru.find lru2 1 with
   | Some a1, Some a2 ->
     print_int a1.[0];
     print_string " ";
     print_int a2.[0];
     print_endline ""
   | _ -> ());

  let m = Core.Map.add Int.compare Core.Map.empty 1 { Res.tag = 3 } in
  let m2 = copy m in
  (match Core.Map.find Int.compare m2 1 with Some r -> print_int r.Res.tag | None -> ());
  print_endline "";
  free m2;
  free { r = { Res.tag = 4 } };
  print_int freed;
  print_endline ""
end
|};
  [%expect
    {|
    (Node Leaf 42(Node Leaf 7 Leaf))
    (Node Leaf 42(Node Leaf 7 Leaf))
    1 11 99
    2
    5 55
    10 88
    13
    4
    |}]
;;

let%expect_test "a recursive caller waits for two templates in reverse \
                 completion order"
  =
  diff_source
    {|
module M : Copy with type t = int = struct
  type t = int
  let free (_ : t @ local) = ()
  let copy (x : t) = x
end
let a {A : Copy with type t = int} (n : int) : int =
  match n with 0 -> 1 | _ -> b {M} (Int.sub n 1)
let b {B : Copy with type t = int} (n : int) : int =
  match n with 0 -> 2 | _ -> c (Int.sub n 1)
let c (n : int) : int = Int.add (a {M} n) (b {M} n)
let _ = print_endline (Int.to_string (a {M} 2))
|};
  [%expect {| 3 |}]
;;

let%expect_test "an awaited recursive call leaves independent let obligations \
                 in scope"
  =
  diff_source
    {|
module M : Copy with type t = int = struct
  type t = int
  let free (_ : t @ local) = ()
  let copy (x : t) = x
end
module type Cast = sig type t type ret val cast : t -> ret end
implicit module I : Cast with type t = int with type ret = int = struct
  type t = int
  type ret = int
  let cast (x : int) = x
end
let cast {C : Cast} (x : C.t) : C.ret = C.cast x
let a {A : Copy with type t = int} (n : int) : int =
  match n with 0 -> 1 | _ -> b (Int.sub n 1)
let b (n : int) : int =
  let f (x : int) = (free (a {M} n); cast x) in
  f n
let _ = print_endline (Int.to_string (a {M} 2))
|};
  [%expect {| 1 |}]
;;
