open! Import

let run ?(inspect = ignore) files =
  let files =
    List.map files ~f:(fun (path, contents) -> { Source_file.path; contents })
  in
  let diagnostic d =
    print_string
      (Diagnostic.to_string_hum
         ~contents:(fun path ->
           List.find_map files ~f:(fun (file : Source_file.t) ->
             Option.some_if (String.equal file.path path) file.contents))
         d)
  in
  match Driver.check_files ~interpreter:Treewalk.interpreter files with
  | Error errors ->
    List.iter errors ~f:(fun e -> diagnostic (Diagnostic.of_driver_error e))
  | Ok driver ->
    inspect (Driver.checked driver).program.items;
    Interpreter.set_output (Driver.interpreter driver) print_string;
    (match Driver.eval driver with
     | Ok () -> ()
     | Error e -> diagnostic (Diagnostic.of_runtime_error e))
;;

let%expect_test "replay keeps the selected binder and ordinary alias provenance"
  =
  run
    [ ( "binder.stag"
      , {|
module type Tag = sig type t val tag : string end
let tag {T : Tag} (_x : T.t) = T.tag
module Plain : Tag with type t = int = struct type t = int let tag = "alias" end
module F (X : sig val n : int end) = struct
  let selected =
    let implicit module M : Tag with type t = int = struct
      type t = int
      let tag = "outer"
    end in
    let implicit module M : Tag with type t = bool = struct
      type t = bool
      let tag = "inner"
    end in
    String.append (tag X.n) (tag true)
  let alias = let implicit module M = Plain in tag X.n
end
module A = struct let n = 1 end
module M = F (A)
let main = print_endline M.selected; print_endline M.alias
|}
      )
    ];
  [%expect {|
    outerinner
    alias |}]
;;

let%expect_test "tuple Copy inside a quote replays its abstract companion" =
  run
    [ ( "tuple_copy.stag"
      , {|
module type Arg = sig
  type t
  val x : t
  implicit module C : Copy with type t = t
end
implicit module Lexical : Copy with type t = int = struct
  type t = int
  let free (_ : int @ local) = ()
  let copy (x : int) = Int.add x 100
end
module F (X : Arg) = struct
  let result = Stag.Code.run .< copy (X.x, (X.x, 3)) >.
end
module A = struct
  type t = int
  let x = 7
  implicit module C : Copy with type t = int = struct
    type t = int
    let free (_ : int @ local) = ()
    let copy (x : int) = Int.add x 1
  end
end
module M = F (A)
let main =
  match M.result with
  | (a, (b, c)) ->
  print_endline (Int.to_string a);
  print_endline (Int.to_string b);
  print_endline (Int.to_string c)
|}
      )
    ];
  [%expect {|
    8
    8
    103 |}]
;;

let%expect_test "nested explicit local application via alias captures values" =
  run
    [ ( "local_apps.stag"
      , {|
module type Tag = sig type t val tag : string end
implicit module Lift {E : Tag} : Tag with type t = list[E.t] = struct
  type t = list[E.t]
  let tag = String.append "list " E.tag
end
let tag {T : Tag} (_x : T.t) = T.tag
let display s =
  let implicit module I : Tag with type t = int = struct
    type t = int
    let tag = s
  end in
  let implicit module Alias = Lift in
  tag {Alias(Lift(I))} [[1]]
let main = print_endline (display "captured")
|}
      )
    ];
  [%expect {| list list captured |}]
;;

let%expect_test "row dictionaries are per slot, not per concrete type" =
  run
    [ ( "rows.stag"
      , {|
let dup (r : {`a : int; ..'r}) = copy r
let pass (r : {`a : int; ..'r}) = dup r
let report r =
  print_endline (Int.to_string r.`a);
  print_endline (Int.to_string r.`b)
module A = struct
  implicit module C : Copy with type t = int = struct
    type t = int
    let free (_ : int @ local) = ()
    let copy (x : int) = Int.add x 10
  end
  let y = pass {`a = 1; `b = 2}
end
module B = struct
  implicit module C : Copy with type t = int = struct
    type t = int
    let free (_ : int @ local) = ()
    let copy (x : int) = Int.add x 20
  end
  let y = pass {`a = 1; `b = 2}
end
let local n =
  let implicit module C : Copy with type t = int = struct
    type t = int
    let free (_ : int @ local) = ()
    let copy (x : int) = Int.add x n
  end in
  pass {`a = 1; `b = 2}
let main = report A.y; report B.y; report (local 30)
|}
      )
    ];
  [%expect {|
    1
    12
    1
    22
    1
    32 |}]
;;

let%expect_test "syntax-spliced implicit calls replay in a functor instance" =
  run
    [ ( "replay.stag"
      , {|
module type Tag = sig type t val tag : string end
module type Arg = sig
  type t
  val sample : t
  implicit module T : Tag with type t = t
end
let tag {E : Tag} (_x : E.t) = E.tag
implicit module I : Tag with type t = int = struct
  type t = int
  let tag = "lexical"
end
module F (X : Arg) = struct
  let result = .~(Stag.Expr.apply (Stag.Expr.var "tag") [Stag.Expr.var "X.sample"])
  let both = .~(Stag.Expr.apply (Stag.Expr.var "String.append")
    [Stag.Expr.apply (Stag.Expr.var "tag") [Stag.Expr.var "X.sample"];
     Stag.Expr.apply (Stag.Expr.var "tag") [Stag.Expr.int 3]])
end
module A = struct
  type t = int
  let sample = 42
  implicit module T : Tag with type t = int = struct
    type t = int
    let tag = "companion"
  end
end
module M = F (A)
let main = print_endline M.result; print_endline M.both
|}
      )
    ];
  [%expect {|
    companion
    companionlexical |}]
;;

let%expect_test "implicit applications run once after their arguments, before \
                 first use"
  =
  run
    [ ( "defs.stag"
      , {|
module type Tag = sig type t val tag : string end
implicit module List_tag {E : Tag} : Tag with type t = list[E.t] = struct
  type t = list[E.t]
  let tag = String.append "list " E.tag
  let started = print_endline tag
end
let tag {E : Tag} (_x : E.t) = E.tag
|}
      )
    ; ( "use.stag"
      , {|
implicit module Int_tag : Defs.Tag with type t = int = struct
  type t = int
  let tag = "int"
  let started = print_endline tag
end
let a = print_endline (Defs.tag {Defs.List_tag(Defs.List_tag(Int_tag))} [[1]])
let b = print_endline (Defs.tag {Defs.List_tag(Int_tag)} [2])
|}
      )
    ];
  [%expect
    {|
    int
    list int
    list list int
    list list int
    list int
    |}]
;;

let%expect_test "sealed view of an included module follows the generated member"
  =
  run
    [ ( "a.stag"
      , {|
module type S = sig module M : sig type t val value : t val show : t -> string end end
module Target = struct
  include .~ .< struct module M = struct
    type t = int
    let value = 42
    let show (x : int) = Int.to_string x
  end end >.
end
module View : S = Target
let main = print_endline (View.M.show View.M.value)
|}
      )
    ];
  [%expect {| 42 |}]
;;

let%expect_test "a specialisation used only in expect tests has one runtime \
                 item"
  =
  run
    ~inspect:(fun items ->
      List.concat_map items ~f:Typed.Program.Item.toplevels
      |> List.iter ~f:(fun ident ->
        print_endline (Typed.Toplevel_ident.name ident).name))
    [ ( "a.stag"
      , {stag|
module type Show = sig type t val show : t -> string end
implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : int) = Int.to_string x
end
let display {S : Show} (x : S.t) = S.show x
let%expect_test "one" = print_endline (display 1); [%expect {| 1 |}]
let%expect_test "two" = print_endline (display 2); [%expect {| 2 |}]
|stag}
      )
    ];
  [%expect {|
    show
    display
    |}]
;;

let%expect_test "an unrelated include does not materialise missing view members"
  =
  run
    [ ( "a.stag"
      , {|
module Target = struct
  include .~ .< struct module Other = struct let x = 0 end end >.
end
module View : sig module Missing : sig val x : int end end = Target
let main = print_int View.Missing.x
|}
      )
    ];
  [%expect
    {|
    File "a.stag", line 5, characters 25-32:
    5 | module View : sig module Missing : sig val x : int end end = Target
                                 ^^^^^^^
    Error: The module Missing of the signature is not defined by the module
    File "a.stag", line 6, characters 21-33:
    6 | let main = print_int View.Missing.x
                             ^^^^^^^^^^^^
    Error: Unbound module View.Missing
    |}]
;;

let%expect_test "replay applies a nested implicit functor in its instantiated \
                 owner"
  =
  run
    [ ( "a.stag"
      , {|
module type Tag = sig type t val tag : string end
let tag {E : Tag} (_x : E.t) = E.tag
implicit module Int_tag : Tag with type t = int = struct
  type t = int
  let tag = "int"
end
module F (P : sig val prefix : string end) = struct
  implicit module List_tag {E : Tag} : Tag with type t = list[E.t] = struct
    type t = list[E.t]
    let tag = String.append P.prefix E.tag
  end
  let result = tag [[1]]
end
module A = F (struct let prefix = "a" end)
module B = F (struct let prefix = "b" end)
let main = print_endline A.result; print_endline B.result
|}
      )
    ];
  [%expect {|
    aaint
    bbint
    |}]
;;

let%expect_test "functor-body-cached synth and specialization emit when \
                 demanded by main"
  =
  run
    [ ( "a.stag"
      , {|
module F (X : sig type t end) = struct
  let unused (_ : X.t) =
    let _ = copy ([ (1, Box.make [| 2; 3 |]) ]) in
    ()
end
let main =
  let xs = [ (1, Box.make [| 2; 3 |]) ] in
  let ys = copy xs in
  match ys with
  | Cons *((a, b), Nil) ->
    let arr = b.* in
    print_endline (Int.to_string a);
    print_endline (Int.to_string arr.[0]);
    print_endline (Int.to_string arr.[1])
  | _ -> print_endline "other"
|}
      )
    ];
  [%expect {|
    1
    2
    3
    |}]
;;

let%expect_test "Prelude template specialization emits nested synth and \
                 instances in post-order"
  =
  run
    [ ( "a.stag"
      , {|
type item = Item of int
implicit module Item_copy : Copy with type t = item = struct
  type t = item
  let started = print_endline "init_item_copy"
  let free (v : item @ local) =
    match v with
    | Item x -> print_endline (String.append "free:" (Int.to_string x))
  let copy (v : item) =
    match v with
    | Item x -> Item (Int.add x 10)
end
let main =
  let x = (Box.make (Item 1), [ Some (Item 2) ]) in
  let y = copy x in
  free y;
  match y with
  | (b, Cons *(Some (Item n), Nil)) ->
    (match b.* with
     | Item m ->
       print_endline (Int.to_string m);
       print_endline (Int.to_string n))
  | _ -> ()
|}
      )
    ];
  [%expect {|
    init_item_copy
    free:11
    free:12
    11
    12
    |}]
;;

let%expect_test "specialization does not leak concrete argument extra_sigs" =
  run
    [ ( "a.stag"
      , {|
module type Base = sig
  type t
  val base : t -> string
end
module type Rich = sig
  include Base
  val rich : t -> string
end
let call_rich {R : Rich} (x : R.t) = R.rich x
implicit module Outer_rich : Rich with type t = int = struct
  type t = int
  let base (_ : int) = "outer_base"
  let rich (_ : int) = "outer_rich"
end
module Custom_rich : Rich with type t = int = struct
  type t = int
  let base (_ : int) = "custom_base"
  let rich (_ : int) = "custom_rich"
end
let via_base {B : Base} (x : B.t) =
  String.append (B.base x) (String.append ":" (call_rich 1))
let main = print_endline (via_base {Custom_rich} 1)
|}
      )
    ];
  [%expect {| custom_base:outer_rich |}]
;;

let%expect_test "synthesis and row cache keys distinguish per-field witnesses \
                 and label order"
  =
  run
    [ ( "a.stag"
      , {|
let dup_row (r : {`tag : string; ..'r}) = copy r
module A = struct
  implicit module Int_c : Copy with type t = int = struct
    type t = int
    let free (_ : int @ local) = ()
    let copy (x : int) = Int.add x 100
  end
  let r1 = dup_row {`tag = "a"; `x = 1; `y = "ok"}
  let r2 = dup_row {`y = "ok"; `x = 1; `tag = "a"}
end
module B = struct
  implicit module Str_c : Copy with type t = string = struct
    type t = string
    let free (_ : string @ local) = ()
    let copy (s : string) = String.append s "!"
  end
  let r1 = dup_row {`tag = "b"; `x = 1; `y = "ok"}
end
let main =
  print_endline (Int.to_string A.r1.`x);
  print_endline A.r1.`y;
  print_endline (Int.to_string A.r2.`x);
  print_endline (Int.to_string B.r1.`x);
  print_endline B.r1.`y
|}
      )
    ];
  [%expect {|
    101
    ok
    101
    1
    ok!
    |}]
;;

let%expect_test "symmetric Box_free calls element free at runtime" =
  run
    [ ( "a.stag"
      , {|
type res = Res of int
implicit module Res_copy : Copy with type t = res = struct
  type t = res
  let free (v : res @ local) =
    match v with
    | Res n -> print_endline (String.append "freed:" (Int.to_string n))
  let copy (v : res) =
    match v with
    | Res n -> Res (Int.add n 1)
end
let main =
  let b = Box.make (Res 7) in
  let b2 = copy b in
  free b;
  free b2
|}
      )
    ];
  [%expect {|
    freed:7
    freed:8
    |}]
;;

let%expect_test "generic, row-polymorphic, and declaration-spliced functions \
                 in functors replay companion evidence"
  =
  run
    [ ( "a.stag"
      , {|
module type Tag = sig type t val tag : t -> string end
module type Show = sig type t val show : t -> string end
module type Arg = sig
  type t
  val sample : t
  implicit module T : Tag with type t = t
end
let tag {T : Tag} (x : T.t) = T.tag x
let show {S : Show} (x : S.t) = S.show x
implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : int) = Int.to_string x
end
implicit module Lex_tag : Tag with type t = int = struct
  type t = int
  let tag (_ : int) = "lexical"
end
module F (X : Arg) = struct
  let gen {S : Show} (x : S.t) (y : X.t) =
    String.append (show x) (String.append ":" (tag y))
  let row_fn (r : {`a : int; ..'r}) (y : X.t) =
    let _ = copy r in
    tag y
  include .~ (
    let s = tag 1 in
    .< struct let spliced = .~(Stag.Expr.string s) end >.
  )
end
module A = struct
  type t = int
  let sample = 5
  implicit module T : Tag with type t = int = struct
    type t = int
    let tag (_ : int) = "companion"
  end
end
module R = F (A)
let main =
  print_endline (R.gen 42 A.sample);
  print_endline (R.row_fn {`a = 1; `b = 2} A.sample);
  print_endline R.spliced
|}
      )
    ];
  [%expect {|
    42:companion
    companion
    lexical
    |}]
;;

let%expect_test "local synthesis handles cyclic structural types with \
                 capturing implicits"
  =
  run
    [ ( "a.stag"
      , {|
type node = {`v : int; `next : [`Nil | `Cons of box[node]]}
type opt_node = {`v : int; `next : option[box[opt_node]]}
let run delta =
  let implicit module Int_c : Copy with type t = int = struct
    type t = int
    let free (x : int @ local) =
      print_endline (String.append "free:" (Int.to_string (Int.add x delta)))
    let copy (x : int) = Int.add x delta
  end in
  let n1 : node = {`v = 1; `next = `Cons (Box.make {`v = 2; `next = `Nil})} in
  let n2 = copy n1 in
  free n2;
  let o1 : opt_node = {`v = 3; `next = Some (Box.make {`v = 4; `next = None})} in
  let o2 = copy o1 in
  free o2;
  (n2.`v, o2.`v)
let main =
  match run 10 with
  | (a, b) ->
    print_endline (Int.to_string a);
    print_endline (Int.to_string b)
|}
      )
    ];
  [%expect
    {|
    free:21
    free:22
    free:23
    free:24
    11
    13
    |}]
;;

let%expect_test "Row_argument binders survive peel with implicit params and do \
                 not leak across calls"
  =
  run
    [ ( "a.stag"
      , {|
implicit module Base_int : Copy with type t = int = struct
  type t = int
  let free (_ : int @ local) = ()
  let copy (x : int) = Int.add x 100
end
let both {C : Copy} (r : {`a : C.t; ..'r}) =
  copy r
module Custom = struct
  implicit module Int_c : Copy with type t = int = struct
    type t = int
    let free (_ : int @ local) = ()
    let copy (x : int) = Int.add x 50
  end
  let res = both {Base_int} {`a = 1; `b = 2}
end
let main =
  print_endline (Int.to_string Custom.res.`a);
  print_endline (Int.to_string Custom.res.`b)
|}
      )
    ];
  [%expect {|
    101
    52
    |}]
;;

let%expect_test "Module_scope.implicit_modules forces unforced Include splices" =
  run
    [ ( "a.stag"
      , {|
let use_copy (x : M.item) = copy x
module M = struct
  type item = T of int
  include .~ .< struct
    implicit module M_copy : Copy with type t = item = struct
      type t = item
      let free (_ : item @ local) = ()
      let copy (v : item) =
        match v with
        | T n -> T (Int.add n 7)
    end
  end >.
end
let main =
  match use_copy (M.T 35) with
  | M.T n -> print_endline (Int.to_string n)
|}
      )
    ];
  [%expect {| 42 |}]
;;

let%expect_test "recursive local implicit function and [@implicit.fallback] \
                 priority"
  =
  run
    [ ( "a.stag"
      , {|
module type Show = sig type t val show : t -> string end
let run prefix =
  let implicit module Int_s : Show with type t = int = struct
    type t = int
    let show (x : int) = String.append prefix (Int.to_string x)
  end in
  let countdown {S : Show} (x : S.t) (n : int) : string =
    match Int.le n 0 with
    | true -> S.show x
    | false -> countdown x (Int.sub n 1)
  in
  countdown 7 3
let fb_beats_synth _ =
  (let implicit module Pair_c : Copy with type t = (int * int) = struct
     type t = (int * int)
     let free (_ : (int * int) @ local) = ()
     let copy (p : (int * int)) =
       match p with
       | (a, b) -> (Int.add a 10, Int.add b 20)
   end in
   copy (1, 2)) [@implicit.fallback]
let main =
  print_endline (run "v=");
  match fb_beats_synth () with
  | (a, b) ->
    print_endline (Int.to_string a);
    print_endline (Int.to_string b)
|}
      )
    ];
  [%expect {|
    v=7
    11
    22
    |}]
;;

let%expect_test "local synthesized Copy enforces closure locality and quote \
                 stage checks"
  =
  print_endline "=== return_local_copier ===";
  run
    [ ( "return_local_copier.stag"
      , {|
let get_copier {C : Copy} : C.t -> C.t = C.copy
let bad _ : (int * int) -> (int * int) =
  let p = stack_ (Ptr.make 1) in
  let implicit module L : Copy with type t = int = struct
    type t = int
    let free (_ : int @ local) = ()
    let copy (x : int) = Int.add x p.*
  end in
  (get_copier : (int * int) -> (int * int))
|}
      )
    ];
  print_endline "=== global_closure_capturing_local_implicit ===";
  run
    [ ( "global_closure.stag"
      , {|
let bad _ : (int * int) -> (int * int) =
  let p = stack_ (Ptr.make 1) in
  let implicit module L : Copy with type t = int = struct
    type t = int
    let free (_ : int @ local) = ()
    let copy (x : int) = Int.add x p.*
  end in
  fun (a : int * int) -> copy a
|}
      )
    ];
  print_endline "=== level0_nonportable_local_implicit_in_quote ===";
  run
    [ ( "quote_stage.stag"
      , {|
let bad _ =
  let mut count = 0 in
  let implicit module L : Copy with type t = int = struct
    type t = int
    let free (_ : int @ local) = ()
    let copy (x : int) = count <- Int.add count 1; Int.add x count
  end in
  .< fun (x : int) -> copy (1, x) >.
|}
      )
    ];
  print_endline "=== level0_portable_local_implicit_in_quote_runs ===";
  run
    [ ( "quote_stage_portable.stag"
      , {|
let run_quoted (delta : int @ portable) =
  let implicit module L : Copy with type t = int = struct
    type t = int
    let free (_ : int @ local) = ()
    let copy (x : int) = Int.add x delta
  end in
  Stag.Code.run .< fun (x : int) -> copy (1, x) >. 2
let main =
  match run_quoted 10 with
  | (a, b) ->
    print_endline (Int.to_string a);
    print_endline (Int.to_string b)
|}
      )
    ];
  print_endline "=== valid_local_scoped_copy ===";
  run
    [ ( "valid_local.stag"
      , {|
let ok _ : int * int =
  let p = stack_ (Ptr.make 10) in
  let implicit module L : Copy with type t = int = struct
    type t = int
    let free (_ : int @ local) = ()
    let copy (x : int) = Int.add x p.*
  end in
  let res = copy (1, 2) in
  res
let main =
  match ok () with
  | (a, b) ->
    print_endline (Int.to_string a);
    print_endline (Int.to_string b)
|}
      )
    ];
  [%expect
    {|
    === return_local_copier ===
    File "return_local_copier.stag", line 2, characters 41-47:
    2 | let get_copier {C : Copy} : C.t -> C.t = C.copy
                                                 ^^^^^^
    Error: This is local, because it is allocated by [stack_] (at return_local_copier.stag:4:10-29), then it is part of the value (at return_local_copier.stag:4:10-29), then p is captured by a closure (at return_local_copier.stag:8:35-36), then the closure is made (at return_local_copier.stag:8:4-38), then copy is captured by a closure (at return_local_copier.stag:10:2-43), then C.copy is used (at return_local_copier.stag:2:41-47), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at return_local_copier.stag:4:2-10:43)
    === global_closure_capturing_local_implicit ===
    File "global_closure.stag", line 9, characters 25-29:
    9 |   fun (a : int * int) -> copy a
                                 ^^^^
    Error: This is local, because it is allocated by [stack_] (at global_closure.stag:3:10-29), then it is part of the value (at global_closure.stag:3:10-29), then p is captured by a closure (at global_closure.stag:7:35-36), then the closure is made (at global_closure.stag:7:4-38), then copy is captured by a closure (at global_closure.stag:9:25-29), but must be at most global, because the function returns it, ending its region (return it with [exclave_] instead) (at global_closure.stag:3:2-9:31), then the closure is made (at global_closure.stag:9:2-31)
    File "global_closure.stag", line 9, characters 25-29:
    9 |   fun (a : int * int) -> copy a
                                 ^^^^
    Error: This is local, because it is allocated by [stack_] (at global_closure.stag:3:10-29), then it is part of the value (at global_closure.stag:3:10-29), then p is captured by a closure (at global_closure.stag:7:35-36), then the closure is made (at global_closure.stag:7:4-38), then copy is captured by a closure (at global_closure.stag:9:25-29), then C.copy is captured by a closure (at <prelude>:33:49-55), then the closure is made (at global_closure.stag:9:25-29), but must be at most regional, because it is passed in a tail call, after the current region has ended (mark the call [@nontail]) (at global_closure.stag:9:25-29)
    === level0_nonportable_local_implicit_in_quote ===
    File "quote_stage.stag", line 9, characters 22-26:
    9 |   .< fun (x : int) -> copy (1, x) >.
                              ^^^^
    Error: The quote can't embed copy, as it isn't portable. Write [forget copy in ...] to make copy a free variable of the quote
    === level0_portable_local_implicit_in_quote_runs ===
    11
    12
    === valid_local_scoped_copy ===
    11
    12
    |}]
;;

let%expect_test "functor specialization preserves non-parameter sibling and \
                 open-row proofs"
  =
  run
    [ ( "functor_spec_coherence.stag"
      , {|
module type Arg = sig
  type t
  val x : t
  implicit module C : Copy with type t = t
end
implicit module Int_copy : Copy with type t = int = struct
  type t = int
  let free (_ : int @ local) = ()
  let copy (x : int) = Int.add x 100
end
module F (X : Arg) = struct
  let pair {E : Copy} (y : E.t) = copy (X.x, y)
  let dup (r : {`a : X.t; ..'r}) = copy r
end
module A = struct
  type t = int
  let x = 7
  implicit module C : Copy with type t = int = struct
    type t = int
    let free (_ : int @ local) = ()
    let copy (x : int) = Int.add x 1
  end
end
module M = F (A)
let main =
  (match M.pair 20 with
   | (a, b) ->
     print_endline (Int.to_string a);
     print_endline (Int.to_string b));
  let r = M.dup {`a = A.x; `b = 20} in
  print_endline (Int.to_string r.`a);
  print_endline (Int.to_string r.`b)
|}
      )
    ];
  [%expect {|
    8
    120
    8
    120
    |}]
;;

let%expect_test "cyclic local synthesis runs rec_subs once and calls real copy \
                 inside free"
  =
  run
    [ ( "cyclic_rec_subs.stag"
      , {|
type wrap['a] = Wrap of 'a @@ global
implicit module Wrap_copy {E : Copy} : Copy with type t = wrap[E.t] = struct
  type t = wrap[E.t]
  let started = print_endline "init"
  let free (w : wrap[E.t] @ local) =
    match w with
    | Wrap x ->
      let dup = E.copy x in
      E.free x;
      E.free dup
  let copy (w : wrap[E.t]) =
    match w with
    | Wrap x -> Wrap (E.copy x)
end
type node = {`v : int; `next : [`Nil | `Cons of wrap[box[node]]]}
let free_via_copy {C : Copy} (x : C.t @ local) = C.free x
let run delta =
  let implicit module Int_c : Copy with type t = int = struct
    type t = int
    let free (x : int @ local) =
      print_endline (String.append "free:" (Int.to_string x))
    let copy (x : int) = Int.add x delta
  end in
  let n3 : node = {`v = 3; `next = `Nil} in
  let n2 : node = {`v = 2; `next = `Cons (Wrap (Box.make n3))} in
  let n1 : node = {`v = 1; `next = `Cons (Wrap (Box.make n2))} in
  free_via_copy n1
let main = run 10
|}
      )
    ];
  [%expect
    {|
    init
    free:1
    free:2
    free:3
    free:13
    free:12
    free:13
    free:23
    |}]
;;

let%expect_test "cached static synthesis replays nested Apply_implicit \
                 emission dependencies"
  =
  run
    [ ( "synth_cache_emission_deps.stag"
      , {|
type wrap['a] = Wrap of 'a
type outer['a] = Outer of 'a
implicit module Wrap_copy {E : Copy} : Copy with type t = wrap[E.t] = struct
  type t = wrap[E.t]
  let started = print_endline "inner"
  let free (w : wrap[E.t] @ local) =
    match w with
    | Wrap x -> E.free x
  let copy (w : wrap[E.t]) =
    match w with
    | Wrap x -> Wrap (E.copy x)
end
implicit module Outer_copy {E : Copy} : Copy with type t = outer[E.t] = struct
  type t = outer[E.t]
  let started = print_endline "outer"
  let free (o : outer[E.t] @ local) =
    match o with
    | Outer x -> E.free x
  let copy (o : outer[E.t]) =
    match o with
    | Outer x -> Outer (E.copy x)
end
module F (X : sig type t end) = struct
  let unused _ = copy (1, Wrap 2)
end
let main =
  match copy (Outer (1, Wrap 2)) with
  | Outer (a, Wrap b) ->
    print_endline (Int.to_string a);
    print_endline (Int.to_string b)
|}
      )
    ];
  [%expect {|
    inner
    outer
    1
    2
    |}]
;;

let%expect_test "inline specialization of functor instance toplevels and local \
                 implicit funs replays functor-body implicits"
  =
  run
    [ ( "functor_inline_replay.stag"
      , {|
module type Arg = sig
  type t
  implicit module C : Copy with type t = t
end
implicit module Int_copy : Copy with type t = int = struct
  type t = int
  let free (_ : int @ local) = ()
  let copy (x : int) = Int.add x 100
end
module F (A : Arg) = struct
  let g {C : Copy} (x : C.t) (y : A.t) = (copy x, copy y)
  let main (x : int) (y : A.t) =
    let implicit module Local_copy : Copy with type t = int = struct
      type t = int
      let free (_ : int @ local) = ()
      let copy (n : int) = Int.add n 1
    end in
    g {Local_copy} x y
  let via_local_fun (x : int) (y : A.t) =
    let h {C : Copy} (a : C.t) (b : A.t) = (copy a, copy b) in
    let implicit module Local_copy : Copy with type t = int = struct
      type t = int
      let free (_ : int @ local) = ()
      let copy (n : int) = Int.add n 2
    end in
    h {Local_copy} x y
end
module Int_arg = struct
  type t = int
  implicit module C : Copy with type t = int = struct
    type t = int
    let free (_ : int @ local) = ()
    let copy (n : int) = Int.add n 10
  end
end
module M = F (Int_arg)
let print_pair label p =
  match p with
  | (a, b) ->
    print_endline
      (String.append
         label
         (String.append
            (Int.to_string a)
            (String.append "," (Int.to_string b))))
let cross_module =
  let implicit module Local_copy : Copy with type t = int = struct
    type t = int
    let free (_ : int @ local) = ()
    let copy (n : int) = Int.add n 3
  end in
  M.g {Local_copy} 5 5
let main =
  print_pair "same:" (M.main 5 5);
  print_pair "cross:" cross_module;
  print_pair "local_fun:" (M.via_local_fun 5 5)
|}
      )
    ];
  [%expect {|
    same:6,15
    cross:8,15
    local_fun:7,15
    |}]
;;

let%expect_test "free and copy on polymorphic variant literals inside functors" =
  run
    [ ( "functor_poly_variant.stag"
      , {|
module F (A : sig type t end) = struct
  let test _ =
    free (`A 1);
    copy (`B 2)
end
module I = F (struct type t = int end)
let main =
  match I.test () with
  | `B n -> print_endline (Int.to_string n)
|}
      )
    ];
  [%expect {| 2 |}]
;;

let%expect_test "local materialization follows implicit functor aliases" =
  run
    [ ( "implicit_functor_alias_local.stag"
      , {|
module Implicit_arr = struct
  implicit module My_arr = Array.Copy
  let run delta =
    let implicit module C : Copy with type t = int = struct
      type t = int
      let free (_ : int @ local) = ()
      let copy (x : int) = Int.add x delta
    end in
    copy [| 1; 2 |]
end
module Chained_arr = struct
  implicit module My_arr = Array.Copy
  implicit module My_arr2 = My_arr
  let run delta =
    let implicit module C : Copy with type t = int = struct
      type t = int
      let free (_ : int @ local) = ()
      let copy (x : int) = Int.add x delta
    end in
    copy {My_arr2} [| 3; 4 |]
end
type wrap['a] = Wrap of 'a
module Hidden = struct
  implicit module Copy {E : Copy} : Copy with type t = wrap[E.t] = struct
    type t = wrap[E.t]
    let free (w : wrap[E.t] @ local) =
      match w with
      | Wrap x -> E.free x
    let copy (w : wrap[E.t]) =
      match w with
      | Wrap x -> Wrap (E.copy x)
  end
end
implicit module My_wrap = Hidden.Copy
let run delta =
  let a = Implicit_arr.run delta in
  let b = Chained_arr.run delta in
  let implicit module C : Copy with type t = int = struct
    type t = int
    let free (_ : int @ local) = ()
    let copy (x : int) = Int.add x delta
  end in
  let c = copy (Wrap 5) in
  match c with
  | Wrap v ->
    print_endline (Int.to_string (Array.get a 0));
    print_endline (Int.to_string (Array.get a 1));
    print_endline (Int.to_string (Array.get b 0));
    print_endline (Int.to_string (Array.get b 1));
    print_endline (Int.to_string v)
let main = run 10
|}
      )
    ];
  [%expect {|
    11
    12
    13
    14
    15
    |}]
;;

let%expect_test "lazily-forced compile-time splice does not leak active \
                 implicit mode variables"
  =
  run
    [ ( "m.stag"
      , {|
module type Copy = sig
  type t
  val free : t @ local -> unit
  val copy : t @ borrowed -> t
end
implicit module M ['m : mode] : Copy with type t = ptr[int @@ 'm] = struct
  type t = ptr[int @@ 'm]
  let free (_ : t @ local) : unit = ()
  let copy (p : t @ borrowed) : t =
    let _ = Helper.tag in
    let _ : int = .~(
      let f (x : ptr[int] @ 'm) : ptr[int] @ global =
        let _ : ptr[int] @ global = x in
        x
      in
      let _ = f (Ptr.make 1) in
      .< 99 >.
    ) in
    Unsafe.assume_owned p
end
let main =
  let p = Ptr.make 7 in
  let q = copy {M} p in
  print_endline (Int.to_string q.*)
|}
      )
    ; ( "helper.stag"
      , {|
include .~(
  let f (x : ptr[int] @ 'm) : ptr[int] @ global =
    let _ : ptr[int] @ global = x in
    x
  in
  let _ = f (Ptr.make 1) in
  .< struct let tag = 42 end >.
)
|}
      )
    ];
  [%expect {| 7 |}]
;;

let%expect_test "erased Resolved decl to implicit function respects module \
                 seals and hidden bindings"
  =
  let secret_prefix =
    {|
module type Show = sig
  type t
  val show : t -> string
end
implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : int) = Int.to_string x
end
module Secret : sig
  type t
  val make : int -> t
  val check : {S : Show} -> S.t -> {`tag : int; ..'r} -> t -> string with ..'r : Copy
  val erased_check : unit -> Stag.Expr.t
  val erased_hidden : unit -> Stag.Expr.t
end = struct
  type t = int
  let make (n : int) = n
  let check {S : Show} (x : S.t) (r : {`tag : int; ..'r} with ..'r : Copy) (s : t) =
    let _ = copy r in
    String.append (S.show x) (String.append ":" (Int.to_string s))
  let hidden {S : Show} (x : S.t) (r : {`tag : int; ..'r} with ..'r : Copy) =
    let _ = copy r in
    S.show x
  let find_head (e : Stag.Expr.t) : Stag.Expr.t =
    match e with
    | Stag.Expr.Fun *(_, _, body) -> find_head body
    | Stag.Expr.App *(f, _) -> find_head f
    | Stag.Expr.Annotated *(inner, _) -> find_head inner
    | _ -> e
  let erased_check _ =
    find_head
      (Stag.Code.erase
         .< fun (r : {`tag : int; ..'r} with ..'r : Copy) (s : t) -> check 1 r s >.)
  let erased_hidden _ =
    find_head
      (Stag.Code.erase
         .< fun (r : {`tag : int; ..'r} with ..'r : Copy) -> hidden 1 r >.)
end
|}
  in
  print_endline "=== valid_abstract_use ===";
  run
    [ ( "valid.stag"
      , secret_prefix
        ^ {|
let main =
  let s = Secret.make 2 in
  let res : string = .~(
    Stag.Expr.App
      (Ptr.make
         ( Stag.Expr.App (Ptr.make (Secret.erased_check (), Stag.Expr.int 1))
         , Stag.Code.erase .< { `tag = 0 } >. ))
  ) s in
  print_endline res
|}
      )
    ];
  print_endline "=== reject_int_as_abstract_t ===";
  run
    [ ( "bad_abstract.stag"
      , secret_prefix
        ^ {|
let bad : string = .~(
  Stag.Expr.App
    (Ptr.make
       ( Stag.Expr.App
           (Ptr.make
              ( Stag.Expr.App (Ptr.make (Secret.erased_check (), Stag.Expr.int 1))
              , Stag.Code.erase .< { `tag = 0 } >. ))
       , Stag.Expr.int 2 ))
)
|}
      )
    ];
  print_endline "=== reject_hidden_implicit_helper ===";
  run
    [ ( "bad_hidden.stag"
      , secret_prefix
        ^ {|
let bad : string = .~(
  Stag.Expr.App
    (Ptr.make
       ( Stag.Expr.App (Ptr.make (Secret.erased_hidden (), Stag.Expr.int 1))
       , Stag.Code.erase .< { `tag = 0 } >. ))
)
|}
      )
    ];
  [%expect
    {|
    === valid_abstract_use ===
    1:2
    === reject_int_as_abstract_t ===
    File "bad_abstract.stag", lines 41-49, characters 19-1:
    41 | let bad : string = .~(
    42 |   Stag.Expr.App
    43 |     (Ptr.make
       | ...
    48 |        , Stag.Expr.int 2 ))
    49 | )
    Error: In the expression this splice gave: This expression has type int but an expression was expected of type Bad_abstract.Secret.t
    Note: The splice gave the expression:
      .Bad_abstract.Secret.check 1 {`tag = 0} 2
    === reject_hidden_implicit_helper ===
    File "bad_hidden.stag", lines 41-46, characters 19-1:
    41 | let bad : string = .~(
    42 |   Stag.Expr.App
    43 |     (Ptr.make
    44 |        ( Stag.Expr.App (Ptr.make (Secret.erased_hidden (), Stag.Expr.int 1))
    45 |        , Stag.Code.erase .< { `tag = 0 } >. ))
    46 | )
    Error: In the expression this splice gave: Unbound value Bad_hidden.Secret.hidden (the signature of Bad_hidden.Secret hides it)
    Note: The splice gave the expression:
      .Bad_hidden.Secret.hidden 1 {`tag = 0}
    |}]
;;
