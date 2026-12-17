open! Import

let both source =
  List.iter
    [ "treewalk", Treewalk.interpreter
    ; "runtime_eval", Stag_runtime_eval.interpreter
    ]
    ~f:(fun (name, interpreter) ->
      print_endline ("== " ^ name);
      File_check.check ~interpreter ~run:true source;
      print_endline "")
;;

let check_files files =
  let files =
    List.map files ~f:(fun (path, contents) -> { Source_file.path; contents })
  in
  Driver.check_files ~interpreter:Treewalk.interpreter files
  |> Result.map_error ~f:(fun errors ->
    List.map errors ~f:(fun error ->
      Diagnostic.to_string_hum
        ~contents:(fun path ->
          List.find_map files ~f:(fun (file : Source_file.t) ->
            Option.some_if (String.equal file.path path) file.contents))
        (Diagnostic.of_driver_error error)))
;;

let%expect_test "fallback attributes require implicit module bindings" =
  List.iter
    [ "let x = 1 [@implicit.fallback]"
    ; "let x = 1 [@@implicit.fallback]"
    ; "[@@@implicit.fallback]"
    ; "let x = 1 [@implicit.fallback \"payload\"]"
    ]
    ~f:(fun source ->
      match check_files [ "a.stag", source ] with
      | Ok _ -> print_endline "unexpected success"
      | Error errors -> List.iter errors ~f:print_endline);
  [%expect
    {|
    File "a.stag", line 1, characters 12-29:
    1 | let x = 1 [@implicit.fallback]
                    ^^^^^^^^^^^^^^^^^
    Error: `[@implicit.fallback]` requires an annotated let implicit module

    File "a.stag", line 1, characters 13-30:
    1 | let x = 1 [@@implicit.fallback]
                     ^^^^^^^^^^^^^^^^^
    Error: `[@@implicit.fallback]` requires an implicit module

    File "a.stag", line 1, characters 4-21:
    1 | [@@@implicit.fallback]
            ^^^^^^^^^^^^^^^^^
    Error: `implicit.fallback` belongs on an implicit module

    File "a.stag", line 1, characters 30-39:
    1 | let x = 1 [@implicit.fallback "payload"]
                                      ^^^^^^^^^
    Error: `implicit.fallback` takes no payload
    |}]
;;

let%expect_test "a local fallback does not hide ambiguity" =
  File_check.check
    {|
module type Tag = sig type t val tag : t -> string end
implicit module A : Tag with type t = int = struct
  type t = int
  let tag (_ : t) = "A"
end
implicit module B : Tag with type t = int = struct
  type t = int
  let tag (_ : t) = "B"
end
let f (_ : unit) =
  (let implicit module C : Tag with type t = int = struct
     type t = int
     let tag (_ : t) = "C"
   end in ()) [@implicit.fallback]
|};
  [%expect
    {|
    File "a.stag", lines 12-15, characters 2-34:
    12 |   (let implicit module C : Tag with type t = int = struct
    13 |      type t = int
    14 |      let tag (_ : t) = "C"
    15 |    end in ()) [@implicit.fallback]
    Error: Ambiguous implicit `A.Tag` for int: matching candidates A.A, A.B (pass an explicit argument `{M}` to disambiguate)
    |}]
;;

let%expect_test "end-to-end execution: ground, implicit functors, overrides, \
                 default, multi-param"
  =
  both
    {|
module type Eq = sig
  type t
  val eq : t -> t -> bool
end

module type Show = sig
  type t
  val show : t -> string
end

module type Default = sig
  type t
  val default : t
end

implicit module Int_eq : Eq with type t = int = struct
  type t = int
  let eq (x : int) (y : int) = Int.equal x y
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

let main =
  let d : int = default in
  print_endline (show d);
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
    == treewalk
    module A : sig
      module type Eq = sig
        type t
        val eq : t -> t -> bool
      end
      module type Show = sig
        type t
        val show : t -> string
      end
      module type Default = sig
        type t
        val default : t
      end
      implicit module Int_eq : Eq with type t = int
      implicit module Int_show : Show with type t = int
      implicit module Bool_show : Show with type t = bool
      implicit module Int_default : Default with type t = int
      implicit module Pair_show {A : Show} {B : Show} : Show with type t = A.t * B.t
      implicit module List_show {E : Show} : Show with type t = list[E.t]
      module Tagged_int : sig
        type t = int
        val show : t -> string
      end
      module Alt : sig
        implicit module Bracket_list {E : Show} : Show with type t = list[E.t]
      end
      val show : {S : Show} -> S.t -> string
      val default : {D : Default} -> D.t
      val eq_and_show : {E : Eq} -> {S : Show with type t = E.t} -> E.t -> E.t -> string
      val eq_and_show_tvar : {E : Eq with type t = 'a} -> {S : Show with type t = 'a} -> 'a -> 'a -> string
      val pipe : 'a -> ('a -> 'b) -> 'b
      val map_list : ('a -> 'b) -> list['a] -> list['b]
      val main : unit
    end
    --- output ---
    42
    [(1, true); (2, false)]
    #7
    <1, 2, 3>
    <#4, #5>
    same:9
    neq
    123
    10/20/30

    == runtime_eval
    module A : sig
      module type Eq = sig
        type t
        val eq : t -> t -> bool
      end
      module type Show = sig
        type t
        val show : t -> string
      end
      module type Default = sig
        type t
        val default : t
      end
      implicit module Int_eq : Eq with type t = int
      implicit module Int_show : Show with type t = int
      implicit module Bool_show : Show with type t = bool
      implicit module Int_default : Default with type t = int
      implicit module Pair_show {A : Show} {B : Show} : Show with type t = A.t * B.t
      implicit module List_show {E : Show} : Show with type t = list[E.t]
      module Tagged_int : sig
        type t = int
        val show : t -> string
      end
      module Alt : sig
        implicit module Bracket_list {E : Show} : Show with type t = list[E.t]
      end
      val show : {S : Show} -> S.t -> string
      val default : {D : Default} -> D.t
      val eq_and_show : {E : Eq} -> {S : Show with type t = E.t} -> E.t -> E.t -> string
      val eq_and_show_tvar : {E : Eq with type t = 'a} -> {S : Show with type t = 'a} -> 'a -> 'a -> string
      val pipe : 'a -> ('a -> 'b) -> 'b
      val map_list : ('a -> 'b) -> list['a] -> list['b]
      val main : unit
    end
    --- output ---
    42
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

let%expect_test "end-to-end execution: type-parameterised ['a], local let \
                 implicit module (capturing), private sealed implicit, \
                 recursion"
  =
  both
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

let show_repeat {S : Show} (n : int) (x : S.t) : string =
  match Int.equal n 0 with
  | true -> ""
  | false -> String.append (S.show x) (show_repeat (Int.sub n 1) x)

(* Private implicit inside a sealed module passed to outer show *)
module Sealed_caller : sig
  val result : string
end = struct
  implicit module Secret_int : Show with type t = int = struct
    type t = int
    let show (x : int) = String.append "secret:" (Int.to_string x)
  end
  let result = show [ 1; 2 ]
end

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
  String.append
    (show 5)
    (String.append
       " | "
       (String.append
          (show xs)
          (String.append " | " (String.append (show_repeat 2 7) (String.append " | " (local_rep 3 9))))))

let main =
  (match dup_shared (Shared 42) with | Shared n -> print_endline (Int.to_string n));
  (match dup_shared (Shared "ok") with | Shared s -> print_endline s);
  print_endline Sealed_caller.result;
  print_endline (with_prefix "p=" [ 1; 2; 3 ])
|};
  [%expect
    {|
    == treewalk
    module A : sig
      module type Copy = sig
        type t
        val copy : t -> t
      end
      module type Show = sig
        type t
        val show : t -> string
      end
      type shared['a] = Shared of 'a
      implicit module Shared_copy ['a] : Copy with type t = shared['a]
      val copy : {C : Copy} -> C.t -> C.t
      val dup_shared : shared['a] -> shared['a]
      implicit module Int_show : Show with type t = int
      implicit module List_show {E : Show} : Show with type t = list[E.t]
      val show : {S : Show} -> S.t -> string
      val show_repeat : {S : Show} -> int -> S.t -> string
      module Sealed_caller : sig
        val result : string
      end
      val with_prefix : string -> list[int] -> string
      val main : unit
    end
    --- output ---
    42
    ok
    [secret:1,secret:2]
    p=5 | [p=1,p=2,p=3] | p=7p=7 | p=9p=9p=9

    == runtime_eval
    module A : sig
      module type Copy = sig
        type t
        val copy : t -> t
      end
      module type Show = sig
        type t
        val show : t -> string
      end
      type shared['a] = Shared of 'a
      implicit module Shared_copy ['a] : Copy with type t = shared['a]
      val copy : {C : Copy} -> C.t -> C.t
      val dup_shared : shared['a] -> shared['a]
      implicit module Int_show : Show with type t = int
      implicit module List_show {E : Show} : Show with type t = list[E.t]
      val show : {S : Show} -> S.t -> string
      val show_repeat : {S : Show} -> int -> S.t -> string
      module Sealed_caller : sig
        val result : string
      end
      val with_prefix : string -> list[int] -> string
      val main : unit
    end
    --- output ---
    42
    ok
    [secret:1,secret:2]
    p=5 | [p=1,p=2,p=3] | p=7p=7 | p=9p=9p=9
    |}]
;;

let%expect_test "fallback priority through an imported interface and a seal" =
  let source =
    {|
module type Show = sig type t val show : t -> string end
implicit module Default : Show with type t = int = struct
  type t = int
  let show (_ : t) = "default"
end [@@implicit.fallback]
implicit module Override : Show with type t = int = struct
  type t = int
  let show (_ : t) = "override"
end
|}
  in
  match check_files [ "a.stag", source ] with
  | Error errors -> List.iter errors ~f:print_string
  | Ok driver ->
    let interface =
      Option.value_exn
        (Stag_driver.Interface_file.print (Driver.checked driver) ~path:[ "A" ])
    in
    print_string interface;
    let consumer =
      {|
let show {M : A.Show} (x : M.t) = M.show x
let main = print_endline (show 0)
|}
    in
    File_check.check_files
      ~run:true
      [ "a.stag", source; "a.stagi", interface; "b.stag", consumer ];
    let reversed =
      {|
module type Show = sig type t val show : t -> string end
implicit module Default : Show with type t = int
implicit module Override : Show with type t = int [@@implicit.fallback]
|}
    in
    File_check.check_files
      ~run:true
      [ "a.stag", source; "a.stagi", reversed; "b.stag", consumer ];
    File_check.check
      ~run:true
      ("module A : sig "
       ^ reversed
       ^ " end = struct "
       ^ source
       ^ " end\n"
       ^ consumer);
    [%expect
      {|
      module type Show = sig
        type t
        val show : t -> string
      end
      implicit module Default : Show with type t = int [@@implicit.fallback]
      implicit module Override : Show with type t = int
      module A : sig
        module type Show = sig
          type t
          val show : t -> string
        end
        implicit module Default : Show with type t = int [@@implicit.fallback]
        implicit module Override : Show with type t = int
      end
      module B : sig
        val show : {M : A.Show} -> M.t -> string
        val main : unit
      end
      --- output ---
      override
      module A : sig
        module type Show = sig
          type t
          val show : t -> string
        end
        implicit module Default : Show with type t = int
        implicit module Override : Show with type t = int [@@implicit.fallback]
      end
      module B : sig
        val show : {M : A.Show} -> M.t -> string
        val main : unit
      end
      --- output ---
      default
      module A : sig
        module A : sig
          module type Show = sig
            type t
            val show : t -> string
          end
          implicit module Default : Show with type t = int
          implicit module Override : Show with type t = int [@@implicit.fallback]
        end
        val show : {M : A.Show} -> M.t -> string
        val main : unit
      end
      --- output ---
      default
      |}]
;;

let%expect_test "print-interface round-tripping and cross-file consumption" =
  let a_src =
    {|
module type Show = sig
  type t
  val show : t -> string
end

module type Default = sig
  type t
  val default : t
end

type box_val['a] = Box_val of 'a

implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : int) = Int.to_string x
end

implicit module Box_show ['a] : Show with type t = box_val['a] = struct
  type t = box_val['a]
  let show (_ : box_val['a]) = "<box>"
end

implicit module List_show {E : Show} : Show with type t = list[E.t] = struct
  type t = list[E.t]
  let show (xs : list[E.t]) =
    match xs with
    | Nil -> "[]"
    | Cons *(hd, _) -> String.append (E.show hd) "..."
end

implicit module Int_default : Default with type t = int = struct
  type t = int
  let default = 99
end

let show {S : Show} (x : S.t) = S.show x
let default {D : Default} = D.default
|}
  in
  match check_files [ "a.stag", a_src ] with
  | Error errs -> List.iter errs ~f:print_string
  | Ok driver ->
    let interface =
      Option.value_exn
        (Stag_driver.Interface_file.print (Driver.checked driver) ~path:[ "A" ])
    in
    print_endline "=== a.stagi ===";
    print_string interface;
    (match check_files [ "a.stag", a_src; "a.stagi", interface ] with
     | Ok (_ : Driver.t) -> print_endline "=== sealed ok ==="
     | Error errs -> List.iter errs ~f:print_string);
    let b_src =
      {|
let main =
  let implicit module Int_default = A.Int_default in
  let implicit module Int_show = A.Int_show in
  let implicit module List_show = A.List_show in
  let d : int = A.default in
  print_endline (A.show d);
  print_endline (A.show [ 1; 2 ]);
  print_endline (A.show (A.Box_val "hello"))
|}
    in
    print_endline "=== b.stag ===";
    File_check.check_files
      ~run:true
      [ "a.stag", a_src; "a.stagi", interface; "b.stag", b_src ];
    [%expect
      {|
      === a.stagi ===
      module type Show = sig
        type t
        val show : t -> string
      end
      module type Default = sig
        type t
        val default : t
      end
      type box_val['a] = Box_val of 'a
      implicit module Int_show : Show with type t = int
      implicit module Box_show ['a] : Show with type t = box_val['a]
      implicit module List_show {E : Show} : Show with type t = list[E.t]
      implicit module Int_default : Default with type t = int
      val show : {S : Show} -> S.t @ _[<= global gc writable owned] -> string
      val default : {D : Default} -> D.t
      === sealed ok ===
      === b.stag ===
      module A : sig
        module type Show = sig
          type t
          val show : t -> string
        end
        module type Default = sig
          type t
          val default : t
        end
        type box_val['a] = Box_val of 'a
        implicit module Int_show : Show with type t = int
        implicit module Box_show ['a] : Show with type t = box_val['a]
        implicit module List_show {E : Show} : Show with type t = list[E.t]
        implicit module Int_default : Default with type t = int
        val show : {S : Show} -> S.t -> string
        val default : {D : Default} -> D.t
      end
      module B : sig
        val main : unit
      end
      --- output ---
      99
      1...
      <box>
      |}]
;;

let%expect_test "functor body and instance coherence (no leaking unsealed \
                 implicits or lexical hijack)"
  =
  both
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

(* Outer lexical Int_show: must NOT hijack F(A)'s resolution of X.X_show even
   though A.t = int! *)
implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : int) = String.append "lexical-int:" (Int.to_string x)
end

let show {S : Show} (x : S.t) = S.show x

module F (X : Has_show) = struct
  let shown = show X.sample
  let spliced = .~(let c = .< show 7 >. in c)
  let quoted = Stag.Code.run .< show X.sample >.
end

module A = struct
  type t = int
  let sample = 7
  implicit module X_show : Show with type t = int = struct
    type t = int
    let show (x : int) = String.append "A.X_show:" (Int.to_string x)
  end
  (* Extra unsealed implicit in A: must NOT cause ambiguity inside F(A)! *)
  implicit module Extra_show : Show with type t = int = struct
    type t = int
    let show (_ : int) = "A.Extra_show"
  end
end

module M = F (A)

let main =
  print_endline M.shown;
  print_endline M.spliced;
  print_endline M.quoted;
  print_endline (show 7)
|};
  [%expect
    {|
    == treewalk
    module A : sig
      module type Show = sig
        type t
        val show : t -> string
      end
      module type Has_show = sig
        type t
        val sample : t
        implicit module X_show : Show with type t = t
      end
      implicit module Int_show : Show with type t = int
      val show : {S : Show} -> S.t -> string
      module F (X : sig
        type t
        val sample : t
        implicit module X_show : Show with type t = t
      end) : sig
        val shown : string
        val spliced : string
        val quoted : string
      end
      module A : sig
        type t = int
        val sample : int
        implicit module X_show : Show with type t = int
        implicit module Extra_show : Show with type t = int
      end
      module M = F(A)
      val main : unit
    end
    --- output ---
    A.X_show:7
    lexical-int:7
    A.X_show:7
    lexical-int:7

    == runtime_eval
    module A : sig
      module type Show = sig
        type t
        val show : t -> string
      end
      module type Has_show = sig
        type t
        val sample : t
        implicit module X_show : Show with type t = t
      end
      implicit module Int_show : Show with type t = int
      val show : {S : Show} -> S.t -> string
      module F (X : sig
        type t
        val sample : t
        implicit module X_show : Show with type t = t
      end) : sig
        val shown : string
        val spliced : string
        val quoted : string
      end
      module A : sig
        type t = int
        val sample : int
        implicit module X_show : Show with type t = int
        implicit module Extra_show : Show with type t = int
      end
      module M = F(A)
      val main : unit
    end
    --- output ---
    A.X_show:7
    lexical-int:7
    A.X_show:7
    lexical-int:7
    |}]
;;

let%expect_test "staging: quotes, splices, and Stag.Code.run with modular \
                 implicits"
  =
  both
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
let ran = Stag.Code.run code_val
let ran_fn = Stag.Code.run .< fun (xs : list[int]) -> show xs >.

let main =
  print_endline spliced;
  print_endline ran;
  print_endline (ran_fn [ 7; 8; 9 ])
|};
  [%expect
    {|
    == treewalk
    module A : sig
      module type Show = sig
        type t
        val show : t -> string
      end
      implicit module Int_show : Show with type t = int
      implicit module List_show {E : Show} : Show with type t = list[E.t]
      val show : {S : Show} -> S.t -> string
      val code_val : <string>{..'a}
      val gen_show : int -> <string>{..'a}
      val spliced : string
      val ran : string
      val ran_fn : list[int] -> string
      val main : unit
    end
    --- output ---
    42
    [1,2,3]
    [7,8,9]

    == runtime_eval
    module A : sig
      module type Show = sig
        type t
        val show : t -> string
      end
      implicit module Int_show : Show with type t = int
      implicit module List_show {E : Show} : Show with type t = list[E.t]
      val show : {S : Show} -> S.t -> string
      val code_val : <string>{..'a}
      val gen_show : int -> <string>{..'a}
      val spliced : string
      val ran : string
      val ran_fn : list[int] -> string
      val main : unit
    end
    --- output ---
    42
    [1,2,3]
    [7,8,9]
    |}]
;;

let%expect_test "sub-signature reuse (Ord -> Eq), aliases, functor-app \
                 implicits, mutual recursion, and sibling local shadowing"
  =
  both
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

module Int_ord_impl : Ord with type t = int = struct
  type t = int
  let eq (x : int) (y : int) = Int.equal x y
  let lt (x : int) (y : int) = Int.lt x y
end

(* Alias without explicit signature annotation *)
implicit module Int_ord = Int_ord_impl

module Bool_show_impl : Show with type t = bool = struct
  type t = bool
  let show (b : bool) = match b with | true -> "true" | false -> "false"
end

(* Alias with explicit signature annotation *)
implicit module Bool_show : Show with type t = bool = Bool_show_impl

module Make_pair_eq (E : Eq) : Eq with type t = E.t * E.t = struct
  type t = E.t * E.t
  let eq (a : E.t * E.t) (b : E.t * E.t) =
    match a, b with
    | (x1, y1), (x2, y2) ->
      (match E.eq x1 x2 with | true -> E.eq y1 y2 | false -> false)
end

(* Functor application as implicit module *)
implicit module Int_pair_eq = Make_pair_eq (Int_ord)

let eq {E : Eq} (x : E.t) (y : E.t) = E.eq x y
let leq {O : Ord} (x : O.t) (y : O.t) =
  match O.lt x y with
  | true -> true
  | false -> eq x y

let show {S : Show} (x : S.t) = S.show x

implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : int) = Int.to_string x
end

let even_show {S : Show} (n : int) (x : S.t) : string =
  match Int.equal n 0 with
  | true -> String.append "E:" (S.show x)
  | false -> odd_show (Int.sub n 1) x

let odd_show {S : Show} (n : int) (x : S.t) : string =
  match Int.equal n 0 with
  | true -> String.append "O:" (S.show x)
  | false -> even_show (Int.sub n 1) x

let sibling_locals (_ : unit) =
  let local_f {S : Show} (x : S.t) = S.show x in
  let r1 =
    let implicit module Same : Show with type t = int = struct
      type t = int
      let show (x : int) = String.append "first:" (Int.to_string x)
    end in
    local_f 1
  in
  let r2 =
    let implicit module Same : Show with type t = int = struct
      type t = int
      let show (x : int) = String.append "second:" (Int.to_string x)
    end in
    local_f 1
  in
  String.append r1 (String.append "/" r2)

let main =
  print_endline (show (leq 2 5));
  print_endline (show (leq 5 5));
  print_endline (show (leq 6 5));
  print_endline (show (eq (1, 2) (1, 2)));
  print_endline (show (eq (1, 2) (1, 3)));
  print_endline (even_show 4 7);
  print_endline (even_show 3 7);
  print_endline (sibling_locals ())
|};
  [%expect
    {|
    == treewalk
    module A : sig
      module type Eq = sig
        type t
        val eq : t -> t -> bool
      end
      module type Ord = sig
        type t
        val eq : t -> t -> bool
        val lt : t -> t -> bool
      end
      module type Show = sig
        type t
        val show : t -> string
      end
      module Int_ord_impl : sig
        type t = int
        val eq : t -> t -> bool
        val lt : t -> t -> bool
      end
      implicit module Int_ord : Ord with type t = int
      module Bool_show_impl : sig
        type t = bool
        val show : t -> string
      end
      implicit module Bool_show : Show with type t = bool
      module Make_pair_eq (E : sig
        type t
        val eq : t -> t -> bool
      end) : sig
        type t = E.t * E.t
        val eq : E.t * E.t -> E.t * E.t -> bool
      end
      implicit module Int_pair_eq : Eq with type t = Int_ord_impl.t * Int_ord_impl.t
      val eq : {E : Eq} -> E.t -> E.t -> bool
      val leq : {O : Ord} -> O.t -> O.t -> bool
      val show : {S : Show} -> S.t -> string
      implicit module Int_show : Show with type t = int
      val even_show : {S : Show} -> int -> S.t -> string
      val odd_show : {S : Show} -> int -> S.t -> string
      val sibling_locals : unit -> string
      val main : unit
    end
    --- output ---
    true
    true
    false
    true
    false
    E:7
    O:7
    first:1/second:1

    == runtime_eval
    module A : sig
      module type Eq = sig
        type t
        val eq : t -> t -> bool
      end
      module type Ord = sig
        type t
        val eq : t -> t -> bool
        val lt : t -> t -> bool
      end
      module type Show = sig
        type t
        val show : t -> string
      end
      module Int_ord_impl : sig
        type t = int
        val eq : t -> t -> bool
        val lt : t -> t -> bool
      end
      implicit module Int_ord : Ord with type t = int
      module Bool_show_impl : sig
        type t = bool
        val show : t -> string
      end
      implicit module Bool_show : Show with type t = bool
      module Make_pair_eq (E : sig
        type t
        val eq : t -> t -> bool
      end) : sig
        type t = E.t * E.t
        val eq : E.t * E.t -> E.t * E.t -> bool
      end
      implicit module Int_pair_eq : Eq with type t = Int_ord_impl.t * Int_ord_impl.t
      val eq : {E : Eq} -> E.t -> E.t -> bool
      val leq : {O : Ord} -> O.t -> O.t -> bool
      val show : {S : Show} -> S.t -> string
      implicit module Int_show : Show with type t = int
      val even_show : {S : Show} -> int -> S.t -> string
      val odd_show : {S : Show} -> int -> S.t -> string
      val sibling_locals : unit -> string
      val main : unit
    end
    --- output ---
    true
    true
    false
    true
    false
    E:7
    O:7
    first:1/second:1
    |}]
;;

let%expect_test "companion lookup respects .stagi seals and local shadowing" =
  let sigs_src =
    {|
module type Show = sig
  type t
  val show : t -> string
end

let show {S : Show} (x : S.t) = S.show x
|}
  in
  let secret_src =
    {|
type t = Mk of int
let mk (x : int) = Mk x

implicit module Hidden_show : Sigs.Show with type t = t = struct
  type nonrec t = t
  let show (v : t) = match v with | Mk n -> Int.to_string n
end
|}
  in
  let secret_stagi = {|
type t
val mk : int -> t
|} in
  let bad_client = {|
let main = print_endline (Sigs.show (Secret.mk 5))
|} in
  print_endline "=== hidden by .stagi ===";
  File_check.check_files
    [ "sigs.stag", sigs_src
    ; "secret.stag", secret_src
    ; "secret.stagi", secret_stagi
    ; "client.stag", bad_client
    ];
  let exposed_stagi =
    {|
type t
val mk : int -> t
implicit module Hidden_show : Sigs.Show with type t = t
|}
  in
  let good_client =
    {|
let main =
  let v = Secret.mk 5 in
  print_endline (Sigs.show v);
  let implicit module Override : Sigs.Show with type t = Secret.t = struct
    type t = Secret.t
    let show (_ : Secret.t) = "shadowed"
  end in
  print_endline (Sigs.show v)
|}
  in
  print_endline "=== exposed by .stagi + shadowed locally ===";
  File_check.check_files
    ~run:true
    [ "sigs.stag", sigs_src
    ; "secret.stag", secret_src
    ; "secret.stagi", exposed_stagi
    ; "client.stag", good_client
    ];
  [%expect
    {|
    === hidden by .stagi ===
    File "client.stag", line 2, characters 26-35:
    2 | let main = print_endline (Sigs.show (Secret.mk 5))
                                  ^^^^^^^^^
    Error: No implicit `Sigs.Show` found for Secret.t
    === exposed by .stagi + shadowed locally ===
    module Sigs : sig
      module type Show = sig
        type t
        val show : t -> string
      end
      val show : {S : Show} -> S.t -> string
    end
    module Secret : sig
      type t
      val mk : int -> t
      implicit module Hidden_show : Sigs.Show with type t = t
    end
    module Client : sig
      val main : unit
    end
    --- output ---
    5
    shadowed
    |}]
;;

let%expect_test "Phase 4a: prelude copy/free, Array, Box, Shared vs Owned, Ptr \
                 overrides, and manual resource free counts"
  =
  both
    {|
let mut freed_count = 0

module Handle = struct
  type t = { id : int }

  implicit module Copy : Copy with type t = t = struct
    type nonrec t = t
    let free (_ : t @ local) : unit =
      freed_count <- Int.add freed_count 1
    let copy (h : t) : t = { id = Int.add h.id 100 }
  end
end

let main =
  (* Access-crossing primitives/strings/lists/boxes *)
  let s1 = "hello" in
  let s2 = copy s1 in
  print_endline s2;
  let b1 = Box.make 42 in
  let b2 = copy b1 in
  print_int b2.*;
  print_endline "";

  (* Deep copy of array[int] and array[array[int]] *)
  let a = [| 1; 2; 3 |] in
  let a2 = copy a in
  a2.[0] <- 99;
  print_int a.[0];
  print_string " ";
  print_int a2.[0];
  print_endline "";

  let m = [| [| 10; 20 |]; [| 30 |] |] in
  let m2 = copy m in
  m2.[0].[1] <- 777;
  print_int m.[0].[1];
  print_string " ";
  print_int m2.[0].[1];
  print_endline "";

  (* Box of mutable array gets deep copy *)
  let ba = Box.make [| 5; 6 |] in
  let ba2 = copy ba in
  ba2.*.[0] <- 55;
  print_int ba.*.[0];
  print_string " ";
  print_int ba2.*.[0];
  print_endline "";

  (* Shared.t aliases on copy; Owned.t deep-copies and frees elements *)
  let sh = Shared.make 10 in
  let ow = Owned.make { Handle.id = 7 } in
  let pair = (sh, ow) in
  match copy pair with
  | (sh2, ow2) ->
    Shared.set sh2 20;
    print_int (Shared.get sh);
    print_string " ";
    print_int (Owned.get ow).id;
    print_string " ";
    print_int (Owned.get ow2).id;
    print_endline "";

    (* Freeing array of Owned handles calls Handle.Copy.free on each element *)
    let hs = [| Owned.make { Handle.id = 1 }; Owned.make { Handle.id = 2 } |] in
    free hs;
    free ow2;
    print_int freed_count;
    print_endline "";

    (* Explicit Ptr.Shallow.Copy, Ptr.Deep.Copy, and let implicit module *)
    let p = Ptr.make 10 in
    let ps = copy {Ptr.Shallow.Copy} p in
    ps.* <- 11;
    print_int p.*;
    print_string " ";
    let pd = copy {Ptr.Deep.Copy} p in
    pd.* <- 22;
    print_int p.*;
    print_string " ";
    print_int pd.*;
    print_endline "";

    let p_local =
      let implicit module P = Ptr.Deep.Copy in
      copy p
    in
    p_local.* <- 33;
    print_int p.*;
    print_string " ";
    print_int p_local.*;
    print_endline ""
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val mut freed_count : int
      module Handle : sig
        type t = { id : int }
        implicit module Copy : Copy with type t = t
      end
      val main : unit
    end
    --- output ---
    hello
    42
    1 99
    20 777
    5 55
    20 7 107
    3
    11 11 22
    11 33

    == runtime_eval
    module A : sig
      val mut freed_count : int
      module Handle : sig
        type t = { id : int }
        implicit module Copy : Copy with type t = t
      end
      val main : unit
    end
    --- output ---
    hello
    42
    1 99
    20 777
    5 55
    20 7 107
    3
    11 11 22
    11 33
    |}]
;;

let%expect_test "Phase 4a: structural tuples, records, polymorphic variants, \
                 open rows, and local {C : Copy} in tuple"
  =
  both
    {|
let mut free_hits = 0

module Tracked = struct
  type t = { tag : int }

  implicit module Copy : Copy with type t = t = struct
    type nonrec t = t
    let free (_ : t @ local) : unit = free_hits <- Int.add free_hits 1
    let copy (x : t) : t = { tag = Int.add x.tag 10 }
  end
end

let dup_rec (r : {`a : array[int]; ..'r}) = copy r
let drop_rec (r : {`a : Tracked.t; ..'r}) = free r
let dup_var (v : [`A of array[int]; ..'r]) = copy v
let copy_pair_with_local {C : Copy} (x : int * C.t) = copy x

let main =
  (* Structural record with mixed array + Owned + Shared *)
  let sh = Shared.make 1 in
  let r = {`a = [| 1; 2 |]; `b = Owned.make 5; `c = sh} in
  let r2 = copy r in
  r2.`a.[0] <- 99;
  Owned.set r2.`b 50;
  Shared.set r2.`c 9;
  print_int r.`a.[0];
  print_string " ";
  print_int r2.`a.[0];
  print_string " ";
  print_int (Owned.get r.`b);
  print_string " ";
  print_int (Owned.get r2.`b);
  print_string " ";
  print_int (Shared.get r.`c);
  print_endline "";

  (* Closed polymorphic variant *)
  let v1 : [`A of array[int] | `B of int] = `A [| 7; 8 |] in
  let v2 = copy v1 in
  (match v2 with
   | `A arr -> arr.[0] <- 77
   | `B _ -> ());
  (match (v1, v2) with
   | `A a1, `A a2 ->
     print_int a1.[0];
     print_string " ";
     print_int a2.[0];
     print_endline ""
   | _, _ -> ());

  (* Open row polymorphism at multiple distinct rows *)
  let or1 = {`a = [| 1 |]; `x = [| 2 |]} in
  let or1_c = dup_rec or1 in
  or1_c.`a.[0] <- 10;
  or1_c.`x.[0] <- 20;
  print_int or1.`a.[0];
  print_string " ";
  print_int or1.`x.[0];
  print_string " ";
  print_int or1_c.`a.[0];
  print_string " ";
  print_int or1_c.`x.[0];
  print_endline "";

  let or2 = {`a = [| 3 |]} in
  let or2_c = dup_rec or2 in
  or2_c.`a.[0] <- 30;
  print_int or2.`a.[0];
  print_string " ";
  print_int or2_c.`a.[0];
  print_endline "";

  (* Open row free tracking *)
  drop_rec {`a = { Tracked.tag = 1 }; `b = { Tracked.tag = 2 }; `c = 99};
  print_int free_hits;
  print_endline "";

  (* Open polymorphic variant *)
  let ov1 : [`A of array[int] | `C of Tracked.t] = `C { Tracked.tag = 5 } in
  let ov2 = dup_var ov1 in
  (match ov2 with
   | `C t -> print_int t.tag
   | `A _ -> ());
  print_endline "";

  (* Local row-polymorphic let *)
  let dup_local (r : {`k : array[int]; ..'r}) = copy r in
  let lr = {`k = [| 4 |]; `v = "ok"} in
  let lr2 = dup_local lr in
  lr2.`k.[0] <- 44;
  print_int lr.`k.[0];
  print_string " ";
  print_int lr2.`k.[0];
  print_endline "";

  (* Generic {C : Copy} nested inside synthesized tuple *)
  match copy_pair_with_local (42, [| 8; 9 |]) with
  | (n, arr_c) ->
    print_int n;
    print_string " ";
    print_int arr_c.[1];
    print_endline ""
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val mut free_hits : int
      module Tracked : sig
        type t = { tag : int }
        implicit module Copy : Copy with type t = t
      end
      val dup_rec : {`a : array[int]; ..'a} -> {`a : array[int]; ..'a} with ..'a : Copy
      val drop_rec : {`a : Tracked.t; ..'a} -> unit with ..'a : Free
      val dup_var : [`A of array[int]; ..'a] -> [`A of array[int]; ..'a] with ..'a : Copy
      val copy_pair_with_local : {C : Copy} -> int * C.t -> int * C.t
      val main : unit
    end
    --- output ---
    1 99 5 50 9
    7 77
    1 2 10 20
    3 30
    2
    15
    4 44
    42 9

    == runtime_eval
    module A : sig
      val mut free_hits : int
      module Tracked : sig
        type t = { tag : int }
        implicit module Copy : Copy with type t = t
      end
      val dup_rec : {`a : array[int]; ..'a} -> {`a : array[int]; ..'a} with ..'a : Copy
      val drop_rec : {`a : Tracked.t; ..'a} -> unit with ..'a : Free
      val dup_var : [`A of array[int]; ..'a] -> [`A of array[int]; ..'a] with ..'a : Copy
      val copy_pair_with_local : {C : Copy} -> int * C.t -> int * C.t
      val main : unit
    end
    --- output ---
    1 99 5 50 9
    7 77
    1 2 10 20
    3 30
    2
    15
    4 44
    42 9
    |}]
;;

let%expect_test "Phase 4a: prelude Eq, Ord, Show, Eq-only container, and \
                 signature-module companion"
  =
  both
    {|
module Eq_only = struct
  type t = { v : int }

  implicit module Eq : Eq with type t = t = struct
    type nonrec t = t
    let equal (a : t @ local) (b : t @ local) : bool = Int.equal a.v b.v
  end
end

module My_proto = struct
  module type Proto = sig
    type t
    val label : t -> string
  end

  implicit module Int_proto : Proto with type t = int = struct
    type t = int
    let label (n : int) = String.append "int:" (Int.to_string n)
  end

  let run {P : Proto} (x : P.t) = P.label x
end

let main =
  print_endline (show ());
  print_endline (show true);
  print_endline (show 'z');
  print_endline (show 42);
  print_endline (show "hi");
  print_endline (show (Some 7));
  print_endline (show (None : option[int]));
  print_endline (show [ 1; 2; 3 ]);
  print_endline (show [| 4; 5 |]);
  print_endline (show (Ok 1 : result[int, string]));
  print_endline (show (Error "no" : result[int, string]));
  print_endline (show (Box.make 9));
  print_endline (show (1, "a"));
  print_endline (show (1, true, 'x'));
  print_string (show (equal [| 1; 2 |] [| 1; 2 |]));
  print_string " ";
  print_int (compare [| 1; 2 |] [| 1; 3 |]);
  print_string " ";
  print_int (compare (1, "a") (1, "b"));
  print_string " ";
  print_int (compare (1, 2, 3) (1, 2, 1));
  print_string " ";
  print_string (show (equal [ { Eq_only.v = 1 }; { Eq_only.v = 2 } ] [ { Eq_only.v = 1 }; { Eq_only.v = 2 } ]));
  print_string " ";
  print_string (show (equal [| { Eq_only.v = 3 } |] [| { Eq_only.v = 4 } |]));
  print_endline "";
  print_endline (My_proto.run 42)
|};
  [%expect
    {|
    == treewalk
    module A : sig
      module Eq_only : sig
        type t = { v : int }
        implicit module Eq : Eq with type t = t
      end
      module My_proto : sig
        module type Proto = sig
          type t
          val label : t -> string
        end
        implicit module Int_proto : Proto with type t = int
        val run : {P : Proto} -> P.t -> string
      end
      val main : unit
    end
    --- output ---
    ()
    true
    'z'
    42
    "hi"
    Some(7)
    None
    [1; 2; 3]
    [|4; 5|]
    Ok(1)
    Error("no")
    Box(9)
    (1, "a")
    (1, true, 'x')
    true -1 -1 1 true false
    int:42

    == runtime_eval
    module A : sig
      module Eq_only : sig
        type t = { v : int }
        implicit module Eq : Eq with type t = t
      end
      module My_proto : sig
        module type Proto = sig
          type t
          val label : t -> string
        end
        implicit module Int_proto : Proto with type t = int
        val run : {P : Proto} -> P.t -> string
      end
      val main : unit
    end
    --- output ---
    ()
    true
    'z'
    42
    "hi"
    Some(7)
    None
    [1; 2; 3]
    [|4; 5|]
    Ok(1)
    Error("no")
    Box(9)
    (1, "a")
    (1, true, 'x')
    true -1 -1 1 true false
    int:42
    |}]
;;

let%expect_test "Phase 4a: equirecursive structural variant deep copy and free" =
  both
    {|
let mut leaf_frees = 0

module Leaf = struct
  type t = { arr : array[int] }
  let copy_arr (a : array[int]) : array[int] = copy a

  implicit module Copy : Copy with type t = t = struct
    type nonrec t = t
    let free (_ : t @ local) : unit = leaf_frees <- Int.add leaf_frees 1
    let copy (l : t) : t = { arr = copy_arr l.arr }
  end
end

type tree = [`Leaf of Leaf.t | `Node of array[tree]]

let main =
  let t1 : tree =
    `Node
      [| (`Leaf { Leaf.arr = [| 1; 2 |] } : tree)
       ; (`Leaf { Leaf.arr = [| 3 |] } : tree)
      |]
  in
  let t2 : tree = copy t1 in
  (match t2 with
   | `Node children ->
     (match children.[0] with
      | `Leaf leaf -> leaf.arr.[0] <- 99
      | `Node _ -> ())
   | `Leaf _ -> ());
  (match (t1, t2) with
   | `Node c1, `Node c2 ->
     (match (c1.[0], c2.[0]) with
      | `Leaf a, `Leaf b ->
        print_int a.arr.[0];
        print_string " ";
        print_int b.arr.[0];
        print_endline ""
      | _, _ -> ())
   | _, _ -> ());
  free t2;
  print_int leaf_frees;
  print_endline ""
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val mut leaf_frees : int
      module Leaf : sig
        type t = { arr : array[int] }
        val copy_arr : array[int] -> array[int]
        implicit module Copy : Copy with type t = t
      end
      type tree = [`Leaf of Leaf.t | `Node of array[tree]]
      val main : unit
    end
    --- output ---
    1 99
    2

    == runtime_eval
    module A : sig
      val mut leaf_frees : int
      module Leaf : sig
        type t = { arr : array[int] }
        val copy_arr : array[int] -> array[int]
        implicit module Copy : Copy with type t = t
      end
      type tree = [`Leaf of Leaf.t | `Node of array[tree]]
      val main : unit
    end
    --- output ---
    1 99
    2
    |}]
;;

let%expect_test "Phase 4a: print-interface round-trip for with ..'r : \
                 Copy/Free and sealed .stagi signature companion"
  =
  let a_src =
    {|
let dup_rec (r : {`a : array[int]; ..'r}) = copy r
let drop_rec (r : {`a : Owned.t[int]; ..'r}) = free r
let dup_explicit (r : {`a : int; ..'r} with ..'r : Copy) = copy r

module type Proto = sig
  type t
  val tag : t -> string
end

implicit module Int_proto : Proto with type t = int = struct
  type t = int
  let tag (n : int) = String.append "p:" (Int.to_string n)
end

let run {P : Proto} (x : P.t) = P.tag x
|}
  in
  match check_files [ "a.stag", a_src ] with
  | Error errs -> List.iter errs ~f:print_string
  | Ok driver ->
    let interface =
      Option.value_exn
        (Stag_driver.Interface_file.print (Driver.checked driver) ~path:[ "A" ])
    in
    print_endline "=== a.stagi ===";
    print_string interface;
    (match check_files [ "a.stag", a_src; "a.stagi", interface ] with
     | Ok (_ : Driver.t) -> print_endline "=== sealed ok ==="
     | Error errs -> List.iter errs ~f:print_string);
    let b_src =
      {|
let main =
  let r1 = {`a = [| 1; 2 |]; `b = Owned.make 10} in
  let r2 = A.dup_rec r1 in
  r2.`a.[0] <- 99;
  print_int r1.`a.[0];
  print_string " ";
  print_int r2.`a.[0];
  print_endline "";
  A.drop_rec {`a = Owned.make 10; `b = [| 1 |]};
  print_endline (A.run 42)
|}
    in
    print_endline "=== b.stag ===";
    File_check.check_files
      ~run:true
      [ "a.stag", a_src; "a.stagi", interface; "b.stag", b_src ];
    [%expect
      {|
      === a.stagi ===
      default %apply.Stag.Sig.const_vals
      val dup_rec : {`a : array[int]; ..'a} @ _[<= global gc writable] -> {`a : array[int]; ..'a} with ..'a : Copy
      val drop_rec : {`a : Owned.t[int]; ..'a} @ _[<= gc writable owned] -> unit @ _ with ..'a : Free
      val dup_explicit : {`a : int; ..'a} @ _[<= global gc writable] -> {`a : int; ..'a} with ..'a : Copy
      module type Proto = sig
        type t
        val tag : t -> string
      end
      implicit module Int_proto : Proto with type t = int
      val run : {P : Proto} -> P.t @ _[<= global gc writable owned] -> string @@ nonportable
      === sealed ok ===
      === b.stag ===
      module A : sig
        val dup_rec : {`a : array[int]; ..'a} -> {`a : array[int]; ..'a} with ..'a : Copy
        val drop_rec : {`a : Owned.t[int]; ..'a} -> unit with ..'a : Free
        val dup_explicit : {`a : int; ..'a} -> {`a : int; ..'a} with ..'a : Copy
        module type Proto = sig
          type t
          val tag : t -> string
        end
        implicit module Int_proto : Proto with type t = int
        val run : {P : Proto} -> P.t -> string
      end
      module B : sig
        val main : unit
      end
      --- output ---
      1 99
      p:42
      |}]
;;

let%expect_test "Phase 4b: Core.Sexp implicits (encode, decode, decode_exn, \
                 and Core.Sexp.derive)"
  =
  both
    {|
type color = Red | Green | Blue
include .~(Core.Sexp.derive (type color))

type node['a] = Leaf | Branch of box[node['a]] * 'a * box[node['a]]
include .~(Core.Sexp.derive (type node['a]))

let show_sexp (s : Core.Sexp.t) = print_endline (Core.Sexp.to_string s)

let main =
  show_sexp (Core.Sexp.encode ());
  show_sexp (Core.Sexp.encode true);
  show_sexp (Core.Sexp.encode 'z');
  show_sexp (Core.Sexp.encode 42);
  show_sexp (Core.Sexp.encode "hi");
  show_sexp (Core.Sexp.encode (Core.Sexp.List [Core.Sexp.Atom "raw"]));
  show_sexp (Core.Sexp.encode (Some [1; 2]));
  show_sexp (Core.Sexp.encode [| 10; 20 |]);
  show_sexp (Core.Sexp.encode (Ok (Box.make Green) : result[box[color], string]));
  show_sexp (Core.Sexp.encode (1, ("a", false)));
  show_sexp (Core.Sexp.encode (1, 'b', "c"));

  let arr_s = Core.Sexp.encode [| 3; 4; 5 |] in
  let arr_d : array[int] = Core.Sexp.decode_exn arr_s in
  print_int arr_d.[0];
  print_string " ";
  print_int arr_d.[2];
  print_endline "";

  let t = Branch (Box.make Leaf, Red, Box.make (Branch (Box.make Leaf, Blue, Box.make Leaf))) in
  let ts = Core.Sexp.encode t in
  show_sexp ts;
  let r : result[node[color], Core.Sexp.Of_sexp_error.t] = Core.Sexp.decode ts in
  (match r with
   | Ok t2 -> show_sexp (Core.Sexp.encode t2)
   | Error e -> print_endline (Core.Sexp.Of_sexp_error.to_string e))
|};
  [%expect
    {|
    == treewalk
    module A : sig
      type color = Red | Green | Blue
      implicit module Sexp_color : Core.Sexp.Sexp with type t = color
      val sexp_of_color : color -> Core.Sexp.sexp
      val color_of_sexp_exn : Core.Sexp.sexp -> color
      val color_of_sexp : Core.Sexp.sexp -> result[color, Core.Sexp.Of_sexp_error.t]
      type node['a] = Leaf | Branch of box[node['a]] * 'a * box[node['a]]
      implicit module Sexp_node {P_a : Core.Sexp.Sexp} : Core.Sexp.Sexp with type t = node[P_a.t]
      val sexp_of_node : {P_a : Core.Sexp.Sexp} -> node[P_a.t] -> Core.Sexp.sexp
      val node_of_sexp_exn : {P_a : Core.Sexp.Sexp} -> Core.Sexp.t -> node[P_a.t]
      val node_of_sexp : {P_a : Core.Sexp.Sexp} -> Core.Sexp.t -> result[node[P_a.t], Core.Sexp.Of_sexp_error.t]
      val show_sexp : Core.Sexp.t -> unit
      val main : unit
    end
    --- output ---
    ()
    true
    z
    42
    hi
    (raw)
    ((1 2))
    (10 20)
    (Ok Green)
    (1(a false))
    (1 b c)
    3 5
    (Branch Leaf Red(Branch Leaf Blue Leaf))
    (Branch Leaf Red(Branch Leaf Blue Leaf))

    == runtime_eval
    module A : sig
      type color = Red | Green | Blue
      implicit module Sexp_color : Core.Sexp.Sexp with type t = color
      val sexp_of_color : color -> Core.Sexp.sexp
      val color_of_sexp_exn : Core.Sexp.sexp -> color
      val color_of_sexp : Core.Sexp.sexp -> result[color, Core.Sexp.Of_sexp_error.t]
      type node['a] = Leaf | Branch of box[node['a]] * 'a * box[node['a]]
      implicit module Sexp_node {P_a : Core.Sexp.Sexp} : Core.Sexp.Sexp with type t = node[P_a.t]
      val sexp_of_node : {P_a : Core.Sexp.Sexp} -> node[P_a.t] -> Core.Sexp.sexp
      val node_of_sexp_exn : {P_a : Core.Sexp.Sexp} -> Core.Sexp.t -> node[P_a.t]
      val node_of_sexp : {P_a : Core.Sexp.Sexp} -> Core.Sexp.t -> result[node[P_a.t], Core.Sexp.Of_sexp_error.t]
      val show_sexp : Core.Sexp.t -> unit
      val main : unit
    end
    --- output ---
    ()
    true
    z
    42
    hi
    (raw)
    ((1 2))
    (10 20)
    (Ok Green)
    (1(a false))
    (1 b c)
    3 5
    (Branch Leaf Red(Branch Leaf Blue Leaf))
    (Branch Leaf Red(Branch Leaf Blue Leaf))
    |}]
;;

let%expect_test "Phase 4b: cold array companion loaded under an Lru probe \
                 survives rollback and re-instantiation"
  =
  both
    {|
let main =
  let cache : Core.Lru.t[int, array[int], gc] = Core.Lru.create 1 Int.compare in
  Core.Lru.add cache 1 [| 10 |];
  let first = copy cache in
  let second = copy cache in
  (match Core.Lru.find first 1, Core.Lru.find second 1 with
   | Some a, Some b -> a.[0] <- 99; print_endline (Int.to_string b.[0])
   | _ -> print_endline "missing");
  let strings = copy [| "ok" |] in
  print_endline strings.[0]
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val main : unit
    end
    --- output ---
    10
    ok

    == runtime_eval
    module A : sig
      val main : unit
    end
    --- output ---
    10
    ok
    |}]
;;

let%expect_test "Phase 4b: Core.Lru and Core.Map companion Copy and Free" =
  both
    {|
let mut freed = 0

module Res = struct
  type t = { id : int }

  implicit module Copy : Copy with type t = t = struct
    type nonrec t = t
    let free (_ : t @ local) : unit = freed <- Int.add freed 1
    let copy (x : t) : t = { id = Int.add x.id 100 }
  end
end

module Handle = struct
  type t = { id : int }
  let compare (a : t) (b : t) = Int.compare a.id b.id
  implicit module Free : Free with type t = t = struct
    type nonrec t = t
    let free (x : t @ local) : unit = freed <- Int.add freed x.id
  end
end

let main =
  (* Core.Lru deep copy preserves order/capacity and does not alias *)
  let c1 = Core.Lru.create 2 Int.compare in
  Core.Lru.add c1 1 [| 10 |];
  Core.Lru.add c1 2 [| 20 |];
  let c2 = copy c1 in
  Core.Lru.add c2 3 [| 30 |];
  (match Core.Lru.find c2 2 with
   | Some a -> a.[0] <- 99
   | None -> ());
  let get_arr c k =
    match Core.Lru.find c k with
    | Some a -> a.[0]
    | None -> -1
  in
  print_int (get_arr c1 1);
  print_string " ";
  print_int (get_arr c1 2);
  print_string " ";
  print_int (get_arr c2 1);
  print_string " ";
  print_int (get_arr c2 2);
  print_string " ";
  print_int (get_arr c2 3);
  print_endline "";

  let lru_res = Core.Lru.create 4 Int.compare in
  Core.Lru.add lru_res 1 { Res.id = 1 };
  Core.Lru.add lru_res 2 { Res.id = 2 };
  let lru_res2 = copy lru_res in
  (match Core.Lru.find lru_res2 1 with
   | Some r -> print_int r.Res.id
   | None -> print_int -1);
  print_endline "";
  free lru_res2;
  print_int freed;
  print_endline "";

  (* Core.Map deep copy and free *)
  let m1 = Core.Map.add Int.compare Core.Map.empty 1 { Res.id = 5 } in
  let m2 = Core.Map.add Int.compare m1 2 { Res.id = 6 } in
  let m_copy = copy m2 in
  (match Core.Map.find Int.compare m2 1, Core.Map.find Int.compare m_copy 1, Core.Map.find Int.compare m_copy 2 with
   | Some a, Some b, Some c ->
     print_int a.Res.id;
     print_string " ";
     print_int b.Res.id;
     print_string " ";
     print_int c.Res.id;
     print_endline ""
   | _ -> ());
  free m_copy;
  print_int freed;
  print_endline "";

  let cache = Core.Lru.create 1 Handle.compare in
  Core.Lru.add cache { Handle.id = 10 } { Handle.id = 20 };
  free cache;
  print_int freed;
  print_endline "";
  free (Core.Map.singleton { Handle.id = 100 } { Handle.id = 200 });
  print_int freed;
  print_endline ""
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val mut freed : int
      module Res : sig
        type t = { id : int }
        implicit module Copy : Copy with type t = t
      end
      module Handle : sig
        type t = { id : int }
        val compare : t -> t -> int
        implicit module Free : Free with type t = t
      end
      val main : unit
    end
    --- output ---
    10 20 -1 99 30
    101
    2
    5 105 106
    4
    34
    334

    == runtime_eval
    module A : sig
      val mut freed : int
      module Res : sig
        type t = { id : int }
        implicit module Copy : Copy with type t = t
      end
      module Handle : sig
        type t = { id : int }
        val compare : t -> t -> int
        implicit module Free : Free with type t = t
      end
      val main : unit
    end
    --- output ---
    10 20 -1 99 30
    101
    2
    5 105 106
    4
    34
    334
    |}]
;;

let%expect_test "Phase 4b: Core.Copy.derive and Core.Free.derive" =
  both
    {|
let mut freed = 0

module Res = struct
  type t = { tag : int }

  implicit module Copy : Copy with type t = t = struct
    type nonrec t = t
    let free (_ : t @ local) : unit = freed <- Int.add freed 1
    let copy (x : t) : t = { tag = Int.add x.tag 10 }
  end
end

module Free_only = struct
  type t = { k : int }

  implicit module Free : Free with type t = t = struct
    type nonrec t = t
    let free (_ : t @ local) : unit = freed <- Int.add freed 100
  end
end

type state = {
  buf : array[int];
  own : Owned.t[Res.t];
  sh : Shared.t[int];
}
include .~(Core.Copy.derive (type state))

type holder['a] = Empty | Full of 'a * box[holder['a]]
include .~(Core.Copy.derive (type holder['a]))

type pv_box = [`None | `Some of array[int]]
include .~(Core.Copy.derive (type pv_box))

type resource_bundle['a] = { first : Free_only.t; extra : 'a }
include .~(Core.Free.derive (type resource_bundle['a]))

let main =
  (* Derived record with array, Owned, Shared *)
  let s1 = { buf = [| 1; 2 |]; own = Owned.make { Res.tag = 7 }; sh = Shared.make 5 } in
  let s2 = copy s1 in
  s2.buf.[0] <- 99;
  Shared.set s2.sh 55;
  print_int s1.buf.[0];
  print_string " ";
  print_int s2.buf.[0];
  print_string " ";
  print_int (Owned.get s1.own).Res.tag;
  print_string " ";
  print_int (Owned.get s2.own).Res.tag;
  print_string " ";
  print_int (Shared.get s1.sh);
  print_endline "";
  free s2;
  print_int freed;
  print_endline "";

  (* Derived recursive parameterised variant *)
  let h1 = Full ([| 3; 4 |], Box.make (Full ([| 5 |], Box.make Empty))) in
  let h2 = copy h1 in
  (match h2 with
   | Full (a, next) ->
     a.[0] <- 33;
     (match next.* with
      | Full (b, _) -> b.[0] <- 55
      | Empty -> ())
   | Empty -> ());
  (match h1, h2 with
   | Full (a1, n1), Full (a2, n2) ->
     (match n1.*, n2.* with
      | Full (b1, _), Full (b2, _) ->
        print_int a1.[0];
        print_string " ";
        print_int a2.[0];
        print_string " ";
        print_int b1.[0];
        print_string " ";
        print_int b2.[0];
        print_endline ""
      | _ -> ())
   | _ -> ());

  (* Derived polymorphic variant alias *)
  let p1 : pv_box = `Some [| 8 |] in
  let p2 = copy p1 in
  (match p2 with `Some a -> a.[0] <- 88 | `None -> ());
  (match p1, p2 with
   | `Some a1, `Some a2 ->
     print_int a1.[0];
     print_string " ";
     print_int a2.[0];
     print_endline ""
   | _ -> ());

  (* Derived Free-only parameterised record *)
  let b : resource_bundle[Res.t] = { first = { Free_only.k = 1 }; extra = { Res.tag = 2 } } in
  free b;
  print_int freed;
  print_endline ""
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val mut freed : int
      module Res : sig
        type t = { tag : int }
        implicit module Copy : Copy with type t = t
      end
      module Free_only : sig
        type t = { k : int }
        implicit module Free : Free with type t = t
      end
      type state = { buf : array[int]; own : Owned.t[Res.t]; sh : Shared.t[int] }
      implicit module Copy_state : Copy with type t = state
      type holder['a] = Empty | Full of 'a * box[holder['a]]
      implicit module Copy_holder {P_a : Copy} : Copy with type t = holder[P_a.t]
      type pv_box = [`None | `Some of array[int]]
      type resource_bundle['a] = { first : Free_only.t; extra : 'a }
      implicit module Free_resource_bundle {P_a : Free} : Free with type t = resource_bundle[P_a.t]
      val main : unit
    end
    --- output ---
    1 99 7 17 55
    1
    3 33 5 55
    8 88
    102

    == runtime_eval
    module A : sig
      val mut freed : int
      module Res : sig
        type t = { tag : int }
        implicit module Copy : Copy with type t = t
      end
      module Free_only : sig
        type t = { k : int }
        implicit module Free : Free with type t = t
      end
      type state = { buf : array[int]; own : Owned.t[Res.t]; sh : Shared.t[int] }
      implicit module Copy_state : Copy with type t = state
      type holder['a] = Empty | Full of 'a * box[holder['a]]
      implicit module Copy_holder {P_a : Copy} : Copy with type t = holder[P_a.t]
      type pv_box = [`None | `Some of array[int]]
      type resource_bundle['a] = { first : Free_only.t; extra : 'a }
      implicit module Free_resource_bundle {P_a : Free} : Free with type t = resource_bundle[P_a.t]
      val main : unit
    end
    --- output ---
    1 99 7 17 55
    1
    3 33 5 55
    8 88
    102
    |}]
;;
