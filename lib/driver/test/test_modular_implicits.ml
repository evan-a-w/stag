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
      val show : {S : Show} -> S.t @ (<= global gc writable) -> string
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
