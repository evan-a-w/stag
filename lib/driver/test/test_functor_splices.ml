open! Import
open Source_helpers

(* [gen ty] is code that tells whether [ty] is abstract: 1 if so, else "s". *)
let gen =
  {|
module type S = sig type t val n : int end
module A = struct type t = int let n = 3 end
module B = struct type t let n = 4 end
let abstract ty =
  match Stag.Type.expr ty with
  | Stag.Type_expr.Con (Stag.Path.Ref r, _) ->
    (match Stag.Type.decl r with
     | None -> true
     | Some _ -> false)
  | _ -> false
let gen ty =
  match abstract ty with
  | true -> [Stag.Toplevel.let_ "x" [] (Stag.Expr.int 1)]
  | false -> [Stag.Toplevel.let_ "x" [] (Stag.Expr.string "s")]
|}
;;

let%expect_test "a functor body's declaration splice is expanded once, for \
                 every instance"
  =
  run
    (gen
     ^ {|
module F (O : S) = struct
  include .~(gen (type O.t))
  let y = Int.add x 1
end
module M = F (A)
module N = F (B)
let main = (M.x, M.y, N.y)
|}
    );
  [%expect
    {|
    module type S = sig
      type t
      val n : int
    end
    module A : sig
      type t = int
      val n : int
    end
    module B : sig
      type t
      val n : int
    end
    val abstract : Stag.Type.t['a] -> bool
    val gen : Stag.Type.t['a] -> list[Stag.Toplevel.t]
    module F (O : sig
      type t
      val n : int
    end) : sig
      val x : int
      val y : int
    end
    module M = F(A)
    module N = F(B)
    val main : int * int * int
    -- evaluated at compile time
    (abstract <fun>)
    (gen <fun>)
    -- evaluated
    (A.n 3)
    (B.n 4)
    (abstract <fun>)
    (gen <fun>)
    ("F(A).x" 1)
    ("F(A).y" 2)
    ("F(B).x" 1)
    ("F(B).y" 2)
    (main (Tuple 1 2 2))
    |}]
;;

let%expect_test "a functor body's expression splices see its parameters' types \
                 abstract in every instance"
  =
  run
    (gen
     ^ {|
module F (O : S) = struct
  let a = .~(match abstract (type O.t) with true -> Stag.Expr.int 1 | false -> Stag.Expr.int 2)
  let b = .~(match abstract (type O.t) with true -> .<true>. | false -> .<false>.)
  let c (v : .~(Stag.Type.expr (type O.t))) : O.t = v
end
module M = F (A)
let main = (M.a, M.b, M.c 5)
|}
    );
  [%expect
    {|
    module type S = sig
      type t
      val n : int
    end
    module A : sig
      type t = int
      val n : int
    end
    module B : sig
      type t
      val n : int
    end
    val abstract : Stag.Type.t['a] -> bool
    val gen : Stag.Type.t['a] -> list[Stag.Toplevel.t]
    module F (O : sig
      type t
      val n : int
    end) : sig
      val a : int
      val b : bool
      val c : O.t -> O.t
    end
    module M = F(A)
    val main : int * bool * A.t
    -- evaluated at compile time
    (abstract <fun>)
    -- evaluated
    (A.n 3)
    (B.n 4)
    (abstract <fun>)
    (gen <fun>)
    ("F(A).a" 1)
    ("F(A).b" true)
    ("F(A).c" <fun>)
    (main (Tuple 1 true 5))
    |}]
;;

let%expect_test "a functor body's splice can't use its parameters' values" =
  run
    (gen
     ^ {|
module F (O : S) = struct
  let x = .~(Stag.Expr.int O.n)
  include .~([Stag.Toplevel.let_ "y" [] (Stag.Expr.int O.n)])
end
module M = F (A)
|}
    );
  [%expect
    {|
    ((Compile_time_use_of_param (toplevel F.O.n) (param F.O) (direct true)) @
     t.stag:18:27-30)
    ((Compile_time_use_of_param (toplevel F.O.n) (param F.O) (direct true)) @
     t.stag:19:55-58)
    |}]
;;

(* Typechecks [source], printing what its splices print, then evaluates it. *)
let values source = Option.iter (typecheck source) ~f:eval_and_print_values

let typed =
  {|
module type S = sig type t val v : t end
module A = struct type t = int let v = 7 end
module B = struct type t = string let v = "s" end
|}
;;

let%expect_test "typed code of a parameter's or the body's types, spliced at \
                 instances of different representations"
  =
  values
    (typed
     ^ {|
module F (O : S) = struct
  type u = K of O.t | L
  exception E of u
  let b = .~(.<O.v>.)
  let c = .~(.<K O.v>.)
  let d = .~(.<(O.v, 1)>.)
  let e = .~(.<fun (x : int) -> raise (E L)>.)
  let f = .~(.<match e 0 with _ -> 0 | exception E (K _) -> 1 | exception E L -> 2>.)
  let g = .~(.<(.~(.<L>.), [K O.v])>.)
end
module M = F (A)
module N = F (B)
|}
    );
  [%expect
    {|
    (A.v 7)
    (B.v (String s))
    ("F(A).b" 7)
    ("F(A).c" ("F(A).K" 7))
    ("F(A).d" (Tuple 7 1))
    ("F(A).e" <fun>)
    ("F(A).f" 2)
    ("F(A).g" (Tuple ("F(A).L") (Cons ("F(A).K" 7) (Nil))))
    ("F(B).b" (String s))
    ("F(B).c" ("F(B).K" (String s)))
    ("F(B).d" (Tuple (String s) 1))
    ("F(B).e" <fun>)
    ("F(B).f" 2)
    ("F(B).g" (Tuple ("F(B).L") (Cons ("F(B).K" (String s)) (Nil))))
    |}]
;;

(* [describe ty] prints [ty] with the declarations reflection gives, three deep,
   and is code of the string it printed. *)
let describe =
  {|
let path_name r =
  match Stag.Type_ref.path r with
  | Stag.Type_ref.Path.Program names -> Core.String.concat "." names
  | Stag.Type_ref.Path.Prelude names -> Core.String.concat "." names
let show_expr depth e =
  match e with
  | Stag.Type_expr.Con (Stag.Path.Ref r, args) ->
    Core.String.concat ""
      [ path_name r
      ; (match args with
         | [] -> ""
         | _ -> Core.String.concat "" ["["; Core.String.concat "," (Core.List.map (show_arg depth) args); "]"])
      ; (match depth with 0 -> "" | _ -> show_decl (Int.sub depth 1) r) ]
  | Stag.Type_expr.Tuple ts ->
    Core.String.concat "" ["("; Core.String.concat " * " (Core.List.map (show_expr depth) ts); ")"]
  | Stag.Type_expr.Var v -> Core.String.append "'" v
  | _ -> "?"
let show_arg depth a =
  match a with
  | Stag.Type_expr.Arg.Ty t -> show_expr depth t
  | _ -> "?"
let show_decl depth r =
  match Stag.Type.decl r with
  | None -> "{abstract}"
  | Some d ->
    (match d.kind with
     | Stag.Type.Kind.Variant cs ->
       Core.String.concat ""
         [ "{"
         ; Core.String.concat " | "
             (Core.List.map
                (fun c ->
                  match c with
                  | (c, args) ->
                    Core.String.concat " "
                      (Cons (Box.make (Stag.Constructor_ref.name c, Core.List.map (show_expr depth) args))))
                cs)
         ; "}" ]
     | Stag.Type.Kind.Record fs ->
       Core.String.concat ""
         [ "{"
         ; Core.String.concat "; "
             (Core.List.map
                (fun f -> match f with | (f, t) -> Core.String.concat ":" [Stag.Field_ref.name f; show_expr depth t])
                fs)
         ; "}" ]
     | Stag.Type.Kind.Alias t -> Core.String.append "=" (show_expr depth t))
let describe ty =
  let shown = show_expr 3 (Stag.Type.expr ty) in
  print_endline shown;
  Stag.Expr.string shown
|}
;;

(* The same declarations, by the same paths, in the body and its instances:
   their paths name the body's members through the functor, which code in each
   instance resolves to its own. *)
let%expect_test "reflection in a functor's body" =
  values
    (describe
     ^ typed
     ^ {|
module type V = sig type t = K of int | L type w = int end
module VA = struct type t = K of int | L type w = int end
module F (X : S) (Y : S with type t = X.t) (Z : V) = struct
  type u = U of X.t | W
  let a = .~(describe (type Y.t))
  let b = .~(describe (type Z.t))
  let c = .~(describe (type Z.w))
  let d = .~(describe (type u))
  module N : sig type n val x : string end = struct
    type n = int
    let x = .~(describe (type n))
  end
  let e = .~(describe (type N.n))
end
module M = F (A) (A) (VA)
module H (O : S) : sig type h val r : string end = struct
  type h = O.t
  let r = .~(describe (type h))
end
module HB = H (B)
|}
    );
  [%expect
    {|
    F.Y.t=F.X.t{abstract}
    F.Z.t{K int{abstract} | L}
    F.Z.w=int{abstract}
    F.u{U F.X.t{abstract} | W}
    F.N.n=int{abstract}
    F.N.n{abstract}
    F.Y.t=F.X.t{abstract}
    F.Z.t{K int{abstract} | L}
    F.Z.w=int{abstract}
    F.u{U F.X.t{abstract} | W}
    F.N.n=int{abstract}
    F.N.n{abstract}
    H.h=H.O.t{abstract}
    H.h=H.O.t{abstract}
    (path_name <fun>)
    (show_expr <fun>)
    (show_arg <fun>)
    (show_decl <fun>)
    (describe <fun>)
    (A.v 7)
    (B.v (String s))
    ("F(A)(A)(VA).a" (String F.Y.t=F.X.t{abstract}))
    ("F(A)(A)(VA).b" (String "F.Z.t{K int{abstract} | L}"))
    ("F(A)(A)(VA).c" (String F.Z.w=int{abstract}))
    ("F(A)(A)(VA).d" (String "F.u{U F.X.t{abstract} | W}"))
    ("F(A)(A)(VA).N.x" (String F.N.n=int{abstract}))
    ("F(A)(A)(VA).e" (String F.N.n{abstract}))
    ("H(B).r" (String H.h=H.O.t{abstract}))
    |}]
;;

let%expect_test "nested functors and views evaluate their splices per instance" =
  values
    (describe
     ^ typed
     ^ {|
module F (X : S) = struct
  module G (Y : S) = struct
    type q = X.t * Y.t
    let r = .~(describe (type q))
    let v = .~(.<(X.v, Y.v)>.)
  end
  module GA = G (A)
end
module FB = F (B)
module FBA = FB.G (A)
module type FS = sig module G (Y : S) : sig val v : A.t * Y.t end end
module V : FS = F (A)
module VB = V.G (B)
|}
    );
  [%expect
    {|
    F.G.q=(F.X.t{abstract} * F.G.Y.t{abstract})
    F.G.q=(F.X.t{abstract} * F.G.Y.t{abstract})
    F.G.q=(F.X.t{abstract} * F.G.Y.t{abstract})
    F.G.q=(F.X.t{abstract} * F.G.Y.t{abstract})
    F.G.q=(F.X.t{abstract} * F.G.Y.t{abstract})
    F.G.q=(F.X.t{abstract} * F.G.Y.t{abstract})
    F.G.q=(F.X.t{abstract} * F.G.Y.t{abstract})
    F.G.q=(F.X.t{abstract} * F.G.Y.t{abstract})
    (path_name <fun>)
    (show_expr <fun>)
    (show_arg <fun>)
    (show_decl <fun>)
    (describe <fun>)
    (A.v 7)
    (B.v (String s))
    ("F(B).G(A).r" (String "F.G.q=(F.X.t{abstract} * F.G.Y.t{abstract})"))
    ("F(B).G(A).v" (Tuple (String s) 7))
    ("F(A).G(A).r" (String "F.G.q=(F.X.t{abstract} * F.G.Y.t{abstract})"))
    ("F(A).G(A).v" (Tuple 7 7))
    ("F(A).G(B).r" (String "F.G.q=(F.X.t{abstract} * F.G.Y.t{abstract})"))
    ("F(A).G(B).v" (Tuple 7 (String s)))
    |}]
;;

let%expect_test "a functor's declaration splices are expanded to match it \
                 against a signature's functor"
  =
  values
    (describe
     ^ {|
module type S = sig type t end
module type FS = sig
  module F (O : S) : sig val w : int val r : string end
end
module Impl = struct
  module F (O : S) = struct
    include .~([Stag.Toplevel.let_ "w" [] (Stag.Expr.int 1)])
    let r = .~(describe (type O.t))
  end
end
module M1 : FS = Impl
module A = struct type t = int end
module X = M1.F (A)
module Y = Impl.F (A)
let main = (X.w, X.r, Y.w)
|}
    );
  [%expect
    {|
    Impl.F.O.t{abstract}
    Impl.F.O.t{abstract}
    Impl.F.O.t{abstract}
    (path_name <fun>)
    (show_expr <fun>)
    (show_arg <fun>)
    (show_decl <fun>)
    (describe <fun>)
    ("Impl.F(A).w" 1)
    ("Impl.F(A).r" (String Impl.F.O.t{abstract}))
    (main (Tuple 1 (String Impl.F.O.t{abstract}) 1))
    |}]
;;

let%expect_test "a functor body's splice can't use its parameters' values \
                 through its own toplevels"
  =
  values
    (gen
     ^ {|
module F (O : S) = struct
  let k = O.n
  let h (u : int) = O.n
  let unused (u : int) = O.n
  let fine = 4
  let x = .~(Stag.Expr.int k)
  let y = .~(Stag.Expr.int (h 0))
  let z = .~(let g = unused in Stag.Expr.int 1)
  let w = .~(Stag.Expr.int fine)
  include .~([Stag.Toplevel.let_ "v" [] (Stag.Expr.int (h 1))])
end
module M = F (A)
|}
    );
  [%expect
    {|
    ((Compile_time_use_of_param (toplevel F.k) (param F.O) (direct false)) @
     t.stag:22:27-28)
    ((Compile_time_use_of_param (toplevel F.h) (param F.O) (direct false)) @
     t.stag:23:28-29)
    ((Compile_time_use_of_param (toplevel F.unused) (param F.O) (direct false)) @
     t.stag:24:21-27)
    ((Compile_time_use_of_param (toplevel F.h) (param F.O) (direct false)) @
     t.stag:26:56-57)
    |}]
;;

let%expect_test "a struct quote with an expression that did not parse is an \
                 error, after the parse error"
  =
  let toplevels, errors =
    Parser.program_recovering
      ~file:"t.stag"
      {|
module A = struct
  include .~(.< struct let mk = .~(Stag.Code.erase <fun x -> K x>) end >.)
end
|}
  in
  List.iter errors ~f:(fun error ->
    print_endline (Parser.Error.to_string error));
  ignore (typecheck_program toplevels : t option);
  [%expect
    {| t.stag:3:51-52: expected `)` to close this `(` (opened at 3:34), found `<` |}]
;;

let%expect_test "outside an instance, its parameter's types are the argument's" =
  values
    (describe
     ^ {|
module type S = sig type t end
module A = struct type t = K | L end
module F (O : S) = struct
  type u = U of O.t
  module P = O
  let inside = .~(describe (type O.t))
end
module M = F (A)
let outside = .~(describe (type M.P.t))
let u = .~(describe (type M.u))
|}
    );
  [%expect
    {|
    F.O.t{abstract}
    F.O.t{abstract}
    A.t{K | L}
    F(.A).u{U A.t{K | L}}
    (path_name <fun>)
    (show_expr <fun>)
    (show_arg <fun>)
    (show_decl <fun>)
    (describe <fun>)
    ("F(A).inside" (String F.O.t{abstract}))
    (outside (String "A.t{K | L}"))
    (u (String "F(.A).u{U A.t{K | L}}"))
    |}]
;;

let%expect_test "a splice using a parameter's value through another functor's \
                 instance names whose parameter it is"
  =
  match
    Mode_helpers.located_errors
      {|
module type S = sig val n : int end
module G (P : S) = struct let k = P.n end
module F (O : S) = struct
  module H = G (O)
  let x = .~(Stag.Expr.int H.k)
end
|}
  with
  | Ok () -> print_endline "ok"
  | Error errors ->
    List.iter errors ~f:(fun (_, message) -> print_endline message);
    [%expect
      {| The toplevel G(F.O).k is used at compile time, but it may use a value of the parameter O of the functor F when run: a functor's parameters' values are only known per application |}]
;;

(* [name_of ty] is the path reflection gives [ty]. *)
let name_of =
  {|
module type S = sig type t end
module A = struct type t = int end
module G (X : S) = struct type g = X.t module Y = X end
let name_of ty =
  match Stag.Type.expr ty with
  | Stag.Type_expr.Con (Stag.Path.Ref r, _) ->
    (match Stag.Type_ref.path r with
     | Stag.Type_ref.Path.Program names -> Core.String.concat "." names
     | Stag.Type_ref.Path.Prelude names -> Core.String.concat "." names)
  | _ -> "?"
|}
;;

let%expect_test "a splice branching on a path takes the same branch in the \
                 body and its instances"
  =
  values
    (name_of
     ^ {|
module M : sig module F (X : S) : sig val w : int end end = struct
  module F (O : S) = struct
    module GO = G (O)
    let p = print_endline .~(Stag.Expr.string (name_of (type O.t)))
    let q = print_endline .~(Stag.Expr.string (name_of (type GO.g)))
    include .~(match name_of (type O.t) with
       | "M.F(.A).O.t" -> [Stag.Toplevel.let_ "w" [] (Stag.Expr.string "boom")]
       | _ -> [Stag.Toplevel.let_ "w" [] (Stag.Expr.int 1)])
  end
end
module I = M.F (A)
let u = print_endline (Core.Int.to_string I.w)
|}
    );
  [%expect
    {|
    M.F.O.t
    G(.M.F.O).g
    1
    (name_of <fun>)
    ("M.F(A).p" "()")
    ("M.F(A).q" "()")
    ("M.F(A).w" 1)
    (u "()")
    |}]
;;

let located_errors source =
  match Mode_helpers.located_errors source with
  | Ok () -> print_endline "ok"
  | Error errors ->
    List.iter errors ~f:(fun (loc, message) ->
      print_endline (Loc.to_string loc ^ ": " ^ message))
;;

(* Inside [F (A)], [G (A)] is [G (O)]: an instance can't tell which the body
   wrote, so it names both by the parameter, and a splice telling them apart
   expands differently. *)
let%expect_test "a splice expanding differently in an instance than in the \
                 body is an error"
  =
  located_errors
    (name_of
     ^ {|
module M : sig module F (X : S) : sig val w : int end end = struct
  module F (O : S) = struct
    module GA = G (A)
    include .~(match name_of (type GA.g) with
       | "G(.A).g" -> [Stag.Toplevel.let_ "w" [] (Stag.Expr.int 1)]
       | _ -> [Stag.Toplevel.let_ "w" [] (Stag.Expr.string "boom")])
  end
end
module I = M.F (A)
|}
    );
  [%expect
    {| t.stag:16:4-18:68: This splice expands differently in the instance M.F(A) than in M.F's body: a functor's splices must give the same code for every argument |}];
  located_errors
    (name_of
     ^ {|
module F (O : S) = struct
  module GA = G (A)
  let leak = .~(match name_of (type GA.g) with
     | "G(.A).g" -> Stag.Expr.int 1
     | _ -> Stag.Expr.string "boom")
end
module FA = F (A)
|}
    );
  [%expect
    {| t.stag:15:13-17:36: This splice expands differently in the instance F(A) than in F's body: a functor's splices must give the same code for every argument |}];
  located_errors
    (name_of
     ^ {|
module F (O : S) = struct
  module GA = G (A)
  include .~(match name_of (type GA.g) with
     | "G(.A).g" -> []
     | _ -> [Stag.Toplevel.let_ "extra" [] (Stag.Expr.int 1)])
end
module FA = F (A)
let e = FA.extra
|}
    );
  [%expect
    {| t.stag:15:2-17:62: This splice expands differently in the instance F(A) than in F's body: a functor's splices must give the same code for every argument |}];
  located_errors
    (name_of
     ^ {|
module F (O : S) = struct
  module GA = G (A)
  type t = .~(match name_of (type GA.g) with
     | "G(.A).g" -> Stag.Type_decl.Kind.Alias (Stag.Type.expr (type int))
     | _ -> Stag.Type_decl.Kind.Alias (Stag.Type.expr (type string)))
  let x : .~(match name_of (type GA.g) with
     | "G(.A).g" -> Stag.Type.expr (type int)
     | _ -> Stag.Type.expr (type string)) = 1
end
module FA = F (A)
|}
    );
  [%expect
    {|
    t.stag:15:11-17:69: This splice expands differently in the instance F(A) than in F's body: a functor's splices must give the same code for every argument
    t.stag:18:10-20:41: This splice expands differently in the instance F(A) than in F's body: a functor's splices must give the same code for every argument
    |}]
;;

let%expect_test "reflection of an instance the body makes from its parameter \
                 is the same in the body and its instances"
  =
  values
    (name_of
     ^ {|
module H (X : S) = struct type g = X.t type h = H of X.t end
let describe ty =
  match Stag.Type.expr ty with
  | Stag.Type_expr.Con (Stag.Path.Ref r, _) ->
    Core.String.concat " "
      [ name_of ty
      ; (match Stag.Type.decl r with
         | None -> "abstract"
         | Some d ->
           (match d.kind with
            | Stag.Type.Kind.Alias (Stag.Type_expr.Con (Stag.Path.Ref r2, _)) ->
              (match Stag.Type.decl r2 with
               | None -> "= abstract"
               | Some _ -> "= concrete")
            | Stag.Type.Kind.Variant [(_, [Stag.Type_expr.Con (Stag.Path.Ref r2, _)])] ->
              (match Stag.Type.decl r2 with
               | None -> "of abstract"
               | Some _ -> "of concrete")
            | _ -> "other")) ]
  | _ -> "?"
module F (O : S) = struct
  module HO = H (O)
  let g = .~(Stag.Expr.string (describe (type HO.g)))
  let h = .~(Stag.Expr.string (describe (type HO.h)))
end
module I = F (A)
|}
    );
  [%expect
    {|
    (name_of <fun>)
    (describe <fun>)
    ("F(A).g" (String "H(.F.O).g = abstract"))
    ("F(A).h" (String "H(.F.O).h of abstract"))
    |}]
;;

(* [HO.Y] and [A] are the same module in [F (A)], which can't tell it was
   reached through [O]. *)
let%expect_test "a parameter reached through an instance the body makes from \
                 it reflects as the argument in an instance"
  =
  located_errors
    (name_of
     ^ {|
module H (X : S) = struct type g = X.t module Y = X end
module F (O : S) = struct
  module HO = H (O)
  let x = .~(Stag.Expr.string (name_of (type HO.Y.t)))
end
module I = F (A)
|}
    );
  [%expect
    {| t.stag:16:10-54: This splice expands differently in the instance F(A) than in F's body: a functor's splices must give the same code for every argument |}]
;;

let%expect_test "a generated path names a [struct] argument only as the \
                 argument it was written as"
  =
  located_errors
    {|
module type S = sig type t val v : t end
module type T = sig type t val v : t val secret : int end
module H (O : S) = struct type t = O.t let v = O.v end
module G (O : T) = struct let s = O.secret end
module N = struct
  module J = H (struct type t = int let v = 2 let secret = 3 end)
end
module P : sig end = struct
  module J = H (struct type t = int let v = 2 end)
end
module A = struct type t = int let v = 1 end
let x : int = .~(Stag.Expr.var ".H(.N.J#1).v")
let y = .~(Stag.Expr.var ".G(.N.J#1).s")
let z = .~(Stag.Expr.var ".H(.P.J#1).v")
let w = .~(Stag.Expr.var ".G(.A).s")
|};
  [%expect
    {|
    t.stag:14:8-40: In the expression this splice gave: .N.J#1 is a [struct] argument written in an application: it can only be named as that argument, not of .G
    t.stag:15:8-40: In the expression this splice gave: Unbound module .P.J#1
    t.stag:16:8-36: In the expression this splice gave: The argument for the parameter O of G does not match its signature: The value secret of the signature is not defined by the module
    |}]
;;

let%expect_test "a typed-code splice can't differ per instance" =
  located_errors
    (name_of
     ^ {|
module F (O : S) = struct
  let v = .~(match name_of (type O.t) with
     | "F.O.t" -> .< 1 >.
     | _ -> .< 2 >.)
  module GO = G (O)
  let w = .~(match name_of (type GO.Y.t) with
     | "A.t" -> .< "a" >.
     | _ -> .< "other" >.)
end
module I = F (A)
|}
    );
  [%expect
    {| t.stag:18:10-20:26: This splice expands differently in the instance F(A) than in F's body: a functor's splices must give the same code for every argument |}]
;;

let%expect_test "a splice a splice generates is compared with the body's" =
  values
    (name_of
     ^ {|
module F (O : S) = struct
  let w =
    .~(Stag.Expr.Splice
         (Ptr.make
            {`expr = Stag.Code.erase .< Stag.Expr.int 1 >.; `subs = None}))
  let n =
    .~(Stag.Expr.Splice
         (Ptr.make
            {`expr = Stag.Code.erase .< Stag.Expr.string (name_of (type O.t)) >.
            ; `subs = None}))
end
module I = F (A)
|}
    );
  [%expect
    {|
    (name_of <fun>)
    ("F(A).w" 1)
    ("F(A).n" (String F.O.t))
    |}]
;;

(* Known gap: an instance names a module by its argument, not by how it was
   reached, so where one argument is bound to two parameters, or a module
   reached through a parameter is also written as itself, reflection can't give
   the body's path, and the splice is rejected (safely). *)
let%expect_test "an argument bound to two parameters, or named by the body \
                 itself"
  =
  values
    (name_of
     ^ {|
module B = struct type t = string end
module F (O : S) = struct
  module H (P : S) = struct
    let u = .~(Stag.Expr.string (name_of (type G(O).g)))
    let p = .~(Stag.Expr.string (name_of (type G(P).g)))
  end
  module GO = G (O)
  module GA = G (A)
  let o = .~(Stag.Expr.string (name_of (type GO.Y.t)))
  let a = .~(Stag.Expr.string (name_of (type GA.Y.t)))
end
module I0 = F (B)
module I2 = I0.H (B)
module I3 = F (A)
|}
    );
  [%expect
    {|
    ((Splice_differs_in_instance (instance "F(B).H(B)") (functor_ "F(B).H")) @
     t.stag:16:12-56)
    ((Splice_differs_in_instance (instance "F(B)") (functor_ F)) @
     t.stag:21:10-54)
    ((Splice_differs_in_instance (instance "F(A)") (functor_ F)) @
     t.stag:21:10-54)
    |}]
;;

let%expect_test "a splice in a signature's type definition" =
  located_errors
    {|
module type S = sig type t = .~(Stag.Type.expr (type int)) end
module A : S = struct type t = int end
|};
  [%expect
    {| t.stag:2:20-58: Splices aren't allowed in signatures' type definitions: a signature is not evaluated |}]
;;

let%expect_test "a type splice in an instance names an application of an outer \
                 parameter's argument"
  =
  values
    {|
module type S = sig type t end
module A = struct type t = int end
module G (Y : S) = struct type g = G of Y.t end
module F (O : S) = struct
  module GA = G (O)
  type u = GA.g
  let mk (x : GA.g) : .~(
    match Stag.Type.expr (type u) with
    | Stag.Type_expr.Con (Stag.Path.Ref r, _) ->
      (match Stag.Type.decl r with
       | Some {kind = Stag.Type.Kind.Alias ty; _} -> ty
       | _ -> Stag.Type_expr.con "int" [])
    | _ -> Stag.Type_expr.con "int" []) = x
end
module FA = F (A)
let x = FA.mk (FA.GA.G 1)
|};
  [%expect {|
    ("F(A).mk" <fun>)
    (x ("G(A).G" 1))
    |}]
;;

let%expect_test "a reflected path roots every functor application's arguments" =
  values
    {|
module F (X : sig end) = struct type t = A of int end
module M = struct
  module A = struct end
  module G (X : sig end) = struct end
end
module MGA = M.G (M.A)
module N = F (MGA)
module P = F (Core.List)
let rooted ty =
  match Stag.Type.expr ty with
  | Stag.Type_expr.Con (Stag.Path.Ref r, _) ->
    (match Stag.Type_ref.path r with
     | Stag.Type_ref.Path.Program names ->
       Core.String.concat "" ["."; Core.String.concat "." names]
     | Stag.Type_ref.Path.Prelude names -> Core.String.concat "." names)
  | _ -> "?"
let paths = (.~(Stag.Expr.string (rooted (type N.t))), .~(Stag.Expr.string (rooted (type P.t))))
module Q = struct
  module M = struct end
  module Core = struct end
  let x : .~(Stag.Type_expr.con (rooted (type N.t)) []) = N.A 1
  let y : .~(Stag.Type_expr.con (rooted (type P.t)) []) = P.A 2
end
|};
  [%expect
    {|
    (rooted <fun>)
    (paths (Tuple (String ".F(.M.G(.M.A)).t") (String ".F(.Core.List).t")))
    (Q.x ("F(M.G(M.A)).A" 1))
    (Q.y ("F(Core.List).A" 2))
    |}]
;;

let%expect_test "a spliced path with text after a functor application's \
                 arguments"
  =
  located_errors
    {|
module A = struct end
module F (X : sig end) = struct let x = 1 end
let a = .~(Stag.Expr.var "F(A)junk.x")
let b = .~(Stag.Expr.var "F(A)foo(B).x")
let c = .~(Stag.Expr.var "F(A)).x")
let d = .~(Stag.Expr.var "F(A)(B.x")
let ok = .~(Stag.Expr.var "F(A).x")
|};
  [%expect
    {|
    t.stag:4:8-38: This splice gave malformed syntax: Malformed syntax: expected a path, optionally from the root ([.M.x]), of capitalized identifiers ending in a lowercase identifier, got "F(A)junk.x", within Stag.Expr.Var argument 0 > Stag.Path.Name
    t.stag:5:8-40: This splice gave malformed syntax: Malformed syntax: expected a path, optionally from the root ([.M.x]), of capitalized identifiers ending in a lowercase identifier, got "F(A)foo(B).x", within Stag.Expr.Var argument 0 > Stag.Path.Name
    t.stag:6:8-35: This splice gave malformed syntax: Malformed syntax: expected a path, optionally from the root ([.M.x]), of capitalized identifiers ending in a lowercase identifier, got "F(A)).x", within Stag.Expr.Var argument 0 > Stag.Path.Name
    t.stag:7:8-36: This splice gave malformed syntax: Malformed syntax: expected a path, optionally from the root ([.M.x]), of capitalized identifiers ending in a lowercase identifier, got "F(A)(B.x", within Stag.Expr.Var argument 0 > Stag.Path.Name
    |}]
;;

(* Each interpreter's errors for [source], printed once if they agree. *)
let located_errors_by_interpreter source =
  let errors interpreter =
    let stamps = Stamp_counter.create () in
    let interpreter = Interpreter.create interpreter ~stamps in
    Interpreter.set_limits interpreter limits;
    let typecheck = Typecheck.create ~stamps ~interpreter () in
    match Typecheck.typecheck typecheck ~program:(program source) with
    | Ok (_ : Typecheck.Checked.t) -> [ "ok" ]
    | Error { errors; partial = _ } ->
      List.map errors ~f:(fun (error : Typecheck_error.t) ->
        Loc.to_string error.loc ^ ": " ^ Typecheck_error.message error)
  in
  let treewalk = errors Treewalk.interpreter in
  let runtime_eval = errors Stag_runtime_eval.interpreter in
  if [%equal: string list] treewalk runtime_eval
  then List.iter treewalk ~f:print_endline
  else (
    print_endline "treewalk:";
    List.iter treewalk ~f:print_endline;
    print_endline "runtime_eval:";
    List.iter runtime_eval ~f:print_endline)
;;

let%expect_test "embedded values that print with [<] or name the functor's \
                 types agree"
  =
  located_errors_by_interpreter
    {|
module type S = sig type t = A | B end
module M = struct type t = A | B end
module F (O : S) = struct
  type u = U of int
  let s = .~(let x = "a < b" in .< x >.)
  let c = .~(let x = '<' in .< x >.)
  let p = .~(let x = O.A in .< x >.)
  let l = .~(let x = U 1 in .< x >.)
end
module I = F (M)
|};
  [%expect {| ok |}]
;;

let%expect_test "typed code embedding compile-time locals is compared by their \
                 values"
  =
  let case splice =
    located_errors_by_interpreter
      (name_of
       ^ {|
module type C = sig type c = A | B end
module CA = struct type c = A | B end
let inc (x : int) = Int.add x 1
module F (O : S) (P : C) = struct
  module GO = G (O)
  type u = U of int
  type r = { f : int; g : P.c }
  exception E of P.c
  let w = .~(|}
       ^ splice
       ^ {|)
end
module I = F (A) (CA)
|})
  in
  (* Immutable data is compared structurally: strings and chars whatever they
     hold, and constructors, record types and exceptions of the functor's types
     or its parameters' by their names relative to the body. *)
  case {|let k = 3 in let s = "s" in .< (k, s) >.|};
  [%expect {| ok |}];
  case {|let x = "a < b" in .< x >.|};
  [%expect {| ok |}];
  case {|let x = '<' in .< x >.|};
  [%expect {| ok |}];
  case {|let x = P.A in .< x >.|};
  [%expect {| ok |}];
  case {|let x = U 1 in .< x >.|};
  [%expect {| ok |}];
  case {|let x = { f = 1; g = P.B } in .< x.f >.|};
  [%expect {| ok |}];
  case {|let x = E P.A in .< x >.|};
  [%expect {| ok |}];
  case
    {|let x = ((`T (U 2) : [`T of u]), Box.make [P.A; P.B], { f = 0; g = P.A }) in .< x >.|};
  [%expect {| ok |}];
  case {|let t = (type (P.c * u)) in .< t >.|};
  [%expect {| ok |}];
  (* Values that differ per instance. *)
  case {|let k = Core.String.length (name_of (type GO.Y.t)) in .< k >.|};
  [%expect
    {| t.stag:21:10-75: This splice expands differently in the instance F(A)(CA) than in F's body: a functor's splices must give the same code for every argument |}];
  case {|let x = U (Core.String.length (name_of (type GO.Y.t))) in .< x >.|};
  [%expect
    {| t.stag:21:10-79: This splice expands differently in the instance F(A)(CA) than in F's body: a functor's splices must give the same code for every argument |}];
  case
    {|let x = match Core.String.length (name_of (type GO.Y.t)) with 3 -> P.A | _ -> P.B in .< x >.|};
  [%expect
    {| t.stag:21:10-106: This splice expands differently in the instance F(A)(CA) than in F's body: a functor's splices must give the same code for every argument |}];
  (* Mutable cells can't be embedded. *)
  case {|let p = Ptr.make 1 in .< p.* >.|};
  [%expect
    {| t.stag:21:38-39: The quote can't embed p, as it isn't portable. Write [forget p in ...] to make p a free variable of the quote |}];
  (* A function is the same only as itself: the body's and the instance's each
     make their own, but may embed a toplevel one. Runtime_eval has no value of
     a local function, or of a polymorphic local, to compare. *)
  case {|let one (u : unit) = 1 in .< one () >.|};
  [%expect
    {|
    treewalk:
    t.stag:21:10-52: This splice expands differently in the instance F(A)(CA) than in F's body: a functor's splices must give the same code for every argument
    runtime_eval:
    t.stag:21:10-52: This splice's code can't be compared between F's body and its instance F(A)(CA): it embeds a local value of compile-time code that the interpreter can't compare, such as a function or a polymorphic value; a functor's splices must give the same code for every argument
    |}];
  case {|let f = inc in .< f 1 >.|};
  [%expect
    {|
    treewalk:
    ok
    runtime_eval:
    t.stag:21:10-38: This splice's code can't be compared between F's body and its instance F(A)(CA): it embeds a local value of compile-time code that the interpreter can't compare, such as a function or a polymorphic value; a functor's splices must give the same code for every argument
    |}];
  case {|let one u = 1 in .< one () >.|};
  [%expect
    {|
    treewalk:
    t.stag:21:10-43: This splice expands differently in the instance F(A)(CA) than in F's body: a functor's splices must give the same code for every argument
    runtime_eval:
    t.stag:21:10-43: This splice's code can't be compared between F's body and its instance F(A)(CA): it embeds a local value of compile-time code that the interpreter can't compare, such as a function or a polymorphic value; a functor's splices must give the same code for every argument
    |}];
  case {|let x = [] in .< x >.|};
  [%expect
    {|
    treewalk:
    ok
    runtime_eval:
    t.stag:21:10-35: This splice's code can't be compared between F's body and its instance F(A)(CA): it embeds a local value of compile-time code that the interpreter can't compare, such as a function or a polymorphic value; a functor's splices must give the same code for every argument
    |}];
  case {|let x : list[u] = [] in .< x >.|};
  [%expect {| ok |}]
;;

let%expect_test "a generated path names an instance's parameter only from \
                 within the instance"
  =
  values
    {|
module type S = sig val x : int end
module A = struct let x = 7 end
module F (O : S) = struct
  let y = .~(Stag.Expr.var ".F.O.x")
end
module M = F (A)
let z = M.y
|};
  [%expect {|
    (A.x 7)
    ("F(A).y" 7)
    (z 7)
    |}];
  located_errors
    {|
module type S = sig val x : int end
module A = struct let x = 7 end
module F (O : S) = struct let y = O.x end
module M = F (A)
let w = .~(Stag.Expr.var ".M.O.x")
let v = .~(Stag.Expr.var ".F(.A).O.x")
|};
  [%expect
    {|
    t.stag:6:8-34: In the expression this splice gave: Unbound module .M.O
    t.stag:7:8-38: In the expression this splice gave: Unbound module .F(.A).O
    |}]
;;

let%expect_test "Stag.Code.run in a functor splice rejects parameter values \
                 without evaluating the argument"
  =
  (* Direct O.x *)
  located_errors_by_interpreter
    {|
module type S = sig val x : int end
module F (O : S) = struct
  let y = .~(Stag.Expr.int (Stag.Code.run .< O.x >.))
end
module A = struct
  let x =
    print_int 42;
    1
end
module M = F (A)
|};
  [%expect
    {| t.stag:4:10-53: This toplevel splice failed at compile time: t.stag:4:45-48: The parameter's value F.O.x is used at compile time: a functor's parameters' values are only known per application |}];
  (* Indirect through functor toplevel k = O.x *)
  located_errors_by_interpreter
    {|
module type S = sig val x : int end
module F (O : S) = struct
  let k = O.x
  let y = .~(Stag.Expr.int (Stag.Code.run .< k >.))
end
module A = struct
  let x =
    print_int 42;
    1
end
module M = F (A)
|};
  [%expect
    {| t.stag:5:10-51: This toplevel splice failed at compile time: t.stag:5:45-46: The toplevel F.k is used at compile time, but it may use a value of the parameter O of the functor F when run: a functor's parameters' values are only known per application |}];
  (* Through a toplevel helper building the quote at level 0 *)
  located_errors_by_interpreter
    {|
module type S = sig val x : int end
module F (O : S) = struct
  let mk _ = .< O.x >.
  let y = .~(Stag.Expr.int (Stag.Code.run (mk ())))
end
module A = struct
  let x =
    print_int 42;
    1
end
module M = F (A)
|};
  [%expect
    {| t.stag:5:10-51: This toplevel splice failed at compile time: t.stag:4:16-19: The parameter's value F.O.x is used at compile time: a functor's parameters' values are only known per application |}];
  (* Outside the instance, M.k and Stag.Code.run M.q can still be used at
     compile time. *)
  values
    {|
module type S = sig val x : int end
module A = struct let x = 7 end
module F (O : S) = struct
  let k = O.x
  let q = .< O.x >.
end
module M = F (A)
let z1 = .~(Stag.Expr.int M.k)
let z2 = .~(Stag.Expr.int (Stag.Code.run M.q))
|};
  [%expect
    {|
    (A.x 7)
    ("F(A).k" 7)
    ("F(A).q"
     (Code (Var (By_symbol A.x/4) (((path "F(A).O") (target A))) : int)))
    (z1 7)
    (z2 7)
    |}]
;;

let%expect_test "code types with modes and where bounds in functor signatures \
                 and bodies"
  =
  (* Valid: functor parameter and result with code-type where bounds and modes. *)
  values
    {|
module type Combinator = sig
  val wrap
    : <int @ 'm1>{..'r} @ 'm0 -> <int @ 'm3>{..'s} @ 'm2
    where ..'r <= {..'s}
    with stage('m0) <= stage('m2)
      and provenance('m0) <= provenance('m2)
      and 'm0 <= global
      and 'm1 <= 'm3
      and nonportable <= 'm3
      and gc <= 'm2
end
module Make (C : Combinator) : sig
  val twice
    : <int @ 'm1>{..'r} @ 'm0 -> <int @ 'm3>{..'s} @ 'm2
    where ..'r <= {..'s}
    with stage('m0) <= stage('m2)
      and provenance('m0) <= provenance('m2)
      and 'm0 <= global
      and 'm1 <= 'm3
      and nonportable <= 'm3
      and gc <= 'm2
end = struct
  let twice c = C.wrap (C.wrap c)
end
module Inc = struct
  let wrap c = .< Int.add .~c 1 >.
end
module M = Make (Inc)
let f x = .~(M.twice .< x >.)
let v = f 40
|};
  [%expect
    {|
    (Inc.wrap <fun>)
    ("Make(Inc).twice" <fun>)
    (f <fun>)
    (v 42)
    |}];
  (* Invalid: argument's code combinator captures a free variable not allowed by
     the where bound. *)
  located_errors
    {|
module type Combinator = sig
  val wrap
    : <int @ 'm1>{..'r} @ 'm0 -> <int @ 'm3>{..'s} @ 'm2
    where ..'r <= {..'s}
    with stage('m0) <= stage('m2)
      and provenance('m0) <= provenance('m2)
      and 'm0 <= global
      and 'm1 <= 'm3
      and nonportable <= 'm3
      and gc <= 'm2
end
module Make (C : Combinator) = struct
  let twice c = C.wrap (C.wrap c)
end
module Bad = struct
  let wrap c = .< Int.add .~c secret >.
end
module M = Make (Bad)
|};
  [%expect
    {| t.stag:19:11-15: The argument for the parameter C of Make does not match its signature: The value wrap has type <int>{..'a} -> <int>{secret : mut?'b int; ..'c} where ..'a <= {secret : mut?'b int; ..'c}, which is not as general as the type <int>{..'a} -> <int>{..'b} where ..'a <= {..'b} of the signature |}]
;;

let%expect_test "code quoted inside a functor instance runs outside with \
                 In_viewpoint"
  =
  let run_both source =
    List.iter
      [ "treewalk", Stag_treewalk.interpreter
      ; "runtime_eval", Stag_runtime_eval.interpreter
      ]
      ~f:(fun (name, interpreter) ->
        print_endline ("== " ^ name);
        File_check.check ~interpreter ~run:true source;
        print_endline "")
  in
  (* Code quoted inside a sealed functor instance accesses private helper and
     abstract type; running it outside via Stag.Code.run works in both treewalk
     and runtime_eval. *)
  run_both
    {|
module type S = sig type t  val base : t  val to_int : t -> int end
module A = struct type t = int  let base = 40  let to_int x = x end
module F (O : S) : sig
  type u
  val q : <u @ global>{}
  val show : u -> int
end = struct
  type u = O.t
  let secret_add x = Int.add (O.to_int x) 2
  let q = .< O.base >.
  let show x = secret_add x
end
module M = F (A)
let main =
  let v : M.u = Stag.Code.run M.q in
  print_int (M.show v)
|};
  [%expect
    {|
    == treewalk
    module A : sig
      module type S = sig
        type t
        val base : t
        val to_int : t -> int
      end
      module A : sig
        type t = int
        val base : int
        val to_int : 'a -> 'a
      end
      module F (O : sig
        type t
        val base : t
        val to_int : t -> int
      end) : sig
        type u
        val q : <u>{}
        val show : u -> int
      end
      module M = F(A)
      val main : unit
    end
    --- output ---
    42
    == runtime_eval
    module A : sig
      module type S = sig
        type t
        val base : t
        val to_int : t -> int
      end
      module A : sig
        type t = int
        val base : int
        val to_int : 'a -> 'a
      end
      module F (O : sig
        type t
        val base : t
        val to_int : t -> int
      end) : sig
        type u
        val q : <u>{}
        val show : u -> int
      end
      module M = F(A)
      val main : unit
    end
    --- output ---
    42
    |}];
  (* Code quoted inside a sealed functor instance calling a private helper
     directly. *)
  run_both
    {|
module type S = sig val base : int end
module A = struct let base = 40 end
module F (O : S) : sig
  type u
  val q : <u @ global>{}
  val to_int : u -> int
end = struct
  type u = int
  let secret n = Int.add O.base n
  let q = .< secret 2 >.
  let to_int x = x
end
module M = F (A)
let main = print_int (M.to_int (Stag.Code.run M.q))
|};
  [%expect
    {|
    == treewalk
    module A : sig
      module type S = sig
        val base : int
      end
      module A : sig
        val base : int
      end
      module F (O : sig
        val base : int
      end) : sig
        type u
        val q : <u>{}
        val to_int : u -> int
      end
      module M = F(A)
      val main : unit
    end
    --- output ---
    42
    == runtime_eval
    module A : sig
      module type S = sig
        val base : int
      end
      module A : sig
        val base : int
      end
      module F (O : sig
        val base : int
      end) : sig
        type u
        val q : <u>{}
        val to_int : u -> int
      end
      module M = F(A)
      val main : unit
    end
    --- output ---
    42
    |}];
  (* Abstraction and read_only modality are still enforced when running code
     quoted inside M. *)
  run_both
    {|
module type S = sig val base : int end
module A = struct let base = 40 end
module F (O : S) : sig
  type u
  val q : <u @ global>{}
  val q_ro : <ptr[int] @ read_only>{}
end = struct
  type u = int
  let p = Ptr.make O.base
  let q = .< O.base >.
  let q_ro = .< p >.
end
module M = F (A)
let bad_abs : int = Stag.Code.run M.q
let bad_ro _ = (Stag.Code.run M.q_ro).* <- 99
|};
  [%expect
    {|
    == treewalk
    File "a.stag", line 15, characters 34-37:
    15 | let bad_abs : int = Stag.Code.run M.q
                                           ^^^
    Error: This expression has type A.F(A.A).u but an expression was expected of type int
    File "a.stag", line 16, characters 15-39:
    16 | let bad_ro _ = (Stag.Code.run M.q_ro).* <- 99
                        ^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This is read_only, because it is annotated read_only (at a.stag:7:25-34), then Stag.Code.run gives it, then the function returns it (at a.stag:16:15-37), then it is read from a pointer's cell, which may hold it (at a.stag:16:15-39), then it is dereferenced (at a.stag:16:15-39), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at a.stag:16:15-39)

    == runtime_eval
    File "a.stag", line 15, characters 34-37:
    15 | let bad_abs : int = Stag.Code.run M.q
                                           ^^^
    Error: This expression has type A.F(A.A).u but an expression was expected of type int
    File "a.stag", line 16, characters 15-39:
    16 | let bad_ro _ = (Stag.Code.run M.q_ro).* <- 99
                        ^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This is read_only, because it is annotated read_only (at a.stag:7:25-34), then Stag.Code.run gives it, then the function returns it (at a.stag:16:15-37), then it is read from a pointer's cell, which may hold it (at a.stag:16:15-39), then it is dereferenced (at a.stag:16:15-39), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at a.stag:16:15-39)
    |}]
;;

let%expect_test "Stag.Code.run in a functor splice rejects parameter values \
                 through helper functors without running argument effects"
  =
  check
    {|
module type S = sig val x : int end
module G (P : S) = struct
  let c = .< P.x >.
end
module F (O : S) = struct
  module M = G (O)
  let y = .~(let _n = Stag.Code.run M.c in .< 1 >.)
end
module A = struct
  let x = (print_int 42; 42)
end
module Inst = F (A)
|};
  [%expect
    {|
    ((Splice_evaluation_failed
      (code
       (Let (ident _n/18) (args ()) (generalized false)
        (body
         (App (Var (Bound (Toplevel prelude.Stag.Code.run)) : "<int>{} -> int")
          (Var (Bound (Toplevel "G(F.O).c/17")) : <int>{}) : int))
        (in_ (Quote (Lit (Int 1) : int) : "<int @ const static>{}")) :
        "<int @ const static>{}"))
      (error
       "t.stag:4:13-16: The parameter's value F.O.x is used at compile time: a functor's parameters' values are only known per application"))
     @ t.stag:8:10-51)
    |}];
  (* Even when G(A) was cached beforehand and through nested helper functors. *)
  check
    {|
module type S = sig val x : int end
module H (Q : S) = struct
  let c = .< Q.x >.
end
module G (P : S) = struct
  module N = H (P)
  let c = N.c
end
module A = struct
  let x = (print_int 99; 99)
end
module Pre = G (A)
module F (O : S) = struct
  module M = G (O)
  let y = .~(let _n = Stag.Code.run M.c in .< 1 >.)
end
module Inst = F (A)
|};
  [%expect
    {|
    ((Splice_evaluation_failed
      (code
       (Let (ident _n/24) (args ()) (generalized false)
        (body
         (App (Var (Bound (Toplevel prelude.Stag.Code.run)) : "<int>{} -> int")
          (Var (Bound (Toplevel "G(F.O).c/22")) : <int>{}) : int))
        (in_ (Quote (Lit (Int 1) : int) : "<int @ const static>{}")) :
        "<int @ const static>{}"))
      (error
       "t.stag:4:13-16: The parameter's value F.O.x is used at compile time: a functor's parameters' values are only known per application"))
     @ t.stag:16:10-51)
    |}]
;;

let%expect_test "Stag.Code.run in a functor splice allows concrete helper \
                 applications alongside parameter-dependent ones"
  =
  (* Repro (a): F has both G(O) and G(A) and runs Concrete.c; must accept. *)
  run
    {|
module type S = sig val x : int end
module G (P : S) = struct
  let c = .< P.x >.
end
module A = struct
  let x = 42
end
module F (O : S) = struct
  module M = G (O)
  module Concrete = G (A)
  let y = .~(let n = Stag.Code.run Concrete.c in .< n >.)
end
module Inst = F (A)
let main = Inst.y
|};
  [%expect
    {|
    module type S = sig
      val x : int
    end
    module G (P : sig
      val x : int
    end) : sig
      val c : <int>{..'a}
    end
    module A : sig
      val x : int
    end
    module F (O : sig
      val x : int
    end) : sig
      module M = G(O)
      module Concrete = G(A)
      val y : int
    end
    module Inst = F(A)
    val main : int
    -- evaluated at compile time
    (A.x 42)
    ("G(A).c"
     (Code (Var (By_symbol A.x/5) (((path "G(A).P") (target A))) : int)))
    -- evaluated
    (A.x 42)
    ("G(A).c"
     (Code (Var (By_symbol A.x/5) (((path "G(A).P") (target A))) : int)))
    ("F(A).y" 42)
    (main 42)
    |}];
  (* Repro (b): G(P)(Q) quotes only Q.x, and F applies G(O)(A); must accept. *)
  run
    {|
module type S = sig val x : int end
module G (P : S) (Q : S) = struct
  let c = .< Q.x >.
end
module A = struct
  let x = 42
end
module F (O : S) = struct
  module M = G (O) (A)
  let y = .~(let n = Stag.Code.run M.c in .< n >.)
end
module Inst = F (A)
let main = Inst.y
|};
  [%expect
    {|
    module type S = sig
      val x : int
    end
    module G (P : sig
      val x : int
    end) (Q : sig
      val x : int
    end) : sig
      val c : <int>{..'a}
    end
    module A : sig
      val x : int
    end
    module F (O : sig
      val x : int
    end) : sig
      module M = G(O)(A)
      val y : int
    end
    module Inst = F(A)
    val main : int
    -- evaluated at compile time
    (A.x 42)
    ("G(F.O)(A).c"
     (Code (Var (By_symbol A.x/5) (((path "G(F.O)(A).Q") (target A))) : int)))
    ("G(A)(A).c"
     (Code (Var (By_symbol A.x/5) (((path "G(A)(A).Q") (target A))) : int)))
    -- evaluated
    (A.x 42)
    ("G(F.O)(A).c"
     (Code (Var (By_symbol A.x/5) (((path "G(F.O)(A).Q") (target A))) : int)))
    ("G(A)(A).c"
     (Code (Var (By_symbol A.x/5) (((path "G(A)(A).Q") (target A))) : int)))
    ("F(A).y" 42)
    (main 42)
    |}];
  (* Opposite of (b): G(P)(Q) quotes P.x, and F applies G(O)(A); must reject
     without running A.x. *)
  check
    {|
module type S = sig val x : int end
module G (P : S) (Q : S) = struct
  let c = .< P.x >.
end
module A = struct
  let x = (print_int 77; 77)
end
module F (O : S) = struct
  module M = G (O) (A)
  let y = .~(let _n = Stag.Code.run M.c in .< 1 >.)
end
module Inst = F (A)
|};
  [%expect
    {|
    ((Splice_evaluation_failed
      (code
       (Let (ident _n/19) (args ()) (generalized false)
        (body
         (App (Var (Bound (Toplevel prelude.Stag.Code.run)) : "<int>{} -> int")
          (Var (Bound (Toplevel "G(F.O)(A).c/18")) : <int>{}) : int))
        (in_ (Quote (Lit (Int 1) : int) : "<int @ const static>{}")) :
        "<int @ const static>{}"))
      (error
       "t.stag:4:13-16: The parameter's value F.O.x is used at compile time: a functor's parameters' values are only known per application"))
     @ t.stag:11:10-51)
    |}];
  (* Forward-referenced instance before functor body: must still reject without
     running A.x. *)
  check
    {|
module type S = sig val x : int end
module G (P : S) = struct
  let c = .< P.x >.
end
module A = struct
  let x = (print_int 88; 88)
end
module Inst = F (A)
let z = Inst.y
module F (O : S) = struct
  module M = G (O)
  let y = .~(let _n = Stag.Code.run M.c in .< 1 >.)
end
|};
  [%expect
    {|
    ((Splice_evaluation_failed
      (code
       (Let (ident _n/20) (args ()) (generalized false)
        (body
         (App (Var (Bound (Toplevel prelude.Stag.Code.run)) : "<int>{} -> int")
          (Var (Bound (Toplevel "G(F.O).c/22")) : <int>{}) : int))
        (in_ (Quote (Lit (Int 1) : int) : "<int @ const static>{}")) :
        "<int @ const static>{}"))
      (error
       "t.stag:4:13-16: The parameter's value F.O.x is used at compile time: a functor's parameters' values are only known per application"))
     @ t.stag:13:10-51)
    |}];
  (* Pre-cached G(A) before F: F(O) running G(O).c must still reject without
     running A.x. *)
  check
    {|
module type S = sig val x : int end
module G (P : S) = struct
  let c = .< P.x >.
end
module A = struct
  let x = (print_int 99; 99)
end
module Pre = G (A)
let pre = Pre.c
module F (O : S) = struct
  module M = G (O)
  let y = .~(let _n = Stag.Code.run M.c in .< 1 >.)
end
module Inst = F (A)
|};
  [%expect
    {|
    ((Splice_evaluation_failed
      (code
       (Let (ident _n/20) (args ()) (generalized false)
        (body
         (App (Var (Bound (Toplevel prelude.Stag.Code.run)) : "<int>{} -> int")
          (Var (Bound (Toplevel "G(F.O).c/19")) : <int>{}) : int))
        (in_ (Quote (Lit (Int 1) : int) : "<int @ const static>{}")) :
        "<int @ const static>{}"))
      (error
       "t.stag:4:13-16: The parameter's value F.O.x is used at compile time: a functor's parameters' values are only known per application"))
     @ t.stag:13:10-51)
    |}]
;;

let%expect_test "module splice in functor body rejects parameter value without \
                 running argument"
  =
  check
    {|
module type S = sig val x : int end
module G (P : S) = struct
  let c = .< P.x >.
end
module A = struct
  let x = (print_int 99; 99)
end
module Pre = G (A)
let pre = Pre.c
module Inst = F (A)
let z = Inst.N.y
module F (O : S) = struct
  module M = G (O)
  module N = .~(let _n = Stag.Code.run M.c in [Stag.Toplevel.let_ "y" [] (Stag.Expr.int 1)])
end
|};
  [%expect
    {|
    ((Declaration_splice_failed
      "t.stag:4:13-16: The parameter's value F.O.x is used at compile time: a functor's parameters' values are only known per application")
     @ t.stag:15:2-92)
    |}]
;;

let%expect_test "type expression splices in type and exception declarations \
                 reject parameter value without running argument"
  =
  (* Record field type splice forced from outside before F. *)
  check
    {|
module type S = sig val x : int end
module G (P : S) = struct
  let c = .< P.x >.
end
module A = struct
  let x = (print_int 99; 99)
end
module Pre = G (A)
let pre = Pre.c
module Inst = F (A)
let v : Inst.t = { a = 1 }
module F (O : S) = struct
  module M = G (O)
  type t = { a : .~(let _n = Stag.Code.run M.c in Stag.Type.expr (type int)) }
end
|};
  [%expect
    {|
    ((Unbound_field a) @ t.stag:12:19-20)
    ((Type_splice_failed
      "t.stag:4:13-16: The parameter's value F.O.x is used at compile time: a functor's parameters' values are only known per application")
     @ t.stag:15:17-76)
    |}];
  (* Type alias splice forced from outside before F. *)
  check
    {|
module type S = sig val x : int end
module G (P : S) = struct
  let c = .< P.x >.
end
module A = struct
  let x = (print_int 99; 99)
end
module Pre = G (A)
let pre = Pre.c
module Inst = F (A)
let v : Inst.t = (1, 2)
module F (O : S) = struct
  module M = G (O)
  type t = (.~(let _n = Stag.Code.run M.c in Stag.Type.expr (type int)) * int)
end
|};
  [%expect
    {|
    ((Type_splice_failed
      "t.stag:4:13-16: The parameter's value F.O.x is used at compile time: a functor's parameters' values are only known per application")
     @ t.stag:15:12-71)
    |}];
  (* Exception payload type splice forced from outside before F. *)
  check
    {|
module type S = sig val x : int end
module G (P : S) = struct
  let c = .< P.x >.
end
module A = struct
  let x = (print_int 99; 99)
end
module Pre = G (A)
let pre = Pre.c
module Inst = F (A)
let e = Inst.E 1
module F (O : S) = struct
  module M = G (O)
  exception E of .~(let _n = Stag.Code.run M.c in Stag.Type.expr (type int))
end
|};
  [%expect
    {|
    ((Type_splice_failed
      "t.stag:4:13-16: The parameter's value F.O.x is used at compile time: a functor's parameters' values are only known per application")
     @ t.stag:15:17-76)
    |}];
  (* Valid type expression splice in a record forced from outside before F still
     succeeds. *)
  check
    {|
module type S = sig type t end
module A = struct type t = int end
module Inst = F (A)
let v : Inst.t = { a = 1 }
module F (O : S) = struct
  type t = { a : .~(Stag.Type.expr (type int)) }
end
|};
  [%expect
    {|
    module type S = sig
      type t
    end
    module A : sig
      type t = int
    end
    module Inst = F(A)
    val v : Inst.t
    module F (O : sig
      type t
    end) : sig
      type t = { a : int }
    end
    |}]
;;

let%expect_test "body_scope preserves position in nested unapplied functors \
                 before later includes"
  =
  check
    {|
module type S = sig type t end
module A = struct type t = int end
let gen_later = Stag.Type.expr (type int)
let gen_string = Stag.Type.expr (type string)
module Inst = F (A)
module Sub = Inst.G (A) (A)
let v : Sub.u = { a = 1 }
module F (O : S) = struct
  module G (P : S) (Q : S) = struct
    type u = { a : .~(gen_later) }
    include .~([Stag.Toplevel.let_ "gen_later" [] (Stag.Expr.var "gen_string")])
  end
end
|};
  [%expect
    {|
    module type S = sig
      type t
    end
    module A : sig
      type t = int
    end
    val gen_later : Stag.Type_expr.t
    val gen_string : Stag.Type_expr.t
    module Inst = F(A)
    module Sub = F(A).G(A)(A)
    val v : Sub.u
    module F (O : sig
      type t
    end) : sig
      module G (P : sig
        type t
      end) (Q : sig
        type t
      end) : sig
        type u = { a : int }
        val gen_later : Stag.Type_expr.t
      end
    end
    |}]
;;
