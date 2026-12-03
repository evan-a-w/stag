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

(* The same declarations in the body and its instances; their paths name the
   instance, from the root, so that code can use them. *)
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
    F(.A)(.A)(.VA).Y.t=F(.A)(.A)(.VA).X.t{abstract}
    F(.A)(.A)(.VA).Z.t{K int{abstract} | L}
    F(.A)(.A)(.VA).Z.w=int{abstract}
    F(.A)(.A)(.VA).u{U F(.A)(.A)(.VA).X.t{abstract} | W}
    F(.A)(.A)(.VA).N.n=int{abstract}
    F(.A)(.A)(.VA).N.n{abstract}
    H.h=H.O.t{abstract}
    H(.B).h=H(.B).O.t{abstract}
    (path_name <fun>)
    (show_expr <fun>)
    (show_arg <fun>)
    (show_decl <fun>)
    (describe <fun>)
    (A.v 7)
    (B.v (String s))
    ("F(A)(A)(VA).a" (String "F(.A)(.A)(.VA).Y.t=F(.A)(.A)(.VA).X.t{abstract}"))
    ("F(A)(A)(VA).b" (String "F(.A)(.A)(.VA).Z.t{K int{abstract} | L}"))
    ("F(A)(A)(VA).c" (String "F(.A)(.A)(.VA).Z.w=int{abstract}"))
    ("F(A)(A)(VA).d"
     (String "F(.A)(.A)(.VA).u{U F(.A)(.A)(.VA).X.t{abstract} | W}"))
    ("F(A)(A)(VA).N.x" (String "F(.A)(.A)(.VA).N.n=int{abstract}"))
    ("F(A)(A)(VA).e" (String "F(.A)(.A)(.VA).N.n{abstract}"))
    ("H(B).r" (String "H(.B).h=H(.B).O.t{abstract}"))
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
    F.G(.A).q=(F.X.t{abstract} * F.G(.A).Y.t{abstract})
    F(.B).G.q=(F(.B).X.t{abstract} * F(.B).G.Y.t{abstract})
    F(.B).G(.A).q=(F(.B).X.t{abstract} * F(.B).G(.A).Y.t{abstract})
    F(.A).G.q=(F(.A).X.t{abstract} * F(.A).G.Y.t{abstract})
    F(.A).G(.A).q=(F(.A).X.t{abstract} * F(.A).G(.A).Y.t{abstract})
    F(.A).G(.B).q=(F(.A).X.t{abstract} * F(.A).G(.B).Y.t{abstract})
    F(.A).G(.F(A).G#sig1.Y).q=(F(.A).X.t{abstract} * F(.A).G(.F(A).G#sig1.Y).Y.t{abstract})
    (path_name <fun>)
    (show_expr <fun>)
    (show_arg <fun>)
    (show_decl <fun>)
    (describe <fun>)
    (A.v 7)
    (B.v (String s))
    ("F(B).G(A).r"
     (String "F(.B).G(.A).q=(F(.B).X.t{abstract} * F(.B).G(.A).Y.t{abstract})"))
    ("F(B).G(A).v" (Tuple (String s) 7))
    ("F(A).G(A).r"
     (String "F(.A).G(.A).q=(F(.A).X.t{abstract} * F(.A).G(.A).Y.t{abstract})"))
    ("F(A).G(A).v" (Tuple 7 7))
    ("F(A).G(B).r"
     (String "F(.A).G(.B).q=(F(.A).X.t{abstract} * F(.A).G(.B).Y.t{abstract})"))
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
    Impl.F(.A).O.t{abstract}
    Impl.F(.Impl.F#sig1.O).O.t{abstract}
    (path_name <fun>)
    (show_expr <fun>)
    (show_arg <fun>)
    (show_decl <fun>)
    (describe <fun>)
    ("Impl.F(A).w" 1)
    ("Impl.F(A).r" (String "Impl.F(.A).O.t{abstract}"))
    (main (Tuple 1 (String "Impl.F(.A).O.t{abstract}") 1))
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
  let inside = .~(describe (type O.t))
end
module M = F (A)
let outside = .~(describe (type M.O.t))
let u = .~(describe (type M.u))
|}
    );
  [%expect
    {|
    F.O.t{abstract}
    F(.A).O.t{abstract}
    A.t{K | L}
    F(.A).u{U A.t{K | L}}
    (path_name <fun>)
    (show_expr <fun>)
    (show_arg <fun>)
    (show_decl <fun>)
    (describe <fun>)
    ("F(A).inside" (String "F(.A).O.t{abstract}"))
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
