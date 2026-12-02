open! Import

let parse source =
  match Parser.program ~file:"t.stag" source with
  | Ok program -> program
  | Error error -> raise_s [%sexp (Parser.Error.to_string error : string)]
;;

let print source =
  let program = parse source in
  Round_trip.program program;
  print_string (Printer.program ~width:80 program)
;;

let print_error source =
  match Parser.program ~file:"t.stag" source with
  | Ok _ -> print_endline "parsed"
  | Error error -> print_endline (Parser.Error.to_string error)
;;

let%expect_test "functors and applications" =
  print
    {|
module Make (O : ORD) : SET with type elt = O.t = struct
  type elt = O.t
  type t = list[elt]
end
module Pair (A : ORD) (B : sig type t val x : t end) = struct let x = B.x end
module Anon = functor (X : sig end) (Y : sig end) -> functor (Z : S) -> struct end
module S = Make (Int)
module S2 : SET = M.Make (N.Int)
module P = Pair (A) (struct type t = int let x = 1 end)
module type F = functor (O : ORD) -> SET with type elt = O.t
module type G = sig
  module Make (O : ORD) (P : ORD) : SET
  module Make2 : functor (O : ORD) -> sig end
end
type t = Make(Int).t
type u = list[M.Make(N.Int).Sub.t]
type v = .Make(.Int).t
type w = F(G(X)).t
|};
  [%expect {|
    module Make (O : ORD) : SET with type elt = O.t = struct
      type elt = O.t
      type t = list[elt]
    end

    module Pair (A : ORD) (B : sig
      type t
      val x : t
    end) = struct
      let x = B.x
    end

    module Anon (X : sig end) (Y : sig end) (Z : S) = struct end

    module S = Make (Int)

    module S2 : SET = M.Make (N.Int)

    module P = Pair (A) (struct
      type t = int

      let x = 1
    end)

    module type F = functor (O : ORD) -> SET with type elt = O.t

    module type G = sig
      module Make (O : ORD) (P : ORD) : SET
      module Make2 (O : ORD) : sig end
    end

    type t = Make(Int).t
    type u = list[M.Make(N.Int).Sub.t]
    type v = .Make(.Int).t
    type w = F(G(X)).t
    |}]
;;

let%expect_test "sexps" =
  print_s
    [%sexp
      (parse
         {|
module S = Make (Int) (struct end)
type t = M.Make(N.X)(Y).t
module type F = functor (O : ORD) -> S
|}
       : Syntax.Program.t)];
  [%expect {|
    (((Module_apply (name (S @ t.stag:2:7-8)) (mty ())
       (functor_ (Make @ t.stag:2:11-15))
       (args
        ((Arg_path (Int @ t.stag:2:17-20)) (Arg_struct (() @ t.stag:2:23-33)))))
      @ t.stag:2:0-34)
     ((Type
       ((name (t @ t.stag:3:5-6)) (params ())
        (kind
         (Alias ((Con ("M.Make(N.X)(Y).t" @ t.stag:3:9-25) ()) @ t.stag:3:9-25)))))
      @ t.stag:3:0-25)
     ((Module_type (F @ t.stag:4:12-13)
       ((Functor ((O @ t.stag:4:25-26) ((Path ORD) @ t.stag:4:29-32))
         ((Path S) @ t.stag:4:37-38))
        @ t.stag:4:16-38))
      @ t.stag:4:0-38))
    |}]
;;

let%expect_test "errors" =
  print_error {|module F () = struct end|};
  print_error {|module F (X) = struct end|};
  print_error {|module S = F (struct end|};
  print_error {|type t = F(x).t|};
  [%expect {|
    t.stag:1:10-11: expected a functor parameter's name, found `)`
    t.stag:1:11-12: expected `:`, found `)`
    t.stag:1:24-24: expected `)` to close this `(` (opened at 1:13), found end of file
    t.stag:1:10-11: expected a declaration (`let`, `type`, `exception`, `module` or `include`), found `(`
    |}]
;;

let%expect_test "paths" =
  List.iter
    [ "A.B"; "F(A.B).t"; "F(G(X).Y)(Z).t"; "M.F(.A).u" ]
    ~f:(fun path ->
      let names = Syntax.Path.split path in
      print_s
        [%sexp
          (names : string list)
        , (List.map names ~f:Syntax.Path.application
           : (string * string list) option list)]);
  [%expect {|
    ((A B) (() ()))
    (("F(A.B)" t) (((F (A.B))) ()))
    (("F(G(X).Y)(Z)" t) (((F ("G(X).Y" Z))) ()))
    ((M "F(.A)" u) (() ((F (.A))) ()))
    |}]
;;
