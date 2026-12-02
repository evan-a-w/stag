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

let%expect_test "module types and sealed modules" =
  print
    {|
module type ORD = sig
  type t
  type u['a] = list['a]
  type v = A | B of int
  type r = {x : int; y : string @@ global}
  val compare : t -> t -> int
  val mut count : int
  val k : int @@ portable
  val f : t @ local -> int
  exception Bad of string
  module Inner : sig type w end
  module type S = sig end
  include OTHER with type t = int with type A.B.u = int
end
module M : ORD with type t = int with module Inner = N.I = struct
  type t = int
  let compare a b = Int.compare a b
end
module E : sig end = struct end
module P : A.S = struct let x = 1 end
|};
  [%expect
    {|
    module type ORD = sig
      type t
      type u['a] = list['a]
      type v = A | B of int
      type r = {x : int; y : string @@ global}
      val compare : t -> t -> int
      val mut count : int
      val k : int @@ portable
      val f : t @ local -> int
      exception Bad of string
      module Inner : sig
        type w
      end
      module type S = sig end
      include OTHER with type t = int with type A.B.u = int
    end

    module M : ORD with type t = int with module Inner = N.I = struct
      type t = int

      let compare a b = Int.compare a b
    end

    module E : sig end = struct end

    module P : A.S = struct
      let x = 1
    end
    |}]
;;

let%expect_test "sexp" =
  print_s
    [%sexp
      (parse
         {|module M : S with type t['a] = list['a] = struct end
module type S = sig val mut x : int end|}
       : Syntax.Program.t)];
  [%expect
    {|
    (((Sealed_module (M @ t.stag:1:7-8)
       ((With ((Path S) @ t.stag:1:11-12)
         (With_type ()
          ((name (t @ t.stag:1:23-24)) (params (((Ty a) @ t.stag:1:25-27)))
           (kind
            (Alias
             ((Con (list @ t.stag:1:31-35) ((Ty ((Var a) @ t.stag:1:36-38)))) @
              t.stag:1:31-39))))))
        @ t.stag:1:11-39)
       ())
      @ t.stag:1:0-52)
     ((Module_type (S @ t.stag:2:12-13)
       ((Sig
         (((Val (name (x @ t.stag:2:28-29)) (mut_)
            (ty ((Con (int @ t.stag:2:32-35) ()) @ t.stag:2:32-35)))
           @ t.stag:2:20-35)))
        @ t.stag:2:16-39))
      @ t.stag:2:0-39))
    |}]
;;

let%expect_test "errors" =
  print_error "module type S = sig val x end";
  print_error "module type S = sig type t";
  print_error "module M : S with type t = struct end";
  print_error "module M : S with type t := int = struct end";
  print_error "module type S = sig let x = 1 end";
  [%expect
    {|
    t.stag:1:26-29: expected `:`, found `end`
    t.stag:1:26-26: expected `end` to close this `sig` (opened at 1:16), found end of file
    t.stag:1:27-33: expected a type, found `struct`
    t.stag:1:23-24: expected `type t = ty` after `with`
    t.stag:1:20-23: expected a signature item, found `let`
    |}]
;;

let%expect_test "vals with mode variables, constraints and modalities" =
  print
    {|
module type S = sig
  val id : string @ 'm -> string @ 'n with 'm <= 'n
  val k : string @ 'm -> string @ 'n @@ const with stage('m) <= stage('n) and meet(provenance('m), gc) <= provenance('n)
  val c : cell[string, 'p] @ _ -> string @@ portable
end
|};
  [%expect
    {|
    module type S = sig
      val id : string @ 'm -> string @ 'n with 'm <= 'n
      val k :
        (string @ 'm -> string @ 'n) @@ const
          with stage('m) <= stage('n) and meet(provenance('m), gc) <= provenance('n)
      val c : (cell[string, 'p] @ _ -> string) @@ portable
    end
    |}];
  print_error "module type S = sig val x : int with 'm <= 'n @@ const end";
  [%expect
    {| t.stag:1:46-48: a modality (`@@`) is only written on a type argument, as in `ptr[t @@ external]` |}]
;;
