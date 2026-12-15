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
       (Struct ()))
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

let%expect_test "code type constraints: presences, absent entries and bounds" =
  print
    {|
module type S = sig
  val k : <'a @ 'm1>{x?'b : immut bool; -y; ..'c} @ 'm0 -> <'a>{..'d} where ..'c <= {..'d} except [x; y] with 'm1 <= 'm0
  val s : <'a>{x?'b : mut?'c int @ 'm2 <- 'm3; ..'d} -> <'a>{..'e} where 'c => assign(x : int @ 'm3 <= _ under [closure 'm6; region; exclave]), assign(y : 'a * 'a @ local 'm1 <= global), ..'d <= {x : int; ..'e} under [closure 'm6]
  val p : [`A?'p | -`B | `C?'q of int; ..'r] -> int where 'p <= 'q, 'p => int = 'a, 'b = int, {x : int; ..'d} <= {..'e}
  val r : ([`Leaf | `Node of ptr['a]] as 'a) -> int @@ portable where ..'d <= {} with 'm0 <= 'm1
end
|};
  [%expect
    {|
    module type S = sig
      val k :
        <'a @ 'm1>{x?'b : immut bool; -y; ..'c} @ 'm0 -> <'a>{..'d}
          where ..'c <= {..'d} except [x; y] with 'm1 <= 'm0
      val s :
        <'a>{x?'b : mut?'c int @ 'm2 <- 'm3; ..'d} -> <'a>{..'e}
          where 'c => assign(x : int @ 'm3 <= _ under [closure 'm6; region; exclave]),
          assign(y : 'a * 'a @ local 'm1 <= global),
          ..'d <= {x : int; ..'e} under [closure 'm6]
      val p :
        [`A?'p | -`B | `C?'q of int; ..'r] -> int
          where 'p <= 'q, 'p => int = 'a, 'b = int, {x : int; ..'d} <= {..'e}
      val r :
        (([`Leaf | `Node of ptr['a]] as 'a) -> int) @@ portable where ..'d <= {}
          with 'm0 <= 'm1
    end
    |}];
  print_error {|module type S = sig val f : int where ..'a end|};
  print_error {|module type S = sig val f : int where 'a <= end|};
  print_error
    {|module type S = sig val f : int where 'a => assign(x : int <= 'm) end|};
  print_error
    {|module type S = sig val f : int where ..'a <= {} under [stack] end|};
  [%expect
    {|
    t.stag:1:43-46: expected `<=`, found `end`
    t.stag:1:44-47: expected a type variable like `'a`, found `end`
    t.stag:1:59-60: expected `@`, found `<`
    t.stag:1:56-61: expected `closure m`, `region` or `exclave`, found `stack`
    |}]
;;

let%expect_test "default %apply and rejected default @@" =
  print
    {|
module type S = sig
  default %apply.Stag.Sig.const_vals
  val x : int
  val y : int @@ portable
  default %apply.(Stag.Sig.modality ["portable"])
  val w : int
  module N : sig
    default %apply.(Stag.Sig.modality ["portable"; "gc"])
    val z : int
  end
  type default = int
  val default : default
end
|};
  [%expect
    {|
    module type S = sig
      default %apply.Stag.Sig.const_vals
      val x : int
      val y : int @@ portable
      default %apply.(Stag.Sig.modality ["portable"])
      val w : int
      module N : sig
        default %apply.(Stag.Sig.modality ["portable"; "gc"])
        val z : int
      end
      type default = int
      val default : default
    end
    |}];
  print_error "module type S = sig default end";
  print_error "module type S = sig default @@ const end";
  [%expect
    {|
    t.stag:1:20-27: expected a signature item, found `default`
    t.stag:1:20-30: `default @@ ...` is not valid; use `default %apply.Stag.Sig.const_vals` or `default %apply.(Stag.Sig.modality [...])`
    |}]
;;

let%expect_test "unsized types and mode constraints" =
  print
    {|
module type UNSIZED_SIG = sig
  type t : unsized
  type box_like['a] : unsized
  type row_like['a, {..'r}] : unsized
  val id_ptr : ptr['a] -> ptr['a] with 'a : unsized
  val id_row : ptr[{..'r}] -> ptr[{..'r}] with ..'r : unsized
  val mixed : ptr['a] -> 'b -> ptr['a] with 'a : unsized and 'b : pointer_free
  type unsized = int
  val unsized : unsized
end
let unsized = 1
let id_ptr (p : ptr['a]) : ptr['a] with 'a : unsized = p
|};
  [%expect
    {|
    module type UNSIZED_SIG = sig
      type t : unsized
      type box_like['a] : unsized
      type row_like['a, {..'r}] : unsized
      val id_ptr : ptr['a] -> ptr['a] with 'a : unsized
      val id_row : ptr[{..'r}] -> ptr[{..'r}] with ..'r : unsized
      val mixed : ptr['a] -> 'b -> ptr['a] with 'a : unsized and 'b : pointer_free
      type unsized = int
      val unsized : unsized
    end

    let unsized = 1
    let id_ptr (p : ptr['a]) : ptr['a] with 'a : unsized = p
    |}];
  print_error "module type BAD = UNSIZED_SIG with type t : unsized";
  print_error "module type BAD = sig type t : bogus end";
  print_error
    "module type BAD = sig val f : ptr['a] -> unit with 'a : bogus end";
  [%expect
    {|
    t.stag:1:40-41: expected `type t = ty` after `with`
    t.stag:1:31-36: expected `unsized`, found `bogus`
    t.stag:1:56-61: expected `pointer_free` or `unsized`, found `bogus`
    |}]
;;
