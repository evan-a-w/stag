open! Import

let parse_and_format source =
  match Parser.program ~file:"test.stag" source with
  | Error error -> print_s [%message "parse error" (error : Parser.Error.t)]
  | Ok program ->
    let printed = Printer.program program in
    print_endline "--- printed ---";
    print_string printed;
    (match Parser.program ~file:"test.stag" printed with
     | Error error ->
       print_s [%message "re-parse error" (error : Parser.Error.t)]
     | Ok reparsed ->
       if not (Syntax.Program.equal program reparsed)
       then
         print_s
           [%message
             "round-trip mismatch"
               (program : Syntax.Program.t)
               (reparsed : Syntax.Program.t)]);
    (match Formatter.format ~file:"test.stag" source with
     | Error error -> print_s [%message "format error" (error : Parser.Error.t)]
     | Ok formatted ->
       print_endline "--- formatted ---";
       print_string formatted;
       (match Formatter.format ~file:"test.stag" formatted with
        | Error error ->
          print_s [%message "re-format error" (error : Parser.Error.t)]
        | Ok reformatted ->
          if not (String.equal formatted reformatted)
          then
            print_s
              [%message
                "formatter not idempotent"
                  (formatted : string)
                  (reformatted : string)]))
;;

let parse_error source =
  match Parser.program ~file:"test.stag" source with
  | Ok _ -> print_endline "UNEXPECTED OK"
  | Error error -> print_endline (Parser.Error.to_string error)
;;

let%expect_test "implicit module declarations" =
  parse_and_format
    {|
module type Free = sig
  type t
  val free : t @ local -> unit
end

module type Copy = sig
  include Free
  val copy : t @ local -> t
end

implicit module Int_copy : Copy with type t = int = struct
  type t = int
  let copy x = x
  let free _ = ()
end

implicit module Array_copy {E : Copy} : Copy with type t = array[E.t] = struct
  type t = array[E.t]
  let copy a = Array.map E.copy a
  let free a = Array.iter E.free a
end

implicit module Incr_copy ['a] : Copy with type t = Incr.t['a] = struct
  type t = Incr.t['a]
  let copy x = x
  let free _ = ()
end

implicit module Pair_copy ['a, 'b] {A : Copy with type t = 'a} {B : Copy with type t = 'b} : Copy with type t = 'a * 'b = struct
  type t = 'a * 'b
  let copy p = p
  let free _ = ()
end

implicit module Int_ops : sig
  include Copy with type t = int
end = Int

implicit module Shallow_ptr = Ptr.Shallow_copy
implicit module Root_alias = .Core.Int_copy
implicit module Root_sealed : .Core.Copy = .Core.Int_copy
implicit module Applied_opt = Make_copy (Int_copy)
implicit module Applied_sealed : Copy = .Make_copy (Int_copy) (struct let x = 1 end)
|};
  [%expect
    {|
    --- printed ---
    module type Free = sig
      type t
      val free : t @ local -> unit
    end

    module type Copy = sig
      include Free
      val copy : t @ local -> t
    end

    implicit module Int_copy : Copy with type t = int = struct
      type t = int

      let copy x = x
      let free _ = ()
    end

    implicit module Array_copy {E : Copy} : Copy with type t = array[E.t] = struct
      type t = array[E.t]

      let copy a = Array.map E.copy a
      let free a = Array.iter E.free a
    end

    implicit module Incr_copy ['a] : Copy with type t = Incr.t['a] = struct
      type t = Incr.t['a]

      let copy x = x
      let free _ = ()
    end

    implicit module Pair_copy ['a, 'b]
      {A : Copy with type t = 'a}
      {B : Copy with type t = 'b}
      : Copy with type t = 'a * 'b = struct
      type t = 'a * 'b

      let copy p = p
      let free _ = ()
    end

    implicit module Int_ops : sig
      include Copy with type t = int
    end = Int

    implicit module Shallow_ptr = Ptr.Shallow_copy

    implicit module Root_alias = .Core.Int_copy

    implicit module Root_sealed : .Core.Copy = .Core.Int_copy

    implicit module Applied_opt = Make_copy (Int_copy)

    implicit module Applied_sealed : Copy = .Make_copy (Int_copy) (struct
      let x = 1
    end)
    --- formatted ---
    module type Free = sig
      type t
      val free : t @ local -> unit
    end

    module type Copy = sig
      include Free
      val copy : t @ local -> t
    end

    implicit module Int_copy : Copy with type t = int = struct
      type t = int

      let copy x = x
      let free _ = ()
    end

    implicit module Array_copy {E : Copy} : Copy with type t = array[E.t] = struct
      type t = array[E.t]

      let copy a = Array.map E.copy a
      let free a = Array.iter E.free a
    end

    implicit module Incr_copy ['a] : Copy with type t = Incr.t['a] = struct
      type t = Incr.t['a]

      let copy x = x
      let free _ = ()
    end

    implicit module Pair_copy ['a, 'b]
      {A : Copy with type t = 'a}
      {B : Copy with type t = 'b}
      : Copy with type t = 'a * 'b = struct
      type t = 'a * 'b

      let copy p = p
      let free _ = ()
    end

    implicit module Int_ops : sig
      include Copy with type t = int
    end = Int

    implicit module Shallow_ptr = Ptr.Shallow_copy

    implicit module Root_alias = .Core.Int_copy

    implicit module Root_sealed : .Core.Copy = .Core.Int_copy

    implicit module Applied_opt = Make_copy (Int_copy)

    implicit module Applied_sealed : Copy = .Make_copy (Int_copy) (struct
      let x = 1
    end)
    |}]
;;

let%expect_test "implicit module signature items and interfaces" =
  parse_and_format
    {|
module type Container = sig
  type t['a]
  implicit module Free ['a] {E : Free with type t = 'a} : Free with type t = t['a]
  implicit module Copy ['a] {E : Copy with type t = 'a} : Copy with type t = t['a]
  implicit module Simple : Show
  val show : {S : Show} -> S.t -> string
  val show_poly : {S : Show with type t = 'a} -> 'a -> string
  val multi : {A : Eq} -> {B : Show} -> A.t -> B.t -> string
  val higher : ({S : Show} -> S.t -> string) -> int
  val wrapped : option[{S : Show} -> S.t -> string]
end
|};
  [%expect
    {|
    --- printed ---
    module type Container = sig
      type t['a]
      implicit module Free ['a]
        {E : Free with type t = 'a}
        : Free with type t = t['a]
      implicit module Copy ['a]
        {E : Copy with type t = 'a}
        : Copy with type t = t['a]
      implicit module Simple : Show
      val show : {S : Show} -> S.t -> string
      val show_poly : {S : Show with type t = 'a} -> 'a -> string
      val multi : {A : Eq} -> {B : Show} -> A.t -> B.t -> string
      val higher : ({S : Show} -> S.t -> string) -> int
      val wrapped : option[({S : Show} -> S.t -> string)]
    end
    --- formatted ---
    module type Container = sig
      type t['a]
      implicit module Free ['a]
        {E : Free with type t = 'a}
        : Free with type t = t['a]
      implicit module Copy ['a]
        {E : Copy with type t = 'a}
        : Copy with type t = t['a]
      implicit module Simple : Show
      val show : {S : Show} -> S.t -> string
      val show_poly : {S : Show with type t = 'a} -> 'a -> string
      val multi : {A : Eq} -> {B : Show} -> A.t -> B.t -> string
      val higher : ({S : Show} -> S.t -> string) -> int
      val wrapped : option[({S : Show} -> S.t -> string)]
    end
    |}];
  let iface_src =
    {|
implicit module Int_copy : Copy with type t = int
implicit module Array_copy ['a] {E : Copy with type t = 'a} : Copy with type t = array['a]
val copy : {C : Copy} -> C.t @ local -> C.t
val clone_row : {`a : int; ..'r} @ local -> {`a : int; ..'r} with ..'r : Core.Copy
|}
  in
  (match Parser.interface ~file:"a.stagi" iface_src with
   | Error err -> print_endline (Parser.Error.to_string err)
   | Ok iface ->
     List.iter (Interface.items iface) ~f:(fun item ->
       print_endline (Printer.sig_item item)));
  [%expect
    {|
    implicit module Int_copy : Copy with type t = int
    implicit module Array_copy ['a]
      {E : Copy with type t = 'a}
      : Copy with type t = array['a]
    val copy : {C : Copy} -> C.t @ local -> C.t
    val clone_row :
      {`a : int; ..'r} @ local -> {`a : int; ..'r} with ..'r : Core.Copy
    |}]
;;

let%expect_test "implicit parameters on let, let nonrec, fun, and local let \
                 implicit module"
  =
  parse_and_format
    {|
let zero {M : Monoid} = M.zero
let copy {C : Copy} (x : C.t @ local) : C.t = C.copy x
let nonrec show_a {S : Show with type t = 'a} (x : 'a) : string = S.show x
let both {A : Eq} {B : Show} (x : A.t) (y : B.t) = (A.eq x x, B.show y)
let f0 = fun {M : Monoid} -> M.zero
let f1 = fun {S : Show} (x : S.t) -> S.show x
let local_demo x =
  let zero {M : Monoid} = M.zero in
  let nonrec f {S : Show} (y : S.t) = S.show y in
  let implicit module P = Ptr.Shallow_copy in
  let implicit module Q : Copy = Int_copy in
  let module Regular = Int_copy in
  (zero, f x, P.copy x, Q.copy x, Regular.copy x)
|};
  [%expect
    {|
    --- printed ---
    let zero {M : Monoid} = M.zero
    let copy {C : Copy} (x : C.t @ local) : C.t = C.copy x
    let nonrec show_a {S : Show with type t = 'a} (x : 'a) : string = S.show x
    let both {A : Eq} {B : Show} (x : A.t) (y : B.t) = (A.eq x x, B.show y)
    let f0 = fun {M : Monoid} -> M.zero
    let f1 = fun {S : Show} (x : S.t) -> S.show x

    let local_demo x =
      let zero {M : Monoid} = M.zero in
      let nonrec f {S : Show} (y : S.t) = S.show y in
      let implicit module P = Ptr.Shallow_copy in
      let implicit module Q : Copy = Int_copy in
      let module Regular = Int_copy in
      (zero, f x, P.copy x, Q.copy x, Regular.copy x)
    --- formatted ---
    let zero {M : Monoid} = M.zero
    let copy {C : Copy} (x : C.t @ local) : C.t = C.copy x
    let nonrec show_a {S : Show with type t = 'a} (x : 'a) : string = S.show x
    let both {A : Eq} {B : Show} (x : A.t) (y : B.t) = (A.eq x x, B.show y)
    let f0 = fun {M : Monoid} -> M.zero
    let f1 = fun {S : Show} (x : S.t) -> S.show x

    let local_demo x =
      let zero {M : Monoid} = M.zero in
      let nonrec f {S : Show} (y : S.t) = S.show y in
      let implicit module P = Ptr.Shallow_copy in
      let implicit module Q : Copy = Int_copy in
      let module Regular = Int_copy in
      (zero, f x, P.copy x, Q.copy x, Regular.copy x)
    |}]
;;

let%expect_test "explicit implicit arguments vs record expressions" =
  let show_expr s =
    match Parser.expr ~file:"test.stag" s with
    | Error err -> print_endline (Parser.Error.to_string err)
    | Ok e ->
      print_s [%sexp (e : Syntax.Expr.t)];
      print_endline ("printed: " ^ Printer.expr e)
  in
  show_expr "copy {My_custom_copy} x";
  show_expr "copy {Mod.My_copy} x";
  show_expr "copy {.Mod.My_copy} x";
  show_expr "copy {Array_copy(Int_copy)} x";
  show_expr "copy {F(A)(.B).Sub} {Other} x";
  show_expr "zero {Int_monoid} [@nontail]";
  show_expr "f { M.x = 1 }";
  show_expr "f { .M.x = 1 }";
  show_expr "f { M.r with x = 1 }";
  show_expr "f { Empty with x = 1 }";
  show_expr "f { Empty with `x = 1 }";
  show_expr "f { `a = 1 }";
  show_expr "f {}";
  [%expect
    {|
    ((App
      ((Implicit_app ((Var copy ()) @ test.stag:1:0-4)
        (My_custom_copy @ test.stag:1:6-20))
       @ test.stag:1:0-21)
      ((Var x ()) @ test.stag:1:22-23))
     @ test.stag:1:0-23)
    printed: copy {My_custom_copy} x
    ((App
      ((Implicit_app ((Var copy ()) @ test.stag:1:0-4)
        (Mod.My_copy @ test.stag:1:6-17))
       @ test.stag:1:0-18)
      ((Var x ()) @ test.stag:1:19-20))
     @ test.stag:1:0-20)
    printed: copy {Mod.My_copy} x
    ((App
      ((Implicit_app ((Var copy ()) @ test.stag:1:0-4)
        (.Mod.My_copy @ test.stag:1:6-18))
       @ test.stag:1:0-19)
      ((Var x ()) @ test.stag:1:20-21))
     @ test.stag:1:0-21)
    printed: copy {.Mod.My_copy} x
    ((App
      ((Implicit_app ((Var copy ()) @ test.stag:1:0-4)
        ("Array_copy(Int_copy)" @ test.stag:1:6-26))
       @ test.stag:1:0-27)
      ((Var x ()) @ test.stag:1:28-29))
     @ test.stag:1:0-29)
    printed: copy {Array_copy(Int_copy)} x
    ((App
      ((Implicit_app
        ((Implicit_app ((Var copy ()) @ test.stag:1:0-4)
          ("F(A)(.B).Sub" @ test.stag:1:6-18))
         @ test.stag:1:0-19)
        (Other @ test.stag:1:21-26))
       @ test.stag:1:0-27)
      ((Var x ()) @ test.stag:1:28-29))
     @ test.stag:1:0-29)
    printed: copy {F(A)(.B).Sub} {Other} x
    ((Nontail
      ((Implicit_app ((Var zero ()) @ test.stag:1:0-4)
        (Int_monoid @ test.stag:1:6-16))
       @ test.stag:1:0-17))
     @ test.stag:1:0-28)
    printed: zero {Int_monoid} [@nontail]
    ((App ((Var f ()) @ test.stag:1:0-1)
      ((Record (((M.x @ test.stag:1:4-7) ((Lit (Int 1)) @ test.stag:1:10-11)))) @
       test.stag:1:2-13))
     @ test.stag:1:0-13)
    printed: f {M.x = 1}
    ((App ((Var f ()) @ test.stag:1:0-1)
      ((Record (((.M.x @ test.stag:1:4-8) ((Lit (Int 1)) @ test.stag:1:11-12))))
       @ test.stag:1:2-14))
     @ test.stag:1:0-14)
    printed: f {.M.x = 1}
    ((App ((Var f ()) @ test.stag:1:0-1)
      ((Record_update ((Var M.r ()) @ test.stag:1:4-7)
        (((x @ test.stag:1:13-14) ((Lit (Int 1)) @ test.stag:1:17-18))))
       @ test.stag:1:2-20))
     @ test.stag:1:0-20)
    printed: f {M.r with x = 1}
    ((App ((Var f ()) @ test.stag:1:0-1)
      ((Record_update
        ((Construct (Empty @ test.stag:1:4-9) ()) @ test.stag:1:4-9)
        (((x @ test.stag:1:15-16) ((Lit (Int 1)) @ test.stag:1:19-20))))
       @ test.stag:1:2-22))
     @ test.stag:1:0-22)
    printed: f {Empty with x = 1}
    ((App ((Var f ()) @ test.stag:1:0-1)
      ((Poly_update ((Construct (Empty @ test.stag:1:4-9) ()) @ test.stag:1:4-9)
        (((x @ test.stag:1:15-17) ((Lit (Int 1)) @ test.stag:1:20-21))))
       @ test.stag:1:2-23))
     @ test.stag:1:0-23)
    printed: f {Empty with `x = 1}
    ((App ((Var f ()) @ test.stag:1:0-1)
      ((Poly_record (((a @ test.stag:1:4-6) ((Lit (Int 1)) @ test.stag:1:9-10))))
       @ test.stag:1:2-12))
     @ test.stag:1:0-12)
    printed: f {`a = 1}
    ((App ((Var f ()) @ test.stag:1:0-1) ((Poly_record ()) @ test.stag:1:2-4)) @
     test.stag:1:0-4)
    printed: f {}
    |}]
;;

let%expect_test "row implicit constraints" =
  parse_and_format
    {|
let clone_row (r : {`a : int; ..'r} @ local with ..'r : Copy) : {`a : int; ..'r} = r
let qualified (r : {`a : int; ..'r} @ 'm with ..'r : Core.Copy and ..'r : .Core.Free and 'm <= global) = r
module type Row_sig = sig
  val f : {`a : int; ..'r} -> int with ..'r : Copy and ..'r : Mod.Free
end
|};
  [%expect
    {|
    --- printed ---
    let clone_row
        (r : {`a : int; ..'r} @ local with ..'r : Copy) : {`a : int; ..'r} =
      r

    let qualified
        (r : {`a : int; ..'r} @ 'm
           with ..'r : Core.Copy and ..'r : .Core.Free and 'm <= global) =
      r

    module type Row_sig = sig
      val f : {`a : int; ..'r} -> int with ..'r : Copy and ..'r : Mod.Free
    end
    --- formatted ---
    let clone_row
        (r : {`a : int; ..'r} @ local with ..'r : Copy) : {`a : int; ..'r} =
      r

    let qualified
        (r : {`a : int; ..'r} @ 'm
           with ..'r : Core.Copy and ..'r : .Core.Free and 'm <= global) =
      r

    module type Row_sig = sig
      val f : {`a : int; ..'r} -> int with ..'r : Copy and ..'r : Mod.Free
    end
    |}]
;;

let%expect_test "type_arg disambiguation for implicit arrow" =
  let show_ty s =
    match Parser.type_expr ~file:"test.stag" s with
    | Error err -> print_endline (Parser.Error.to_string err)
    | Ok ty ->
      print_s [%sexp (ty : Syntax.Type_expr.t)];
      let printed = Printer.type_expr ty in
      print_endline ("printed: " ^ printed);
      (match Parser.type_expr ~file:"test.stag" printed with
       | Error err ->
         print_endline ("REPARSE ERROR: " ^ Parser.Error.to_string err)
       | Ok reparsed ->
         if not (Syntax.Type_expr.equal ty reparsed)
         then print_endline "ROUND-TRIP MISMATCH")
  in
  show_ty "option[{S : Show} -> S.t -> string]";
  show_ty "option[{S : Show with type t = 'a} -> 'a -> string]";
  show_ty "option[({S : Show} -> S.t -> string)]";
  show_ty "option[{`a : int; ..'r}]";
  [%expect
    {|
    ((Con (option @ test.stag:1:0-6)
      ((Ty
        ((Implicit_arrow (S @ test.stag:1:8-9) ((Path Show) @ test.stag:1:12-16)
          ((Arrow ((Con (S.t @ test.stag:1:21-24) ()) @ test.stag:1:21-24)
            ((Con (string @ test.stag:1:28-34) ()) @ test.stag:1:28-34))
           @ test.stag:1:21-34))
         @ test.stag:1:7-34))))
     @ test.stag:1:0-35)
    printed: option[({S : Show} -> S.t -> string)]
    ((Con (option @ test.stag:1:0-6)
      ((Ty
        ((Implicit_arrow (S @ test.stag:1:8-9)
          ((With ((Path Show) @ test.stag:1:12-16)
            (With_type ()
             ((name (t @ test.stag:1:27-28)) (params ())
              (kind (Alias ((Var a) @ test.stag:1:31-33))))))
           @ test.stag:1:12-33)
          ((Arrow ((Var a) @ test.stag:1:38-40)
            ((Con (string @ test.stag:1:44-50) ()) @ test.stag:1:44-50))
           @ test.stag:1:38-50))
         @ test.stag:1:7-50))))
     @ test.stag:1:0-51)
    printed: option[({S : Show with type t = 'a} -> 'a -> string)]
    ((Con (option @ test.stag:1:0-6)
      ((Ty
        ((Implicit_arrow (S @ test.stag:1:9-10) ((Path Show) @ test.stag:1:13-17)
          ((Arrow ((Con (S.t @ test.stag:1:22-25) ()) @ test.stag:1:22-25)
            ((Con (string @ test.stag:1:29-35) ()) @ test.stag:1:29-35))
           @ test.stag:1:22-35))
         @ test.stag:1:7-36))))
     @ test.stag:1:0-37)
    printed: option[({S : Show} -> S.t -> string)]
    ((Con (option @ test.stag:1:0-6)
      ((Row
        ((Extend (a @ test.stag:1:8-10)
          ((Con (int @ test.stag:1:13-16) ()) @ test.stag:1:13-16)
          ((Var (r @ test.stag:1:20-22)) @ test.stag:1:18-22))
         @ test.stag:1:7-23))))
     @ test.stag:1:0-24)
    printed: option[{`a : int; ..'r}]
    |}]
;;

let%expect_test "modular implicits parse errors" =
  parse_error "let f (x : 'a with 'a : Copy) = x";
  parse_error "let f x {M : Show} = x";
  parse_error "let f = fun x {M : Show} -> x";
  parse_error "let f = fun { x = y } -> x";
  parse_error "let mut x {M : Show} = 1";
  parse_error "implicit module Bad = struct let x = 1 end";
  parse_error "let implicit = 1";
  [%expect
    {|
    test.stag:1:24-28: implicit signature bounds only apply to row variables like `..'a : Copy`, not type variables `'a`; use an implicit module parameter `{M : S}` instead
    test.stag:1:8-9: implicit module parameters `{M : S}` must precede value parameters
    test.stag:1:14-15: implicit module parameters `{M : S}` must precede value parameters
    test.stag:1:12-13: patterns are not allowed as parameters, only `x`, `_`, `(x : t)` or `(x @ m)`; use `match`
    test.stag:1:8-9: a mutable variable has no parameters
    test.stag:1:22-28: an `implicit module` with a `struct ... end` body requires a signature annotation `: S`
    test.stag:1:4-12: expected a name to bind, found `implicit`
    |}]
;;

let%expect_test "formatter preserves comments in modular implicits" =
  let source =
    {|(* Header comment *)
implicit module Int_copy : Copy with type t = int = struct
  (* inside implicit module *)
  type t = int
  let copy x = x
end

(* Explicit override *)
let use x =
  (* local override *)
  let implicit module P = Ptr.Shallow_copy in
  copy {P} x
|}
  in
  (match Formatter.format ~file:"test.stag" source with
   | Error err -> print_endline (Parser.Error.to_string err)
   | Ok formatted -> print_string formatted);
  [%expect
    {|
    (* Header comment *)
    implicit module Int_copy : Copy with type t = int = struct
      (* inside implicit module *)
      type t = int

      let copy x = x
    end

    (* Explicit override *)
    let use x =
      (* local override *)
      let implicit module P = Ptr.Shallow_copy in
      copy {P} x
    |}]
;;

let%expect_test "decl_paths traverses row implicit, implicit app, and implicit \
                 module"
  =
  let source =
    {|
let f (r : {`a : int; ..'r} with ..'r : Core.Copy) = copy {My_copy} r
implicit module Alias = Mod.Impl
|}
  in
  (match Parser.program ~file:"test.stag" source with
   | Error err -> print_endline (Parser.Error.to_string err)
   | Ok program ->
     List.iter program ~f:(fun toplevel ->
       ignore
         (Decl_paths.map toplevel ~f:(fun namespace ~modules ~locals path ->
            print_s
              [%message
                ""
                  ~_:(path.txt : Syntax.Decl_path.t)
                  (namespace : Decl_paths.Namespace.t)
                  (modules : string list)
                  (locals : String.Set.t)];
            path)
          : Syntax.Toplevel.t)));
  [%expect
    {|
    (int (namespace Type) (modules ()) (locals ()))
    (Core.Copy (namespace Module_type) (modules ()) (locals ()))
    (copy (namespace Value) (modules ()) (locals (r)))
    (My_copy (namespace Module) (modules ()) (locals ()))
    (r (namespace Value) (modules ()) (locals (r)))
    (Mod.Impl (namespace Module) (modules ()) (locals ()))
    |}]
;;
