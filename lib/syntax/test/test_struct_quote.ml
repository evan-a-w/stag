open! Import

let parse source =
  match Parser.program ~file:"t.stag" source with
  | Ok program -> program
  | Error error -> raise_s [%sexp (Parser.Error.to_string error : string)]
;;

let print ?(width = 80) source =
  let program = parse source in
  Round_trip.program program;
  print_string (Printer.program ~width program)
;;

let%expect_test "struct quotes and type splices" =
  print
    {|
let ds = .< struct type t = .~(variants names) let f (x : .~ty) = .~body include .~items end >.
type t = .~(Gen.record fields)
let x : .~ty = (e : .~(Stag.Type_expr.con "int" Nil))
let nested = .< struct let q = .< struct module M = .~a end >. include .~(gen .~names) end >.
let e = .< struct end >.
let types = (type .~t, type list[.~t], f (type .~t))
|};
  [%expect
    {|
    let ds =
      .< struct
        type t = .~(variants names)

        let f (x : .~ty) = .~body

        include .~items
      end >.

    type t = .~(Gen.record fields)

    let x : .~ty = (e : .~(Stag.Type_expr.con "int" Nil))

    let nested =
      .< struct
        let q =
          .< struct
            module M = .~a
          end >.

        include .~(gen .~names)
      end >.

    let e = .< struct end >.
    let types = (type .~t, type list[.~t], f (type .~t))
    |}]
;;

(* The expression a struct quote is sugar for, printed. *)
let expand source =
  match Parser.expr ~file:"t.stag" source with
  | Error error -> print_endline (Parser.Error.to_string error)
  | Ok { txt = Syntax.Expr.Struct_quote toplevels; loc } ->
    (match Struct_quote.expand toplevels ~loc with
     | Ok expr -> print_endline (Printer.expr ~width:80 expr)
     | Error (_, message) -> print_endline message)
  | Ok _ -> print_endline "not a struct quote"
;;

let%expect_test "expansion" =
  expand {|.< struct type t = .~kind let x : .~ty = .~e include .~items end >.|};
  [%expect
    {|
    let antiquote_0 : .Stag.Type_decl.Kind.t = kind in
    let antiquote_1 : .Stag.Type_expr.t = ty in
    let antiquote_2 : .Stag.Expr.t = e in
    let antiquote_3 : .list[.Stag.Toplevel.t] = items in
    .Cons
      (.Box.make
         (.Stag.Toplevel.Type {`name = "t"; `params = []; `kind = antiquote_0},
          .Cons
            (.Box.make
               (.Stag.Toplevel.Let
                  ("x",
                   [],
                   [],
                   {`ty = .Some antiquote_1; `mode = .None},
                   antiquote_2),
                antiquote_3))))
    |}];
  expand {|.< struct let q = .< .~x >. module M = .~items end >.|};
  [%expect
    {|
    let antiquote_0 : .list[.Stag.Toplevel.t] = items in
    [
      .Stag.Toplevel.Let
        ("q",
         [],
         [],
         {`ty = .None; `mode = .None},
         .Stag.Expr.Quote
           (.Ptr.make
              (.Stag.Expr.Splice
                 (.Ptr.make
                    {
                      `expr =
                        .Stag.Expr.Var
                          (.Stag.Path.Name "x", {`ty = .None; `mode = .None});
                      `subs = .None;
                    }))));
      .Stag.Toplevel.Module ("M", antiquote_0);
    ]
    |}];
  expand {|.< struct include%inline .~e end%inline end >.|};
  [%expect
    {| A struct quote can't hold an inline expansion: generated declarations have none |}];
  expand
    {|.< struct module M : sig val x : int end = struct let x = 1 end end >.|};
  [%expect
    {|
    [
      .Stag.Toplevel.Sealed_module
        ("M",
         .Stag.Module_type.Sig [
           .Stag.Module_type.Item.Val
             {
               `name = "x";
               `mut_ = false;
               `ty = .Stag.Type_expr.Con (.Stag.Path.Name "int", []);
             };
         ],
         [
           .Stag.Toplevel.Let
             ("x",
              [],
              [],
              {`ty = .None; `mode = .None},
              .Stag.Expr.Lit (.Stag.Lit.Int 1));
         ]);
    ]
    |}];
  expand {|.< struct module N = struct module type S = sig end end end >.|};
  [%expect
    {|
    [
      .Stag.Toplevel.Module
        ("N", [.Stag.Toplevel.Module_type ("S", .Stag.Module_type.Sig [])]);
    ]
    |}];
  expand {|.< struct module N : sig end = M end >.|};
  [%expect
    {|
    [
      .Stag.Toplevel.Module_alias
        ("N", .Some (.Stag.Module_type.Sig []), .Stag.Path.Name "M");
    ]
    |}];
  expand {|.< struct let x = .~e.{y} end >.|};
  [%expect
    {| An antiquote of a struct quote takes no substitutions: write `.~e`, of a `Stag.Expr.t` |}];
  expand {|.< struct let q = .< struct module type S = sig end end >. end >.|};
  [%expect
    {|
    [
      .Stag.Toplevel.Let
        ("q",
         [],
         [],
         {`ty = .None; `mode = .None},
         .Stag.Expr.Struct_quote [
           .Stag.Toplevel.Module_type ("S", .Stag.Module_type.Sig []);
         ]);
    ]
    |}];
  expand
    {|.< struct let q = .< struct module M : sig end = struct end end >. end >.|};
  [%expect
    {|
    [
      .Stag.Toplevel.Let
        ("q",
         [],
         [],
         {`ty = .None; `mode = .None},
         .Stag.Expr.Struct_quote [
           .Stag.Toplevel.Sealed_module ("M", .Stag.Module_type.Sig [], []);
         ]);
    ]
    |}];
  expand {|.< struct let q = .< struct module M : sig end = N end >. end >.|};
  [%expect
    {|
    [
      .Stag.Toplevel.Let
        ("q",
         [],
         [],
         {`ty = .None; `mode = .None},
         .Stag.Expr.Struct_quote [
           .Stag.Toplevel.Module_alias
             ("M", .Some (.Stag.Module_type.Sig []), .Stag.Path.Name "N");
         ]);
    ]
    |}];
  expand {|.< struct module type S = sig type t include .~extra end end >.|};
  [%expect
    {|
    let antiquote_0 : .list[.Stag.Module_type.Item.t] = extra in
    [
      .Stag.Toplevel.Module_type
        ("S",
         .Stag.Module_type.Sig (.Cons
           (.Box.make
              (.Stag.Module_type.Item.Type
                 {`name = "t"; `params = []; `kind = .Stag.Type_decl.Kind.Abstract},
               antiquote_0))));
    ]
    |}];
  let bounded_toplevel () =
    let loc = Loc.none in
    let bounded =
      Located.create
        ~loc
        (Syntax.Type_expr.Bounded
           ( Located.create
               ~loc
               (Syntax.Type_expr.Var "a" : Syntax.Type_expr.desc)
           , [ Located.create
                 ~loc
                 (Syntax.Type_expr.Bound.Presence_bound
                    { lower = Located.create ~loc "p"
                    ; upper = Located.create ~loc "q"
                    })
             ] ))
    in
    Located.create
      ~loc
      (Syntax.Toplevel.Let
         ( Located.create ~loc "x"
         , []
         , []
         , { ty = Some bounded; mode = None }
         , Located.create ~loc (Syntax.Expr.Lit Unit) ))
  in
  let check_ast toplevels =
    match Struct_quote.expand toplevels ~loc:Loc.none with
    | Ok expr -> print_endline (Printer.expr ~width:80 expr)
    | Error (_, message) -> print_endline message
  in
  check_ast [ bounded_toplevel () ];
  [%expect
    {|
    [
      .Stag.Toplevel.Let
        ("x",
         [],
         [],
         {
           `ty =
             .Some (.Stag.Type_expr.Bounded
               (.Ptr.make
                  (.Stag.Type_expr.Var "a",
                   [
                     .Stag.Type_expr.Bound.Presence_bound
                       {`lower = "p"; `upper = "q"};
                   ])));
           `mode = .None;
         },
         .Stag.Expr.Lit .Stag.Lit.Unit);
    ]
    |}];
  check_ast
    [ Located.create
        ~loc:Loc.none
        (Syntax.Toplevel.Let
           ( Located.create ~loc:Loc.none "q"
           , []
           , []
           , Syntax.Annot.none
           , Located.create
               ~loc:Loc.none
               (Syntax.Expr.Struct_quote [ bounded_toplevel () ]) ))
    ];
  [%expect
    {|
    [
      .Stag.Toplevel.Let
        ("q",
         [],
         [],
         {`ty = .None; `mode = .None},
         .Stag.Expr.Struct_quote [
           .Stag.Toplevel.Let
             ("x",
              [],
              [],
              {
                `ty =
                  .Some (.Stag.Type_expr.Bounded
                    (.Ptr.make
                       (.Stag.Type_expr.Var "a",
                        [
                          .Stag.Type_expr.Bound.Presence_bound
                            {`lower = "p"; `upper = "q"};
                        ])));
                `mode = .None;
              },
              .Stag.Expr.Lit .Stag.Lit.Unit);
         ]);
    ]
    |}]
;;

let%expect_test "struct quote parse error bails cleanly" =
  let program, errors =
    Parser.program_recovering
      ~file:"t.stag"
      {|let q = .< struct let x = ) end >.|}
  in
  List.iter errors ~f:(fun error ->
    print_endline (Parser.Error.to_string error));
  (match program with
   | [ { txt = Let (_, _, _, _, { txt = Struct_quote toplevels; loc }); _ } ] ->
     (match Struct_quote.expand toplevels ~loc with
      | Ok expr -> print_endline (Printer.expr ~width:80 expr)
      | Error (_, message) -> print_endline message)
   | _ -> print_endline "unexpected");
  [%expect
    {|
    t.stag:1:26-27: expected an expression, found `)`
    <error>
    |}]
;;

let%expect_test "antiquote binding hygiene" =
  (* A real variable reference named [antiquote_0] bumps the prefix. *)
  expand {|.< struct let a = .~x let b = .~antiquote_0 end >.|};
  [%expect
    {|
    let antiquote__0 : .Stag.Expr.t = x in
    let antiquote__1 : .Stag.Expr.t = antiquote_0 in
    [
      .Stag.Toplevel.Let ("a", [], [], {`ty = .None; `mode = .None}, antiquote__0);
      .Stag.Toplevel.Let ("b", [], [], {`ty = .None; `mode = .None}, antiquote__1);
    ]
    |}];
  (* A string literal containing "antiquote_0" does not collide. *)
  expand {|.< struct let a = .~"antiquote_0" let b = .~y end >.|};
  [%expect
    {|
    let antiquote_0 : .Stag.Expr.t = "antiquote_0" in
    let antiquote_1 : .Stag.Expr.t = y in
    [
      .Stag.Toplevel.Let ("a", [], [], {`ty = .None; `mode = .None}, antiquote_0);
      .Stag.Toplevel.Let ("b", [], [], {`ty = .None; `mode = .None}, antiquote_1);
    ]
    |}];
  (* Shorthand splice substitution and [forget] count as value references. *)
  expand {|.< struct let a = .~x let b = .~(f .< .~c.{antiquote_0} >.) end >.|};
  [%expect
    {|
    let antiquote__0 : .Stag.Expr.t = x in
    let antiquote__1 : .Stag.Expr.t = f .< .~c.{antiquote_0} >. in
    [
      .Stag.Toplevel.Let ("a", [], [], {`ty = .None; `mode = .None}, antiquote__0);
      .Stag.Toplevel.Let ("b", [], [], {`ty = .None; `mode = .None}, antiquote__1);
    ]
    |}];
  expand {|.< struct let a = .~x let b = .~(forget antiquote_0 in y) end >.|};
  [%expect
    {|
    let antiquote__0 : .Stag.Expr.t = x in
    let antiquote__1 : .Stag.Expr.t = forget antiquote_0 in y in
    [
      .Stag.Toplevel.Let ("a", [], [], {`ty = .None; `mode = .None}, antiquote__0);
      .Stag.Toplevel.Let ("b", [], [], {`ty = .None; `mode = .None}, antiquote__1);
    ]
    |}]
;;
