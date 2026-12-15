open! Import
open Syntax

let relocate_printed program =
  let printed = Printer.program program in
  match Parser.program ~file:"t.stag" printed with
  | Error error -> Error (Parser.Error.to_string error)
  | Ok written ->
    (match Relocate.toplevels ~written program with
     | None -> Error ("not relocated:\n" ^ printed)
     | Some relocated ->
       if [%equal: Sexp.t]
            (Round_trip.without_resolved [%sexp (relocated : Program.t)])
            (Round_trip.without_resolved [%sexp (written : Program.t)])
       then Ok ()
       else Error ("relocated differs:\n" ^ printed))
;;

let%expect_test "random programs relocate to themselves printed and parsed" =
  let random = Random.State.make [| 2 |] in
  let failures =
    List.init 3000 ~f:(fun size ->
      let gen = { Gen.random; size = size % 60; deep = false } in
      relocate_printed (List.init 3 ~f:(fun _ -> Gen.toplevel gen)))
    |> List.filter_map ~f:Result.error
  in
  print_s [%sexp (List.take failures 3 : string list)];
  [%expect {| () |}]
;;

let parse source =
  match Parser.program ~file:"t.stag" source with
  | Ok program -> program
  | Error error -> failwith (Parser.Error.to_string error)
;;

let show ~written generated =
  print_s
    [%sexp
      (Relocate.toplevels ~written:(parse written) (parse generated)
       : Program.t option)]
;;

let%expect_test "relocating" =
  show ~written:"let x =\n  f   (y)" "let x = f y";
  [%expect
    {|
    ((((Let (x @ t.stag:1:4-5) () () ()
        ((App ((Var f ()) @ t.stag:2:2-3) ((Var y ()) @ t.stag:2:6-9)) @
         t.stag:2:2-9))
       @ t.stag:1:0-2:9)))
    |}];
  show ~written:"let x = f y" "let x = f z";
  [%expect {| () |}];
  show ~written:"let x = 1 let y = 2" "let x = 1";
  [%expect {| () |}];
  let resolved =
    match parse "type u = t" with
    | [ ({ txt =
             Type
               ({ kind = Alias ({ txt = Con (path, []); _ } as ty); _ } as decl)
         ; _
         } as toplevel)
      ] ->
      [ { toplevel with
          txt =
            Toplevel.Type
              { decl with
                kind =
                  Alias
                    { ty with
                      txt =
                        Con
                          ( { path with
                              txt =
                                Decl_path.resolved
                                  (Canonical_name.create
                                     (Module_path.of_names Program [ "M" ])
                                     "t")
                            }
                          , [] )
                    }
              }
        }
      ]
    | _ -> assert false
  in
  print_s
    [%sexp
      (Relocate.toplevels ~written:(parse "\ntype u = M.t") resolved
       : Program.t option)];
  [%expect
    {|
    ((((Type
        ((name (u @ t.stag:2:5-6)) (params ())
         (kind (Alias ((Con (<M.t> @ t.stag:2:9-12) ()) @ t.stag:2:9-12)))))
       @ t.stag:2:0-12)))
    |}];
  show
    ~written:"let f (x : string @ 'm0 ->\n  @('m1) string @ _ -> bool) = x"
    "let f (x : string @ 'm0 -> @('m1) string @ _ -> bool) = x";
  show
    ~written:"let f (x : string @ 'm0 -> @('m1) string @ _ -> bool) = x"
    "let f (x : string @ 'm0 -> @('m2) string @ _ -> bool) = x";
  [%expect
    {|
    ((((Let (f @ t.stag:1:4-5) ()
        (((x @ t.stag:1:7-8)
          ((ty
            ((Curried_arrow
              ((Moded ((Con (string @ t.stag:1:11-17) ()) @ t.stag:1:11-17)
                ((Var (Named m0)) @ t.stag:1:20-23))
               @ t.stag:1:11-23)
              ((Var (Named m1)) @ t.stag:2:4-7)
              ((Arrow
                ((Moded ((Con (string @ t.stag:2:9-15) ()) @ t.stag:2:9-15)
                  ((Var Anonymous) @ t.stag:2:18-19))
                 @ t.stag:2:9-19)
                ((Con (bool @ t.stag:2:23-27) ()) @ t.stag:2:23-27))
               @ t.stag:2:9-27))
             @ t.stag:1:11-2:27)))))
        () ((Var x ()) @ t.stag:2:31-32))
       @ t.stag:1:0-2:32)))
    ()
    |}]
;;

let%expect_test "Relocate.Preserve.sig_items handles deeply nested Apply in \
                 linear time"
  =
  let origin_item =
    match Parser.interface ~file:"t.stagi" "val x : int\n" with
    | Ok iface -> List.hd_exn (Interface.items iface)
    | Error err -> raise_s [%sexp (err : Parser.Error.t)]
  in
  let gen_val =
    Located.create
      ~loc:Loc.none
      (Module_type.Item.Val
         { name = Located.create ~loc:Loc.none "x"
         ; mut_ = false
         ; ty =
             Located.create
               ~loc:Loc.none
               (Type_expr.Con
                  ( Located.create
                      ~loc:Loc.none
                      (Decl_path.Path (Path.of_list_exn [ "int" ]))
                  , [] ))
         })
  in
  let macro =
    Located.create
      ~loc:Loc.none
      (Macro.Path
         (Located.create
            ~loc:Loc.none
            (Decl_path.Path (Path.of_list_exn [ "m" ]))))
  in
  let rec wrap n item =
    if n = 0
    then item
    else
      wrap
        (n - 1)
        (Located.create ~loc:Loc.none (Module_type.Item.Apply (macro, item)))
  in
  let deep = wrap 40 gen_val in
  let result = Relocate.preserve_sig_items ~origin:[ origin_item ] [ deep ] in
  let rec innermost (item : Module_type.Item.t) =
    match item.txt with
    | Apply (_, inner) -> innermost inner
    | _ -> item
  in
  let preserved = List.hd_exn result in
  let leaf = innermost preserved in
  let outer_loc = preserved.loc in
  let leaf_loc = leaf.loc in
  print_s [%message (outer_loc : Loc.t) (leaf_loc : Loc.t)];
  [%expect {| ((outer_loc t.stagi:1:0-11) (leaf_loc t.stagi:1:0-11)) |}]
;;
