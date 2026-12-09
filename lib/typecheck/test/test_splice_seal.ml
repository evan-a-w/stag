open! Import
module Fresh = Stag_types.Fresh
module Unify = Stag_types.Unify
module Splice_seal = Stag_typecheck.Splice_seal
module Typecheck_error = Stag_typecheck.Typecheck_error
module Undo = Stag_mode.Private.Undo

(* A row sealed at a splice where [zz] would be bound, and an entry of [zz]
   reaching it in [f]: what is judged when the check ends. *)
let seal_then ~f =
  let fresh = Fresh.create () in
  let late = Splice_seal.Late.create () in
  let rest = Type.RVar (Fresh.var fresh ~rank:1) in
  let entry =
    Type.RExtend
      ("zz", Present, Absent, None, Type.int, RVar (Fresh.var fresh ~rank:1))
  in
  Splice_seal.Late.within late ~f:(fun () ->
    Splice_seal.seal
      late
      rest
      (Splice_seal.Site.create
         ~error:(fun name ->
           Option.some_if
             (String.equal name "zz")
             (Typecheck_error.create ~loc:Loc.none (Captured_late name)))
         ~report:(fun error -> print_s [%sexp (error : Typecheck_error.t)]));
    f (fun () -> Unify.unify_row fresh ~row1:rest ~row2:entry))
;;

let%expect_test "a recorded entry is judged when the check ends" =
  seal_then ~f:(fun unify ->
    print_s [%sexp (Result.is_ok (unify ()) : bool)];
    print_endline "(check ends)");
  [%expect {|
    true
    (check ends)
    (Captured_late zz)
    |}]
;;

let%expect_test "an entry recorded by a unification that is undone is not \
                 judged"
  =
  seal_then ~f:(fun unify ->
    let undone : (unit, string) Result.t =
      Undo.atomically (fun () ->
        print_s [%sexp (Result.is_ok (unify ()) : bool)];
        Error "rolled back")
    in
    print_s [%sexp (undone : (unit, string) Result.t)]);
  [%expect {|
    true
    (Error "rolled back")
    |}]
;;

let%expect_test "an entry recorded in a nested check is judged when the \
                 outermost ends"
  =
  let fresh = Fresh.create () in
  let late = Splice_seal.Late.create () in
  Splice_seal.Late.within late ~f:(fun () ->
    Splice_seal.Late.within late ~f:(fun () ->
      Splice_seal.Late.add
        late
        (PVar (Fresh.var fresh ~rank:1))
        ~check:(fun () -> print_endline "judged"));
    print_endline "(nested check ended)");
  [%expect {|
    (nested check ended)
    judged
    |}];
  print_s
    [%sexp
      (Or_error.try_with (fun () ->
         Splice_seal.Late.add late Present ~check:(fun () ->
           print_endline "judged"))
       : unit Or_error.t)];
  [%expect
    {| (Error "Splice_seal.Late.add: an entry arrived outside checks") |}]
;;

(* Two rests sealed at the same splice, unified, so [zz] reaches the site twice:
   reported once per check, and again in a later check. *)
let%expect_test "a name reaching a site is reported once per check" =
  let fresh = Fresh.create () in
  let late = Splice_seal.Late.create () in
  let site =
    Splice_seal.Site.create
      ~error:(fun name ->
        print_endline [%string "(judging %{name})"];
        Some (Typecheck_error.create ~loc:Loc.none (Captured_late name)))
      ~report:(fun error -> print_s [%sexp (error : Typecheck_error.t)])
  in
  let check () =
    Splice_seal.Late.within late ~f:(fun () ->
      let rest1 = Type.RVar (Fresh.var fresh ~rank:1) in
      let rest2 = Type.RVar (Fresh.var fresh ~rank:1) in
      Splice_seal.seal late rest1 site;
      Splice_seal.seal late rest2 site;
      let unify row1 row2 =
        print_s
          [%sexp (Result.is_ok (Unify.unify_row fresh ~row1 ~row2) : bool)]
      in
      unify rest1 rest2;
      unify
        rest1
        (RExtend
           ( "zz"
           , Present
           , Absent
           , None
           , Type.int
           , RVar (Fresh.var fresh ~rank:1) ));
      print_endline "(check ends)")
  in
  check ();
  check ();
  [%expect
    {|
    true
    true
    (check ends)
    (judging zz)
    (Captured_late zz)
    true
    true
    (check ends)
    (judging zz)
    (Captured_late zz)
    |}]
;;
