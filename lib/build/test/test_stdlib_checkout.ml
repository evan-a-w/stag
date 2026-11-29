open! Import
open Stag_build

let%expect_test "finding checkouts and their sources" =
  Helpers.with_dir
    [ "stag/stag-stdlib", ""
    ; "stag/stdlib/prelude/prelude.stag", "let x = 1\n"
    ; "stag/stdlib/core/b.stag", "let b = 1\n"
    ; "stag/stdlib/core/a.stag", "let a = 1\n"
    ; "stag/stdlib/core/notes.txt", ""
    ; "stag/stdlib/core/sub/c.stag", ""
    ; "stag/tests/t.stag", ""
    ; "stag/_build/default/stag-stdlib", ""
    ; "other/stdlib/core/a.stag", ""
    ; "other/stdlib/prelude/prelude.stag", ""
    ]
    ~f:(fun root ->
      let root = Filename_unix.realpath root in
      let show path checkout =
        printf
          "%s: %s\n"
          path
          (match checkout with
           | None -> "none"
           | Some checkout ->
             String.chop_prefix_exn (Stdlib_checkout.root checkout) ~prefix:root)
      in
      List.iter
        [ "stag/stdlib/prelude/prelude.stag"
        ; "stag/stdlib/core/a.stag"
        ; "stag/stdlib/core/sub/c.stag"
        ; "stag/tests/t.stag"
        ; "stag/prelude/prelude.stag"
        ; "stag/core/a.stag"
        ; "stag/stdlib/prelude.stag"
        ; "other/stdlib/core/a.stag"
        ; "other/stdlib/prelude/prelude.stag"
        ]
        ~f:(fun path -> show path (Stdlib_checkout.of_source (root ^/ path)));
      [%expect
        {|
        stag/stdlib/prelude/prelude.stag: /stag
        stag/stdlib/core/a.stag: /stag
        stag/stdlib/core/sub/c.stag: none
        stag/tests/t.stag: none
        stag/prelude/prelude.stag: none
        stag/core/a.stag: none
        stag/stdlib/prelude.stag: none
        other/stdlib/core/a.stag: none
        other/stdlib/prelude/prelude.stag: none
        |}];
      List.iter
        [ "stag/tests"; "stag"; "other/stdlib/core"; "stag/_build/default/bin" ]
        ~f:(fun dir -> show dir (Stdlib_checkout.find (root ^/ dir)));
      List.iter
        [ "stag/_build/default/bin/stag"; "stag/bin/stag"; "other/bin/stag" ]
        ~f:(fun exe -> show exe (Stdlib_checkout.of_executable (root ^/ exe)));
      [%expect
        {|
        stag/tests: /stag
        stag: /stag
        other/stdlib/core: none
        stag/_build/default/bin: none
        stag/_build/default/bin/stag: /stag
        stag/bin/stag: /stag
        other/bin/stag: none
        |}];
      let checkout = Option.value_exn (Stdlib_checkout.find (root ^/ "stag")) in
      let relative (file : Stag_syntax.Source_file.t) =
        String.chop_prefix_exn file.path ~prefix:(root ^ "/"), file.contents
      in
      (match
         Stdlib_checkout.sources checkout ~contents:(fun path ->
           Option.some_if
             (String.is_suffix path ~suffix:"/a.stag")
             "let a = 2\n")
       with
       | Error diagnostic -> print_s [%sexp (diagnostic : Diagnostic.t)]
       | Ok { prelude; core } ->
         print_s
           [%sexp
             (relative prelude : string * string)
             , (List.map core ~f:relative : (string * string) list)]);
      [%expect
        {|
        ((stag/stdlib/prelude/prelude.stag "let x = 1\n")
         ((stag/stdlib/core/a.stag "let a = 2\n")
          (stag/stdlib/core/b.stag "let b = 1\n")))
        |}])
;;

let%expect_test "_build directories, nested ones, and symlinks" =
  Helpers.with_dir
    [ "stag/stag-stdlib", ""
    ; "stag/stdlib/core/a.stag", ""
    ; "stag/_build/default/stag-stdlib", ""
    ; "stag/_build/default/stdlib/core/a.stag", ""
    ; "outer/_build/default/stag/stag-stdlib", ""
    ; "outer/_build/default/stag/stdlib/core/a.stag", ""
    ; "outer/_build/default/stag/_build/default/bin/stag", ""
    ; "outer/stag-stdlib", ""
    ]
    ~f:(fun root ->
      let root = Filename_unix.realpath root in
      Core_unix.symlink ~target:(root ^/ "stag") ~link_name:(root ^/ "link");
      let show path checkout =
        printf
          "%s: %s\n"
          path
          (match checkout with
           | None -> "none"
           | Some checkout ->
             String.chop_prefix_exn (Stdlib_checkout.root checkout) ~prefix:root)
      in
      List.iter
        [ "stag/_build/default/stdlib/core/a.stag"
        ; "outer/_build/default/stag/stdlib/core/a.stag"
        ; "link/stdlib/core/a.stag"
        ]
        ~f:(fun path -> show path (Stdlib_checkout.of_source (root ^/ path)));
      show
        "outer/_build/default/stag/_build/default/bin/stag"
        (Stdlib_checkout.of_executable
           (root ^/ "outer/_build/default/stag/_build/default/bin/stag"));
      [%expect
        {|
        stag/_build/default/stdlib/core/a.stag: none
        outer/_build/default/stag/stdlib/core/a.stag: none
        link/stdlib/core/a.stag: /stag
        outer/_build/default/stag/_build/default/bin/stag: /outer/_build/default/stag
        |}])
;;

let%expect_test "core files that are not modules" =
  Helpers.with_dir
    [ "stag/stag-stdlib", ""
    ; "stag/stdlib/prelude/prelude.stag", ""
    ; "stag/stdlib/core/bad-name.stag", "let x = 1\n"
    ]
    ~f:(fun root ->
      let checkout = Option.value_exn (Stdlib_checkout.find (root ^/ "stag")) in
      let print result =
        match result with
        | Ok _ -> print_endline "ok"
        | Error diagnostic ->
          print_string
            (Diagnostic.to_string_hum
               (Diagnostic.relocate diagnostic ~f:(fun loc ->
                  { loc with
                    file =
                      Stag_common.Loc.File.of_string
                        (String.chop_prefix_exn
                           (Stag_common.Loc.file_name loc)
                           ~prefix:(Stdlib_checkout.root checkout ^ "/"))
                  })))
      in
      print (Stdlib_checkout.prelude checkout);
      [%expect
        {|
        File "stdlib/core/bad-name.stag":
        Error: bad-name.stag is not a valid module file name: it should be a letter followed by letters, digits, _ and ', then .stag
        |}];
      Out_channel.write_all
        (root ^/ "stag/stdlib/core/bad-name.stag")
        ~data:"let x =\n";
      Core_unix.rename
        ~src:(root ^/ "stag/stdlib/core/bad-name.stag")
        ~dst:(root ^/ "stag/stdlib/core/good.stag");
      print (Stdlib_checkout.prelude checkout);
      [%expect
        {|
        File "stdlib/core/good.stag", line 2, characters 0-0:
        Error: Expected an expression, found end of file
        |}])
;;

let%expect_test "the signature of a source of the prelude" =
  Helpers.with_dir
    [ "stag/stag-stdlib", ""
    ; "stag/stdlib/prelude/prelude.stag", "type t = A\nlet x = A\n"
    ; "stag/stdlib/core/a.stag", "let a = x\nmodule M = struct type u = B end\n"
    ; "stag/stdlib/core/b.stag", "let b = Prim.Int.add 1 2\nlet c = A.a\n"
    ]
    ~f:(fun root ->
      let root = Filename_unix.realpath root in
      let checkout = Option.value_exn (Stdlib_checkout.find (root ^/ "stag")) in
      match
        Stdlib_checkout.prelude checkout
        |> Result.ok
        |> Option.value_exn
        |> Pipeline.check_prelude ~limits:Limits.unlimited
        |> Pipeline.Checked.to_result
      with
      | Error diagnostics -> print_s [%sexp (diagnostics : Diagnostic.t list)]
      | Ok driver ->
        let signature = (Driver.checked driver).signature in
        List.iter
          [ "stag/stdlib/prelude/prelude.stag"
          ; "stag/stdlib/core/a.stag"
          ; "stag/stdlib/core/b.stag"
          ; "stag/stdlib/core/c.stag"
          ]
          ~f:(fun path ->
            printf "%s:\n" path;
            match
              Stdlib_checkout.signature_of_source
                checkout
                signature
                (root ^/ path)
            with
            | Ok signature ->
              print_string (Signature.to_string_hum ~of_prelude:true signature)
            | Error diagnostic -> print_s [%sexp (diagnostic : Diagnostic.t)]);
        [%expect
          {|
          stag/stdlib/prelude/prelude.stag:
          type t = A
          val x : t
          stag/stdlib/core/a.stag:
          module Core : sig
            module A : sig
              val a : t
              module M : sig
                type u = B
              end
            end
          end
          stag/stdlib/core/b.stag:
          module Core : sig
            module B : sig
              val b : int
              val c : t
            end
          end
          stag/stdlib/core/c.stag:
          module Core : sig end
          |}])
;;
