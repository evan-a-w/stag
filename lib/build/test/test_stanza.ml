open! Import
open Stag_build

let parse contents =
  match Stanza.parse ~path:"dir/stag" contents with
  | Ok stanza -> print_s [%sexp (stanza : Stanza.t option)]
  | Error diagnostics ->
    List.iter diagnostics ~f:(fun diagnostic ->
      print_string
        (Diagnostic.to_string_hum ~contents:(fun _ -> Some contents) diagnostic))
;;

let%expect_test "stanzas" =
  parse "(library (name foo) (libraries bar baz))";
  [%expect
    {|
    (((kind Library) (name (foo @ dir/stag:1:15-18))
      (libraries ((bar @ dir/stag:1:31-34) (baz @ dir/stag:1:35-38)))
      (compile_time_c_calls false) (runtime_codegen false) (compiled_only false)
      (js_externals ()) (loc dir/stag:1:0-40)))
    |}];
  parse {|; a comment
(executable
 (name main) #;(ignored)
 (libraries foo))|};
  [%expect
    {|
    (((kind Executable) (name (main @ dir/stag:3:7-11))
      (libraries ((foo @ dir/stag:4:12-15))) (compile_time_c_calls false)
      (runtime_codegen false) (compiled_only false) (js_externals ())
      (loc dir/stag:2:0-4:17)))
    |}];
  parse "(test (name foo_test2))";
  [%expect
    {|
    (((kind Test) (name (foo_test2 @ dir/stag:1:12-21)) (libraries ())
      (compile_time_c_calls false) (runtime_codegen false) (compiled_only false)
      (js_externals ()) (loc dir/stag:1:0-23)))
    |}];
  parse "(library (libraries) (name foo))";
  [%expect
    {|
    (((kind Library) (name (foo @ dir/stag:1:27-30)) (libraries ())
      (compile_time_c_calls false) (runtime_codegen false) (compiled_only false)
      (js_externals ()) (loc dir/stag:1:0-32)))
    |}]
;;

let%expect_test "no stanza" =
  parse "";
  parse "; just a comment\n";
  [%expect {|
    ()
    ()
    |}]
;;

let%expect_test "syntax errors" =
  parse "(library (name foo)";
  [%expect
    {|
    File "dir/stag", line 1, characters 19-19:
    1 | (library (name foo)
                           ^
    Error: Unclosed parentheses at end of input
    |}];
  parse "(library (name \"foo)";
  [%expect
    {|
    File "dir/stag", line 1, characters 20-20:
    1 | (library (name "foo)
                            ^
    Error: Unterminated quoted string
    |}]
;;

let%expect_test "invalid stanzas" =
  parse "library";
  [%expect
    {|
    File "dir/stag", line 1, characters 0-7:
    1 | library
        ^^^^^^^
    Error: Expected a stanza: (library ...), (executable ...) or (test ...)
    |}];
  parse "()";
  [%expect
    {|
    File "dir/stag", line 1, characters 0-2:
    1 | ()
        ^^
    Error: Expected a stanza: (library ...), (executable ...) or (test ...)
    |}];
  parse "(rule (name foo))";
  [%expect
    {|
    File "dir/stag", line 1, characters 1-5:
    1 | (rule (name foo))
         ^^^^
    Error: Unknown stanza rule: expected library, executable or test
    |}];
  parse "(library (name a))\n(library (name b))\n(test (name c))";
  [%expect
    {|
    File "dir/stag", line 2, characters 0-18:
    2 | (library (name b))
        ^^^^^^^^^^^^^^^^^^
    Error: A stag file has at most one stanza; put the others in their own directories
    File "dir/stag", line 3, characters 0-15:
    3 | (test (name c))
        ^^^^^^^^^^^^^^^
    Error: A stag file has at most one stanza; put the others in their own directories
    |}]
;;

let%expect_test "invalid fields" =
  parse "(library (libraries foo))";
  [%expect
    {|
    File "dir/stag", line 1, characters 0-25:
    1 | (library (libraries foo))
        ^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The library stanza has no name: add (name ...)
    |}];
  parse "(executable (name foo) (modes byte) name () ((x)))";
  [%expect
    {|
    File "dir/stag", line 1, characters 24-29:
    1 | (executable (name foo) (modes byte) name () ((x)))
                                ^^^^^
    Error: Unknown field modes: expected name, libraries, compile_time_c_calls, runtime_codegen, compiled_only or js_externals
    File "dir/stag", line 1, characters 36-40:
    1 | (executable (name foo) (modes byte) name () ((x)))
                                            ^^^^
    Error: Expected a field: (name ...), (libraries ...), (compile_time_c_calls), (runtime_codegen), (compiled_only) or (js_externals ...)
    File "dir/stag", line 1, characters 41-43:
    1 | (executable (name foo) (modes byte) name () ((x)))
                                                 ^^
    Error: Expected a field: (name ...), (libraries ...), (compile_time_c_calls), (runtime_codegen), (compiled_only) or (js_externals ...)
    File "dir/stag", line 1, characters 44-49:
    1 | (executable (name foo) (modes byte) name () ((x)))
                                                    ^^^^^
    Error: Expected a field: (name ...), (libraries ...), (compile_time_c_calls), (runtime_codegen), (compiled_only) or (js_externals ...)
    |}];
  parse "(library (name foo) (name bar) (libraries) (libraries x))";
  [%expect
    {|
    File "dir/stag", line 1, characters 21-25:
    1 | (library (name foo) (name bar) (libraries) (libraries x))
                             ^^^^
    Error: The field name is given more than once
    File "dir/stag", line 1, characters 44-53:
    1 | (library (name foo) (name bar) (libraries) (libraries x))
                                                    ^^^^^^^^^
    Error: The field libraries is given more than once
    |}];
  parse "(library (name))";
  parse "(library (name a b))";
  parse "(library (name (a)))";
  [%expect
    {|
    File "dir/stag", line 1, characters 9-15:
    1 | (library (name))
                 ^^^^^^
    Error: The field name expects one name, eg. (name foo)
    File "dir/stag", line 1, characters 9-19:
    1 | (library (name a b))
                 ^^^^^^^^^^
    Error: The field name expects one name, eg. (name foo)
    File "dir/stag", line 1, characters 15-18:
    1 | (library (name (a)))
                       ^^^
    Error: Expected a library name
    |}]
;;

let%expect_test "invalid names" =
  parse "(test (name Foo))";
  parse "(library (name foo-bar) (libraries 1x (y) ok ok))";
  [%expect
    {|
    File "dir/stag", line 1, characters 12-15:
    1 | (test (name Foo))
                    ^^^
    Error: Invalid test name Foo: it should be a lowercase letter followed by letters, digits and _
    File "dir/stag", line 1, characters 15-22:
    1 | (library (name foo-bar) (libraries 1x (y) ok ok))
                       ^^^^^^^
    Error: Invalid library name foo-bar: it should be a lowercase letter followed by letters, digits and _
    File "dir/stag", line 1, characters 35-37:
    1 | (library (name foo-bar) (libraries 1x (y) ok ok))
                                           ^^
    Error: Invalid library name 1x: it should be a lowercase letter followed by letters, digits and _
    File "dir/stag", line 1, characters 38-41:
    1 | (library (name foo-bar) (libraries 1x (y) ok ok))
                                              ^^^
    Error: Expected a library name
    File "dir/stag", line 1, characters 45-47:
    1 | (library (name foo-bar) (libraries 1x (y) ok ok))
                                                     ^^
    Error: The library ok is listed more than once
    |}]
;;

let%expect_test "compile_time_c_calls" =
  parse "(library (name foo) (compile_time_c_calls))";
  [%expect
    {|
    (((kind Library) (name (foo @ dir/stag:1:15-18)) (libraries ())
      (compile_time_c_calls true) (runtime_codegen false) (compiled_only false)
      (js_externals ()) (loc dir/stag:1:0-43)))
    |}];
  parse "(library (name foo) (compile_time_c_calls yes))";
  [%expect
    {|
    File "dir/stag", line 1, characters 20-46:
    1 | (library (name foo) (compile_time_c_calls yes))
                            ^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The field compile_time_c_calls takes no arguments: (compile_time_c_calls)
    |}];
  parse "(library (name foo) (compile_time_c_calls) (compile_time_c_calls))";
  [%expect
    {|
    File "dir/stag", line 1, characters 44-64:
    1 | (library (name foo) (compile_time_c_calls) (compile_time_c_calls))
                                                    ^^^^^^^^^^^^^^^^^^^^
    Error: The field compile_time_c_calls is given more than once
    |}]
;;

let%expect_test "compiled_only" =
  parse "(test (name sweeps) (compiled_only))";
  [%expect
    {|
    (((kind Test) (name (sweeps @ dir/stag:1:12-18)) (libraries ())
      (compile_time_c_calls false) (runtime_codegen false) (compiled_only true)
      (js_externals ()) (loc dir/stag:1:0-36)))
    |}];
  parse "(test (name sweeps) (compiled_only) (compiled_only))";
  [%expect
    {|
    File "dir/stag", line 1, characters 37-50:
    1 | (test (name sweeps) (compiled_only) (compiled_only))
                                             ^^^^^^^^^^^^^
    Error: The field compiled_only is given more than once
    |}];
  parse "(test (name sweeps) (compiled_only interpreted))";
  [%expect
    {|
    File "dir/stag", line 1, characters 20-47:
    1 | (test (name sweeps) (compiled_only interpreted))
                            ^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The field compiled_only takes no arguments: (compiled_only)
    |}]
;;

let%expect_test "js_externals" =
  parse "(library (name foo) (js_externals host.mjs ../shared/util.mjs))";
  [%expect
    {|
    (((kind Library) (name (foo @ dir/stag:1:15-18)) (libraries ())
      (compile_time_c_calls false) (runtime_codegen false) (compiled_only false)
      (js_externals
       ((host.mjs @ dir/stag:1:34-42) (../shared/util.mjs @ dir/stag:1:43-61)))
      (loc dir/stag:1:0-63)))
    |}];
  parse "(executable (name app) (js_externals \"my ext.mjs\" node:crypto))";
  [%expect
    {|
    (((kind Executable) (name (app @ dir/stag:1:18-21)) (libraries ())
      (compile_time_c_calls false) (runtime_codegen false) (compiled_only false)
      (js_externals
       (("my ext.mjs" @ dir/stag:1:37-49) (node:crypto @ dir/stag:1:50-61)))
      (loc dir/stag:1:0-63)))
    |}];
  parse "(library (name foo) (js_externals))";
  [%expect
    {|
    (((kind Library) (name (foo @ dir/stag:1:15-18)) (libraries ())
      (compile_time_c_calls false) (runtime_codegen false) (compiled_only false)
      (js_externals ()) (loc dir/stag:1:0-35)))
    |}];
  parse "(library (name foo) (js_externals (bad.mjs) \"\" a.mjs a.mjs))";
  [%expect
    {|
    File "dir/stag", line 1, characters 34-43:
    1 | (library (name foo) (js_externals (bad.mjs) "" a.mjs a.mjs))
                                          ^^^^^^^^^
    Error: Expected a JS external path or specifier
    File "dir/stag", line 1, characters 44-46:
    1 | (library (name foo) (js_externals (bad.mjs) "" a.mjs a.mjs))
                                                    ^^
    Error: JS external path cannot be empty
    File "dir/stag", line 1, characters 53-58:
    1 | (library (name foo) (js_externals (bad.mjs) "" a.mjs a.mjs))
                                                             ^^^^^
    Error: The JS external a.mjs is listed more than once
    |}];
  parse "(library (name foo) (js_externals a.mjs) (js_externals b.mjs))";
  [%expect
    {|
    File "dir/stag", line 1, characters 42-54:
    1 | (library (name foo) (js_externals a.mjs) (js_externals b.mjs))
                                                  ^^^^^^^^^^^^
    Error: The field js_externals is given more than once
    |}]
;;
