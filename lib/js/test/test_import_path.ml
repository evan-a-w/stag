open! Import

let%expect_test "relative_specifier pure POSIX cases" =
  let show ~from_dir ~target =
    print_endline (Import_path.relative_specifier ~from_dir ~target)
  in
  show ~from_dir:"/a/b" ~target:"/a/b/ext.mjs";
  show ~from_dir:"/a/b" ~target:"/a/b/sub/ext.mjs";
  show ~from_dir:"/a/b/out" ~target:"/a/b/ext.mjs";
  show ~from_dir:"/a/b/out/deep" ~target:"/a/c/ext.mjs";
  show ~from_dir:"/a/b/../c" ~target:"/a/c/./sub/../ext.mjs";
  show ~from_dir:"/" ~target:"/ext.mjs";
  show ~from_dir:"/out" ~target:"/ext.mjs";
  [%expect
    {|
    ./ext.mjs
    ./sub/ext.mjs
    ../ext.mjs
    ../../../c/ext.mjs
    ./ext.mjs
    ./ext.mjs
    ../ext.mjs
    |}]
;;

let%expect_test "resolve_for_output: paths, URLs, pkg: and bare specifiers" =
  let show ~cwd ~base_dir ~output spec =
    print_endline
      (Import_path.resolve_for_output
         ~cwd
         ~canonicalize:false
         ~base_dir
         ~output
         spec)
  in
  (* Same dir, subdir output, parent dir output *)
  show ~cwd:"/work" ~base_dir:"/work" ~output:"a.mjs" "ext.mjs";
  show ~cwd:"/work" ~base_dir:"/work" ~output:"a.mjs" "./ext.mjs";
  show ~cwd:"/work" ~base_dir:"/work" ~output:"dist/a.mjs" "ext.mjs";
  show
    ~cwd:"/work"
    ~base_dir:"/work"
    ~output:"dist/nested/a.mjs"
    "../shared/ext.mjs";
  show ~cwd:"/work" ~base_dir:"/work" ~output:"a.mjs" "/opt/js/ext.mjs";
  (* Stanza base_dir distinct from cwd *)
  show ~cwd:"/work/app" ~base_dir:"/work/lib/host" ~output:"out.mjs" "host.mjs";
  show
    ~cwd:"/work/app"
    ~base_dir:"/work/lib/host"
    ~output:"../dist/out.mjs"
    "../shared/util.js";
  (* URL schemes preserved *)
  show ~cwd:"/work" ~base_dir:"/work" ~output:"a.mjs" "file:///tmp/ext.mjs";
  show ~cwd:"/work" ~base_dir:"/work" ~output:"a.mjs" "node:crypto";
  show
    ~cwd:"/work"
    ~base_dir:"/work"
    ~output:"a.mjs"
    "https://example.com/mod.mjs";
  (* Explicit pkg: prefix stripped *)
  show ~cwd:"/work" ~base_dir:"/work" ~output:"a.mjs" "pkg:lodash";
  show ~cwd:"/work" ~base_dir:"/work" ~output:"a.mjs" "pkg:@scope/pkg";
  show ~cwd:"/work" ~base_dir:"/work" ~output:"a.mjs" "pkg:highlight.js";
  (* Bare non-path specifiers preserved *)
  show ~cwd:"/work" ~base_dir:"/work" ~output:"a.mjs" "lodash";
  show ~cwd:"/work" ~base_dir:"/work" ~output:"a.mjs" "@scope/pkg";
  show ~cwd:"/work" ~base_dir:"/work" ~output:"a.mjs" "lodash/fp";
  [%expect
    {|
    ./ext.mjs
    ./ext.mjs
    ../ext.mjs
    ../../../shared/ext.mjs
    ../opt/js/ext.mjs
    ../lib/host/host.mjs
    ../lib/shared/util.js
    file:///tmp/ext.mjs
    node:crypto
    https://example.com/mod.mjs
    lodash
    @scope/pkg
    highlight.js
    lodash
    @scope/pkg
    lodash/fp
    |}]
;;

let%expect_test "resolve_for_output canonicalizes symlinked roots" =
  Test_helpers.with_temp_dir ~f:(fun dir ->
    let real_root = Filename.concat dir "real" in
    let link_root = Filename.concat dir "link" in
    Core_unix.mkdir real_root ~perm:0o755;
    Core_unix.mkdir (Filename.concat real_root "out") ~perm:0o755;
    Out_channel.write_all
      (Filename.concat real_root "ext.mjs")
      ~data:"export const x = 1;\n";
    Core_unix.symlink ~target:real_root ~link_name:link_root;
    (* Output via real path, extern via symlinked root *)
    let spec1 =
      Import_path.resolve_for_output
        ~cwd:link_root
        ~base_dir:link_root
        ~output:(Filename.concat real_root "out/app.mjs")
        "ext.mjs"
    in
    (* Output via symlinked root (nonexistent nested dir), extern via real path *)
    let spec2 =
      Import_path.resolve_for_output
        ~cwd:real_root
        ~base_dir:real_root
        ~output:(Filename.concat link_root "out/sub/app.mjs")
        "ext.mjs"
    in
    print_endline spec1;
    print_endline spec2);
  [%expect {|
    ../ext.mjs
    ../../ext.mjs
    |}]
;;

let%expect_test "percent-encoding URL-reserved chars in relative specifiers \
                 and Node import of # filename"
  =
  let show ~from_dir ~target =
    print_endline (Import_path.relative_specifier ~from_dir ~target)
  in
  show ~from_dir:"/a/b" ~target:"/a/b/mod#1.mjs";
  show ~from_dir:"/a/b" ~target:"/a/b/dir?q/file%20name.mjs";
  show ~from_dir:"/a/b/out" ~target:"/a/b/x#y?z%w.mjs";
  let spec =
    Import_path.relative_specifier
      ~from_dir:"/tmp/dir"
      ~target:"/tmp/dir/ext#1.mjs"
  in
  let res =
    Test_helpers.run_node
      ~extra_files:[ "ext#1.mjs", "export const msg = 'hash-ok';\n" ]
      (sprintf "import * as m from %S;\nconsole.log(m.msg);\n" spec)
  in
  print_s [%sexp (res : Test_helpers.Run_result.t)];
  [%expect
    {|
    ./mod%231.mjs
    ./dir%3Fq/file%2520name.mjs
    ../x%23y%3Fz%25w.mjs
    ((exit_code 0) (stdout "hash-ok\n") (stderr ""))
    |}]
;;

let%expect_test "percent-encoding non-ASCII UTF-8 paths and backslashes and \
                 importing via Node ESM"
  =
  let show ~from_dir ~target =
    print_endline (Import_path.relative_specifier ~from_dir ~target)
  in
  show ~from_dir:"/a/b" ~target:"/a/b/caf\xc3\xa9/ext.mjs";
  show ~from_dir:"/a/b" ~target:"/a/b/dir\\name/ext\\1.mjs";
  let utf8_spec =
    Import_path.relative_specifier
      ~from_dir:"/tmp/dir"
      ~target:"/tmp/dir/caf\xc3\xa9/ext.mjs"
  in
  let res =
    Test_helpers.run_js
      ~extern_imports:[ utf8_spec ]
      ~extra_files:
        [ "caf\xc3\xa9/ext.mjs", "export const utf8Msg = \"cafe-ok\";\n" ]
      {|
external utf8_msg : string = "utf8Msg" [@@js]
let _ = print_endline utf8_msg
|}
  in
  print_s [%sexp (res : Test_helpers.Run_result.t)];
  (* Backslash is percent-encoded as %5C so WHATWG URL parsing does not silently
     rewrite it to '/' and load an unrelated file in a subdirectory. *)
  let bs_spec =
    Import_path.relative_specifier
      ~from_dir:"/tmp/dir"
      ~target:"/tmp/dir/dir\\ext.mjs"
  in
  let bs_res =
    Test_helpers.run_js
      ~extern_imports:[ bs_spec ]
      ~extra_files:[ "dir/ext.mjs", "export const x = \"wrong-file\";\n" ]
      {|
external x : string = "x" [@@js]
let _ = print_endline x
|}
  in
  printf
    "bs_rejected=%b has_invalid_specifier=%b\n"
    (bs_res.exit_code <> 0)
    (String.is_substring
       bs_res.stderr
       ~substring:"ERR_INVALID_MODULE_SPECIFIER");
  [%expect
    {|
    ./caf%C3%A9/ext.mjs
    ./dir%5Cname/ext%5C1.mjs
    ((exit_code 0) (stdout "cafe-ok\n") (stderr ""))
    bs_rejected=true has_invalid_specifier=true
    |}]
;;
