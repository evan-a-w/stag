open! Import

let%expect_test "Cli_flags.normalize_subcommand_flags" =
  let flags : Stag_build.Cli_flags.Value_flag.t list =
    Stag_build.Cli_flags.shared_compile_value_flags
    @ [ { name = "--emit-llvm"
        ; aliases = [ "-emit-llvm" ]
        ; allow_equals = true
        }
      ; { name = "--runtime"; aliases = [ "-runtime" ]; allow_equals = true }
      ]
  in
  let show argv =
    let out =
      Stag_build.Cli_flags.normalize_subcommand_flags
        ~subcommand:"compile"
        ~value_flags:flags
        argv
    in
    print_s [%sexp (out : string list)]
  in
  show
    [ "stag"
    ; "compile"
    ; "--target=js"
    ; "-js-extern=a.mjs"
    ; "--emit-llvm=out.ll"
    ; "-runtime=stag"
    ; "-o"
    ; "--target=literal_filename"
    ; "foo.stag"
    ];
  (* Stops at -- *)
  show
    [ "stag"
    ; "compile"
    ; "--target=js"
    ; "--"
    ; "--target=not_split"
    ; "--emit-llvm=not_split"
    ];
  (* Non-matching subcommand untouched *)
  show [ "stag"; "run"; "--target=js"; "foo.stag" ];
  [%expect
    {|
    (stag compile --target js --js-extern a.mjs --emit-llvm out.ll --runtime stag
     -o --target=literal_filename foo.stag)
    (stag compile --target js -- --target=not_split --emit-llvm=not_split)
    (stag run --target=js foo.stag)
    |}]
;;
