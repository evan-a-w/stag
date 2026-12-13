open! Import

let parse_and_format source =
  match Parser.program ~file:"test.stag" source with
  | Error error -> print_s [%message "parse error" (error : Parser.Error.t)]
  | Ok program ->
    print_s [%sexp (program : Syntax.Program.t)];
    let printed = Printer.program program in
    print_endline "--- printed ---";
    print_endline printed;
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
       print_string formatted)
;;

let%expect_test "package types" =
  parse_and_format
    {|
type t = (module S)
type u = (module A.S with type t = int)
type v = (module sig type t val show : t -> string end) -> list[(module S)]
|};
  [%expect
    {|
    (((Type
       ((name (t @ test.stag:2:5-6)) (params ())
        (kind
         (Alias ((Package ((Path S) @ test.stag:2:17-18)) @ test.stag:2:9-19)))))
      @ test.stag:2:0-19)
     ((Type
       ((name (u @ test.stag:3:5-6)) (params ())
        (kind
         (Alias
          ((Package
            ((With ((Path A.S) @ test.stag:3:17-20)
              (With_type ()
               ((name (t @ test.stag:3:31-32)) (params ())
                (kind
                 (Alias ((Con (int @ test.stag:3:35-38) ()) @ test.stag:3:35-38))))))
             @ test.stag:3:17-38))
           @ test.stag:3:9-39)))))
      @ test.stag:3:0-39)
     ((Type
       ((name (v @ test.stag:4:5-6)) (params ())
        (kind
         (Alias
          ((Arrow
            ((Package
              ((Sig
                (((Type
                   ((name (t @ test.stag:4:26-27)) (params ()) (kind Abstract)))
                  @ test.stag:4:21-27)
                 ((Val (name (show @ test.stag:4:32-36))
                   (ty
                    ((Arrow
                      ((Con (t @ test.stag:4:39-40) ()) @ test.stag:4:39-40)
                      ((Con (string @ test.stag:4:44-50) ()) @ test.stag:4:44-50))
                     @ test.stag:4:39-50)))
                  @ test.stag:4:28-50)))
               @ test.stag:4:17-54))
             @ test.stag:4:9-55)
            ((Con (list @ test.stag:4:59-63)
              ((Ty
                ((Package ((Path S) @ test.stag:4:72-73)) @ test.stag:4:64-74))))
             @ test.stag:4:59-75))
           @ test.stag:4:9-75)))))
      @ test.stag:4:0-75))
    --- printed ---
    type t = (module S)
    type u = (module A.S with type t = int)

    type v =
      (module sig
                type t
                val show : t -> string
              end) ->
      list[(module S)]

    --- formatted ---
    type t = (module S)
    type u = (module A.S with type t = int)

    type v =
      (module sig
                type t
                val show : t -> string
              end) ->
      list[(module S)]
    |}]
;;

let%expect_test "pack expressions" =
  parse_and_format
    {|
let p1 = (module M : S)
let p2 = (module M)
let p3 = (module struct type t = int let x = 1 end : S)
let p4 = (module F (A) : S)
let p5 = (module F (struct let x = 1 end) (val p1 : S) : T)
let p6 = (module (M : S))
|};
  [%expect
    {|
    (((Let (p1 @ test.stag:2:4-6) () () ()
       ((Pack ((Path (M @ test.stag:2:17-18)) @ test.stag:2:17-18)
         (((Path S) @ test.stag:2:21-22)))
        @ test.stag:2:9-23))
      @ test.stag:2:0-23)
     ((Let (p2 @ test.stag:3:4-6) () () ()
       ((Pack ((Path (M @ test.stag:3:17-18)) @ test.stag:3:17-18) ()) @
        test.stag:3:9-19))
      @ test.stag:3:0-19)
     ((Let (p3 @ test.stag:4:4-6) () () ()
       ((Pack
         ((Struct
           (((Type
              ((name (t @ test.stag:4:29-30)) (params ())
               (kind
                (Alias ((Con (int @ test.stag:4:33-36) ()) @ test.stag:4:33-36)))))
             @ test.stag:4:24-36)
            ((Let (x @ test.stag:4:41-42) () () ()
              ((Lit (Int 1)) @ test.stag:4:45-46))
             @ test.stag:4:37-46)))
          @ test.stag:4:17-50)
         (((Path S) @ test.stag:4:53-54)))
        @ test.stag:4:9-55))
      @ test.stag:4:0-55)
     ((Let (p4 @ test.stag:5:4-6) () () ()
       ((Pack
         ((Apply ((Path (F @ test.stag:5:17-18)) @ test.stag:5:17-18)
           ((Path (A @ test.stag:5:20-21)) @ test.stag:5:20-21))
          @ test.stag:5:17-22)
         (((Path S) @ test.stag:5:25-26)))
        @ test.stag:5:9-27))
      @ test.stag:5:0-27)
     ((Let (p5 @ test.stag:6:4-6) () () ()
       ((Pack
         ((Apply
           ((Apply ((Path (F @ test.stag:6:17-18)) @ test.stag:6:17-18)
             ((Struct
               (((Let (x @ test.stag:6:31-32) () () ()
                  ((Lit (Int 1)) @ test.stag:6:35-36))
                 @ test.stag:6:27-36)))
              @ test.stag:6:20-40))
            @ test.stag:6:17-41)
           ((Unpack ((Var p1 ()) @ test.stag:6:47-49)
             (((Path S) @ test.stag:6:52-53)))
            @ test.stag:6:42-54))
          @ test.stag:6:17-54)
         (((Path T) @ test.stag:6:57-58)))
        @ test.stag:6:9-59))
      @ test.stag:6:0-59)
     ((Let (p6 @ test.stag:7:4-6) () () ()
       ((Pack
         ((Constrained ((Path (M @ test.stag:7:18-19)) @ test.stag:7:18-19)
           ((Path S) @ test.stag:7:22-23))
          @ test.stag:7:17-24)
         ())
        @ test.stag:7:9-25))
      @ test.stag:7:0-25))
    --- printed ---
    let p1 = (module M : S)
    let p2 = (module M)

    let p3 =
      (module struct
                type t = int

                let x = 1
              end : S)

    let p4 = (module F (A) : S)

    let p5 =
      (module F (struct
                   let x = 1
                 end) (val p1 : S) : T)

    let p6 = (module (M : S))

    --- formatted ---
    let p1 = (module M : S)
    let p2 = (module M)

    let p3 =
      (module struct
                type t = int

                let x = 1
              end : S)

    let p4 = (module F (A) : S)

    let p5 =
      (module F (struct
                   let x = 1
                 end) (val p1 : S) : T)

    let p6 = (module (M : S))
    |}]
;;

let%expect_test "let module and unpack expressions" =
  parse_and_format
    {|
let f (p : (module S)) =
  let module M = (val p : S) in
  let module N : S = (val p) in
  let module L = struct let x = 1 end in
  (M.x, N.x, L.x)
|};
  [%expect
    {|
    (((Let (f @ test.stag:2:4-5) ()
       (((p @ test.stag:2:7-8)
         ((ty ((Package ((Path S) @ test.stag:2:19-20)) @ test.stag:2:11-21)))))
       ()
       ((Let_module (name (M @ test.stag:3:13-14)) (mty ())
         (mod_expr
          ((Unpack ((Var p ()) @ test.stag:3:22-23)
            (((Path S) @ test.stag:3:26-27)))
           @ test.stag:3:17-28))
         (body
          ((Let_module (name (N @ test.stag:4:13-14))
            (mty (((Path S) @ test.stag:4:17-18)))
            (mod_expr
             ((Unpack ((Var p ()) @ test.stag:4:26-27) ()) @ test.stag:4:21-28))
            (body
             ((Let_module (name (L @ test.stag:5:13-14)) (mty ())
               (mod_expr
                ((Struct
                  (((Let (x @ test.stag:5:28-29) () () ()
                     ((Lit (Int 1)) @ test.stag:5:32-33))
                    @ test.stag:5:24-33)))
                 @ test.stag:5:17-37))
               (body
                ((Tuple
                  (((Var M.x ()) @ test.stag:6:3-6)
                   ((Var N.x ()) @ test.stag:6:8-11)
                   ((Var L.x ()) @ test.stag:6:13-16)))
                 @ test.stag:6:2-17)))
              @ test.stag:5:2-6:17)))
           @ test.stag:4:2-6:17)))
        @ test.stag:3:2-6:17))
      @ test.stag:2:0-6:17))
    --- printed ---
    let f (p : (module S)) =
      let module M = (val p : S) in
      let module N : S = (val p) in
      let module L =
        struct
          let x = 1
        end
      in
      (M.x, N.x, L.x)

    --- formatted ---
    let f (p : (module S)) =
      let module M = (val p : S) in
      let module N : S = (val p) in
      let module L =
        struct
          let x = 1
        end
      in
      (M.x, N.x, L.x)
    |}]
;;

let%expect_test "let module with sequence and match" =
  parse_and_format
    {|
let g p =
  match p with
  | x ->
    let module M = (val x : S) in
    M.f ();
    M.x
|};
  [%expect
    {|
    (((Let (g @ test.stag:2:4-5) () (((p @ test.stag:2:6-7) ())) ()
       ((Match ((Var p ()) @ test.stag:3:8-9)
         ((((Var x) @ test.stag:4:4-5)
           ((Let_module (name (M @ test.stag:5:15-16)) (mty ())
             (mod_expr
              ((Unpack ((Var x ()) @ test.stag:5:24-25)
                (((Path S) @ test.stag:5:28-29)))
               @ test.stag:5:19-30))
             (body
              ((Seq
                ((App ((Var M.f ()) @ test.stag:6:4-7)
                  ((Lit Unit) @ test.stag:6:8-10))
                 @ test.stag:6:4-10)
                ((Var M.x ()) @ test.stag:7:4-7))
               @ test.stag:6:4-7:7)))
            @ test.stag:5:4-7:7))))
        @ test.stag:3:2-7:7))
      @ test.stag:2:0-7:7))
    --- printed ---
    let g p =
      match p with
      | x ->
        let module M = (val x : S) in
        M.f ();
        M.x

    --- formatted ---
    let g p =
      match p with
      | x ->
        let module M = (val x : S) in
        M.f ();
        M.x
    |}]
;;
