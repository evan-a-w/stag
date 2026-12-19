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

let parse_error source =
  match Parser.program ~file:"test.stag" source with
  | Ok _ -> print_endline "UNEXPECTED OK"
  | Error error -> print_endline (Parser.Error.to_string error)
;;

let%expect_test "coroutine and unboxed arrow types" =
  parse_and_format
    {|
type c1['k] = (a =[y]=> r)['k]
type c2 = (a @ local =[y @ global]=> r @ local read_only)[Read_k]
type c3 = (a =[y]=> r)[_]
type c4 = a =[y]=> r
type u1 = a => b
type u2['k] = (a @ local => b @ local)['k]
type u3 = (a => b)[_]
type higher['k] = int -> (unit =[req]=> int)['k]
type higher2['k] = ((unit =[req]=> int)['k]) -> unit
type higher3['k] = (unit =[req]=> int)['k] -> unit
type chain = a => b => c
type nested['k] = a =[[`A | `B]]=> r
type list_init = list[int]
let xs : list[int] = [1; 2]
|};
  [%expect
    {|
    (((Type
       ((name (c1 @ test.stag:2:5-7)) (params (((Ty k) @ test.stag:2:8-10)))
        (kind
         (Alias
          ((Coroutine
            (arg ((Con (a @ test.stag:2:15-16) ()) @ test.stag:2:15-16))
            (yield ((Con (y @ test.stag:2:19-20) ()) @ test.stag:2:19-20))
            (ret ((Con (r @ test.stag:2:24-25) ()) @ test.stag:2:24-25))
            (frame ((Type ((Var k) @ test.stag:2:27-29)))))
           @ test.stag:2:14-30)))))
      @ test.stag:2:0-30)
     ((Type
       ((name (c2 @ test.stag:3:5-7)) (params ())
        (kind
         (Alias
          ((Coroutine
            (arg
             ((Moded ((Con (a @ test.stag:3:11-12) ()) @ test.stag:3:11-12)
               ((Atoms (Local)) @ test.stag:3:15-20))
              @ test.stag:3:11-20))
            (yield
             ((Moded ((Con (y @ test.stag:3:23-24) ()) @ test.stag:3:23-24)
               ((Atoms (Global)) @ test.stag:3:27-33))
              @ test.stag:3:23-33))
            (ret
             ((Moded ((Con (r @ test.stag:3:37-38) ()) @ test.stag:3:37-38)
               ((Atoms (Local Read_only)) @ test.stag:3:41-56))
              @ test.stag:3:37-56))
            (frame
             ((Type ((Con (Read_k @ test.stag:3:58-64) ()) @ test.stag:3:58-64)))))
           @ test.stag:3:10-65)))))
      @ test.stag:3:0-65)
     ((Type
       ((name (c3 @ test.stag:4:5-7)) (params ())
        (kind
         (Alias
          ((Coroutine
            (arg ((Con (a @ test.stag:4:11-12) ()) @ test.stag:4:11-12))
            (yield ((Con (y @ test.stag:4:15-16) ()) @ test.stag:4:15-16))
            (ret ((Con (r @ test.stag:4:20-21) ()) @ test.stag:4:20-21))
            (frame ((Wildcard Opaque))))
           @ test.stag:4:10-25)))))
      @ test.stag:4:0-25)
     ((Type
       ((name (c4 @ test.stag:5:5-7)) (params ())
        (kind
         (Alias
          ((Coroutine
            (arg ((Con (a @ test.stag:5:10-11) ()) @ test.stag:5:10-11))
            (yield ((Con (y @ test.stag:5:14-15) ()) @ test.stag:5:14-15))
            (ret ((Con (r @ test.stag:5:19-20) ()) @ test.stag:5:19-20))
            (frame ()))
           @ test.stag:5:10-20)))))
      @ test.stag:5:0-20)
     ((Type
       ((name (u1 @ test.stag:6:5-7)) (params ())
        (kind
         (Alias
          ((Unboxed_arrow
            (arg ((Con (a @ test.stag:6:10-11) ()) @ test.stag:6:10-11))
            (ret ((Con (b @ test.stag:6:15-16) ()) @ test.stag:6:15-16))
            (frame ()))
           @ test.stag:6:10-16)))))
      @ test.stag:6:0-16)
     ((Type
       ((name (u2 @ test.stag:7:5-7)) (params (((Ty k) @ test.stag:7:8-10)))
        (kind
         (Alias
          ((Unboxed_arrow
            (arg
             ((Moded ((Con (a @ test.stag:7:15-16) ()) @ test.stag:7:15-16)
               ((Atoms (Local)) @ test.stag:7:19-24))
              @ test.stag:7:15-24))
            (ret
             ((Moded ((Con (b @ test.stag:7:28-29) ()) @ test.stag:7:28-29)
               ((Atoms (Local)) @ test.stag:7:32-37))
              @ test.stag:7:28-37))
            (frame ((Type ((Var k) @ test.stag:7:39-41)))))
           @ test.stag:7:14-42)))))
      @ test.stag:7:0-42)
     ((Type
       ((name (u3 @ test.stag:8:5-7)) (params ())
        (kind
         (Alias
          ((Unboxed_arrow
            (arg ((Con (a @ test.stag:8:11-12) ()) @ test.stag:8:11-12))
            (ret ((Con (b @ test.stag:8:16-17) ()) @ test.stag:8:16-17))
            (frame ((Wildcard Opaque))))
           @ test.stag:8:10-21)))))
      @ test.stag:8:0-21)
     ((Type
       ((name (higher @ test.stag:9:5-11))
        (params (((Ty k) @ test.stag:9:12-14)))
        (kind
         (Alias
          ((Arrow ((Con (int @ test.stag:9:18-21) ()) @ test.stag:9:18-21)
            ((Coroutine
              (arg ((Con (unit @ test.stag:9:26-30) ()) @ test.stag:9:26-30))
              (yield ((Con (req @ test.stag:9:33-36) ()) @ test.stag:9:33-36))
              (ret ((Con (int @ test.stag:9:40-43) ()) @ test.stag:9:40-43))
              (frame ((Type ((Var k) @ test.stag:9:45-47)))))
             @ test.stag:9:25-48))
           @ test.stag:9:18-48)))))
      @ test.stag:9:0-48)
     ((Type
       ((name (higher2 @ test.stag:10:5-12))
        (params (((Ty k) @ test.stag:10:13-15)))
        (kind
         (Alias
          ((Arrow
            ((Coroutine
              (arg ((Con (unit @ test.stag:10:21-25) ()) @ test.stag:10:21-25))
              (yield ((Con (req @ test.stag:10:28-31) ()) @ test.stag:10:28-31))
              (ret ((Con (int @ test.stag:10:35-38) ()) @ test.stag:10:35-38))
              (frame ((Type ((Var k) @ test.stag:10:40-42)))))
             @ test.stag:10:19-44)
            ((Con (unit @ test.stag:10:48-52) ()) @ test.stag:10:48-52))
           @ test.stag:10:19-52)))))
      @ test.stag:10:0-52)
     ((Type
       ((name (higher3 @ test.stag:11:5-12))
        (params (((Ty k) @ test.stag:11:13-15)))
        (kind
         (Alias
          ((Arrow
            ((Coroutine
              (arg ((Con (unit @ test.stag:11:20-24) ()) @ test.stag:11:20-24))
              (yield ((Con (req @ test.stag:11:27-30) ()) @ test.stag:11:27-30))
              (ret ((Con (int @ test.stag:11:34-37) ()) @ test.stag:11:34-37))
              (frame ((Type ((Var k) @ test.stag:11:39-41)))))
             @ test.stag:11:19-42)
            ((Con (unit @ test.stag:11:46-50) ()) @ test.stag:11:46-50))
           @ test.stag:11:19-50)))))
      @ test.stag:11:0-50)
     ((Type
       ((name (chain @ test.stag:12:5-10)) (params ())
        (kind
         (Alias
          ((Unboxed_arrow
            (arg ((Con (a @ test.stag:12:13-14) ()) @ test.stag:12:13-14))
            (ret
             ((Unboxed_arrow
               (arg ((Con (b @ test.stag:12:18-19) ()) @ test.stag:12:18-19))
               (ret ((Con (c @ test.stag:12:23-24) ()) @ test.stag:12:23-24))
               (frame ()))
              @ test.stag:12:18-24))
            (frame ()))
           @ test.stag:12:13-24)))))
      @ test.stag:12:0-24)
     ((Type
       ((name (nested @ test.stag:13:5-11))
        (params (((Ty k) @ test.stag:13:12-14)))
        (kind
         (Alias
          ((Coroutine
            (arg ((Con (a @ test.stag:13:18-19) ()) @ test.stag:13:18-19))
            (yield
             ((Variant
               ((Extend (A @ test.stag:13:23-25)
                 ((Con (.unit @ test.stag:13:23-25) ()) @ test.stag:13:23-25)
                 ((Extend (B @ test.stag:13:28-30)
                   ((Con (.unit @ test.stag:13:28-30) ()) @ test.stag:13:28-30)
                   (Empty @ test.stag:13:30-30))
                  @ test.stag:13:28-30))
                @ test.stag:13:22-31))
              @ test.stag:13:22-31))
            (ret ((Con (r @ test.stag:13:35-36) ()) @ test.stag:13:35-36))
            (frame ()))
           @ test.stag:13:18-36)))))
      @ test.stag:13:0-36)
     ((Type
       ((name (list_init @ test.stag:14:5-14)) (params ())
        (kind
         (Alias
          ((Con (list @ test.stag:14:17-21)
            ((Ty ((Con (int @ test.stag:14:22-25) ()) @ test.stag:14:22-25))))
           @ test.stag:14:17-26)))))
      @ test.stag:14:0-26)
     ((Let (xs @ test.stag:15:4-6) () ()
       ((ty
         ((Con (list @ test.stag:15:9-13)
           ((Ty ((Con (int @ test.stag:15:14-17) ()) @ test.stag:15:14-17))))
          @ test.stag:15:9-18)))
       ((Construct (<Cons> @ test.stag:15:21-22)
         (((App ((Var <Box.make> ()) @ test.stag:15:21-27)
            ((Tuple
              (((Lit (Int 1)) @ test.stag:15:22-23)
               ((Construct (<Cons> @ test.stag:15:23-24)
                 (((App ((Var <Box.make> ()) @ test.stag:15:23-27)
                    ((Tuple
                      (((Lit (Int 2)) @ test.stag:15:25-26)
                       ((Construct (<Nil> @ test.stag:15:26-27) ()) @
                        test.stag:15:26-27)))
                     @ test.stag:15:23-27))
                   @ test.stag:15:23-27)))
                @ test.stag:15:23-27)))
             @ test.stag:15:21-27))
           @ test.stag:15:21-27)))
        @ test.stag:15:21-27))
      @ test.stag:15:0-27))
    --- printed ---
    type c1['k] = (a =[y]=> r)['k]
    type c2 = (a @ local =[y @ global]=> r @ local read_only)[Read_k]
    type c3 = (a =[y]=> r)[_]
    type c4 = a =[y]=> r
    type u1 = a => b
    type u2['k] = (a @ local => b @ local)['k]
    type u3 = (a => b)[_]
    type higher['k] = int -> (unit =[req]=> int)['k]
    type higher2['k] = (unit =[req]=> int)['k] -> unit
    type higher3['k] = (unit =[req]=> int)['k] -> unit
    type chain = a => b => c
    type nested['k] = a =[[`A | `B]]=> r
    type list_init = list[int]

    let xs : list[int] = [1; 2]

    --- formatted ---
    type c1['k] = (a =[y]=> r)['k]
    type c2 = (a @ local =[y @ global]=> r @ local read_only)[Read_k]
    type c3 = (a =[y]=> r)[_]
    type c4 = a =[y]=> r
    type u1 = a => b
    type u2['k] = (a @ local => b @ local)['k]
    type u3 = (a => b)[_]
    type higher['k] = int -> (unit =[req]=> int)['k]
    type higher2['k] = (unit =[req]=> int)['k] -> unit
    type higher3['k] = (unit =[req]=> int)['k] -> unit
    type chain = a => b => c
    type nested['k] = a =[[`A | `B]]=> r
    type list_init = list[int]

    let xs : list[int] = [1; 2]
    |}]
;;

let%expect_test "no conflict with polymorphic variant aliases, where clauses, \
                 or type yield"
  =
  parse_and_format
    {|
type pv = [`A | `B]
type pv2 = [`A of int | `B; ..'r]
module type S = sig
  type t
  type arg
  type yield
  type ret
  val resume : ptr[t] @ local -> arg -> step[yield, ret]
  val guarded : 'a -> 'b where 'p => 'a = 'b
  val pv_eq : 'a -> 'b where 'a = [`A | `B] => int
end
|};
  [%expect
    {|
    (((Type
       ((name (pv @ test.stag:2:5-7)) (params ())
        (kind
         (Alias
          ((Variant
            ((Extend (A @ test.stag:2:11-13)
              ((Con (.unit @ test.stag:2:11-13) ()) @ test.stag:2:11-13)
              ((Extend (B @ test.stag:2:16-18)
                ((Con (.unit @ test.stag:2:16-18) ()) @ test.stag:2:16-18)
                (Empty @ test.stag:2:18-18))
               @ test.stag:2:16-18))
             @ test.stag:2:10-19))
           @ test.stag:2:10-19)))))
      @ test.stag:2:0-19)
     ((Type
       ((name (pv2 @ test.stag:3:5-8)) (params ())
        (kind
         (Alias
          ((Variant
            ((Extend (A @ test.stag:3:12-14)
              ((Con (int @ test.stag:3:18-21) ()) @ test.stag:3:18-21)
              ((Extend (B @ test.stag:3:24-26)
                ((Con (.unit @ test.stag:3:24-26) ()) @ test.stag:3:24-26)
                ((Var (r @ test.stag:3:30-32)) @ test.stag:3:28-32))
               @ test.stag:3:24-32))
             @ test.stag:3:11-33))
           @ test.stag:3:11-33)))))
      @ test.stag:3:0-33)
     ((Module_type (S @ test.stag:4:12-13)
       ((Sig
         (((Type ((name (t @ test.stag:5:7-8)) (params ()) (kind Abstract))) @
           test.stag:5:2-8)
          ((Type ((name (arg @ test.stag:6:7-10)) (params ()) (kind Abstract))) @
           test.stag:6:2-10)
          ((Type ((name (yield @ test.stag:7:7-12)) (params ()) (kind Abstract)))
           @ test.stag:7:2-12)
          ((Type ((name (ret @ test.stag:8:7-10)) (params ()) (kind Abstract))) @
           test.stag:8:2-10)
          ((Val (name (resume @ test.stag:9:6-12))
            (ty
             ((Arrow
               ((Moded
                 ((Con (ptr @ test.stag:9:15-18)
                   ((Ty ((Con (t @ test.stag:9:19-20) ()) @ test.stag:9:19-20))))
                  @ test.stag:9:15-21)
                 ((Atoms (Local)) @ test.stag:9:24-29))
                @ test.stag:9:15-29)
               ((Arrow ((Con (arg @ test.stag:9:33-36) ()) @ test.stag:9:33-36)
                 ((Con (step @ test.stag:9:40-44)
                   ((Ty
                     ((Con (yield @ test.stag:9:45-50) ()) @ test.stag:9:45-50))
                    (Ty ((Con (ret @ test.stag:9:52-55) ()) @ test.stag:9:52-55))))
                  @ test.stag:9:40-56))
                @ test.stag:9:33-56))
              @ test.stag:9:15-56)))
           @ test.stag:9:2-56)
          ((Val (name (guarded @ test.stag:10:6-13))
            (ty
             ((Bounded
               ((Arrow ((Var a) @ test.stag:10:16-18)
                 ((Var b) @ test.stag:10:22-24))
                @ test.stag:10:16-24)
               (((Equal (guard ((p @ test.stag:10:31-33)))
                  (left ((Var a) @ test.stag:10:37-39))
                  (right ((Var b) @ test.stag:10:42-44)))
                 @ test.stag:10:31-44)))
              @ test.stag:10:16-44)))
           @ test.stag:10:2-44)
          ((Val (name (pv_eq @ test.stag:11:6-11))
            (ty
             ((Bounded
               ((Arrow ((Var a) @ test.stag:11:14-16)
                 ((Var b) @ test.stag:11:20-22))
                @ test.stag:11:14-22)
               (((Equal (guard ()) (left ((Var a) @ test.stag:11:29-31))
                  (right
                   ((Unboxed_arrow
                     (arg
                      ((Variant
                        ((Extend (A @ test.stag:11:35-37)
                          ((Con (.unit @ test.stag:11:35-37) ()) @
                           test.stag:11:35-37)
                          ((Extend (B @ test.stag:11:40-42)
                            ((Con (.unit @ test.stag:11:40-42) ()) @
                             test.stag:11:40-42)
                            (Empty @ test.stag:11:42-42))
                           @ test.stag:11:40-42))
                         @ test.stag:11:34-43))
                       @ test.stag:11:34-43))
                     (ret
                      ((Con (int @ test.stag:11:47-50) ()) @ test.stag:11:47-50))
                     (frame ()))
                    @ test.stag:11:34-50)))
                 @ test.stag:11:29-50)))
              @ test.stag:11:14-50)))
           @ test.stag:11:2-50)))
        @ test.stag:4:16-12:3))
      @ test.stag:4:0-12:3))
    --- printed ---
    type pv = [`A | `B]
    type pv2 = [`A of int | `B; ..'r]

    module type S = sig
      type t
      type arg
      type yield
      type ret
      val resume : ptr[t] @ local -> arg -> step[yield, ret]
      val guarded : 'a -> 'b where 'p => 'a = 'b
      val pv_eq : 'a -> 'b where 'a = [`A | `B] => int
    end

    --- formatted ---
    type pv = [`A | `B]
    type pv2 = [`A of int | `B; ..'r]

    module type S = sig
      type t
      type arg
      type yield
      type ret
      val resume : ptr[t] @ local -> arg -> step[yield, ret]
      val guarded : 'a -> 'b where 'p => 'a = 'b
      val pv_eq : 'a -> 'b where 'a = [`A | `B] => int
    end
    |}]
;;

let%expect_test "coroutine expressions, unboxed closures, yield and yield_from" =
  parse_and_format
    {|
let c1 = fun x => yield x
let c2 = fun () => yield_from c a
let c3 = fun (a, b) =>> Int.add a b
let c4 = fun (x : int) => yield (f x)
let c5 = fun (x : int @ local) : string @ local => yield x; yield_from (&child) (Int.add x 1)
let c6 = fun ((a, b) : int * int) =>> a
let c7 = fun _ => let r = yield_from (make ()) () in r
let c8 = fun x => a <- yield y; yield_from c.sub x
|};
  [%expect
    {|
    (((Let (c1 @ test.stag:2:4-6) () () ()
       ((Coroutine (arg ((Var x) @ test.stag:2:13-14)) (arg_annot ())
         (ret_annot ())
         (body ((Yield ((Var x ()) @ test.stag:2:24-25)) @ test.stag:2:18-25)))
        @ test.stag:2:9-25))
      @ test.stag:2:0-25)
     ((Let (c2 @ test.stag:3:4-6) () () ()
       ((Coroutine (arg ((Lit Unit) @ test.stag:3:13-15)) (arg_annot ())
         (ret_annot ())
         (body
          ((Yield_from ((Var c ()) @ test.stag:3:30-31)
            ((Var a ()) @ test.stag:3:32-33))
           @ test.stag:3:19-33)))
        @ test.stag:3:9-33))
      @ test.stag:3:0-33)
     ((Let (c3 @ test.stag:4:4-6) () () ()
       ((Coroutine
         (arg
          ((Tuple (((Var a) @ test.stag:4:14-15) ((Var b) @ test.stag:4:17-18)))
           @ test.stag:4:14-18))
         (arg_annot ()) (ret_annot ())
         (body
          ((App
            ((App ((Var Int.add ()) @ test.stag:4:24-31)
              ((Var a ()) @ test.stag:4:32-33))
             @ test.stag:4:24-33)
            ((Var b ()) @ test.stag:4:34-35))
           @ test.stag:4:24-35))
         (unboxed_closure))
        @ test.stag:4:9-35))
      @ test.stag:4:0-35)
     ((Let (c4 @ test.stag:5:4-6) () () ()
       ((Coroutine (arg ((Var x) @ test.stag:5:14-15))
         (arg_annot
          ((ty ((Con (int @ test.stag:5:18-21) ()) @ test.stag:5:18-21))))
         (ret_annot ())
         (body
          ((Yield
            ((App ((Var f ()) @ test.stag:5:33-34)
              ((Var x ()) @ test.stag:5:35-36))
             @ test.stag:5:32-37))
           @ test.stag:5:26-37)))
        @ test.stag:5:9-37))
      @ test.stag:5:0-37)
     ((Let (c5 @ test.stag:6:4-6) () () ()
       ((Coroutine (arg ((Var x) @ test.stag:6:14-15))
         (arg_annot
          ((ty ((Con (int @ test.stag:6:18-21) ()) @ test.stag:6:18-21))
           (mode ((Atoms (Local)) @ test.stag:6:24-29))))
         (ret_annot
          (((Moded ((Con (string @ test.stag:6:33-39) ()) @ test.stag:6:33-39)
             ((Atoms (Local)) @ test.stag:6:42-47))
            @ test.stag:6:33-47)))
         (body
          ((Seq ((Yield ((Var x ()) @ test.stag:6:57-58)) @ test.stag:6:51-58)
            ((Yield_from
              ((Addr ((Var child ()) @ test.stag:6:73-78)) @ test.stag:6:71-79)
              ((App
                ((App ((Var Int.add ()) @ test.stag:6:81-88)
                  ((Var x ()) @ test.stag:6:89-90))
                 @ test.stag:6:81-90)
                ((Lit (Int 1)) @ test.stag:6:91-92))
               @ test.stag:6:80-93))
             @ test.stag:6:60-93))
           @ test.stag:6:51-93)))
        @ test.stag:6:9-93))
      @ test.stag:6:0-93)
     ((Let (c6 @ test.stag:7:4-6) () () ()
       ((Coroutine
         (arg
          ((Tuple (((Var a) @ test.stag:7:15-16) ((Var b) @ test.stag:7:18-19)))
           @ test.stag:7:14-20))
         (arg_annot
          ((ty
            ((Tuple
              (((Con (int @ test.stag:7:23-26) ()) @ test.stag:7:23-26)
               ((Con (int @ test.stag:7:29-32) ()) @ test.stag:7:29-32)))
             @ test.stag:7:23-32))))
         (ret_annot ()) (body ((Var a ()) @ test.stag:7:38-39))
         (unboxed_closure))
        @ test.stag:7:9-39))
      @ test.stag:7:0-39)
     ((Let (c7 @ test.stag:8:4-6) () () ()
       ((Coroutine (arg (Any @ test.stag:8:13-14)) (arg_annot ()) (ret_annot ())
         (body
          ((Let (r @ test.stag:8:22-23) () () ()
            ((Yield_from
              ((App ((Var make ()) @ test.stag:8:38-42)
                ((Lit Unit) @ test.stag:8:43-45))
               @ test.stag:8:37-46)
              ((Lit Unit) @ test.stag:8:47-49))
             @ test.stag:8:26-49)
            ((Var r ()) @ test.stag:8:53-54))
           @ test.stag:8:18-54)))
        @ test.stag:8:9-54))
      @ test.stag:8:0-54)
     ((Let (c8 @ test.stag:9:4-6) () () ()
       ((Coroutine (arg ((Var x) @ test.stag:9:13-14)) (arg_annot ())
         (ret_annot ())
         (body
          ((Seq
            ((Assign (a @ test.stag:9:18-19)
              ((Yield ((Var y ()) @ test.stag:9:29-30)) @ test.stag:9:23-30))
             @ test.stag:9:18-30)
            ((Yield_from
              ((Field ((Var c ()) @ test.stag:9:43-44) (sub @ test.stag:9:45-48))
               @ test.stag:9:43-48)
              ((Var x ()) @ test.stag:9:49-50))
             @ test.stag:9:32-50))
           @ test.stag:9:18-50)))
        @ test.stag:9:9-50))
      @ test.stag:9:0-50))
    --- printed ---
    let c1 = fun x => yield x
    let c2 = fun () => yield_from c a
    let c3 = fun (a, b) =>> Int.add a b
    let c4 = fun (x : int) => yield f x

    let c5 =
      fun (x : int @ local) : string @ local =>
        yield x;
        yield_from &child (Int.add x 1)

    let c6 = fun ((a, b) : int * int) =>> a

    let c7 =
      fun _ =>
        let r = yield_from (make ()) () in
        r

    let c8 =
      fun x =>
        a <- yield y;
        yield_from c.sub x

    --- formatted ---
    let c1 = fun x => yield x
    let c2 = fun () => yield_from c a
    let c3 = fun (a, b) =>> Int.add a b
    let c4 = fun (x : int) => yield f x

    let c5 =
      fun (x : int @ local) : string @ local =>
        yield x;
        yield_from &child (Int.add x 1)

    let c6 = fun ((a, b) : int * int) =>> a

    let c7 =
      fun _ =>
        let r = yield_from (make ()) () in
        r

    let c8 =
      fun x =>
        a <- yield y;
        yield_from c.sub x
    |}]
;;

let%expect_test "coroutine parse errors" =
  parse_error "let bad1 = fun x y => x";
  parse_error "let bad2 = fun x y =>> x";
  parse_error "let bad3 = fun {M : S} x => x";
  parse_error "let bad4 = fun x {M : S} => x";
  parse_error "type bad5 = a =[]=> r";
  parse_error "type bad6 = (a =[y]=> r)[]";
  parse_error "type bad7 = ((a =[y]=> r)['k])['m]";
  parse_error "let bad8 = fun => 1";
  parse_error "let bad9 = fun (a, b) -> a";
  parse_error "let bad10 = fun () -> 1";
  parse_error "type bad11 = (int => int)[F(A)]";
  [%expect
    {|
    test.stag:1:17-18: a coroutine takes a single argument; use a tuple pattern like fun (x, y) => ...
    test.stag:1:17-18: a coroutine takes a single argument; use a tuple pattern like fun (x, y) => ...
    test.stag:1:11-14: a coroutine cannot take implicit module parameters
    test.stag:1:17-18: a coroutine cannot take implicit module parameters
    test.stag:1:16-17: expected a yield type inside `=[...]=>`
    test.stag:1:25-26: expected a frame type or `_`, found `]`
    test.stag:1:30-31: coroutine frame is written once
    test.stag:1:15-17: expected a parameter, found `=>`
    test.stag:1:15-16: patterns are not allowed as parameters, only `x`, `_`, `(x : t)` or `(x @ m)`; use `match`
    test.stag:1:16-17: patterns are not allowed as parameters, only `x`, `_`, `(x : t)` or `(x @ m)`; use `match`
    test.stag:1:27-28: expected `]` to close this `[` (opened at 1:25), found `(`
    |}]
;;

let%expect_test "functor-qualified frame type, where empty variant eq, and \
                 interface generated yield"
  =
  parse_and_format
    {|
type ok_frame = (int => int)[F(A).Read_k]
module type S = sig
  val empty_pv_eq : 'a -> 'b where 'a =[] => int
end
|};
  (match
     Parser.interface ~file:"test.stagi" "[%%generated yield\n  type yield\n]"
   with
   | Error error ->
     print_s [%message "interface error" (error : Parser.Error.t)]
   | Ok iface -> print_s [%sexp (iface : Interface.t)]);
  [%expect
    {|
    (((Type
       ((name (ok_frame @ test.stag:2:5-13)) (params ())
        (kind
         (Alias
          ((Unboxed_arrow
            (arg ((Con (int @ test.stag:2:17-20) ()) @ test.stag:2:17-20))
            (ret ((Con (int @ test.stag:2:24-27) ()) @ test.stag:2:24-27))
            (frame
             ((Type
               ((Con ("F(A).Read_k" @ test.stag:2:29-40) ()) @ test.stag:2:29-40)))))
           @ test.stag:2:16-41)))))
      @ test.stag:2:0-41)
     ((Module_type (S @ test.stag:3:12-13)
       ((Sig
         (((Val (name (empty_pv_eq @ test.stag:4:6-17))
            (ty
             ((Bounded
               ((Arrow ((Var a) @ test.stag:4:20-22)
                 ((Var b) @ test.stag:4:26-28))
                @ test.stag:4:20-28)
               (((Equal (guard ()) (left ((Var a) @ test.stag:4:35-37))
                  (right
                   ((Unboxed_arrow
                     (arg
                      ((Variant (Empty @ test.stag:4:39-41)) @ test.stag:4:39-41))
                     (ret
                      ((Con (int @ test.stag:4:45-48) ()) @ test.stag:4:45-48))
                     (frame ()))
                    @ test.stag:4:39-48)))
                 @ test.stag:4:35-48)))
              @ test.stag:4:20-48)))
           @ test.stag:4:2-48)))
        @ test.stag:3:16-5:3))
      @ test.stag:3:0-5:3))
    --- printed ---
    type ok_frame = (int => int)[F(A).Read_k]

    module type S = sig
      val empty_pv_eq : 'a -> 'b where 'a = [] => int
    end

    --- formatted ---
    type ok_frame = (int => int)[F(A).Read_k]

    module type S = sig
      val empty_pv_eq : 'a -> 'b where 'a = [] => int
    end
    ((Generated
      ((name ((yield @ test.stagi:1:13-18)))
       (items
        (((Type ((name (yield @ test.stagi:2:7-12)) (params ()) (kind Abstract)))
          @ test.stagi:2:2-12)))
       (loc test.stagi:1:0-3:1))))
    |}]
;;
