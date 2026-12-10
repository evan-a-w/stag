open! Import
open Source_helpers

(* [against_interfaces] marks the modules it stubs by their body,
   [Interface_stub], which no source can write: a written module printed the
   same way is an ordinary sealed module. *)

let show (group : Driver.Module_group.t) =
  match group with
  | File toplevel ->
    print_endline (Printer.toplevel toplevel);
    (match toplevel.txt with
     | Sealed_module (_, _, body) ->
       print_s
         [%message
           ""
             ~stub:
               ((match body with
                 | Interface_stub -> true
                 | Struct _ -> false)
                : bool)]
     | _ -> print_endline "not a sealed module")
  | Group _ -> print_endline "a group"
;;

let sealed_lib =
  {|module Lib : sig val x : int end = struct let x = 1 let y = 2 end|}
;;

let%expect_test "a library's sealed files are stubbed by their interfaces" =
  let toplevel = List.hd_exn (parse_exn sealed_lib) in
  let stubbed, names =
    Driver.Module_group.against_interfaces
      (Group
         (Located.create ~loc:toplevel.loc "Library", None, [ File toplevel ]))
  in
  (match stubbed with
   | Group (_, _, members) -> List.iter members ~f:show
   | File _ -> print_endline "a file");
  print_s [%sexp (names : string list)];
  [%expect
    {|
    module Lib : sig
      val x : int
    end = struct (* interface stub *) end
    (stub true)
    (Lib)
    |}]
;;

let%expect_test "a written module printed as a stub is not one" =
  let toplevel =
    List.hd_exn
      (parse_exn
         {|module Lib : sig val x : int end = struct (* interface stub *) end|})
  in
  show (File toplevel);
  [%expect
    {|
    module Lib : sig
      val x : int
    end = struct end
    (stub false)
    |}]
;;
