open! Import
module Tags = Code_wire.Tags

external c_reads
  :  string
  -> (int * int array) array
  -> unit
  = "stag_code_wire_test_c_reads"

(* Code written byte by byte, to make code no writer makes. *)
module Bytes_out = struct
  let u8 b n = Buffer.add_char b (Char.of_int_exn (n land 0xff))

  let u16 b n =
    u8 b n;
    u8 b (n lsr 8)
  ;;

  let u32 b n =
    u16 b n;
    u16 b (n lsr 16)
  ;;

  let u64 b n =
    u32 b n;
    u32 b (n asr 32)
  ;;

  let string b s =
    u32 b (String.length s);
    Buffer.add_string b s
  ;;

  let build f =
    let b = Buffer.create 64 in
    f b;
    Buffer.contents b
  ;;
end

open Bytes_out

let ty_var n b =
  u8 b (Tags.Ty_entry.to_int Ty_var);
  u32 b n
;;

let row_empty b = u8 b (Tags.Ty_entry.to_int Row_empty)
let present b = u8 b (Tags.Ty_entry.to_int Present)

let record row b =
  u8 b (Tags.Ty_entry.to_int Record);
  u32 b row
;;

let row_extend ~presence ~ty ~rest b =
  u8 b (Tags.Ty_entry.to_int Row_extend);
  string b "a";
  u32 b presence;
  u32 b presence;
  u8 b 0;
  u32 b ty;
  u32 b rest
;;

let tuple entries b =
  u8 b (Tags.Ty_entry.to_int Tuple);
  u32 b (List.length entries);
  List.iter entries ~f:(u32 b)
;;

let table entries =
  build (fun b ->
    let body =
      build (fun b ->
        u32 b (List.length entries);
        List.iter entries ~f:(fun entry -> entry b))
    in
    u32 b (String.length body);
    Buffer.add_string b body)
;;

let ty_ref ?(instance = 0) entry b =
  u32 b instance;
  u32 b entry
;;

let int_lit ?(ty = ty_ref 0) n b =
  u8 b (Tags.Expr.to_int Lit);
  ty b;
  u8 b (Tags.Lit.to_int Int);
  u64 b n
;;

let var ?(ty = ty_ref 0) (var_ref : Tags.Var_ref.t) payload b =
  u8 b (Tags.Expr.to_int Var);
  ty b;
  u8 b (Tags.Var_ref.to_int var_ref);
  payload b
;;

let capture_prefix name b =
  u8 b (Tags.Capture_kind.to_int Plain);
  string b name;
  u32 b 0;
  ty_ref 0 b;
  for _ = 1 to Tags.mode_axes do
    u8 b 0
  done
;;

let capture ?(bytes = 8) ?(bitmap = []) name b =
  capture_prefix name b;
  u32 b bytes;
  u32 b (List.length bitmap);
  List.iter bitmap ~f:(u64 b)
;;

let code
  ?(magic = Tags.magic)
  ?(version = Tags.version)
  ?(tables = [ table [ ty_var 0 ] ])
  ?(captures = [])
  ?(viewpoint = Tags.no_viewpoint)
  expr
  =
  build (fun b ->
    Buffer.add_string b magic;
    u16 b version;
    u16 b 0;
    u32 b (List.length tables);
    List.iter tables ~f:(Buffer.add_string b);
    u32 b (List.length captures);
    List.iter captures ~f:(fun c -> c b);
    u32 b viewpoint;
    string b "t.stag";
    List.iter [ 1; 0; 0; 1; 1; 1 ] ~f:(u32 b);
    expr b)
;;

let ocaml_reads bytes =
  Code_wire.Reader.read
    ~statics:
      { decl_ref = (fun _ -> None)
      ; annot = (fun _ -> None)
      ; type_expr = (fun _ -> None)
      ; viewpoint = (fun _ -> None)
      ; sealed_ty = (fun _ -> None)
      }
    ~stamps:(Stamp_counter.create ())
    ~owner:(Typed.Ident.Owner.create ())
    bytes
  |> Or_error.ignore_m
;;

(* The C reader in a child, as rejecting code is fatal there: what it says on
   stderr, or that it accepted the code. *)
let c_says bytes ~layouts =
  let read_fd, write_fd = Core_unix.pipe () in
  match Core_unix.fork () with
  | `In_the_child ->
    Core_unix.close read_fd;
    Core_unix.dup2 ~src:write_fd ~dst:Core_unix.stderr ();
    c_reads bytes layouts;
    Out_channel.output_string stderr "accepted";
    Out_channel.flush stderr;
    Core_unix.exit_immediately 0
  | `In_the_parent child ->
    Core_unix.close write_fd;
    let said = In_channel.input_all (Core_unix.in_channel_of_descr read_fd) in
    Core_unix.close read_fd;
    let status = Core_unix.waitpid child in
    if String.is_empty said
    then
      raise_s
        [%message
          "C reader produced no output" (status : Core_unix.Exit_or_signal.t)];
    String.strip said
;;

let both ?(layouts = [||]) bytes =
  print_s
    [%message
      ""
        ~ocaml:(ocaml_reads bytes : unit Or_error.t)
        ~c:(c_says bytes ~layouts : string)]
;;

let%expect_test "well-formed code is read by both" =
  both (code (int_lit 1));
  both
    ~layouts:[| 8, [||] |]
    (code ~captures:[ capture "x" ] (var Capture (fun b -> u32 b 0)));
  both
    ~layouts:[| 1032, [| 0; 128 |] |]
    (code
       ~captures:[ capture ~bytes:1032 ~bitmap:[ 1; 0; 1 ] "x" ]
       (var Capture (fun b -> u32 b 0)));
  [%expect
    {|
    ((ocaml (Ok ())) (c accepted))
    ((ocaml (Ok ())) (c accepted))
    ((ocaml (Ok ())) (c accepted))
    |}]
;;

let%expect_test "v7 single-pointer capture rejected before reading the bitmap" =
  let string_ty b =
    u8 b (Tags.Ty_entry.to_int Con);
    u8 b (Tags.Path_root.to_int Program);
    u32 b 0;
    string b "string";
    u32 b 0
  in
  let v7_string_capture b =
    capture_prefix "s" b;
    u32 b 0;
    (* One pointer word, with no following bitmap in v7. *)
    u32 b 1
  in
  both
    ~layouts:[| 8, [| 0 |] |]
    (code
       ~version:7
       ~tables:[ table [ string_ty ] ]
       ~captures:[ v7_string_capture ]
       (var Capture (fun b -> u32 b 0)));
  [%expect
    {|
    ((ocaml
      (Error ("Code_wire.Reader: unsupported version" (version 7) (expected 9))))
     (c
      "stag runtime fatal error: stag_rt_quote_build: code of version 7 (flags 0), expected 9"))
    |}]
;;

let%expect_test "both readers require canonical capture bitmaps" =
  List.iter
    [ 8, [ 2 ]; 9, [ 1 ]; 8, [ 0 ]; 520, [ 1; 0 ]; 512, [ 0; 1 ] ]
    ~f:(fun (bytes, bitmap) ->
      both
        ~layouts:[| bytes, [||] |]
        (code
           ~captures:[ capture ~bytes ~bitmap "x" ]
           (var Capture (fun b -> u32 b 0))));
  [%expect
    {|
    ((ocaml
      (Error (Code_wire.Reader "pointer bitmap exceeds capture size" (pos 68))))
     (c
      "stag runtime fatal error: stag_rt_quote_build: pointer bitmap exceeds block size (ptrdata=2, size_words=1)"))
    ((ocaml
      (Error (Code_wire.Reader "unaligned pointer-bearing capture" (pos 68))))
     (c
      "stag runtime fatal error: stag_rt_quote_build: pointer-bearing block size 9 is not a multiple of 8"))
    ((ocaml
      (Error (Code_wire.Reader "trailing zero capture bitmap word" (pos 68))))
     (c
      "stag runtime fatal error: stag_rt_quote_build: trailing zero capture bitmap word"))
    ((ocaml
      (Error (Code_wire.Reader "trailing zero capture bitmap word" (pos 76))))
     (c
      "stag runtime fatal error: stag_rt_quote_build: trailing zero capture bitmap word"))
    ((ocaml
      (Error (Code_wire.Reader "pointer bitmap exceeds capture size" (pos 76))))
     (c
      "stag runtime fatal error: stag_rt_quote_build: pointer bitmap exceeds block size (ptrdata=65, size_words=64)"))
    |}]
;;

let%expect_test "malformed code is rejected by both" =
  List.iter
    [ "bad magic", code ~magic:"XXXX" (int_lit 1)
    ; "other version", code ~version:(Tags.version + 1) (int_lit 1)
    ; "truncated", String.drop_suffix (code (int_lit 1)) 1
    ; "trailing byte", code (int_lit 1) ^ "\000"
    ; ( "unknown expr tag"
      , code (fun b ->
          u8 b 0xff;
          ty_ref 0 b) )
    ; "type of no instance", code (int_lit ~ty:(ty_ref ~instance:1 0) 1)
    ; "type of no entry", code (int_lit ~ty:(ty_ref 1) 1)
    ; ( "intrinsic of no index"
      , code
          (var Inexpressible_intrinsic (fun b ->
             u32 b (List.length Intrinsic.all))) )
      (* C can't know the program's viewpoints (see [parse_code_prefix]). *)
    ; "viewpoint of no static", code ~viewpoint:0 (int_lit 1)
    ; ( "type table shorter than its count"
      , code ~tables:[ build (fun b -> u32 b 2) ] (int_lit 1) )
    ]
    ~f:(fun (what, bytes) ->
      print_endline what;
      both bytes);
  [%expect
    {|
    bad magic
    ((ocaml (Error (Code_wire.Reader "not code (bad magic)" (pos 0))))
     (c "stag runtime fatal error: stag_rt_quote_build: not code (bad magic)"))
    other version
    ((ocaml
      (Error ("Code_wire.Reader: unsupported version" (version 10) (expected 9))))
     (c
      "stag runtime fatal error: stag_rt_quote_build: code of version 10 (flags 0), expected 9"))
    truncated
    ((ocaml (Error (Code_wire.Reader "unexpected end of code" (pos 77))))
     (c
      "stag runtime fatal error: stag_rt_quote_build: unexpected EOF at offset 77 (need 8, len 84)"))
    trailing byte
    ((ocaml (Error (Code_wire.Reader "trailing bytes" (pos 85))))
     (c
      "stag runtime fatal error: stag_rt_quote_build: trailing bytes (85 of 86)"))
    unknown expr tag
    ((ocaml (Error (Code_wire.Reader "invalid expression tag" (pos 68))))
     (c "stag runtime fatal error: stag_rt_quote_build: invalid expr tag 255"))
    type of no instance
    ((ocaml (Error (Code_wire.Reader "a type of no instance" (pos 76))))
     (c
      "stag runtime fatal error: stag_rt_quote_build: a type of instance 1 of 1"))
    type of no entry
    ((ocaml
      (Error (Code_wire.Reader "a type of an entry that is no type" (pos 76))))
     (c "stag runtime fatal error: stag_rt_quote_build: type 1 of 1"))
    intrinsic of no index
    ((ocaml (Error (Code_wire.Reader "an intrinsic of no index" (pos 81))))
     (c "stag runtime fatal error: stag_rt_quote_build: intrinsic 56 of 56"))
    viewpoint of no static
    ((ocaml (Error (Code_wire.Reader "unknown viewpoint" (pos 33))))
     (c accepted))
    type table shorter than its count
    ((ocaml (Error (Code_wire.Reader "a type table of another length" (pos 20))))
     (c "stag runtime fatal error: stag_rt_quote_build: a type table of 2 bytes"))
    |}];
  print_endline "capture of no index";
  both
    ~layouts:[| 8, [||] |]
    (code ~captures:[ capture "x" ] (var Capture (fun b -> u32 b 1)));
  print_endline "invalid capture kind";
  both
    ~layouts:[| 8, [||] |]
    (code
       ~captures:
         [ (fun b ->
             u8 b 99;
             string b "x";
             u32 b 0)
         ]
       (int_lit 1));
  print_endline "polymorphic capture referring forward";
  both
    ~layouts:[| 8, [||] |]
    (code
       ~captures:
         [ (fun b ->
             u8 b (Tags.Capture_kind.to_int Poly);
             string b "f";
             u32 b 0;
             u32 b 0;
             u32 b 1;
             u32 b 0)
         ]
       (int_lit 1));
  [%expect
    {|
    capture of no index
    ((ocaml (Error (Code_wire.Reader "a capture of no index" (pos 112))))
     (c "stag runtime fatal error: stag_rt_quote_build: capture 1 of 1"))
    invalid capture kind
    ((ocaml (Error (Code_wire.Reader "invalid capture kind tag" (pos 30))))
     (c "stag runtime fatal error: stag_rt_quote_build: invalid capture kind 99"))
    polymorphic capture referring forward
    ((ocaml
      (Error
       (Code_wire.Reader "a polymorphic capture referring forward" (pos 51))))
     (c
      "stag runtime fatal error: stag_rt_quote_build: polymorphic capture 0 refers to 0"))
    |}]
;;

(* C keeps type tables as it reads them, so only OCaml checks them; their
   malformations are rejected as the code is read, before any check. *)
let%expect_test "malformed type tables are rejected when read" =
  List.iter
    [ "reference out of the table", [ tuple [ 1 ] ]
    ; "a row where a type is", [ tuple [ 1 ]; row_empty ]
    ; "a cycle through only a tuple", [ tuple [ 0 ] ]
    ; ( "a cycle through only a row's rest"
      , [ record 1; row_extend ~presence:2 ~ty:0 ~rest:1; present ] )
    ]
    ~f:(fun (what, entries) ->
      print_s
        [%message
          what
            ~ocaml:
              (ocaml_reads (code ~tables:[ table entries ] (int_lit 1))
               : unit Or_error.t)]);
  print_s
    [%message
      "a node typed by a row"
        ~ocaml:
          (ocaml_reads (code ~tables:[ table [ row_empty ] ] (int_lit 1))
           : unit Or_error.t)];
  [%expect
    {|
    ("reference out of the table"
     (ocaml
      (Error
       (Code_wire.Reader ("Type_table: no such entry" (index 0) (child 1))
        (pos 29)))))
    ("a row where a type is"
     (ocaml
      (Error
       (Code_wire.Reader
        ("Type_table: an entry of another kind" (index 0) (child 1) (kind Row)
         (expected Ty))
        (pos 30)))))
    ("a cycle through only a tuple"
     (ocaml
      (Error
       (Code_wire.Reader
        ("Type_table: a cycle through no type constructor" (index 0)) (pos 29)))))
    ("a cycle through only a row's rest"
     (ocaml
      (Error
       (Code_wire.Reader
        ("Type_table: a cycle through no type constructor" (index 1)) (pos 49)))))
    ("a node typed by a row"
     (ocaml
      (Error (Code_wire.Reader "a type of an entry that is no type" (pos 72)))))
    |}]
;;
