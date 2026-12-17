open! Import

(* The quotes of [source]'s toplevels, in order. *)
let quotes source =
  let program =
    match Parser.program ~file:"test.stag" source with
    | Ok p -> p
    | Error err -> raise_s [%message "Parse error" (err : Parser.Error.t)]
  in
  let driver =
    match Driver.check ~interpreter:Runtime_eval.interpreter program with
    | Ok d -> d
    | Error failed ->
      raise_s
        [%message
          "Typecheck error"
            (failed.errors : Stag_typecheck.Typecheck_error.t list)]
  in
  let checked = Driver.checked driver in
  let found = Queue.create () in
  let rec walk (expr : Typed.Expr.t) =
    match expr.desc with
    | Quote { body; viewpoint } -> Queue.enqueue found (body, viewpoint)
    | _ -> Typed.Expr.iter_children expr ~f:(fun _ child -> walk child)
  in
  List.iter checked.program.sccs ~f:(fun scc ->
    List.iter scc.members ~f:(fun (toplevel : Typed.Toplevel.t) ->
      match (Typed.Toplevel_ident.name toplevel.ident).module_.root with
      | Program -> walk toplevel.body
      | Prelude | Self _ | Local _ -> ()));
  Queue.to_list found
;;

(* Each static a writer refers to, by its index. *)
module Statics = struct
  let add q x =
    Queue.enqueue q x;
    Queue.length q - 1
  ;;

  let find q i =
    if i >= 0 && i < Queue.length q then Some (Queue.get q i) else None
  ;;
end

module Static = struct
  type t =
    | Decl_ref of Decl_ref.t
    | Annot of Syntax.Annot.t
    | Type_expr of Syntax.Type_expr.t
end

external through_c
  :  string
  -> int
  -> (int * int array) array
  -> string * int array * int * int array
  = "stag_code_wire_test_through_c"

let write ~captures (body, viewpoint) =
  let refs = Queue.create () in
  let viewpoints = Queue.create () in
  let sealed = Queue.create () in
  let%map.Or_error written =
    Code_wire.Writer.write
      ~statics:
        { decl_ref = (fun r -> Statics.add refs (Static.Decl_ref r))
        ; annot = (fun a -> Statics.add refs (Static.Annot a))
        ; type_expr = (fun t -> Statics.add refs (Static.Type_expr t))
        ; viewpoint = Statics.add viewpoints
        ; sealed_ty =
            (fun ty -> Code_wire.Tags.no_sealed_ty + 1 + Statics.add sealed ty)
        }
      ~holes:None_
      ~types:Code_wire.Writer.Types.as_they_are
      ~captures
      ~viewpoint:(Some viewpoint)
      body
  in
  written, refs, viewpoints, sealed
;;

(* [body] written, the number of references it makes, and it read back. *)
let write_and_read ?(captures = []) ?(via_c = false) quote =
  let%bind.Or_error written, refs, viewpoints, sealed = write ~captures quote in
  let bytes, ref_index, sources =
    if via_c
    then (
      let layouts =
        List.map captures ~f:(fun capture ->
          match capture.kind with
          | Plain { box; _ } ->
            let pointers = Bitmap.of_words box.ptr_bitmap in
            box.bytes, Array.of_list (Bitmap.to_word_indices pointers)
          | Poly _ -> assert false)
        |> Array.of_list
      in
      let bytes, indices, count, order =
        through_c written.bytes (Queue.length refs) layouts
      in
      bytes, (fun i -> if i >= count then -1 else indices.(i)), Some order)
    else written.bytes, Fn.id, None
  in
  let static f i = Option.bind (Statics.find refs (ref_index i)) ~f in
  let%map.Or_error read =
    Code_wire.Reader.read
      ~statics:
        { decl_ref =
            static (function
              | Static.Decl_ref r -> Some r
              | _ -> None)
        ; annot =
            static (function
              | Static.Annot a -> Some a
              | _ -> None)
        ; type_expr =
            static (function
              | Static.Type_expr t -> Some t
              | _ -> None)
        ; viewpoint = Statics.find viewpoints
        ; sealed_ty =
            (fun i -> Statics.find sealed (i - Code_wire.Tags.no_sealed_ty - 1))
        }
      ~stamps:(Stamp_counter.create ())
      ~owner:(Typed.Ident.Owner.create ())
      bytes
  in
  Option.iter sources ~f:(fun order ->
    let input = Array.of_list captures in
    let decoded = Array.of_list read.captures in
    assert (Array.length decoded = Array.length input);
    Array.iteri order ~f:(fun i source ->
      let src = input.(source) in
      let dst = decoded.(i) in
      assert (Value_name.equal src.ident.name dst.ident.name);
      match src.kind, dst.kind with
      | Plain a, Plain b -> assert (Run_code.Capture_box.equal a.box b.box)
      | _ -> assert false));
  written, Queue.length refs, read
;;

(* [written] read by the C runtime and written back: the same bytes, its
   references in the same order. *)
let same_through_c (written : Code_wire.Writer.Written.t) ~num_statics =
  let bytes, refs, num_refs, _ = through_c written.bytes num_statics [||] in
  let refs = Array.sub refs ~pos:0 ~len:num_refs in
  String.equal bytes written.bytes
  && [%equal: int array] refs (Array.init num_statics ~f:Fn.id)
;;

let print_quotes source =
  List.iter (quotes source) ~f:(fun quote ->
    match write_and_read quote with
    | Error error -> print_s [%message "error" (error : Error.t)]
    | Ok (written, num_statics, read) ->
      print_s
        [%message
          ""
            ~bytes:(String.length written.bytes : int)
            ~same_through_c:(same_through_c written ~num_statics : bool)
            (read : Run_code.Decoded.Code.t)])
;;

let%expect_test "round trip" =
  print_quotes
    {|
let c1 = .< 1 >.
let c2 = .< fun (x : int) -> let y = Int.add x 2 in (y, "s", 'c', true, ()) >.
let c3 = .< fun l -> match l with | [] -> 0 | Cons *(x, _) -> x >.
type r = { a : int; b : string }
let c4 = .< fun (r : r) -> (r.a, { r with b = "t" }) >.
let c5 = .< fun (x @ portable) -> let id y = y in let z = .< x >. in (id 1, id "s", z) >.
|};
  [%expect
    {|
    ((bytes 100) (same_through_c true)
     (read
      ((viewpoint ("")) (loc test.stag:2:12-13)
       (expr ((desc (Lit (Int 1))) (ty ((instance 0) (entry 0)))))
       (instances (((entries ((Con int ())))))) (captures ()))))
    ((bytes 513) (same_through_c true)
     (read
      ((viewpoint ("")) (loc test.stag:3:12-75)
       (expr
        ((desc
          (Fun (args (x/0))
           (annots
            ((x/0
              ((ty ((Con (<int> @ test.stag:3:21-24) ()) @ test.stag:3:21-24))))))
           (body
            ((desc
              (Let (ident y/1) (args ()) (annots ()) (result_annot ()) (mode ())
               (body
                ((desc
                  (App
                   ((desc
                     (App
                      ((desc (Var (Prim Int.add))) (ty ((instance 0) (entry 8))))
                      ((desc (Var (Local x/0))) (ty ((instance 0) (entry 0))))))
                    (ty ((instance 0) (entry 7))))
                   ((desc (Lit (Int 2))) (ty ((instance 0) (entry 0))))))
                 (ty ((instance 0) (entry 0)))))
               (in_
                ((desc
                  (Tuple
                   (((desc (Var (Local y/1))) (ty ((instance 0) (entry 0))))
                    ((desc (Lit (String s))) (ty ((instance 0) (entry 1))))
                    ((desc (Lit (Char c))) (ty ((instance 0) (entry 2))))
                    ((desc (Lit (Bool true))) (ty ((instance 0) (entry 3))))
                    ((desc (Lit Unit)) (ty ((instance 0) (entry 4)))))))
                 (ty ((instance 0) (entry 5)))))))
             (ty ((instance 0) (entry 5)))))))
         (ty ((instance 0) (entry 6)))))
       (instances
        (((entries
           ((Con int ()) (Con string ()) (Con char ()) (Con bool ())
            (Con unit ()) (Tuple (0 1 2 3 4))
            (Arrow (arg 0) (res 5) (arg_mode (Var 2)) (res_mode (Var 1))
             (curry (Var 0)))
            (Arrow (arg 0) (res 0) (arg_mode (Var 3))
             (res_mode
              (Fixed
               ((stage Nonportable) (provenance Gc) (locality Global)
                (access Writable) (ownership Owned))))
             (curry
              (Fixed
               ((stage Nonportable) (provenance Gc) (locality Regional)
                (access Writable) (ownership Owned)))))
            (Arrow (arg 0) (res 7) (arg_mode (Var 5)) (res_mode (Var 4))
             (curry
              (Fixed
               ((stage Nonportable) (provenance Gc) (locality Regional)
                (access Writable) (ownership Owned))))))))))
       (captures ()))))
    ((bytes 378) (same_through_c true)
     (read
      ((viewpoint ("")) (loc test.stag:4:12-63)
       (expr
        ((desc
          (Fun (args (l/0)) (annots ())
           (body
            ((desc
              (Match
               (scrutinee
                ((desc (Var (Local l/0))) (ty ((instance 0) (entry 1)))))
               (cases
                ((((desc (Construct prelude.Nil ()))
                   (ty ((instance 0) (entry 1))))
                  ((desc (Lit (Int 0))) (ty ((instance 0) (entry 0)))))
                 (((desc
                    (Construct prelude.Cons
                     (((desc
                        (Deref
                         ((desc
                           (Tuple
                            (((desc (Var x/1)) (ty ((instance 0) (entry 0))))
                             ((desc Any) (ty ((instance 0) (entry 1)))))))
                          (ty ((instance 0) (entry 3))))))
                       (ty ((instance 0) (entry 4)))))))
                   (ty ((instance 0) (entry 1))))
                  ((desc (Var (Local x/1))) (ty ((instance 0) (entry 0)))))))
               (exception_cases ())))
             (ty ((instance 0) (entry 0)))))))
         (ty ((instance 0) (entry 2)))))
       (instances
        (((entries
           ((Con int ()) (Con prelude.list ((Ty 0)))
            (Arrow (arg 1) (res 0) (arg_mode (Var 2)) (res_mode (Var 1))
             (curry (Var 0)))
            (Tuple (0 1)) (Con prelude.box ((Ty 3))))))))
       (captures ()))))
    ((bytes 321) (same_through_c true)
     (read
      ((viewpoint ("")) (loc test.stag:6:12-52)
       (expr
        ((desc
          (Fun (args (r/0))
           (annots
            ((r/0
              ((ty ((Con (<r> @ test.stag:6:21-22) ()) @ test.stag:6:21-22))))))
           (body
            ((desc
              (Tuple
               (((desc
                  (Field ((desc (Var (Local r/0))) (ty ((instance 0) (entry 0))))
                   a))
                 (ty ((instance 0) (entry 1))))
                ((desc
                  (Record_update
                   (expr
                    ((desc (Var (Local r/0))) (ty ((instance 0) (entry 0)))))
                   (fields
                    ((b ((desc (Lit (String t))) (ty ((instance 0) (entry 4)))))))))
                 (ty ((instance 0) (entry 0)))))))
             (ty ((instance 0) (entry 2)))))))
         (ty ((instance 0) (entry 3)))))
       (instances
        (((entries
           ((Con r ()) (Con int ()) (Tuple (1 0))
            (Arrow (arg 0) (res 2) (arg_mode (Var 2)) (res_mode (Var 1))
             (curry (Var 0)))
            (Con string ()))))))
       (captures ()))))
    ((bytes 583) (same_through_c true)
     (read
      ((viewpoint ("")) (loc test.stag:7:12-86)
       (expr
        ((desc
          (Fun (args (x/0))
           (annots ((x/0 ((mode ((Atoms (Portable)) @ test.stag:7:21-29))))))
           (body
            ((desc
              (Let (ident id/1) (args (y/2)) (annots ()) (result_annot ())
               (mode ())
               (body ((desc (Var (Local y/2))) (ty ((instance 0) (entry 7)))))
               (in_
                ((desc
                  (Let (ident z/3) (args ()) (annots ()) (result_annot ())
                   (mode ())
                   (body
                    ((desc
                      (Quote
                       (body
                        ((desc (Var (Persistent_local x/0)))
                         (ty ((instance 0) (entry 0)))))
                       (viewpoint "")))
                     (ty ((instance 0) (entry 4)))))
                   (in_
                    ((desc
                      (Tuple
                       (((desc
                          (App
                           ((desc (Var (Local id/1)))
                            (ty ((instance 0) (entry 8))))
                           ((desc (Lit (Int 1))) (ty ((instance 0) (entry 1))))))
                         (ty ((instance 0) (entry 1))))
                        ((desc
                          (App
                           ((desc (Var (Local id/1)))
                            (ty ((instance 0) (entry 9))))
                           ((desc (Lit (String s)))
                            (ty ((instance 0) (entry 2))))))
                         (ty ((instance 0) (entry 2))))
                        ((desc (Var (Local z/3))) (ty ((instance 0) (entry 4)))))))
                     (ty ((instance 0) (entry 5)))))))
                 (ty ((instance 0) (entry 5)))))))
             (ty ((instance 0) (entry 5)))))))
         (ty ((instance 0) (entry 6)))))
       (instances
        (((entries
           ((Ty_var 0) (Con int ()) (Con string ()) (Row_var 0)
            (Code (inner 0) (context 3) (mode (Var 0))) (Tuple (1 2 4))
            (Arrow (arg 0) (res 5) (arg_mode (Var 3)) (res_mode (Var 2))
             (curry (Var 1)))
            (Ty_var 1)
            (Arrow (arg 1) (res 1) (arg_mode (Var 6)) (res_mode (Var 5))
             (curry (Var 4)))
            (Arrow (arg 2) (res 2) (arg_mode (Var 9)) (res_mode (Var 8))
             (curry (Var 7))))))))
       (captures ()))))
    |}]
;;

(* [table]'s types made again and written to a table: the same table, so a table
   is decoded into the types it was written from (sharing, modes and cycles
   included). *)
let table_round_trips table =
  let materialiser = Type_table.Materialiser.create table (Fresh.create ()) in
  let builder = Type_table.Builder.create () in
  Array.iteri
    (Type_table.entries table)
    ~f:(fun index (entry : Type_table.Entry.t) ->
      match entry with
      | Con _
      | Arrow _
      | Tuple _
      | Coroutine _
      | Frame _
      | Code _
      | Record _
      | Variant _
      | Package _
      | Ty_var _ ->
        let ty =
          Type_table.Materialiser.ty materialiser index ~rank:Int.max_value
        in
        ignore (Type_table.Builder.ty builder ty : int)
      | Row_empty | Row_extend _ | Row_var _ | Present | Absent | Presence_var _
        -> ());
  Type_table.equal
    table
    (Type_table.Builder.finish builder ~fix:(fun _ -> Int.Map.empty))
;;

(* Whether [a] and [b] are the same type up to renaming their variables (type,
   row, presence and mode): their tables are equal. *)
let same_up_to_renaming a b =
  let table ty =
    let builder = Type_table.Builder.create () in
    ignore (Type_table.Builder.ty builder ty : int);
    Type_table.Builder.finish builder ~fix:(fun _ -> Int.Map.empty)
  in
  Type_table.equal (table a) (table b)
;;

(* Of each quote of [source]: whether its types and bytes round trip, and the
   type of its body as decoded, which has the modes the program gave it. *)
let print_types source =
  List.iter (quotes source) ~f:(fun ((body : Typed.Expr.t), viewpoint) ->
    match write_and_read (body, viewpoint) with
    | Error error -> print_s [%message "error" (error : Error.t)]
    | Ok (written, num_statics, read) ->
      let materialiser =
        Type_table.Materialiser.create read.instances.(0) (Fresh.create ())
      in
      let decoded =
        Type_table.Materialiser.ty
          materialiser
          read.expr.ty.entry
          ~rank:Int.max_value
      in
      print_s
        [%message
          (Type.to_string_hum decoded : string)
            ~same_as_written:(same_up_to_renaming body.ty decoded : bool)
            ~tables_round_trip:
              (Array.for_all read.instances ~f:table_round_trips : bool)
            ~same_through_c:(same_through_c written ~num_statics : bool)])
;;

let%expect_test "types round trip" =
  print_types
    {|
type tree = { value : int; children : list[tree] }
type shape = Circle of int | Square of int * int
let c1 = .< fun (t : tree) -> t.children >.
let c2 = .< fun (s : shape) -> match s with Circle r -> r | Square (w, h) -> Int.mul w h >.
let c3 = .< fun x -> (x, x) >.
let c4 = .< fun (f @ local) (x : int) -> f x >.
let c5 = .< fun (x @ portable) -> .< Int.add x 1 >. >.
let c6 = .< fun (v : [`A of int | `B]) -> v >.
let c7 = .< fun (q : <int>{x : int}) -> q >.
let c8 = .< let id y = y in (id 1, id "s") >.
|};
  [%expect
    {|
    (("Type.to_string_hum decoded" "tree -> list[tree]") (same_as_written true)
     (tables_round_trip true) (same_through_c true))
    (("Type.to_string_hum decoded" "shape -> int") (same_as_written true)
     (tables_round_trip true) (same_through_c true))
    (("Type.to_string_hum decoded" "'_a -> '_a * '_a") (same_as_written true)
     (tables_round_trip true) (same_through_c true))
    (("Type.to_string_hum decoded" "(int -> '_a) -> int -> '_a")
     (same_as_written true) (tables_round_trip true) (same_through_c true))
    (("Type.to_string_hum decoded" "int -> <int>{..'_a}") (same_as_written true)
     (tables_round_trip true) (same_through_c true))
    (("Type.to_string_hum decoded" "[`A of int | `B] -> [`A of int | `B]")
     (same_as_written true) (tables_round_trip true) (same_through_c true))
    (("Type.to_string_hum decoded"
      "<int>{x : mut?'_a int} -> <int>{x : mut?'_a int}")
     (same_as_written true) (tables_round_trip true) (same_through_c true))
    (("Type.to_string_hum decoded" "int * string") (same_as_written true)
     (tables_round_trip true) (same_through_c true))
    |}]
;;

let%expect_test "modes are recorded" =
  List.iter
    (quotes
       {|
let c = .< fun (f @ local) (x : int) -> f x >.
let d = .< fun (x @ portable) -> let g (y @ local) = Int.add x y in g >.
|})
    ~f:(fun quote ->
      match write_and_read quote with
      | Error error -> print_s [%message "error" (error : Error.t)]
      | Ok (_, _, read) -> print_s [%sexp (read.instances : Type_table.t array)]);
  [%expect
    {|
    (((entries
       ((Con int ()) (Ty_var 0)
        (Arrow (arg 0) (res 1) (arg_mode (Var 2)) (res_mode (Var 1))
         (curry (Var 0)))
        (Arrow (arg 0) (res 1) (arg_mode (Var 5)) (res_mode (Var 4))
         (curry (Var 3)))
        (Arrow (arg 2) (res 3) (arg_mode (Var 8)) (res_mode (Var 7))
         (curry (Var 6)))))))
    (((entries
       ((Con int ())
        (Arrow (arg 0) (res 0) (arg_mode (Var 2)) (res_mode (Var 1))
         (curry (Var 0)))
        (Arrow (arg 0) (res 1) (arg_mode (Var 5)) (res_mode (Var 4))
         (curry (Var 3)))
        (Arrow (arg 0) (res 0) (arg_mode (Var 6))
         (res_mode
          (Fixed
           ((stage Nonportable) (provenance Gc) (locality Global)
            (access Writable) (ownership Owned))))
         (curry
          (Fixed
           ((stage Nonportable) (provenance Gc) (locality Regional)
            (access Writable) (ownership Owned)))))
        (Arrow (arg 0) (res 3) (arg_mode (Var 8)) (res_mode (Var 7))
         (curry
          (Fixed
           ((stage Nonportable) (provenance Gc) (locality Regional)
            (access Writable) (ownership Owned)))))))))
    |}]
;;

(* The values [body] embeds, as a native template's capture table has them. *)
let captures (body : Typed.Expr.t) =
  let found = Queue.create () in
  let rec walk (expr : Typed.Expr.t) =
    (match expr.desc with
     | Var (Persistent (Local ident), _)
       when not (Queue.exists found ~f:(Typed.Ident.equal ident)) ->
       Queue.enqueue found ident
     | _ -> ());
    Typed.Expr.iter_children expr ~f:(fun _ child -> walk child)
  in
  walk body;
  let types =
    Runtime_eval.Lower.runtime_types
      (Runtime_eval.Lower.create ~stamps:(Stamp_counter.create ()) ())
  in
  Queue.to_list found
  |> List.map ~f:(fun ident ->
    let ty = (ok_exn (Typed.Ident.info ident)).ty in
    let layout = Runtime_eval.Type_layout_util.layout_of_ty_exn types ty in
    { Code_wire.Capture.ident
    ; direct = true
    ; kind =
        Plain
          { ty = ty, Int.Map.empty
          ; binding = Mode.Const.min
          ; box =
              { bytes = Layout.bytes layout
              ; ptr_bitmap = Bitmap.to_words (Layout.ptr_bitmap layout)
              }
          }
    })
;;

let%expect_test "captures keep their names and types" =
  List.iter
    (quotes {|
let f (x : int) (s : string @ portable) = .< (x, s, x) >.
|})
    ~f:(fun ((body, _) as quote) ->
      match write_and_read ~via_c:true ~captures:(captures body) quote with
      | Error error -> print_s [%message "error" (error : Error.t)]
      | Ok (_, _, read) ->
        print_s [%sexp (read.captures : Run_code.Decoded.Capture.t list)];
        print_s [%sexp (read.expr : Run_code.Decoded.Expr.t)]);
  [%expect
    {|
    (((ident x/0) (direct true)
      (kind
       (Plain (ty ((instance 0) (entry 0)))
        (binding
         ((stage Const) (provenance Static) (locality Global) (access Writable)
          (ownership Owned)))
        (box ((bytes 8) (ptr_bitmap ()))))))
     ((ident s/1) (direct true)
      (kind
       (Plain (ty ((instance 0) (entry 1)))
        (binding
         ((stage Const) (provenance Static) (locality Global) (access Writable)
          (ownership Owned)))
        (box ((bytes 8) (ptr_bitmap (1))))))))
    ((desc
      (Tuple
       (((desc (Var (Persistent_local x/0))) (ty ((instance 0) (entry 0))))
        ((desc (Var (Persistent_local s/1))) (ty ((instance 0) (entry 1))))
        ((desc (Var (Persistent_local x/0))) (ty ((instance 0) (entry 0)))))))
     (ty ((instance 0) (entry 2))))
    |}]
;;

let%expect_test "template widths preserve table order and count only the poly \
                 owner"
  =
  let ((body, _) as quote) = List.hd_exn (quotes "let f (x : int) = .< x >.") in
  let capture = List.hd_exn (captures body) in
  let plain bytes ptr_bitmap =
    match capture.kind with
    | Plain p ->
      { capture with
        direct = false
      ; kind = Plain { p with box = { bytes; ptr_bitmap } }
      }
    | Poly _ -> assert false
  in
  let widths sub_captures =
    let poly = { capture with kind = Poly { poly_id = 7; sub_captures } } in
    let captures = [ plain 0 [||]; plain 3 [||]; plain 24 [| 4L |]; poly ] in
    let written, _, _, _ = ok_exn (write ~captures quote) in
    Code_wire.Reader.capture_widths written.bytes
  in
  print_s [%sexp (ok_exn (widths [ 0; 1; 2 ]) : int array)];
  print_s [%sexp (Or_error.is_error (widths [ 3 ]) : bool)];
  [%expect {|
    (0 3 24 8)
    true
    |}]
;;

let%expect_test "empty capture table and truncated header" =
  let quote = List.hd_exn (quotes "let f = .< 1 >.") in
  let written, _, _, _ = ok_exn (write ~captures:[] quote) in
  let widths = Code_wire.Reader.capture_widths in
  print_s [%sexp (ok_exn (widths written.bytes) : int array)];
  print_s [%sexp (Or_error.is_error (widths "") : bool)];
  [%expect {|
    ()
    true
    |}]
;;

let%expect_test "writer rejects invalid capture boxes before serialisation" =
  let ((body, _) as quote) = List.hd_exn (quotes "let f (x : int) = .< x >.") in
  let capture = List.hd_exn (captures body) in
  List.iter
    [ -1, [||]
    ; 0x1_0000_0000, [||]
    ; 8, [| 2L |]
    ; 9, [| 1L |]
    ; 8, [| 0L |]
    ; 520, [| 1L; 0L |]
    ]
    ~f:(fun (bytes, ptr_bitmap) ->
      let kind : _ Code_wire.Capture.Kind.t =
        match capture.kind with
        | Plain plain -> Plain { plain with box = { bytes; ptr_bitmap } }
        | Poly _ -> assert false
      in
      match write ~captures:[ { capture with kind } ] quote with
      | Ok _ -> failwith "writer accepted malformed capture"
      | Error error -> print_s [%sexp (error : Error.t)]);
  [%expect
    {|
    "capture size does not fit in u32"
    "capture size does not fit in u32"
    "pointer bitmap exceeds capture size"
    "unaligned pointer-bearing capture"
    "trailing zero capture bitmap word"
    "trailing zero capture bitmap word"
    |}]
;;

let%expect_test "mixed capture survives C boxing, GC and readback across bit 64"
  =
  let fields =
    List.init 65 ~f:(function
      | 0 | 2 | 63 | 64 -> "string"
      | _ -> "int")
    |> String.concat ~sep:" * "
  in
  let source =
    sprintf
      "let f (a : int) (b : int) (c : int) (d : int) (x : (%s) @ portable) = \
       .< (a, b, c, d, x) >."
      fields
  in
  let ((body, _) as quote) = List.hd_exn (quotes source) in
  let _, _, read =
    write_and_read ~via_c:true ~captures:(List.rev (captures body)) quote
    |> ok_exn
  in
  List.iter read.captures ~f:(fun capture ->
    match capture.kind with
    | Plain { box; _ } ->
      let words = Bitmap.to_word_indices (Bitmap.of_words box.ptr_bitmap) in
      print_s
        [%sexp
          (capture.ident : Typed.Ident.t), (box.bytes : int), (words : int list)]
    | Poly _ -> assert false);
  [%expect
    {|
    (a/0 8 ())
    (b/1 8 ())
    (c/2 8 ())
    (d/3 8 ())
    (x/4 520 (0 2 63 64))
    |}]
;;

(* A capture's type is the type the embedded value was made at: its modes are
   those the instance making the code fixed ([Mode_instance.fixed]), written as
   constants. Without them, its arrow's modes would be variables. *)
let%expect_test "a capture's type has the modes its instance fixed" =
  List.iter
    (quotes {|
let f (c : <int>{} @ portable) = .< let _ = c in 1 >.
|})
    ~f:(fun ((body, _) as quote) ->
      List.iter
        [ "fixed", true; "unfixed", false ]
        ~f:(fun (what, fixed) ->
          let captures =
            List.map (captures body) ~f:(fun capture ->
              match capture.kind with
              | Plain ({ ty = ty, _; _ } as plain) ->
                { capture with
                  kind =
                    Plain
                      { plain with
                        ty =
                          ( ty
                          , if fixed
                            then
                              Mode_instance.fixed
                                Mode_instance.empty
                                ty
                                ~polymorphic:false
                            else Int.Map.empty )
                      }
                }
              | Poly _ -> capture)
          in
          match write_and_read ~captures quote with
          | Error error -> print_s [%message "error" (error : Error.t)]
          | Ok (_, _, read) ->
            print_s
              [%message
                what
                  ~captures:(read.captures : Run_code.Decoded.Capture.t list)
                  ~instances:(read.instances : Type_table.t array)]));
  [%expect
    {|
    (fixed
     (captures
      (((ident c/0) (direct true)
        (kind
         (Plain (ty ((instance 0) (entry 2)))
          (binding
           ((stage Const) (provenance Static) (locality Global) (access Writable)
            (ownership Owned)))
          (box ((bytes 8) (ptr_bitmap (1)))))))))
     (instances
      (((entries
         ((Con int ()) Row_empty
          (Code (inner 0) (context 1)
           (mode
            (Fixed
             ((stage Nonportable) (provenance Gc) (locality Global)
              (access Writable) (ownership Owned)))))
          (Code (inner 0) (context 1) (mode (Var 0)))))))))
    (unfixed
     (captures
      (((ident c/0) (direct true)
        (kind
         (Plain (ty ((instance 0) (entry 2)))
          (binding
           ((stage Const) (provenance Static) (locality Global) (access Writable)
            (ownership Owned)))
          (box ((bytes 8) (ptr_bitmap (1)))))))))
     (instances
      (((entries
         ((Con int ()) Row_empty (Code (inner 0) (context 1) (mode (Var 0)))))))))
    |}]
;;

(* Captures from different mode-id sources may share the same integer
   [Mode.Var.id]. Fixing a mode variable on one capture must neither clobber an
   unfixed variable of the same id on another capture (or the quote body) nor
   conflict with a different fixed point on another capture. *)
let%expect_test "per-capture fixed modes do not clobber colliding mode ids" =
  let fresh_code_ty () =
    let var = Mode.Var.create (Mode.Id_source.create ()) ~rank:0 in
    Type.TCode { inner = Type.int; context = REmpty; mode = Var var }, var
  in
  let ty1, var1 = fresh_code_ty () in
  let ty2, var2 = fresh_code_ty () in
  assert (Mode.Var.id var1 = Mode.Var.id var2);
  let point_global = Mode.Const.min in
  let point_local = { Mode.Const.min with locality = Local } in
  List.iter
    (quotes
       {|
let f (c1 : <int>{} @ portable) (c2 : <int>{} @ portable) =
  .< let _ = c1 in let _ = c2 in 1 >.
|})
    ~f:(fun ((body, _) as quote) ->
      let base_caps = captures body in
      let cap1, cap2 =
        match base_caps with
        | [ c1; c2 ] -> c1, c2
        | _ -> assert false
      in
      let with_ty (cap : _ Code_wire.Capture.t) ty fixed =
        match cap.kind with
        | Plain plain -> { cap with kind = Plain { plain with ty = ty, fixed } }
        | Poly _ -> assert false
      in
      let cases =
        [ ( "one_fixed_one_open"
          , [ with_ty
                cap1
                ty1
                (Int.Map.singleton (Mode.Var.id var1) point_global)
            ; with_ty cap2 ty2 Int.Map.empty
            ] )
        ; ( "conflicting_fixed"
          , [ with_ty
                cap1
                ty1
                (Int.Map.singleton (Mode.Var.id var1) point_global)
            ; with_ty
                cap2
                ty2
                (Int.Map.singleton (Mode.Var.id var2) point_local)
            ] )
        ]
      in
      List.iter cases ~f:(fun (what, caps) ->
        match write_and_read ~captures:caps quote with
        | Error error -> print_s [%message "error" (error : Error.t)]
        | Ok (_, _, read) ->
          let cap_entries =
            List.map read.captures ~f:(fun cap ->
              match cap.kind with
              | Plain { ty = { instance; entry }; _ } ->
                ( Typed.Ident.to_string cap.ident
                , (Type_table.entries read.instances.(instance)).(entry) )
              | Poly _ -> assert false)
          in
          print_s
            [%message
              what
                ~cap_entries:(cap_entries : (string * Type_table.Entry.t) list)]));
  [%expect
    {|
    (one_fixed_one_open
     (cap_entries
      ((c1
        (Code (inner 0) (context 1)
         (mode
          (Fixed
           ((stage Const) (provenance Static) (locality Global) (access Writable)
            (ownership Owned))))))
       (c2 (Code (inner 0) (context 1) (mode (Var 0)))))))
    (conflicting_fixed
     (cap_entries
      ((c1
        (Code (inner 0) (context 1)
         (mode
          (Fixed
           ((stage Const) (provenance Static) (locality Global) (access Writable)
            (ownership Owned))))))
       (c2
        (Code (inner 0) (context 1)
         (mode
          (Fixed
           ((stage Const) (provenance Static) (locality Local) (access Writable)
            (ownership Owned)))))))))
    |}]
;;

let%expect_test "round trip: generative exceptions and first-class module \
                 package slots"
  =
  let source =
    {|
module type S = sig
  val x : int
  exception E of int
end

exception Top_exn of string

let c_local_exn = .<
  let module M = struct
    exception Boom of int
    let throw n = raise (Boom n)
  end in
  match M.throw 1 with
  | v -> v
  | exception M.Boom k -> k
>.

let c_pack_and_repack = .<
  let p = (module struct
    let x = 10
    exception E of int
  end : S) in
  let module A = (val p) in
  let q = (module A : S) in
  let module B = (val q) in
  match raise (B.E 2) with
  | v -> v
  | exception B.E n -> n
>.
|}
  in
  List.iteri (quotes source) ~f:(fun i quote ->
    match write_and_read quote with
    | Error error -> print_s [%message "error" (i : int) (error : Error.t)]
    | Ok (written, num_statics, read) ->
      let has_fresh_exn = ref false in
      let has_dyn_ctor_local = ref false in
      let has_dyn_ctor_pkg = ref false in
      let has_dyn_pat_local = ref false in
      let has_dyn_pat_pkg = ref false in
      let has_pack_exn_local = ref false in
      let has_pack_exn_pkg = ref false in
      let rec walk_pat (p : Run_code.Decoded.Pattern.t) =
        match p.desc with
        | Dynamic_exception
            { tag = Local _; arg_tys = [ _ ]; modalities = [ _ ]; args } ->
          has_dyn_pat_local := true;
          List.iter args ~f:walk_pat
        | Dynamic_exception
            { tag = Package_slot _; arg_tys = [ _ ]; modalities = [ _ ]; args }
          ->
          has_dyn_pat_pkg := true;
          List.iter args ~f:walk_pat
        | Dynamic_exception { args; _ }
        | Tuple args
        | Array { items = args; _ }
        | Construct (_, args) -> List.iter args ~f:walk_pat
        | Deref inner | Poly_variant (_, Some inner) -> walk_pat inner
        | Record fs -> List.iter fs ~f:(fun (_, p) -> walk_pat p)
        | Poly_record { fields; _ } ->
          List.iter fields ~f:(fun (_, p) -> walk_pat p)
        | Or (l, r) ->
          walk_pat l;
          walk_pat r
        | Any | Var _ | Lit _ | Poly_variant (_, None) -> ()
      and walk (e : Run_code.Decoded.Expr.t) =
        match e.desc with
        | Fresh_exn _ -> has_fresh_exn := true
        | Dynamic_exn_construct { source; modalities = _; args } ->
          (match source with
           | Static _ -> ()
           | Local _ -> has_dyn_ctor_local := true
           | Package_slot { pkg; _ } ->
             has_dyn_ctor_pkg := true;
             walk pkg);
          List.iter args ~f:walk
        | Pack { slots; _ } ->
          List.iter slots ~f:(function
            | Val sub -> walk sub
            | Mut (Package_slot { pkg; _ }) -> walk pkg
            | Mut (Local _ | Toplevel _) | Exn (Static _) -> ()
            | Exn (Local _) -> has_pack_exn_local := true
            | Exn (Package_slot { pkg; _ }) ->
              has_pack_exn_pkg := true;
              walk pkg)
        | Let { body; in_; _ } | Let_mut { body; in_; _ } ->
          walk body;
          walk in_
        | Match { scrutinee; cases; exception_cases } ->
          walk scrutinee;
          List.iter cases ~f:(fun (p, b) ->
            walk_pat p;
            walk b);
          List.iter exception_cases ~f:(fun (p, b) ->
            walk_pat p;
            walk b)
        | App (a, b)
        | Seq (a, b)
        | Index (a, b)
        | Store (a, b)
        | At_offset (a, b)
        | Yield_from (a, b) ->
          walk a;
          walk b
        | Coroutine { arg; body; _ } ->
          walk_pat arg;
          walk body
        | Fun { body; _ }
        | Yield body
        | Quote { body; _ }
        | In_viewpoint { expr = body; _ }
        | Annotated (body, _)
        | Marked (_, body)
        | Assign (_, body)
        | Deref body
        | Addr body
        | Field (body, _)
        | Poly_field (body, _)
        | Poly_restrict (body, _)
        | Package_get { pkg = body; _ }
        | Package_get_mut { pkg = body; _ }
        | Package_addr { pkg = body; _ }
        | Package_addr_mut { pkg = body; _ } -> walk body
        | Package_set_mut { pkg; value; _ } ->
          walk pkg;
          walk value
        | Tuple es | Array es | Construct (_, es) -> List.iter es ~f:walk
        | Index_set (a, b, c) ->
          walk a;
          walk b;
          walk c
        | Record fs -> List.iter fs ~f:(fun (_, e) -> walk e)
        | Record_update { expr; fields } ->
          walk expr;
          List.iter fields ~f:(fun (_, e) -> walk e)
        | Poly_record fs -> List.iter fs ~f:(fun (_, e) -> walk e)
        | Poly_extend (fs, base) | Poly_update (base, fs) ->
          walk base;
          List.iter fs ~f:(fun (_, e) -> walk e)
        | Poly_variant (_, opt) -> Option.iter opt ~f:walk
        | Splice { code; subs } ->
          walk code;
          (match subs with
           | Explicit subs -> List.iter subs ~f:(fun (_, e) -> walk e)
           | Implicit _ -> ())
        | Lit _ | Var _ | Offset _ | Expect _ | Type _ -> ()
      in
      walk read.expr;
      print_s
        [%message
          (i : int)
            ~same_through_c:(same_through_c written ~num_statics : bool)
            ~fresh_exn:(!has_fresh_exn : bool)
            ~dyn_ctor_local:(!has_dyn_ctor_local : bool)
            ~dyn_ctor_pkg:(!has_dyn_ctor_pkg : bool)
            ~dyn_pat_local:(!has_dyn_pat_local : bool)
            ~dyn_pat_pkg:(!has_dyn_pat_pkg : bool)
            ~pack_exn_local:(!has_pack_exn_local : bool)
            ~pack_exn_pkg:(!has_pack_exn_pkg : bool)]);
  [%expect
    {|
    ((i 0) (same_through_c true) (fresh_exn true) (dyn_ctor_local true)
     (dyn_ctor_pkg false) (dyn_pat_local true) (dyn_pat_pkg false)
     (pack_exn_local false) (pack_exn_pkg false))
    ((i 1) (same_through_c true) (fresh_exn true) (dyn_ctor_local false)
     (dyn_ctor_pkg true) (dyn_pat_local false) (dyn_pat_pkg true)
     (pack_exn_local true) (pack_exn_pkg true))
    |}]
;;

let%expect_test "round trip unsized package slots, Package_addr, and 'a : \
                 unsized through OCaml and C"
  =
  let source =
    {|
module type UNSIZED_WIRE = sig
  type t : unsized
  val x : t
  val mut y : t
  val tag : int
  val get : ptr[t] @ read_only -> int
end

type wire_rec = { a : int; b : string }

let id_ptr (p : ptr['a] @ 'm) : ptr['a] @ 'm with 'a : unsized = p

let q = .<
  let p : (module UNSIZED_WIRE) =
    (module struct
      type t = wire_rec
      let x = { a = 1; b = "hi" }
      let mut y = { a = 2; b = "yo" }
      let tag = 3
      let get (r : ptr[t] @ read_only) = r.*.a
    end : UNSIZED_WIRE)
  in
  let module M = (val p) in
  let px = id_ptr (&M.x) in
  let py = id_ptr (&M.y) in
  let pt = &M.tag in
  Int.add (M.get px) (Int.add (M.get py) pt.*)
>.
|}
  in
  List.iteri (quotes source) ~f:(fun i quote ->
    match write_and_read quote with
    | Error error -> print_s [%message "error" (i : int) (error : Error.t)]
    | Ok (written, num_statics, read) ->
      let has_unsized_val = ref false in
      let has_unsized_mut = ref false in
      let has_pkg_addr = ref false in
      let has_pkg_addr_mut = ref false in
      let check_slots (slots : Run_code.Decoded.Package_slot.t list) =
        List.iter slots ~f:(fun s ->
          match s.kind with
          | Unsized_val _ -> has_unsized_val := true
          | Unsized_mut _ -> has_unsized_mut := true
          | Val _ | Mut _ | Exn -> ())
      in
      let rec walk (e : Run_code.Decoded.Expr.t) =
        match e.desc with
        | Pack { slots; slot_kinds } ->
          check_slots slot_kinds;
          List.iter slots ~f:(function
            | Val sub -> walk sub
            | Mut (Package_slot { pkg; _ }) | Exn (Package_slot { pkg; _ }) ->
              walk pkg
            | Mut (Local _ | Toplevel _) | Exn (Static _ | Local _) -> ())
        | Package_addr { pkg; slot_kinds; _ } ->
          has_pkg_addr := true;
          check_slots slot_kinds;
          walk pkg
        | Package_addr_mut { pkg; slot_kinds; _ } ->
          has_pkg_addr_mut := true;
          check_slots slot_kinds;
          walk pkg
        | Let { body; in_; _ } | Let_mut { body; in_; _ } ->
          walk body;
          walk in_
        | App (a, b) | Seq (a, b) | Store (a, b) ->
          walk a;
          walk b
        | Fun { body; _ }
        | Quote { body; _ }
        | In_viewpoint { expr = body; _ }
        | Annotated (body, _)
        | Marked (_, body)
        | Deref body
        | Addr body
        | Field (body, _)
        | Package_get { pkg = body; _ }
        | Package_get_mut { pkg = body; _ } -> walk body
        | Record fs -> List.iter fs ~f:(fun (_, e) -> walk e)
        | _ -> ()
      in
      walk read.expr;
      print_s
        [%message
          (i : int)
            ~same_through_c:(same_through_c written ~num_statics : bool)
            ~unsized_val:(!has_unsized_val : bool)
            ~unsized_mut:(!has_unsized_mut : bool)
            ~pkg_addr:(!has_pkg_addr : bool)
            ~pkg_addr_mut:(!has_pkg_addr_mut : bool)]);
  [%expect
    {|
    ((i 0) (same_through_c true) (unsized_val true) (unsized_mut true)
     (pkg_addr true) (pkg_addr_mut true))
    |}]
;;
