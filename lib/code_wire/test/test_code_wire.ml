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
      | Prelude -> ()));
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

(* [body] written, the number of references it makes, and it read back. *)
let write_and_read (body, viewpoint) =
  let refs = Queue.create () in
  let viewpoints = Queue.create () in
  let sealed = Queue.create () in
  let%bind.Or_error written =
    Code_wire.Writer.write
      ~statics:
        { decl_ref = (fun r -> Statics.add refs (Static.Decl_ref r))
        ; annot = (fun a -> Statics.add refs (Static.Annot a))
        ; type_expr = (fun t -> Statics.add refs (Static.Type_expr t))
        ; viewpoint = Statics.add viewpoints
        ; sealed_ty =
            (function
              | None -> 0
              | Some ty -> 1 + Statics.add sealed ty)
        }
      ~holes:None_
      ~types:Code_wire.Writer.Types.as_they_are
      ~captures:[]
      ~viewpoint:(Some viewpoint)
      body
  in
  let static f i = Option.bind (Statics.find refs i) ~f in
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
        ; sealed_ty = (fun i -> Statics.find sealed (i - 1))
        }
      ~stamps:(Stamp_counter.create ())
      ~owner:(Typed.Ident.Owner.create ())
      written.bytes
  in
  written, Queue.length refs, read
;;

external through_c
  :  string
  -> int
  -> string * int array * int
  = "stag_code_wire_test_through_c"

(* [written] read by the C runtime and written back: the same bytes, its
   references in the same order. *)
let same_through_c (written : Code_wire.Writer.Written.t) ~num_statics =
  let bytes, refs, num_refs = through_c written.bytes num_statics in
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
    ((bytes 76) (same_through_c true)
     (read
      ((expr
        ((desc
          (In_viewpoint (viewpoint "") (sealed_ty ())
           (expr ((desc (Lit (Int 1))) (ty ((instance 0) (entry 0)))))))
         (ty ((instance 0) (entry 0)))))
       (instances (((entries ((Con int ())))))) (captures ()))))
    ((bytes 488) (same_through_c true)
     (read
      ((expr
        ((desc
          (In_viewpoint (viewpoint "") (sealed_ty ())
           (expr
            ((desc
              (Fun (args (x/0))
               (annots
                ((x/0
                  ((ty
                    ((Con (<int> @ test.stag:3:21-24) ()) @ test.stag:3:21-24))))))
               (body
                ((desc
                  (Let (ident y/1) (args ()) (annots ()) (result_annot ())
                   (mode ())
                   (body
                    ((desc
                      (App
                       ((desc
                         (App
                          ((desc (Var (Prim Int.add)))
                           (ty ((instance 0) (entry 8))))
                          ((desc (Var (Local x/0)))
                           (ty ((instance 0) (entry 0))))))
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
             (ty ((instance 0) (entry 6)))))))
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
                (access Writable))))
             (curry
              (Fixed
               ((stage Nonportable) (provenance Gc) (locality Regional)
                (access Writable)))))
            (Arrow (arg 0) (res 7) (arg_mode (Var 5)) (res_mode (Var 4))
             (curry
              (Fixed
               ((stage Nonportable) (provenance Gc) (locality Regional)
                (access Writable))))))))))
       (captures ()))))
    ((bytes 354) (same_through_c true)
     (read
      ((expr
        ((desc
          (In_viewpoint (viewpoint "") (sealed_ty ())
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
             (ty ((instance 0) (entry 2)))))))
         (ty ((instance 0) (entry 2)))))
       (instances
        (((entries
           ((Con int ()) (Con prelude.list ((Ty 0)))
            (Arrow (arg 1) (res 0) (arg_mode (Var 2)) (res_mode (Var 1))
             (curry (Var 0)))
            (Tuple (0 1)) (Con prelude.box ((Ty 3))))))))
       (captures ()))))
    ((bytes 298) (same_through_c true)
     (read
      ((expr
        ((desc
          (In_viewpoint (viewpoint "") (sealed_ty ())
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
                      (Field
                       ((desc (Var (Local r/0))) (ty ((instance 0) (entry 0))))
                       a))
                     (ty ((instance 0) (entry 1))))
                    ((desc
                      (Record_update
                       (expr
                        ((desc (Var (Local r/0))) (ty ((instance 0) (entry 0)))))
                       (fields
                        ((b
                          ((desc (Lit (String t))) (ty ((instance 0) (entry 4)))))))))
                     (ty ((instance 0) (entry 0)))))))
                 (ty ((instance 0) (entry 2)))))))
             (ty ((instance 0) (entry 3)))))))
         (ty ((instance 0) (entry 3)))))
       (instances
        (((entries
           ((Con r ()) (Con int ()) (Tuple (1 0))
            (Arrow (arg 0) (res 2) (arg_mode (Var 2)) (res_mode (Var 1))
             (curry (Var 0)))
            (Con string ()))))))
       (captures ()))))
    ((bytes 562) (same_through_c true)
     (read
      ((expr
        ((desc
          (In_viewpoint (viewpoint "") (sealed_ty ())
           (expr
            ((desc
              (Fun (args (x/0))
               (annots ((x/0 ((mode ((Atoms (Portable)) @ test.stag:7:21-29))))))
               (body
                ((desc
                  (Let (ident id/1) (args (y/2)) (annots ()) (result_annot ())
                   (mode ())
                   (body
                    ((desc (Var (Local y/2))) (ty ((instance 0) (entry 7)))))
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
                               ((desc (Lit (Int 1)))
                                (ty ((instance 0) (entry 1))))))
                             (ty ((instance 0) (entry 1))))
                            ((desc
                              (App
                               ((desc (Var (Local id/1)))
                                (ty ((instance 0) (entry 9))))
                               ((desc (Lit (String s)))
                                (ty ((instance 0) (entry 2))))))
                             (ty ((instance 0) (entry 2))))
                            ((desc (Var (Local z/3)))
                             (ty ((instance 0) (entry 4)))))))
                         (ty ((instance 0) (entry 5)))))))
                     (ty ((instance 0) (entry 5)))))))
                 (ty ((instance 0) (entry 5)))))))
             (ty ((instance 0) (entry 6)))))))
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
