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
      ~capture_info:(fun ~type_id:_ -> Or_error.error_string "no captures")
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
            (read : Code_wire.Reader.Read.t)])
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
    ((bytes 31) (same_through_c true)
     (read
      ((expr (In_viewpoint (viewpoint "") (sealed_ty ()) (expr (Lit (Int 1)))))
       (captures ()))))
    ((bytes 176) (same_through_c true)
     (read
      ((expr
        (In_viewpoint (viewpoint "") (sealed_ty ())
         (expr
          (Fun (args (x/0))
           (annots
            ((x/0
              ((ty ((Con (<int> @ test.stag:3:21-24) ()) @ test.stag:3:21-24))))))
           (body
            (Let (ident y/1) (args ()) (annots ()) (result_annot ()) (mode ())
             (body
              (App (App (Var (Prim Int.add)) (Var (Local x/0))) (Lit (Int 2))))
             (in_
              (Tuple
               ((Var (Local y/1)) (Lit (String s)) (Lit (Char c))
                (Lit (Bool true)) (Lit Unit))))))))))
       (captures ()))))
    ((bytes 147) (same_through_c true)
     (read
      ((expr
        (In_viewpoint (viewpoint "") (sealed_ty ())
         (expr
          (Fun (args (l/0)) (annots ())
           (body
            (Match (scrutinee (Var (Local l/0)))
             (cases
              (((Construct prelude.Nil ()) (Lit (Int 0)))
               ((Construct prelude.Cons ((Deref (Tuple ((Var x/1) Any)))))
                (Var (Local x/1)))))
             (exception_cases ())))))))
       (captures ()))))
    ((bytes 133) (same_through_c true)
     (read
      ((expr
        (In_viewpoint (viewpoint "") (sealed_ty ())
         (expr
          (Fun (args (r/0))
           (annots
            ((r/0
              ((ty ((Con (<r> @ test.stag:6:21-22) ()) @ test.stag:6:21-22))))))
           (body
            (Tuple
             ((Field (Var (Local r/0)) a)
              (Record_update (expr (Var (Local r/0)))
               (fields ((b (Lit (String t)))))))))))))
       (captures ()))))
    ((bytes 275) (same_through_c true)
     (read
      ((expr
        (In_viewpoint (viewpoint "") (sealed_ty ())
         (expr
          (Fun (args (x/0))
           (annots ((x/0 ((mode ((Atoms (Portable)) @ test.stag:7:21-29))))))
           (body
            (Let (ident id/1) (args (y/2)) (annots ()) (result_annot ())
             (mode ()) (body (Var (Local y/2)))
             (in_
              (Let (ident z/3) (args ()) (annots ()) (result_annot ()) (mode ())
               (body (Quote (body (Var (Persistent_local x/0))) (viewpoint "")))
               (in_
                (Tuple
                 ((App (Var (Local id/1)) (Lit (Int 1)))
                  (App (Var (Local id/1)) (Lit (String s))) (Var (Local z/3)))))))))))))
       (captures ()))))
    |}]
;;
