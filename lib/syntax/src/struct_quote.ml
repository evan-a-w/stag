open! Import
open Syntax

exception Error of Loc.t * string
exception Parse_error

(* Its value, of the type of a splice of its kind. *)
module Bound = struct
  type t =
    { antiquote : Antiquote.t
    ; name : string
    }

  let type_ (kind : Antiquote.Kind.t) ~loc : Type_expr.t =
    let con ?(args = []) name : Type_expr.t =
      Located.create
        ~loc
        (Type_expr.Con (Located.create ~loc (Decl_path.resolved name), args))
    in
    match kind with
    | Item ->
      con Prelude_name.list ~args:[ Ty (con Prelude_name.Stag.Toplevel.t) ]
    | Type_expr -> con Prelude_name.Stag.Type_expr.t
    | Type_kind -> con Prelude_name.Stag.Type_decl.Kind.t
    | Expr -> con Prelude_name.Stag.Expr.t
  ;;

  let referenced_value_names antiquotes =
    let names = String.Hash_set.create () in
    let default =
      Traverse.Visitor.default ~enter:(fun () _ -> ()) ~into_expansions:true
    in
    let visitor =
      { default with
        decl_path =
          (fun () namespace p ->
            (match namespace, p.txt with
             | Value, Path path ->
               (match Path.names path with
                | Some [ name ] -> Hash_set.add names name
                | Some _ | None -> ())
             | _ -> ());
            p)
      ; expr =
          (fun v () _ (e : Expr.t) ->
            (match e.txt with
             | Splice { subs = Some subs; _ } ->
               List.iter subs ~f:(fun (name, expr) ->
                 if Option.is_none expr then Hash_set.add names name.txt)
             | Forget (hidden, _) ->
               List.iter hidden ~f:(fun name -> Hash_set.add names name.txt)
             | _ -> ());
            Traverse.expr v () e)
      }
    in
    List.iter antiquotes ~f:(fun (antiquote : Antiquote.t) ->
      ignore
        (visitor.expr visitor () Traverse.Child.same antiquote.expr : Expr.t));
    names
  ;;

  (* Valid, so that erased code holding the expansion is syntax, and unused as a
     value name in any antiquote, so that none captures the bindings before it. *)
  let prefix antiquotes =
    let used = referenced_value_names antiquotes in
    let count = List.length antiquotes in
    let rec go prefix =
      if List.exists (List.init count ~f:Fn.id) ~f:(fun i ->
           Hash_set.mem used (sprintf "%s%d" prefix i))
      then go (prefix ^ "_")
      else prefix
    in
    go "antiquote_"
  ;;

  let var t ~loc : Expr.t =
    Located.create ~loc (Expr.Var (Path (Path.name t.name), Annot.none))
  ;;

  let bind t ~(in_ : Expr.t) : Expr.t =
    let loc = t.antiquote.loc in
    Located.create
      ~loc:in_.loc
      (Expr.Let
         ( Binder.Name (Located.create ~loc t.name)
         , []
         , []
         , { ty = Some (type_ t.antiquote.kind ~loc); mode = None }
         , t.antiquote.expr
         , in_ ))
  ;;
end

(* Validates the exact tree [Lift.program] traverses, after antiquotes have been
   replaced by placeholders. Raises [Parse_error] if an [Expr.Error] is present
   so lifting bails cleanly, and [Error] on unsupported constructs. *)
let validate toplevels =
  let has_error = ref false in
  let default =
    Traverse.Visitor.default ~enter:(fun () _ -> ()) ~into_expansions:false
  in
  let visitor =
    { default with
      expr =
        (fun v () _ (e : Expr.t) ->
          match e.txt with
          | Error ->
            has_error := true;
            e
          | Implicit_app _
          | Let (_, _ :: _, _, _, _, _)
          | Let_nonrec (_, _ :: _, _, _, _, _)
          | Fun (_ :: _, _, _) ->
            raise
              (Error (e.loc, "A struct quote can't hold modular implicits yet"))
          | _ -> Traverse.expr v () e)
    ; type_expr =
        (fun v () (ty : Type_expr.t) ->
          match ty.txt with
          | Bounded _ ->
            raise
              (Error
                 (ty.loc, "A struct quote can't hold a `where` constraint yet"))
          | Curried_arrow (_, mode, _) ->
            raise
              (Error
                 ( mode.loc
                 , "A curried arrow mode (`-> @(...)`) is only allowed in a \
                    signature, not in a struct quote" ))
          | Implicit_arrow _ ->
            raise
              (Error (ty.loc, "A struct quote can't hold modular implicits yet"))
          | Constrained (_, cs)
            when List.exists cs ~f:(function
                   | Mode_expr.Constraint.Row_implicit _ -> true
                   | Submode _ | Pointer_free _ | Unsized _ -> false) ->
            raise
              (Error
                 ( ty.loc
                 , "A struct quote can't hold row implicit constraints yet" ))
          | _ -> Traverse.type_expr v () ty)
    ; toplevel =
        (fun v () (toplevel : Toplevel.t) ->
          match toplevel.txt with
          | Include (_, Some _) | Module_splice (_, _, Some _) ->
            raise
              (Error
                 ( toplevel.loc
                 , "A struct quote can't hold an inline expansion: generated \
                    declarations have none" ))
          | Sealed_module _ | Module_type _ | Module_alias (_, Some _, _) ->
            raise
              (Error
                 ( toplevel.loc
                 , "A struct quote can't hold a signature or sealed module yet"
                 ))
          | Functor _ | Module_apply _ ->
            raise
              (Error (toplevel.loc, "A struct quote can't hold a functor yet"))
          | Implicit_module _
          | Let (_, _ :: _, _, _, _)
          | Let_nonrec (_, _ :: _, _, _, _) ->
            raise
              (Error
                 ( toplevel.loc
                 , "A struct quote can't hold modular implicits yet" ))
          | Attributed ({ txt = Include (e, _); _ }, _)
            when Option.is_some (Antiquote.index e) ->
            raise
              (Error
                 ( toplevel.loc
                 , "An attribute can't follow `include .~e` in a struct quote, \
                    as it stands for a list of declarations" ))
          | _ -> Traverse.toplevel v () toplevel)
    }
  in
  List.iter toplevels ~f:(fun toplevel ->
    ignore (visitor.toplevel visitor () toplevel : Toplevel.t));
  if !has_error then raise Parse_error
;;

let expand_exn toplevels ~loc =
  let bound = Queue.create () in
  let toplevels =
    Antiquote.map toplevels ~f:(fun antiquote ->
      if antiquote.has_subs
      then
        raise
          (Error
             ( antiquote.loc
             , "An antiquote of a struct quote takes no substitutions: write \
                `.~e`, of a `Stag.Expr.t`" ));
      let index = Queue.length bound in
      Queue.enqueue bound antiquote;
      Antiquote.placeholder index)
  in
  validate toplevels;
  let prefix = Bound.prefix (Queue.to_list bound) in
  let bound =
    Queue.mapi bound ~f:(fun i antiquote ->
      { Bound.antiquote; name = sprintf "%s%d" prefix i })
  in
  let node txt = Located.create ~loc txt in
  let resolved name = Decl_path.resolved name in
  let module Lift =
    Lift.Make (struct
      type t = Expr.t

      let con name args =
        node (Expr.Construct (Located.create ~loc (resolved name), args))
      ;;

      let int n = node (Expr.Lit (Int n))
      let bool b = node (Expr.Lit (Bool b))
      let string s = node (Expr.Lit (String s))
      let char c = node (Expr.Lit (Char c))
      let tuple es = node (Expr.Tuple es)

      let ptr e =
        node
          (Expr.App
             (node (Expr.Var (resolved Prelude_name.Ptr.make, Annot.none)), e))
      ;;

      let box e =
        node
          (Expr.App
             (node (Expr.Var (resolved Prelude_name.Box.make, Annot.none)), e))
      ;;

      let record fields =
        node
          (Expr.Poly_record
             (List.map fields ~f:(fun (name, e) -> Located.create ~loc name, e)))
      ;;

      let ref_ ref_ =
        raise
          (Error
             ( loc
             , sprintf
                 "A struct quote can't hold the resolved reference %s"
                 (Decl_ref.to_string_hum ref_) ))
      ;;

      let sealed_expr (_ : Syntax.Sealed_expr.t) =
        raise (Error (loc, "A struct quote can't hold a sealed expression"))
      ;;

      let append a b =
        let append =
          node (Expr.Var (resolved Prelude_name.Stag.append, Annot.none))
        in
        node (Expr.App (node (Expr.App (append, a)), b))
      ;;
    end)
  in
  let lifted =
    Lift.program toplevels ~antiquote:(fun _ e ->
      Antiquote.index e
      |> Option.map ~f:(fun i ->
        let bound = Queue.get bound i in
        Bound.var bound ~loc:bound.antiquote.loc))
  in
  List.fold_right (Queue.to_list bound) ~init:lifted ~f:(fun bound in_ ->
    Bound.bind bound ~in_)
;;

let expand toplevels ~loc =
  match expand_exn toplevels ~loc with
  | expr -> Ok expr
  | exception Parse_error -> Ok (Located.create ~loc Expr.Error)
  | exception Error (loc, message) -> Error (loc, message)
;;
