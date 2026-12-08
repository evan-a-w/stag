open! Import

module Expansion = struct
  type t =
    | Expr of Syntax.Expr.t
    | Type_expr of Syntax.Type_expr.t
    | Toplevels of Syntax.Toplevel.t list
    | Embedding of
        { expr : Syntax.Expr.t
        ; values : Interpreter.Value.t option list
        }
end

(* An expansion's syntax, with its resolved names taken out, in order. *)
module Syntax_shape = struct
  type t =
    | Expr of Syntax.Expr.t
    | Type_expr of Syntax.Type_expr.t
    | Toplevels of Syntax.Toplevel.t list
    | Embedding of Syntax.Expr.t
  [@@deriving equal]
end

(* An expansion taken apart: two expansions agree when their syntax shapes are
   equal, their names pairwise, and their embedded values pairwise. *)
module Shape = struct
  type 'name t =
    { syntax : Syntax_shape.t
    ; sealed_tys : Resolved_names.Ty_shape.t option list
    ; names : 'name list
    ; values : Interpreter.Value.t option list
    }

  let of_expansion (expansion : Expansion.t) ~f =
    let names = Queue.create () in
    let sealed_tys = Queue.create () in
    let record_name name = Queue.enqueue names (f name) in
    let default_visitor =
      Traverse.Visitor.default ~enter:(fun () _ -> ()) ~into_expansions:true
    in
    let visitor =
      { default_visitor with
        expr =
          (fun v () child (expr : Syntax.Expr.t) ->
            let expr = default_visitor.expr v () child expr in
            match expr.txt with
            | In_viewpoint { viewpoint; sealed_ty; expr = inner } ->
              record_name (Module_path.to_string viewpoint);
              Queue.enqueue
                sealed_tys
                (Option.map
                   sealed_ty
                   ~f:(Resolved_names.Ty_shape.of_ty ~record_name));
              { expr with
                txt =
                  In_viewpoint
                    { viewpoint = Module_path.program []
                    ; sealed_ty = None
                    ; expr = inner
                    }
              }
            | _ -> expr)
      ; decl_path =
          (fun () _ (path : Syntax.Decl_path.t Located.t) ->
            match path.txt with
            | Resolved decl ->
              record_name (Syntax.Decl_name.canonical_string decl);
              { path with txt = Resolved_module (Module_path.program []) }
            | Path _ | Root _ | Resolved_module _ -> path)
      }
    in
    let syntax, values =
      match expansion with
      | Expr expr -> Syntax_shape.Expr (Traverse.expr visitor () expr), []
      | Type_expr ty -> Type_expr (Traverse.type_expr visitor () ty), []
      | Toplevels toplevels ->
        Toplevels (List.map toplevels ~f:(Traverse.toplevel visitor ())), []
      | Embedding { expr; values } ->
        Embedding (Traverse.expr visitor () expr), values
    in
    { syntax
    ; sealed_tys = Queue.to_list sealed_tys
    ; names = Queue.to_list names
    ; values
    }
  ;;

  let comparable { values; _ } = List.for_all values ~f:Option.is_some
end

module Instance_expansion = struct
  type t =
    { instance : Module_path.t
    ; functor_ : Module_path.t
    ; loc : Loc.t
    ; expansion : String.Set.t Shape.t
        (* Each name as the body may have written it: in an instance, an
           argument is also its parameter. *)
    ; body_names : string -> String.Set.t
    }

  let agrees { expansion; body_names; _ } ~(body : string Shape.t) =
    let pairwise xs ys ~f =
      match List.for_all2 xs ys ~f with
      | Ok agree -> agree
      | Unequal_lengths -> false
    in
    Syntax_shape.equal expansion.syntax body.syntax
    && List.equal
         (Option.equal Resolved_names.Ty_shape.equal)
         expansion.sealed_tys
         body.sealed_tys
    && pairwise expansion.names body.names ~f:(fun names name ->
      Set.mem names name)
    && pairwise expansion.values body.values ~f:(fun value body_value ->
      match value, body_value with
      | Some value, Some body_value ->
        Interpreter.Value.same
          body_value
          value
          ~same_name:(fun body_name name -> Set.mem (body_names name) body_name)
      | None, _ | _, None -> false)
  ;;

  let check ({ instance; functor_; loc; expansion; _ } as t) ~(body : _ Shape.t)
    =
    let instance = Module_path.to_string instance
    and functor_ = Module_path.to_string functor_ in
    if not (Shape.comparable body && Shape.comparable expansion)
    then
      Some
        (Typecheck_error.create
           ~loc
           (Splice_incomparable_in_instance { instance; functor_ }))
    else
      Option.some_if
        (not (agrees t ~body))
        (Typecheck_error.create
           ~loc
           (Splice_differs_in_instance { instance; functor_ }))
  ;;
end

module Splice = struct
  type t =
    | Body of string Shape.t
    | Body_failed of Error_sink.Reported.t
    | Instances of Instance_expansion.t list
  (* Expanded in instances only, so far. *)
end

type t = Splice.t String.Table.t

let create () = String.Table.create ()

let splice_key ~viewpoint ~loc ~code =
  (* Splices a splice generates have its location, but other code. *)
  let code =
    Option.map code ~f:(fun code ->
      (Shape.of_expansion (Expr code) ~f:ignore).syntax)
  in
  Sexp.to_string
    [%sexp
      (Module_scope.body_relative_module viewpoint : Module_path.t)
      , (loc : Loc.t)
      , (Md5.digest_string
           (Sexp.to_string
              (match code with
               | Some (Syntax_shape.Expr code) -> [%sexp (code : Syntax.Expr.t)]
               | Some (Type_expr _ | Toplevels _ | Embedding _) | None ->
                 [%sexp ()]))
         : Md5.t)]
;;

let record_failure t ~viewpoint ~loc ~code reported =
  if Option.is_none (Module_scope.innermost_instance viewpoint)
     && Module_scope.in_functor_body viewpoint
  then (
    let key = splice_key ~viewpoint ~loc ~code in
    match Hashtbl.find t key with
    | Some (Splice.Body _) -> None
    | Some (Body_failed before) ->
      Hashtbl.set t ~key ~data:(Body_failed reported);
      Some before
    | Some (Instances _) | None ->
      Hashtbl.set t ~key ~data:(Body_failed reported);
      None)
  else None
;;

let body_status t ~viewpoint ~loc ~code =
  let key = splice_key ~viewpoint ~loc ~code in
  match Hashtbl.find t key with
  | Some (Splice.Body _) -> `Expanded
  | Some (Body_failed reported) -> `Failed reported
  | Some (Instances _) | None -> `Unchecked
;;

let record t ~viewpoint ~loc ~code expansion =
  let in_instance = Module_scope.innermost_instance viewpoint in
  if Option.is_none in_instance && not (Module_scope.in_functor_body viewpoint)
  then None
  else (
    let key = splice_key ~viewpoint ~loc ~code in
    match in_instance with
    | None ->
      let body = Shape.of_expansion expansion ~f:Fn.id in
      (match Hashtbl.find t key with
       | Some (Splice.Body _) -> None
       | Some (Instances instances) ->
         Hashtbl.set t ~key ~data:(Body body);
         List.find_map (List.rev instances) ~f:(fun instance ->
           Instance_expansion.check instance ~body)
       | Some (Body_failed _) | None ->
         Hashtbl.set t ~key ~data:(Body body);
         None)
    | Some (instance, functor_) ->
      let instance =
        { Instance_expansion.instance
        ; functor_
        ; loc
        ; expansion =
            Shape.of_expansion expansion ~f:(Module_scope.body_names viewpoint)
        ; body_names = Module_scope.body_names viewpoint
        }
      in
      (match Hashtbl.find t key with
       | Some (Splice.Body body) -> Instance_expansion.check instance ~body
       | Some (Body_failed _) -> None
       | Some (Instances instances) ->
         Hashtbl.set t ~key ~data:(Instances (instance :: instances));
         None
       | None ->
         Hashtbl.set t ~key ~data:(Instances [ instance ]);
         None))
;;

let unmatched t =
  Hashtbl.data t
  |> List.concat_map ~f:(function
    | Splice.Body _ | Body_failed _ -> []
    | Instances instances ->
      List.map instances ~f:(fun { Instance_expansion.loc; instance; _ } ->
        loc, Module_path.to_string instance))
;;
