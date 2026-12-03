open! Import

module Expansion = struct
  type t =
    | Expr of Syntax.Expr.t
    | Type_expr of Syntax.Type_expr.t
    | Toplevels of Syntax.Toplevel.t list
  [@@deriving equal]

  let map_resolved t ~f =
    let visitor =
      { (Traverse.Visitor.default ~enter:(fun () _ -> ()) ~into_expansions:true) with
        decl_path =
          (fun () _ (path : Syntax.Decl_path.t Located.t) ->
            match path.txt with
            | Resolved name -> { path with txt = Resolved (f name) }
            | Path _ | Root _ -> path)
      }
    in
    match t with
    | Expr expr -> Expr (Traverse.expr visitor () expr)
    | Type_expr ty -> Type_expr (Traverse.type_expr visitor () ty)
    | Toplevels toplevels ->
      Toplevels (List.map toplevels ~f:(Traverse.toplevel visitor ()))
  ;;
end

module Instance_expansion = struct
  type t =
    { instance : string
    ; functor_ : string
    ; loc : Loc.t
    ; expansion : Expansion.t
    }

  let check { instance; functor_; loc; expansion } ~body =
    Option.some_if
      (not (Expansion.equal expansion body))
      (Typecheck_error.create
         ~loc
         (Splice_differs_in_instance { instance; functor_ }))
  ;;
end

module Splice = struct
  type t =
    | Body of Expansion.t
    | Instances of Instance_expansion.t list
  (* Expanded in instances only, so far. *)
end

type t = Splice.t String.Table.t

let create () = String.Table.create ()

let record t ~viewpoint ~loc expansion =
  let in_instance = Module_scope.innermost_instance viewpoint in
  if Option.is_none in_instance && not (Module_scope.in_functor_body viewpoint)
  then None
  else (
    let relative = Module_scope.body_relative viewpoint in
    let key =
      Sexp.to_string
        [%sexp
          (relative (String.concat ~sep:"." (Module_scope.path viewpoint))
           : string)
          , (loc : Loc.t)]
    in
    match in_instance with
    | None ->
      (match Hashtbl.find t key with
       | Some (Splice.Body _) -> None
       | Some (Instances instances) ->
         Hashtbl.set t ~key ~data:(Body expansion);
         List.find_map (List.rev instances) ~f:(fun instance ->
           Instance_expansion.check instance ~body:expansion)
       | None ->
         Hashtbl.set t ~key ~data:(Body expansion);
         None)
    | Some (instance, functor_) ->
      let instance =
        { Instance_expansion.instance
        ; functor_
        ; loc
        ; expansion = Expansion.map_resolved expansion ~f:relative
        }
      in
      (match Hashtbl.find t key with
       | Some (Splice.Body body) -> Instance_expansion.check instance ~body
       | Some (Instances instances) ->
         Hashtbl.set t ~key ~data:(Instances (instance :: instances));
         None
       | None ->
         Hashtbl.set t ~key ~data:(Instances [ instance ]);
         None))
;;
