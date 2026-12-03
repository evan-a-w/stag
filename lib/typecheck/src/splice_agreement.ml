open! Import

module Expansion = struct
  type t =
    | Expr of Syntax.Expr.t
    | Type_expr of Syntax.Type_expr.t
    | Toplevels of Syntax.Toplevel.t list
    | Embedding of
        { expr : Syntax.Expr.t
        ; comparable : bool
        }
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
    | Embedding { expr; comparable } ->
      Embedding { expr = Traverse.expr visitor () expr; comparable }
  ;;

  let comparable = function
    | Embedding { comparable; _ } -> comparable
    | Expr _ | Type_expr _ | Toplevels _ -> true
  ;;
end

(* An expansion with its resolved names taken out, in order: two expansions
   agree when their shapes are equal and their names pairwise. *)
module Shape = struct
  type 'name t =
    { shape : Expansion.t
    ; names : 'name list
    }

  let of_expansion expansion ~f =
    let names = Queue.create () in
    let shape =
      Expansion.map_resolved expansion ~f:(fun name ->
        Queue.enqueue names (f name);
        "")
    in
    { shape; names = Queue.to_list names }
  ;;
end

module Instance_expansion = struct
  type t =
    { instance : string
    ; functor_ : string
    ; loc : Loc.t
    ; expansion : String.Set.t Shape.t
    (* Each name as the body may have written it: in an instance, an argument is
       also its parameter. *)
    }

  let agrees { expansion; _ } ~(body : string Shape.t) =
    Expansion.equal expansion.shape body.shape
    &&
    match List.zip expansion.names body.names with
    | Ok pairs ->
      List.for_all pairs ~f:(fun (names, name) -> Set.mem names name)
    | Unequal_lengths -> false
  ;;

  let check ({ instance; functor_; loc; expansion } as t) ~(body : _ Shape.t) =
    if not
         (Expansion.comparable body.shape
          && Expansion.comparable expansion.shape)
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
    | Instances of Instance_expansion.t list
  (* Expanded in instances only, so far. *)
end

type t = Splice.t String.Table.t

let create () = String.Table.create ()

let record t ~viewpoint ~loc ~code expansion =
  let in_instance = Module_scope.innermost_instance viewpoint in
  if Option.is_none in_instance && not (Module_scope.in_functor_body viewpoint)
  then None
  else (
    (* Splices a splice generates have its location, but other code. *)
    let code =
      Option.map code ~f:(fun code ->
        (Shape.of_expansion (Expr code) ~f:ignore).shape)
    in
    let key =
      Sexp.to_string
        [%sexp
          (Module_scope.body_relative
             viewpoint
             (String.concat ~sep:"." (Module_scope.path viewpoint))
           : string)
          , (loc : Loc.t)
          , (Md5.digest_string
               (Sexp.to_string
                  (match code with
                   | Some (Expr code) -> [%sexp (code : Syntax.Expr.t)]
                   | Some (Type_expr _ | Toplevels _ | Embedding _) | None ->
                     [%sexp ()]))
             : Md5.t)]
    in
    match in_instance with
    | None ->
      let body = Shape.of_expansion expansion ~f:Fn.id in
      (match Hashtbl.find t key with
       | Some (Splice.Body _) -> None
       | Some (Instances instances) ->
         Hashtbl.set t ~key ~data:(Body body);
         List.find_map (List.rev instances) ~f:(fun instance ->
           Instance_expansion.check instance ~body)
       | None ->
         Hashtbl.set t ~key ~data:(Body body);
         None)
    | Some (instance, functor_) ->
      let instance =
        { Instance_expansion.instance
        ; functor_
        ; loc
        ; expansion =
            Shape.of_expansion expansion ~f:(Module_scope.body_names viewpoint)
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

let unmatched t =
  Hashtbl.data t
  |> List.concat_map ~f:(function
    | Splice.Body _ -> []
    | Instances instances ->
      List.map instances ~f:(fun { Instance_expansion.loc; instance; _ } ->
        loc, instance))
;;
