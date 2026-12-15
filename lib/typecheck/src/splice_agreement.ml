open! Import

module Expansion = struct
  type t =
    | Expr of Syntax.Expr.t
    | Type_expr of Syntax.Type_expr.t
    | Toplevels of Syntax.Toplevel.t list
    | Sig_items of Syntax.Module_type.Item.t list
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
    | Sig_items of Syntax.Module_type.Item.t list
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
    let visitor =
      Resolved_names.blanking_visitor
        ~record_name:(fun name -> Queue.enqueue names (f name))
        ~record_sealed_ty:(Queue.enqueue sealed_tys)
    in
    let syntax, values =
      match expansion with
      | Expr expr -> Syntax_shape.Expr (Traverse.Root.expr visitor () expr), []
      | Type_expr ty -> Type_expr (Traverse.Root.type_expr visitor () ty), []
      | Toplevels toplevels ->
        ( Toplevels (List.map toplevels ~f:(Traverse.Root.toplevel visitor ()))
        , [] )
      | Sig_items items ->
        Sig_items (List.map items ~f:(Traverse.Root.sig_item visitor ())), []
      | Embedding { expr; values } ->
        Embedding (Traverse.Root.expr visitor () expr), values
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
    ; expansion : Module_path.Set.t Shape.t
        (* Each name as the body may have written it: in an instance, an
           argument is also its parameter. *)
    ; body_paths : Module_path.t -> Module_path.Set.t
    }

  let agrees { expansion; body_paths; _ } ~(body : Module_path.t Shape.t) =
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
          ~same_name:(fun body_name name -> Set.mem (body_paths name) body_name)
      | None, _ | _, None -> false)
  ;;

  let check ({ instance; functor_; loc; expansion; _ } as t) ~(body : _ Shape.t)
    =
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
    | Body of Module_path.t Shape.t
    | Body_failed of Error_sink.Reported.t
    | Instances of Instance_expansion.t list
  (* Expanded in instances only, so far. *)
end

module Key = struct
  module T = struct
    (* Splices a splice generates have its location, and may share its code
       (e.g. [default %apply.M] over [let%apply.M], or recursive [M]): [step]
       records the deterministic expansion path so each step has its own key. *)
    type t =
      { module_ : Module_path.t
      ; loc : Loc.t
      ; code : Syntax.Expr.t option
      ; step : int list
      }
    [@@deriving compare, sexp_of]
  end

  include T
  include Comparable.Make_plain (T)
end

type t = Splice.t Key.Map.t ref

let create () = ref Key.Map.empty

let splice_key ~viewpoint ~loc ~code ~step : Key.t =
  let code =
    Option.bind code ~f:(fun code ->
      match (Shape.of_expansion (Expr code) ~f:ignore).syntax with
      | Syntax_shape.Expr code -> Some code
      | Type_expr _ | Toplevels _ | Sig_items _ | Embedding _ -> None)
  in
  { module_ = Module_scope.body_relative_module viewpoint; loc; code; step }
;;

let record_failure ?(step = []) t ~viewpoint ~loc ~code reported =
  if Option.is_none (Module_scope.innermost_instance viewpoint)
     && Module_scope.in_functor_body viewpoint
  then (
    let key = splice_key ~viewpoint ~loc ~code ~step in
    match Map.find !t key with
    | Some (Splice.Body _) -> None
    | Some (Body_failed before) ->
      t := Map.set !t ~key ~data:(Body_failed reported);
      Some before
    | Some (Instances _) | None ->
      t := Map.set !t ~key ~data:(Body_failed reported);
      None)
  else None
;;

let body_status ?(step = []) t ~viewpoint ~loc ~code =
  let key = splice_key ~viewpoint ~loc ~code ~step in
  match Map.find !t key with
  | Some (Splice.Body _) -> `Expanded
  | Some (Body_failed reported) -> `Failed reported
  | Some (Instances _) | None -> `Unchecked
;;

let record ?(step = []) t ~viewpoint ~loc ~code expansion =
  let in_instance = Module_scope.innermost_instance viewpoint in
  if Option.is_none in_instance && not (Module_scope.in_functor_body viewpoint)
  then None
  else (
    let key = splice_key ~viewpoint ~loc ~code ~step in
    match in_instance with
    | None ->
      let body = Shape.of_expansion expansion ~f:Fn.id in
      (match Map.find !t key with
       | Some (Splice.Body _) -> None
       | Some (Instances instances) ->
         t := Map.set !t ~key ~data:(Body body);
         List.find_map (List.rev instances) ~f:(fun instance ->
           Instance_expansion.check instance ~body)
       | Some (Body_failed _) | None ->
         t := Map.set !t ~key ~data:(Body body);
         None)
    | Some (instance, functor_) ->
      let instance =
        { Instance_expansion.instance
        ; functor_
        ; loc
        ; expansion =
            Shape.of_expansion expansion ~f:(Module_scope.body_paths viewpoint)
        ; body_paths = Module_scope.body_paths viewpoint
        }
      in
      (match Map.find !t key with
       | Some (Splice.Body body) -> Instance_expansion.check instance ~body
       | Some (Body_failed _) -> None
       | Some (Instances instances) ->
         t := Map.set !t ~key ~data:(Instances (instance :: instances));
         None
       | None ->
         t := Map.set !t ~key ~data:(Instances [ instance ]);
         None))
;;

let unmatched t =
  Map.data !t
  |> List.concat_map ~f:(function
    | Splice.Body _ | Body_failed _ -> []
    | Instances instances ->
      List.map instances ~f:(fun { Instance_expansion.loc; instance; _ } ->
        loc, Module_path.to_string instance))
;;
