open! Import
module Atom = Js_size.Atom
module Size = Js_size.Size

module Value = struct
  type t =
    | Size of Size.t
    | Present of bool
    | Atom of Atom.t

  let atoms = function
    | Size size -> Size.atoms size
    | Present _ -> []
    | Atom atom -> [ atom ]
  ;;
end

(* The generic type, row and presence variables of [ty], by id. *)
let generic_vars ty =
  let vars = ref Int.Set.empty in
  let generic (var : _ Type.var) =
    (match var.state with
     | Generic -> vars := Set.add !vars var.id
     | Unbound _ | Link _ -> ());
    Ok ()
  in
  let (_ : (unit, Nothing.t) Result.t) =
    Type.iter_ty
      { ty = (fun ~guarded:_ var -> generic var)
      ; row = (fun ~guarded:_ var -> generic var)
      ; presence = (fun ~guarded:_ var -> generic var)
      ; mode = (fun _ -> Ok ())
      }
      ty
  in
  !vars
;;

module Binder_info = struct
  type t =
    { scheme : Type.ty
    ; arity : int
    ; own : Int.Set.t
    (** The variables it generalises, generic in no enclosing binder's scheme. *)
    ; mutable dictionary : Atom.t list (** In the order they were found. *)
    }
end

type t =
  { runtime_types : Runtime_types.t
  ; fresh_id : unit -> Type.Id.t
  ; binders : Binder_info.t Typed.Ident.Table.t
  }

let dictionary t binder =
  match Hashtbl.find t.binders (Typed.Binder.ident binder) with
  | Some info -> info.dictionary
  | None -> []
;;

let arity t binder =
  match Hashtbl.find t.binders (Typed.Binder.ident binder) with
  | Some info -> info.arity
  | None -> 0
;;

let size_of_repr = function
  | Ok repr -> Ok (Js_size.size repr)
  | Error error -> Or_error.error_s [%sexp (error : Runtime_types.Error.t)]
;;

let size t ty =
  size_of_repr
    (Runtime_types.repr_open
       t.runtime_types
       (Type_util.expand_head t.runtime_types ty))
;;

let row_entries t row ~record =
  let id = t.fresh_id () in
  let ty : Type.ty =
    if record then TRecord { id; row } else TVariant { id; row }
  in
  match Runtime_types.repr_open t.runtime_types ty with
  | Ok (Record entries | Structural_variant entries) -> Ok entries
  | Ok repr ->
    Or_error.error_s
      [%message "Layout_needs: a row's repr" (repr : Runtime_types.Repr.t)]
  | Error error -> Or_error.error_s [%sexp (error : Runtime_types.Error.t)]
;;

let at_reference t binder ~instance =
  match Hashtbl.find t.binders (Typed.Binder.ident binder) with
  | None -> Ok []
  | Some { dictionary = []; _ } -> Ok []
  | Some { scheme; dictionary; own = _; arity = _ } ->
    let resolver = Runtime_types.resolver t.runtime_types in
    let matched =
      Type_match.match_vars
        ~expand:(fun name args ->
          Alias_expansion.expand_once
            ~find:(Runtime_types.Resolver.find resolver)
            ~fresh_id:t.fresh_id
            name
            args)
        ~preserve_tail:true
        ~init:Type_match.Matched.empty
        ~scheme
        ~instance
    in
    List.map dictionary ~f:(fun (atom : Atom.t) : Value.t Or_error.t ->
      let open Or_error.Let_syntax in
      match atom with
      | Bytes id ->
        (match Map.find matched.ty_map id with
         | None -> Ok (Atom atom)
         | Some ty ->
           let%map size = size t ty in
           Value.Size size)
      | Fields id | Largest id ->
        (match Map.find matched.row_map id with
         | None -> Ok (Atom atom)
         | Some row ->
           let record =
             match atom with
             | Fields _ -> true
             | Bytes _ | Largest _ | Present _ -> false
           in
           let%map entries = row_entries t row ~record in
           Value.Size
             (if record then Js_size.fields entries else Js_size.largest entries))
      | Present id ->
        (match Map.find matched.pres_map id with
         | None -> Ok (Atom atom)
         | Some presence ->
           (match Type.canonical_presence presence with
            | Present -> Ok (Present true)
            | Absent -> Ok (Present false)
            | PVar var -> Ok (Atom (Present var.id)))))
    |> Or_error.all
;;

module Binding = struct
  type t =
    | Elided
    | Function of
        { params : Typed.Ident.t Nonempty_list.t
        ; body : Typed.Expr.t
        }
    | Value

  let rec function_params params (body : Typed.Expr.t) =
    match body.desc with
    | Fun { args; body; annots = _ } ->
      function_params (params @ Nonempty_list.to_list args) body
    | _ -> params, body
  ;;

  let of_let (ident : Typed.Ident.t) ~generalized ~args ~body =
    if generalized && ident.wildcard
    then Elided
    else (
      match function_params args body with
      | [], _ -> Value
      | param :: params, body -> Function { params = param :: params; body })
  ;;

  let arity = function
    | Elided | Value -> 0
    | Function { params; body = _ } -> Nonempty_list.length params
  ;;
end

module Use = struct
  type t =
    | Size of Type.ty
    | Ref of
        { target : Typed.Binder.t
        ; instance : Type.ty
        }
end

(* The binders enclosing a use, innermost first. *)
type enclosing = Binder_info.t list

let register t ~(enclosing : enclosing) binder ~scheme ~arity =
  let outer =
    List.fold enclosing ~init:Int.Set.empty ~f:(fun acc (o : Binder_info.t) ->
      Set.union acc o.own)
  in
  let info =
    { Binder_info.scheme
    ; arity
    ; own = Set.diff (generic_vars scheme) outer
    ; dictionary = []
    }
  in
  Hashtbl.set t.binders ~key:(Typed.Binder.ident binder) ~data:info;
  info
;;

let uses_of t ~enclosing (root : Typed.Expr.t) =
  let uses = Queue.create () in
  let rec walk ~enclosing (e : Typed.Expr.t) =
    match e.desc with
    | Type _ ->
      Option.iter
        (Type_util.type_value_target t.runtime_types e.ty)
        ~f:(fun ty -> Queue.enqueue uses (enclosing, Use.Size ty))
    | Var ((Bound target | Persistent target), _) ->
      Queue.enqueue uses (enclosing, Use.Ref { target; instance = e.ty })
    | Var (By_symbol tid, _) ->
      Queue.enqueue
        uses
        (enclosing, Use.Ref { target = Toplevel tid; instance = e.ty })
    | Toplevel_splice { code; expansion } ->
      walk ~enclosing code;
      walk ~enclosing expansion
    | Let { ident; args; generalized; body; in_; _ } ->
      (match Binding.of_let ident ~generalized ~args ~body with
       | Elided -> ()
       | (Function _ | Value) as binding ->
         (match generalized, Typed.Ident.find_info ident with
          | true, Some info ->
            let o =
              register
                t
                ~enclosing
                (Local ident)
                ~scheme:info.ty
                ~arity:(Binding.arity binding)
            in
            walk ~enclosing:(o :: enclosing) body
          | (true | false), _ -> walk ~enclosing body));
      walk ~enclosing in_
    | _ -> Typed.Expr.iter_children e ~f:(fun _ sub -> walk ~enclosing sub)
  in
  walk ~enclosing root;
  Queue.to_list uses
;;

(* Each atom is the dictionary entry of the innermost binder generalising its
   variable. One of no binder's variable is no entry: it is read where it is
   used, which fails there. *)
let require ~(enclosing : enclosing) atom =
  match
    List.find enclosing ~f:(fun (o : Binder_info.t) ->
      Set.mem o.own (Atom.var atom))
  with
  | Some o when not (List.mem o.dictionary atom ~equal:Atom.equal) ->
    o.dictionary <- o.dictionary @ [ atom ];
    true
  | Some _ | None -> false
;;

(* Dictionaries only grow, within the finite atoms of the binders' variables. A
   use only adds to the dictionaries of the binders enclosing it. *)
let rec fixpoint t uses =
  let changed =
    List.fold uses ~init:false ~f:(fun changed (enclosing, use) ->
      let atoms =
        match (use : Use.t) with
        | Size ty ->
          (match size t ty with
           | Ok size -> Size.atoms size
           | Error _ -> [])
        | Ref { target; instance } ->
          (match at_reference t target ~instance with
           | Ok values -> List.concat_map values ~f:Value.atoms
           | Error _ -> [])
      in
      List.fold atoms ~init:changed ~f:(fun changed atom ->
        require ~enclosing atom || changed))
  in
  if changed then fixpoint t uses
;;

let compute runtime_types ~fresh_id (tops : Typed.Toplevel.t list) =
  let t = { runtime_types; fresh_id; binders = Typed.Ident.Table.create () } in
  let uses =
    List.concat_map tops ~f:(fun top ->
      let o =
        register
          t
          ~enclosing:[]
          (Toplevel top.ident)
          ~scheme:top.scheme
          ~arity:
            (match top.kind with
             | Function args -> Nonempty_list.length args
             | Value | Mut -> 0)
      in
      uses_of t ~enclosing:[ o ] top.body)
  in
  fixpoint t uses;
  t
;;

let lifted t ident ~body =
  (* Lifted as a function of its dictionary to its closure. *)
  if not (Hashtbl.mem t.binders ident)
  then (
    match Typed.Ident.find_info ident with
    | None -> ()
    | Some info ->
      let o = register t ~enclosing:[] (Local ident) ~scheme:info.ty ~arity:0 in
      fixpoint t (uses_of t ~enclosing:[ o ] body))
;;
