open! Import
open Or_error.Let_syntax
open Js_ast

module Hooks = struct
  type t =
    { takes_dictionary : Typed.Ident.t -> Treewalk.Value.t -> bool
    ; emit_closure :
        dictionary:Typed.Ident.t option
        -> cell_idents:Typed.Ident.Set.t
        -> ident_map:Ident.t Typed.Ident.Map.t
        -> args:Typed.Ident.t list
        -> body:Typed.Expr.t
        -> Expr.t Or_error.t
    ; compile_coroutine_plan :
        capture_is_cell:(Typed.Ident.t -> bool)
        -> Suspension_plan.t
        -> Ident.t Or_error.t
    ; emit_prim_value : Prim.t -> applied:Expr.t list -> Expr.t
    ; emit_intrinsic_value : Intrinsic.t -> applied:Expr.t list -> Expr.t
    ; emit_external_value :
        symbol:string
        -> kind:External_kind.t
        -> applied:Expr.t list
        -> Expr.t Or_error.t
    ; static_exn_tag_expr : Canonical_name.t -> Expr.t
    }
end

module Lifted = struct
  type t =
    { js_ident : Ident.t
    ; is_cell : bool
    }
end

type t =
  { treewalk : Treewalk.t
  ; runtime_types : Runtime_types.t
  ; hooks : Hooks.t
  ; mutable counter : int
  ; decls : Stmt.t Queue.t
  ; fn_inits : Stmt.t Queue.t
  ; inits : Stmt.t Queue.t
  ; lifted_idents : Lifted.t Typed.Ident.Table.t
  ; gen_exn_tags : Ident.t Int64.Table.t
  ; mutable slots : (Treewalk.Value.t Treewalk.Env.Slot.t * Ident.t) list
  ; mutable shared_slots : Treewalk.Value.t Treewalk.Env.Slot.t list
  ; mutable arrays :
      (Treewalk.Value.t Treewalk.Value.Array_buf.t * Ident.t) list
  ; mutable elem_bufs : (Treewalk.Value.t array * Expr.t) list
  ; mutable closures :
      ((Treewalk.Value.t * Typed.Ident.t option) * Ident.t) list
  ; mutable coroutines : (Treewalk.Value.coroutine * Ident.t) list
  }

let create ~treewalk ~runtime_types ~hooks =
  { treewalk
  ; runtime_types
  ; hooks
  ; counter = 0
  ; decls = Queue.create ()
  ; fn_inits = Queue.create ()
  ; inits = Queue.create ()
  ; lifted_idents = Typed.Ident.Table.create ()
  ; gen_exn_tags = Int64.Table.create ()
  ; slots = []
  ; shared_slots = []
  ; arrays = []
  ; elem_bufs = []
  ; closures = []
  ; coroutines = []
  }
;;

let fresh_id t prefix =
  let n = t.counter in
  t.counter <- n + 1;
  Ident.of_string (sprintf "$p_%s_%d" prefix n)
;;

let stmts t =
  Queue.to_list t.decls @ Queue.to_list t.fn_inits @ Queue.to_list t.inits
;;

let find_phys assoc key =
  List.find_map assoc ~f:(fun (k, v) ->
    if phys_equal k key then Some v else None)
;;

let mem_phys list key = List.exists list ~f:(fun k -> phys_equal k key)

let is_shared_slot t slot =
  Option.is_some (find_phys t.slots slot) || mem_phys t.shared_slots slot
;;

let scan_shared_slots t (root : Treewalk.Value.t) =
  let visited = ref [] in
  let rec go (v : Treewalk.Value.t) =
    match v with
    | Int _
    | Bool _
    | String _
    | Char _
    | Unit
    | Raw_ptr _
    | Offset _
    | Type _
    | Ref _
    | Code _
    | Sealed_expr _ -> ()
    | _ when mem_phys !visited v -> ()
    | _ ->
      visited := v :: !visited;
      (match v with
       | Tuple vs | Construct (_, vs) | Dynamic_exn { args = vs; _ } ->
         List.iter vs ~f:go
       | Box inner | Poly_variant (_, inner) -> go inner
       | Record (_, arr) -> Array.iter arr ~f:go
       | Poly_record map -> Map.iter map ~f:go
       | Array buf ->
         (match Treewalk.Value.Array_buf.backing_array buf with
          | Some data -> Array.iter data ~f:go
          | None ->
            let len = Treewalk.Value.Array_buf.length buf in
            for i = 0 to len - 1 do
              go (Treewalk.Value.Array_buf.get_unchecked buf i)
            done)
       | Ptr { cell = Slot slot; _ } ->
         if not (mem_phys t.shared_slots slot)
         then t.shared_slots <- slot :: t.shared_slots;
         (match slot.value with
          | This inner -> go inner
          | Null -> ())
       | Ptr { cell = Element { data; _ }; _ } -> Array.iter data ~f:go
       | Package slots ->
         Array.iter slots ~f:(function
           | Treewalk.Value.Val inner -> go inner
           | Mut slot ->
             if not (mem_phys t.shared_slots slot)
             then t.shared_slots <- slot :: t.shared_slots;
             (match slot.value with
              | This inner -> go inner
              | Null -> ())
           | Exn _ -> ())
       | Function { env; _ } ->
         Treewalk.Env.iter env ~f:(fun ~ident:_ ~value -> go value)
       | Coroutine co ->
         Treewalk.Env.iter co.env ~f:(fun ~ident:_ ~value -> go value);
         (match co.state with
          | Suspended { live; _ } ->
            List.iter live ~f:(fun (_, slot) ->
              match slot.value with
              | This inner -> go inner
              | Null -> ())
          | Start | Running | Done -> ())
       | Prim { applied; _ }
       | Intrinsic { applied; _ }
       | External { applied; _ } -> List.iter applied ~f:go
       | Int _
       | Bool _
       | String _
       | Char _
       | Unit
       | Raw_ptr _
       | Offset _
       | Type _
       | Ref _
       | Code _
       | Sealed_expr _ -> ())
  in
  go root
;;

let get_gen_exn_tag t ~id ~(name : Canonical_name.t) =
  match Hashtbl.find t.gen_exn_tags id with
  | Some js_id -> js_id
  | None ->
    let js_id = fresh_id t "exn" in
    Hashtbl.set t.gen_exn_tags ~key:id ~data:js_id;
    Queue.enqueue
      t.decls
      (Stmt.Const
         ( js_id
         , Expr.Call
             ( Expr.Ident (Ident.of_string "$freshExn")
             , [ Expr.String (Canonical_name.to_string_hum name) ] ) ));
    js_id
;;

let is_exn_tag_ty runtime_types (ty : Type.ty) =
  match Type_util.expand_head runtime_types ty with
  | TCon (cn, []) ->
    Option.equal
      Builtin_type.Kind.equal
      (Builtin_type.find_kind cn)
      (Some Exn_tag)
  | _ -> false
;;

let field_path_keys (path : Treewalk.Value.Field_path.t) : string list =
  List.map path ~f:(function
    | Treewalk.Value.Field_path.Step.Field { index = _; name } -> name
    | Poly_field label -> label)
;;

let expand_opt runtime_types ty_opt =
  Option.map ty_opt ~f:(Type_util.expand_head runtime_types)
;;

let builtin_first_ty_arg runtime_types (kind : Builtin_type.Kind.t) ty_opt =
  match expand_opt runtime_types ty_opt with
  | Some (TCon (cn, ATy inner :: _))
    when Option.equal
           Builtin_type.Kind.equal
           (Builtin_type.find_kind cn)
           (Some kind) -> Some inner
  | _ -> None
;;

let tuple_elem_tys runtime_types ty_opt n =
  match expand_opt runtime_types ty_opt with
  | Some (TTuple ts) when List.length ts = n -> List.map ts ~f:Option.some
  | _ -> List.init n ~f:(Fn.const None)
;;

let record_field_tys
  runtime_types
  ~(rec_name : Canonical_name.t)
  ~field_count
  ty_opt
  =
  let resolver = Runtime_types.resolver runtime_types in
  let from_decl (decl : Signature.Type_decl.t) args =
    match decl.kind with
    | Record fields when List.length fields = field_count ->
      Some
        (List.map fields ~f:(fun f ->
           Some (Type_util.instantiate_decl_ty ~decl ~args f.ty)))
    | _ -> None
  in
  let found =
    match expand_opt runtime_types ty_opt with
    | Some (TCon (cn, args)) ->
      Option.bind (Runtime_types.Resolver.find resolver cn) ~f:(fun decl ->
        from_decl decl args)
    | _ ->
      Option.bind
        (Runtime_types.Resolver.find resolver rec_name)
        ~f:(fun decl ->
          if List.is_empty decl.params then from_decl decl [] else None)
  in
  Option.value found ~default:(List.init field_count ~f:(Fn.const None))
;;

let construct_arg_tys
  runtime_types
  ~(ctor : Typed.Constructor_ref.t)
  ~arg_count
  ty_opt
  =
  let resolver = Runtime_types.resolver runtime_types in
  let from_decl (decl : Signature.Type_decl.t) args =
    match decl.kind with
    | Variant ctors ->
      let ctor_opt =
        List.nth ctors ctor.index
        |> Option.filter ~f:(fun c -> String.equal c.name ctor.name.name)
      in
      let ctor_opt =
        match ctor_opt with
        | Some _ -> ctor_opt
        | None ->
          List.find ctors ~f:(fun c -> String.equal c.name ctor.name.name)
      in
      Option.bind ctor_opt ~f:(fun c ->
        if List.length c.args = arg_count
        then
          Some
            (List.map c.args ~f:(fun arg_ty ->
               Some (Type_util.instantiate_decl_ty ~decl ~args arg_ty)))
        else None)
    | _ -> None
  in
  let found =
    match expand_opt runtime_types ty_opt with
    | Some (TCon (cn, args)) ->
      Option.bind (Runtime_types.Resolver.find resolver cn) ~f:(fun decl ->
        from_decl decl args)
    | _ ->
      Option.bind
        (Runtime_types.Resolver.find resolver ctor.type_name)
        ~f:(fun decl ->
          if List.is_empty decl.params then from_decl decl [] else None)
  in
  Option.value found ~default:(List.init arg_count ~f:(Fn.const None))
;;

let package_slot_tys runtime_types ~slot_count ty_opt =
  match expand_opt runtime_types ty_opt with
  | Some (TPackage psig) ->
    let slots = Type.package_slots psig in
    if List.length slots = slot_count
    then
      List.map slots ~f:(fun slot ->
        match slot.kind with
        | Val ty | Unsized_val ty | Mut ty | Unsized_mut ty -> Some ty
        | Exn -> None)
    else List.init slot_count ~f:(Fn.const None)
  | _ -> List.init slot_count ~f:(Fn.const None)
;;

let rec place_root_local (expr : Typed.Expr.t) : Typed.Ident.t option =
  let expr = Typed.Expr.unwrap expr in
  match expr.desc with
  | Var ((Bound (Local id) | Persistent (Local id)), _) -> Some id
  | Field (inner, _) | Poly_field (inner, _) -> place_root_local inner
  | _ -> None
;;

let collect_mutated_locals (expr : Typed.Expr.t) : Typed.Ident.Set.t =
  let mutated = Typed.Ident.Hash_set.create () in
  let rec walk (e : Typed.Expr.t) =
    (match e.desc with
     | Assign ((Bound (Local id) | Persistent (Local id)), _, _) ->
       Hash_set.add mutated id
     | Addr place | Store (place, _) ->
       Option.iter (place_root_local place) ~f:(Hash_set.add mutated)
     | Pack { slots; _ } ->
       List.iter slots ~f:(function
         | Typed.Expr.Pack_slot.Mut (Local id) -> Hash_set.add mutated id
         | _ -> ())
     | _ -> ());
    Typed.Expr.iter_children e ~f:(fun _ sub -> walk sub)
  in
  walk expr;
  Typed.Ident.Set.of_hash_set mutated
;;

let dictionary_of t ident value =
  Option.some_if (t.hooks.takes_dictionary ident value) ident
;;

let is_function : Treewalk.Value.t -> bool = function
  | Function _ -> true
  | _ -> false
;;

let rec lift_slot
  t
  ~(ty_opt : Type.ty option)
  (slot : Treewalk.Value.t Treewalk.Env.Slot.t)
  : Ident.t Or_error.t
  =
  match find_phys t.slots slot with
  | Some js_id -> Ok js_id
  | None ->
    let js_id = fresh_id t "cell" in
    t.slots <- (slot, js_id) :: t.slots;
    Queue.enqueue
      t.decls
      (Stmt.Const
         ( js_id
         , Expr.Call (Expr.Ident (Ident.of_string "$cell"), [ Expr.Undefined ])
         ));
    (match slot.value with
     | Null -> Ok js_id
     | This v ->
       let%map lifted = lift_value t ~ty_opt ~is_exn_tag:false v in
       Queue.enqueue
         t.inits
         (Stmt.Assign (Expr.Field (Expr.Ident js_id, "$v"), lifted));
       js_id)

and lift_elem_buf t ?(elem_ty_opt = None) (arr : Treewalk.Value.t array)
  : Expr.t Or_error.t
  =
  match find_phys t.elem_bufs arr with
  | Some expr -> Ok expr
  | None ->
    let js_id = fresh_id t "buf" in
    let expr = Expr.Ident js_id in
    t.elem_bufs <- (arr, expr) :: t.elem_bufs;
    Queue.enqueue t.decls (Stmt.Const (js_id, Expr.Array []));
    let%map items =
      Array.to_list arr
      |> List.map ~f:(lift_value t ~ty_opt:elem_ty_opt ~is_exn_tag:false)
      |> Or_error.all
    in
    List.iteri items ~f:(fun i item ->
      Queue.enqueue t.inits (Stmt.Assign (Expr.Index (expr, Expr.Int i), item)));
    expr

(* With [dictionary], the value of a binder that takes a dictionary
   ([Layout_needs]): a function of it. *)
and lift_value
  ?dictionary
  t
  ~(ty_opt : Type.ty option)
  ~(is_exn_tag : bool)
  (value : Treewalk.Value.t)
  : Expr.t Or_error.t
  =
  let is_exn_tag =
    is_exn_tag || Option.exists ty_opt ~f:(is_exn_tag_ty t.runtime_types)
  in
  match value with
  | Int id when is_exn_tag ->
    let name =
      Treewalk.fresh_exn_name t.treewalk id
      |> Option.value ~default:(Canonical_name.toplevel "<exn>")
    in
    Ok (Expr.Ident (get_gen_exn_tag t ~id ~name))
  | Int n -> Ok (Expr.Bigint n)
  | Bool b -> Ok (Expr.Bool b)
  | String s -> Ok (Expr.String s)
  | Char c -> Ok (Expr.Int (Char.to_int c))
  | Unit -> Ok Expr.Undefined
  | Tuple vs ->
    let elem_tys = tuple_elem_tys t.runtime_types ty_opt (List.length vs) in
    let%map items =
      List.map2_exn vs elem_tys ~f:(fun v elem_ty ->
        lift_value t ~ty_opt:elem_ty ~is_exn_tag:false v)
      |> Or_error.all
    in
    Expr.Array items
  | Array buf ->
    (match find_phys t.arrays buf with
     | Some js_id -> Ok (Expr.Ident js_id)
     | None ->
       let js_id = fresh_id t "arr" in
       t.arrays <- (buf, js_id) :: t.arrays;
       let len = Treewalk.Value.Array_buf.length buf in
       let elem_ty_opt = builtin_first_ty_arg t.runtime_types Array ty_opt in
       (match Treewalk.Value.Array_buf.backing_array buf with
        | Some data ->
          Queue.enqueue
            t.decls
            (Stmt.Const
               (js_id, Expr.Object [ "$len", Expr.Int len; "$buf", Expr.Null ]));
          let%map buf_expr = lift_elem_buf t ~elem_ty_opt data in
          Queue.enqueue
            t.inits
            (Stmt.Assign (Expr.Field (Expr.Ident js_id, "$buf"), buf_expr));
          Expr.Ident js_id
        | None ->
          Queue.enqueue
            t.decls
            (Stmt.Const
               ( js_id
               , Expr.Call
                   (Expr.Ident (Ident.of_string "$arrLit"), [ Expr.Array [] ])
               ));
          let%map items =
            List.init len ~f:(fun i ->
              Treewalk.Value.Array_buf.get_unchecked buf i)
            |> List.map ~f:(lift_value t ~ty_opt:elem_ty_opt ~is_exn_tag:false)
            |> Or_error.all
          in
          if len > 0
          then (
            List.iteri items ~f:(fun i item ->
              Queue.enqueue
                t.inits
                (Stmt.Assign
                   ( Expr.Index
                       (Expr.Field (Expr.Ident js_id, "$buf"), Expr.Int i)
                   , item )));
            Queue.enqueue
              t.inits
              (Stmt.Assign (Expr.Field (Expr.Ident js_id, "$len"), Expr.Int len)));
          Expr.Ident js_id))
  | Box v ->
    let inner_ty = builtin_first_ty_arg t.runtime_types Box ty_opt in
    let%map inner = lift_value t ~ty_opt:inner_ty ~is_exn_tag:false v in
    Expr.Call (Expr.Ident (Ident.of_string "$box"), [ inner ])
  | Ptr { cell = Slot slot; path } ->
    let slot_ty =
      if List.is_empty path
      then builtin_first_ty_arg t.runtime_types Ptr ty_opt
      else None
    in
    let%map cell_id = lift_slot t ~ty_opt:slot_ty slot in
    if List.is_empty path
    then Expr.Call (Expr.Ident (Ident.of_string "$ptr"), [ Expr.Ident cell_id ])
    else (
      let keys = field_path_keys path in
      Expr.Call
        ( Expr.Ident (Ident.of_string "$ptr")
        , [ Expr.Ident cell_id
          ; Expr.Array (List.map keys ~f:(fun k -> Expr.String k))
          ] ))
  | Ptr { cell = Element { data; index }; path } ->
    let elem_ty_opt =
      if List.is_empty path
      then builtin_first_ty_arg t.runtime_types Ptr ty_opt
      else None
    in
    let%map buf_expr = lift_elem_buf t ~elem_ty_opt data in
    if List.is_empty path
    then
      Expr.Call
        (Expr.Ident (Ident.of_string "$elemPtr"), [ buf_expr; Expr.Int index ])
    else (
      let keys = field_path_keys path in
      Expr.Call
        ( Expr.Ident (Ident.of_string "$elemPtr")
        , [ buf_expr
          ; Expr.Int index
          ; Expr.Array (List.map keys ~f:(fun k -> Expr.String k))
          ] ))
  | Raw_ptr n -> Ok (Expr.Bigint n)
  | Offset path ->
    let keys = field_path_keys path in
    Ok (Expr.Array (List.map keys ~f:(fun k -> Expr.String k)))
  | Construct (ctor, args) ->
    let arg_tys =
      construct_arg_tys
        t.runtime_types
        ~ctor
        ~arg_count:(List.length args)
        ty_opt
    in
    let%map lifted_args =
      List.map2_exn args arg_tys ~f:(fun a arg_ty ->
        lift_value t ~ty_opt:arg_ty ~is_exn_tag:false a)
      |> Or_error.all
    in
    if Typed.Constructor_ref.is_exception ctor
    then (
      let tag_expr = t.hooks.static_exn_tag_expr ctor.name in
      Expr.Call
        ( Expr.Ident (Ident.of_string "$makeExn")
        , [ tag_expr; Expr.Array lifted_args ] ))
    else (
      let props =
        ("$tag", Expr.String ctor.name.name)
        :: List.mapi lifted_args ~f:(fun i a -> sprintf "_%d" i, a)
      in
      Expr.Object props)
  | Dynamic_exn { id; name; args } ->
    let tag_id = get_gen_exn_tag t ~id ~name in
    let%map lifted_args =
      List.map args ~f:(lift_value t ~ty_opt:None ~is_exn_tag:false)
      |> Or_error.all
    in
    Expr.Call
      ( Expr.Ident (Ident.of_string "$makeExn")
      , [ Expr.Ident tag_id; Expr.Array lifted_args ] )
  | Record (rec_ty, vals) ->
    let field_tys =
      record_field_tys
        t.runtime_types
        ~rec_name:rec_ty.name
        ~field_count:(Array.length vals)
        ty_opt
    in
    let%map props =
      List.map2_exn (Array.to_list vals) field_tys ~f:(fun v f_ty -> v, f_ty)
      |> List.mapi ~f:(fun i (v, f_ty) ->
        let%map lifted = lift_value t ~ty_opt:f_ty ~is_exn_tag:false v in
        rec_ty.fields.(i).name, lifted)
      |> Or_error.all
    in
    Expr.Object props
  | Poly_record map ->
    if Map.is_empty map
    then
      Ok
        (Expr.Call
           ( Expr.Field (Expr.Ident (Ident.of_string "Object"), "create")
           , [ Expr.Null ] ))
    else (
      let row_opt =
        match expand_opt t.runtime_types ty_opt with
        | Some (TRecord { row; _ }) -> Some row
        | _ -> None
      in
      let%map props =
        Map.to_alist map
        |> List.map ~f:(fun (k, v) ->
          let f_ty =
            Option.bind row_opt ~f:(fun row -> Type_util.find_row_field row k)
          in
          let%map lifted = lift_value t ~ty_opt:f_ty ~is_exn_tag:false v in
          k, lifted)
        |> Or_error.all
      in
      Expr.Call (Expr.Ident (Ident.of_string "$polyObj"), [ Expr.Object props ]))
  | Poly_variant (tag, v) ->
    let payload_ty =
      match expand_opt t.runtime_types ty_opt with
      | Some (TVariant { row; _ }) -> Type_util.find_row_field row tag
      | _ -> None
    in
    let%map lifted = lift_value t ~ty_opt:payload_ty ~is_exn_tag:false v in
    Expr.Object [ "$poly", Expr.String tag; "$v", lifted ]
  | Package slots ->
    let slot_tys =
      package_slot_tys t.runtime_types ~slot_count:(Array.length slots) ty_opt
    in
    let%map items =
      List.map2_exn (Array.to_list slots) slot_tys ~f:(fun slot s_ty ->
        match slot with
        | Treewalk.Value.Val v -> lift_value t ~ty_opt:s_ty ~is_exn_tag:false v
        | Mut slot ->
          let%map cell_id = lift_slot t ~ty_opt:s_ty slot in
          Expr.Ident cell_id
        | Exn (Static cn) -> Ok (t.hooks.static_exn_tag_expr cn)
        | Exn (Generative { id; name }) ->
          Ok (Expr.Ident (get_gen_exn_tag t ~id ~name)))
      |> Or_error.all
    in
    Expr.Array items
  | _ when Option.is_some dictionary && not (is_function value) ->
    Or_error.error_s
      [%message
        "Stag_js.Persistent: a compile-time value of polymorphic code that \
         sizes its type variables, not a function"
          (dictionary : Typed.Ident.t option)]
  | Function { args; body; env; _ } ->
    (match
       List.Assoc.find
         t.closures
         (value, dictionary)
         ~equal:(fun (v, d) (v', d') ->
           phys_equal v v' && Option.equal Typed.Ident.equal d d')
     with
     | Some js_id -> Ok (Expr.Ident js_id)
     | None ->
       let js_id = fresh_id t "fn" in
       t.closures <- ((value, dictionary), js_id) :: t.closures;
       Queue.enqueue t.decls (Stmt.Let (js_id, None));
       let mutated_in_body = collect_mutated_locals body in
       let free_locals =
         Captures.run_time_free_locals
           ~bound:(Typed.Ident.Set.of_list args)
           ~in_scope:(Treewalk.Env.mem env)
           body
       in
       let%bind cell_idents, ident_map =
         List.fold_result
           free_locals
           ~init:(Typed.Ident.Set.empty, Typed.Ident.Map.empty)
           ~f:(fun (cells, imap) id ->
             match Treewalk.Env.find_slot env ~fallback:env id with
             | Null -> Ok (cells, imap)
             | This slot ->
               let cap_ty =
                 Typed.Ident.find_info id |> Option.map ~f:(fun i -> i.ty)
               in
               let need_cell =
                 Set.mem mutated_in_body id || is_shared_slot t slot
               in
               if need_cell
               then (
                 let%map cell_id = lift_slot t ~ty_opt:cap_ty slot in
                 Set.add cells id, Map.set imap ~key:id ~data:cell_id)
               else (
                 match slot.value with
                 | Null ->
                   Or_error.error_s
                     [%message
                       "Persistent: captured closure slot is uninitialized"
                         (id : Typed.Ident.t)]
                 | This cap_val ->
                   let%map cap_expr =
                     lift_value
                       ?dictionary:(dictionary_of t id cap_val)
                       t
                       ~ty_opt:cap_ty
                       ~is_exn_tag:false
                       cap_val
                   in
                   let cap_id =
                     match cap_expr with
                     | Expr.Ident existing -> existing
                     | _ ->
                       let cap_id = fresh_id t "cap" in
                       Queue.enqueue t.decls (Stmt.Let (cap_id, None));
                       Queue.enqueue
                         t.inits
                         (Stmt.Assign (Expr.Ident cap_id, cap_expr));
                       cap_id
                   in
                   cells, Map.set imap ~key:id ~data:cap_id))
       in
       let%map closure_expr =
         t.hooks.emit_closure ~dictionary ~cell_idents ~ident_map ~args ~body
       in
       Queue.enqueue t.fn_inits (Stmt.Assign (Expr.Ident js_id, closure_expr));
       Expr.Ident js_id)
  | Coroutine co ->
    (match find_phys t.coroutines co with
     | Some js_id -> Ok (Expr.Ident js_id)
     | None ->
       let js_id = fresh_id t "co" in
       t.coroutines <- (co, js_id) :: t.coroutines;
       Queue.enqueue
         t.decls
         (Stmt.Const
            ( js_id
            , Expr.Object
                [ "$step", Expr.Null
                ; "$state", Expr.Int 0
                ; "$cap", Expr.Null
                ; "$live", Expr.Null
                ] ));
       let plan_mutated =
         List.fold
           (Suspension_plan.exprs co.plan
            @ List.map (Suspension_plan.bindings co.plan) ~f:(fun b -> b.body))
           ~init:Typed.Ident.Set.empty
           ~f:(fun acc e -> Set.union acc (collect_mutated_locals e))
       in
       let cap_ids = Suspension_plan.captures co.plan in
       let cap_is_cell_set = ref Typed.Ident.Set.empty in
       let%bind cap_exprs =
         List.map cap_ids ~f:(fun id ->
           let slot_opt =
             match Treewalk.Env.find_slot co.env ~fallback:co.env id with
             | This s -> Some s
             | Null -> Treewalk.find_slot t.treewalk ~ident:id
           in
           match slot_opt with
           | None ->
             Or_error.error_s
               [%message
                 "Persistent: coroutine capture not found in env"
                   (id : Typed.Ident.t)]
           | Some slot ->
             let cap_ty =
               Typed.Ident.find_info id |> Option.map ~f:(fun i -> i.ty)
             in
             let need_cell = Set.mem plan_mutated id || is_shared_slot t slot in
             if need_cell
             then (
               cap_is_cell_set := Set.add !cap_is_cell_set id;
               let%map cell_id = lift_slot t ~ty_opt:cap_ty slot in
               Expr.Ident cell_id)
             else (
               match slot.value with
               | Null ->
                 Or_error.error_s
                   [%message
                     "Persistent: coroutine capture slot is uninitialized"
                       (id : Typed.Ident.t)]
               | This v ->
                 lift_value
                   ?dictionary:(dictionary_of t id v)
                   t
                   ~ty_opt:cap_ty
                   ~is_exn_tag:false
                   v))
         |> Or_error.all
       in
       let%bind step_name =
         t.hooks.compile_coroutine_plan
           ~capture_is_cell:(Set.mem !cap_is_cell_set)
           co.plan
       in
       let local_cells = Coroutine.local_cell_idents co.plan in
       let%map state_num, live_expr =
         match co.state with
         | Start -> Ok (0, Expr.Null)
         | Running -> Ok (1, Expr.Null)
         | Done -> Ok (2, Expr.Null)
         | Suspended { resume; live } ->
           let susp = Suspension_plan.suspension co.plan ~resume in
           let%map live_vals =
             List.map live ~f:(fun (id, slot) ->
               let v_ty =
                 Typed.Ident.find_info id |> Option.map ~f:(fun i -> i.ty)
               in
               if Set.mem local_cells id
               then (
                 let%map cell_id = lift_slot t ~ty_opt:v_ty slot in
                 Expr.Ident cell_id)
               else (
                 match slot.value with
                 | Null ->
                   Or_error.error_s
                     [%message
                       "Persistent: coroutine live slot is uninitialized"
                         (id : Typed.Ident.t)]
                 | This v -> lift_value t ~ty_opt:v_ty ~is_exn_tag:false v))
             |> Or_error.all
           in
           3 + susp.index, Expr.Array live_vals
       in
       Queue.enqueue
         t.inits
         (Stmt.Assign
            (Expr.Field (Expr.Ident js_id, "$step"), Expr.Ident step_name));
       Queue.enqueue
         t.inits
         (Stmt.Assign
            (Expr.Field (Expr.Ident js_id, "$state"), Expr.Int state_num));
       Queue.enqueue
         t.inits
         (Stmt.Assign
            (Expr.Field (Expr.Ident js_id, "$cap"), Expr.Array cap_exprs));
       Queue.enqueue
         t.inits
         (Stmt.Assign (Expr.Field (Expr.Ident js_id, "$live"), live_expr));
       Expr.Ident js_id)
  | Prim { prim; applied } ->
    let%map args =
      List.rev applied
      |> List.map ~f:(lift_value t ~ty_opt:None ~is_exn_tag:false)
      |> Or_error.all
    in
    t.hooks.emit_prim_value prim ~applied:args
  | Intrinsic { intrinsic; applied; viewpoint = _ } ->
    let%map args =
      List.rev applied
      |> List.map ~f:(lift_value t ~ty_opt:None ~is_exn_tag:false)
      |> Or_error.all
    in
    t.hooks.emit_intrinsic_value intrinsic ~applied:args
  | External { symbol; kind; applied } ->
    let%bind args =
      List.rev applied
      |> List.map ~f:(lift_value t ~ty_opt:None ~is_exn_tag:false)
      |> Or_error.all
    in
    t.hooks.emit_external_value ~symbol ~kind ~applied:args
  | Type target_ty_expr ->
    let bytes =
      match
        Option.bind ty_opt ~f:(Type_util.bytes_of_type_arg t.runtime_types)
      with
      | Some bytes -> Some bytes
      | None -> Type_util.bytes_of_type_expr t.runtime_types target_ty_expr
    in
    (match bytes with
     | Some (Ok bytes) ->
       Ok (Expr.Object [ "$type", Expr.Bool true; "$bytes", Expr.Bigint bytes ])
     | Some (Error (error : Runtime_types.Error.t)) ->
       Or_error.error_s
         [%message
           "Stag.Layout.size_of: the JavaScript backend can't size a \
            compile-time type value"
             (error : Runtime_types.Error.t)]
     | None ->
       Or_error.error_s
         [%message
           "Stag_js.Persistent: a compile-time type value names no type"
             (target_ty_expr : Syntax.Type_expr.t)])
  | Ref _ | Code _ | Sealed_expr _ ->
    Ok (Expr.Object [ "$meta", Expr.Bool true ])
;;

let lift_ident t ~is_cell ~is_exn_tag (ident : Typed.Ident.t)
  : Lifted.t Or_error.t
  =
  match Hashtbl.find t.lifted_idents ident with
  | Some existing -> Ok existing
  | None ->
    let ty_opt = Typed.Ident.find_info ident |> Option.map ~f:(fun i -> i.ty) in
    let%bind value = Treewalk.find t.treewalk ~ident in
    scan_shared_slots t value;
    let slot_opt = Treewalk.find_slot t.treewalk ~ident in
    let need_cell = is_cell || Option.exists slot_opt ~f:(is_shared_slot t) in
    if need_cell
    then (
      match slot_opt with
      | Some slot ->
        let%map cell_id = lift_slot t ~ty_opt slot in
        let res = { Lifted.js_ident = cell_id; is_cell = true } in
        Hashtbl.set t.lifted_idents ~key:ident ~data:res;
        res
      | None ->
        Or_error.error_s
          [%message
            "Persistent: could not find slot for persistent local"
              (ident : Typed.Ident.t)])
    else (
      let%map expr =
        lift_value
          ?dictionary:(dictionary_of t ident value)
          t
          ~ty_opt
          ~is_exn_tag
          value
      in
      let js_id =
        match expr with
        | Expr.Ident id -> id
        | _ ->
          let js_id = fresh_id t "val" in
          Queue.enqueue t.decls (Stmt.Let (js_id, None));
          Queue.enqueue t.inits (Stmt.Assign (Expr.Ident js_id, expr));
          js_id
      in
      let res = { Lifted.js_ident = js_id; is_cell = false } in
      Hashtbl.set t.lifted_idents ~key:ident ~data:res;
      res)
;;
