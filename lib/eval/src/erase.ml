open! Import

module Error = struct
  type t =
    | Reached_error
    | Inexpressible of Base.Error.t
  [@@deriving sexp_of]
end

exception Reached

module Uses = struct
  type t =
    { idents : Typed.Ident.Set.t
    ; free : String.Set.t
    }

  let empty = { idents = Typed.Ident.Set.empty; free = String.Set.empty }

  let union a b =
    { idents = Set.union a.idents b.idents; free = Set.union a.free b.free }
  ;;

  let own (expr : Typed.Expr.t) =
    let uses = ref empty in
    Typed.Expr.iter_own_refs expr ~f:(function
      | Binder (Local ident) ->
        uses := { !uses with idents = Set.add !uses.idents ident }
      | Free name -> uses := { !uses with free = Set.add !uses.free name }
      | Binder (Toplevel _) -> ());
    !uses
  ;;

  (* The uses within the scope of each local [expr] binds, computed in one pass. *)
  let scopes (expr : Typed.Expr.t) =
    let scopes = Typed.Ident.Table.create () in
    let rec go expr =
      Typed.Expr.fold_children expr ~init:(own expr) ~f:(fun uses child expr ->
        let child_uses = go expr in
        List.iter child.binds ~f:(fun ident ->
          Hashtbl.update scopes ident ~f:(function
            | None -> child_uses
            | Some scope -> union scope child_uses));
        union uses child_uses)
    in
    ignore (go expr : t);
    scopes
  ;;
end

module Names = struct
  type t =
    { names : string Typed.Ident.Map.t
    ; named : Typed.Ident.Set.t String.Map.t (** The inverse of [names]. *)
    ; taken : String.Hash_set.t
    ; scopes : Uses.t Typed.Ident.Table.t
    }

  let create (expr : Typed.Expr.t) =
    let taken = String.Hash_set.create () in
    let take (i : Typed.Ident.t) =
      Hash_set.add taken (Typed.Ident.to_string i)
    in
    let rec add (expr : Typed.Expr.t) =
      Typed.Expr.iter_own_refs expr ~f:(function
        | Free name -> Hash_set.add taken name
        | Binder (Local ident) -> take ident
        | Binder (Toplevel _) -> ());
      Typed.Expr.iter_children expr ~f:(fun child expr ->
        List.iter child.binds ~f:take;
        add expr)
    in
    add expr;
    { names = Typed.Ident.Map.empty
    ; named = String.Map.empty
    ; taken
    ; scopes = Uses.scopes expr
    }
  ;;

  let fresh t base =
    let rec go i =
      let name = sprintf "%s_%d" base i in
      if Hash_set.mem t.taken name then go (i + 1) else name
    in
    let name = go 1 in
    Hash_set.add t.taken name;
    name
  ;;

  (* Binds [idents] over their scope: each keeps its name unless that would
     capture a variable the scope uses, of that name but bound elsewhere. *)
  let bind t idents =
    List.fold idents ~init:t ~f:(fun t (ident : Typed.Ident.t) ->
      (* Each of [idents] is bound in a child of its binder
         ([Typed.Expr.Child.binds]), so has a scope. *)
      let scope = Hashtbl.find_exn t.scopes ident in
      let ident_name = Typed.Ident.to_string ident in
      let captures =
        Set.mem scope.free ident_name
        || Map.find t.named ident_name
           |> Option.value_map ~default:false ~f:(fun others ->
             Set.exists others ~f:(fun other ->
               (not (Typed.Ident.equal other ident))
               && Set.mem scope.idents other
               && not (List.mem idents other ~equal:Typed.Ident.equal)))
      in
      let name = if captures then fresh t ident_name else ident_name in
      let named =
        match Map.find t.names ident with
        | None -> t.named
        | Some old ->
          Map.change
            t.named
            old
            ~f:(Option.map ~f:(fun s -> Set.remove s ident))
      in
      { t with
        names = Map.set t.names ~key:ident ~data:name
      ; named =
          Map.update named name ~f:(fun others ->
            Set.add (Option.value others ~default:Typed.Ident.Set.empty) ident)
      })
  ;;

  (* The name [bind] gave [ident]: the code's binders are bound before their
     scopes are erased. *)
  let binder t ident = Map.find_exn t.names ident

  let local t (ident : Typed.Ident.t) =
    match Map.find t.names ident with
    | Some name -> Ok name
    | None ->
      Or_error.error_string
        (sprintf
           "the code embeds %s, a local from outside it, which nothing names \
            where the code is spliced"
           (Typed.Ident.to_string ident))
  ;;
end

let resolved ?(views = []) name : Syntax.Decl_path.t =
  Resolved (Seen_through.canonical name views)
;;

let ty_annot ty : Syntax.Annot.t = { ty; mode = None }

let constructor_path (c : Typed.Constructor_ref.t) =
  resolved c.name ~views:c.views
;;

let expr_or_error
  ?embedded
  ?(should_seal = fun ~viewpoint:_ ~sealed_ty:_ -> true)
  (expr : Typed.Expr.t)
  =
  let open Or_error.Let_syntax in
  let local names ident =
    match Names.local names ident, embedded with
    | Error _, Some embedded -> Ok (embedded ident)
    | result, (Some _ | None) -> result
  in
  let located loc txt = Located.create ~loc txt in
  let rec pattern names (p : Typed.Pattern.t) : Syntax.Pattern.t Or_error.t =
    let go = pattern names in
    let all ps = List.map ps ~f:go |> Or_error.all in
    let decl_path name = located p.loc (resolved name) in
    let%map desc =
      match p.desc with
      | Any -> Ok Syntax.Pattern.Any
      | Error (_ : Typed.Pattern.t list) -> raise Reached
      | Or (left, right) ->
        let%bind left = go left in
        let%map right = go right in
        Syntax.Pattern.Or (left, right)
      | Var ident -> Ok (Syntax.Pattern.Var (Names.binder names ident))
      | Lit lit -> Ok (Syntax.Pattern.Lit lit)
      | Tuple ps -> all ps >>| fun ps -> Syntax.Pattern.Tuple ps
      | Array { items; open_ } ->
        all items >>| fun items -> Syntax.Pattern.Array { items; open_ }
      | Deref p -> go p >>| fun p -> Syntax.Pattern.Deref p
      | Construct (c, ps) ->
        all ps
        >>| fun ps ->
        Syntax.Pattern.Construct (located p.loc (constructor_path c), ps)
      | Record fields ->
        List.map fields ~f:(fun (f, p) ->
          go p >>| fun p -> decl_path (Typed.Field_ref.name f), p)
        |> Or_error.all
        >>| fun fields -> Syntax.Pattern.Record fields
      | Poly_variant (tag, arg) ->
        let%map arg =
          match arg with
          | None -> Ok None
          | Some p -> go p >>| Option.some
        in
        Syntax.Pattern.Poly_variant (located p.loc tag, arg)
      | Poly_record { fields; rest } ->
        let%map fields =
          List.map fields ~f:(fun (l, field) ->
            go field >>| fun field -> located p.loc l, field)
          |> Or_error.all
        in
        Syntax.Pattern.Poly_record
          { fields
          ; rest =
              (match rest with
               | Closed -> Closed
               | Open -> Open
               | Bind ident -> Bind (located p.loc (Names.binder names ident)))
          }
      | Dynamic_exception _ ->
        Or_error.error_s
          [%message "A dynamic exception pattern cannot be erased to syntax"]
    in
    located p.loc desc
  in
  let var_path (names : Names.t) ?(views = []) : Typed.Var_ref.t -> _ =
    let resolved name = resolved ~views name in
    function
    | Bound (Local ident) | Persistent (Local ident) ->
      let%map name = local names ident in
      Syntax.Decl_path.Path (Syntax.Path.name name)
    | Bound (Toplevel ident) | Persistent (Toplevel ident) | By_symbol ident ->
      Ok (resolved (Typed.Toplevel_ident.name ident))
    | Free name -> Ok (Syntax.Decl_path.Path (Syntax.Path.name name))
    | Prim prim -> Ok (resolved (Prim.canonical_name prim))
    | Intrinsic intrinsic ->
      (match Intrinsic.erasable_name intrinsic with
       | Some name -> Ok (resolved name)
       | None ->
         Or_error.error_s
           [%message
             "intrinsics are named only in the prelude, which quotes none"
               (intrinsic : Intrinsic.t)])
  in
  let rec go (names : Names.t) (e : Typed.Expr.t) : Syntax.Expr.t Or_error.t =
    let loc = e.loc in
    let node (desc : Syntax.Expr.desc) = Ok (located loc desc) in
    let label l = located loc l in
    let all es = List.map es ~f:(go names) |> Or_error.all in
    let fields ~key es =
      List.map es ~f:(fun (k, e) ->
        let%map e = go names e in
        key k, e)
      |> Or_error.all
    in
    let field_path f = located loc (resolved (Typed.Field_ref.name f)) in
    let binder names (ident : Typed.Ident.t) : Syntax.Binder.t =
      if ident.wildcard
      then Wildcard loc
      else Name (label (Names.binder names ident))
    in
    let binding names annots ident : Syntax.Binding.t =
      ( binder names ident
      , List.Assoc.find annots ident ~equal:Typed.Ident.equal
        |> Option.value ~default:Syntax.Annot.none )
    in
    match e.desc with
    | Lit lit -> node (Lit lit)
    | Var (var_ref, views) ->
      let%bind path = var_path names var_ref ~views in
      node (Var (path, Syntax.Annot.none))
    | Assign (var_ref, views, value) ->
      let%bind path = var_path names var_ref ~views in
      let%bind value = go names value in
      node (Assign (located loc path, value))
    | Store (target, value) ->
      let%bind target = go names target in
      let%bind value = go names value in
      node (Store (target, value))
    | Seq (first, second) ->
      let%bind first = go names first in
      let%bind second = go names second in
      node (Seq (first, second))
    | Let_mut { ident; annot; mode; body; in_ } ->
      let%bind body = go names body in
      let names = Names.bind names [ ident ] in
      let%bind in_ = go names in_ in
      node
        (Let_mut (binder names ident, { (ty_annot annot) with mode }, body, in_))
    | Settled_splice settled ->
      go names (Typed.Expr.Settled_splice.settled_exn settled)
    | Marked (marker, e) ->
      let%bind e = go names e in
      node
        (match marker with
         | Stack -> Stack e
         | Exclave -> Exclave e
         | Region -> Region e
         | Nontail -> Nontail e)
    | Annotated (e, annot) ->
      let%bind e = go names e in
      (match e.txt with
       | Var (path, existing) when Syntax.Annot.is_none existing ->
         node (Var (path, annot))
       | _ -> node (Annotated (e, annot)))
    | App (f, x) ->
      let%bind f = go names f in
      let%bind x = go names x in
      node (App (f, x))
    | Let
        { ident; args; annots; result_annot; mode; body; in_; generalized = _ }
      ->
      let outer = Names.bind names [ ident ] in
      let inner = Names.bind outer args in
      let%bind body = go inner body in
      let%bind in_ = go outer in_ in
      node
        (Let
           ( binder outer ident
           , []
           , List.map args ~f:(binding inner annots)
           , { (ty_annot result_annot) with mode }
           , body
           , in_ ))
    | Fun { args; annots; body } ->
      let args = Nonempty_list.to_list args in
      let names = Names.bind names args in
      let%bind body = go names body in
      node (Fun ([], List.map args ~f:(binding names annots), body))
    | Splice { code; subs } ->
      let%bind code = go names code in
      let%bind subs =
        match subs with
        | Implicit providers ->
          let%bind providers =
            Map.filter_map providers ~f:Typed.Provider.binder
            |> Map.map ~f:(fun (binder : Typed.Binder.t) ->
              match binder with
              | Local ident ->
                let%map name = local names ident in
                `Local name
              | Toplevel ident -> Ok (`Toplevel ident))
            |> Map.combine_errors
          in
          let renamed =
            Map.existsi providers ~f:(fun ~key ~data ->
              match data with
              | `Local name -> not (String.equal name key)
              | `Toplevel _ -> false)
          in
          let sub = function
            | `Local name -> Syntax.Decl_path.Path (Syntax.Path.name name)
            | `Toplevel (ident : Typed.Toplevel_ident.t) ->
              resolved (Typed.Toplevel_ident.name ident)
          in
          if not renamed
          then Ok None
          else
            Ok
              (Some
                 (Map.to_alist providers
                  |> List.map ~f:(fun (key, binder) ->
                    ( label key
                    , Some
                        (located
                           loc
                           (Syntax.Expr.Var (sub binder, Syntax.Annot.none))) ))
                 ))
        | Explicit subs ->
          let%map subs = fields subs ~key:label in
          Some (List.map subs ~f:(fun (name, e) -> name, Some e))
      in
      node (Splice { expr = code; subs })
    | Toplevel_splice { expansion; code = _ } -> go names expansion
    | Quote { body; viewpoint = _ } ->
      let%bind body = go names body in
      node (Quote body)
    | In_viewpoint { viewpoint; sealed_ty; expr } ->
      let%bind erased = go names expr in
      if should_seal ~viewpoint ~sealed_ty
      then node (In_viewpoint { viewpoint; sealed_ty; expr = erased })
      else Ok erased
    | Tuple es ->
      let%bind es = all es in
      node (Tuple es)
    | Array es ->
      let%bind es = all es in
      node (Array es)
    | Index (arr, idx) ->
      let%bind arr = go names arr in
      let%bind idx = go names idx in
      node (Index (arr, idx))
    | Index_set (arr, idx, value) ->
      let%bind arr = go names arr in
      let%bind idx = go names idx in
      let%bind value = go names value in
      node (Index_set (arr, idx, value))
    | Deref e ->
      let%bind e = go names e in
      node (Deref e)
    | Addr e ->
      let%bind e = go names e in
      node (Addr e)
    | Offset path ->
      let rec steps (e : Typed.Expr.t) acc =
        match e.desc with
        | Field (inner, f) ->
          steps inner (Syntax.Offset_step.Field (field_path f) :: acc)
        | Poly_field (inner, l) -> steps inner (Poly_field (label l) :: acc)
        | _ -> acc
      in
      node (Offset (steps path []))
    | Offset_base -> Or_error.error_s [%message "A bare offset base"]
    | At_offset (pointer, offset) ->
      let%bind pointer = go names pointer in
      let%bind offset = go names offset in
      node
        (Addr
           (located
              loc
              (Syntax.Expr.At_offset
                 (located loc (Syntax.Expr.Deref pointer), offset))))
    | Construct (c, es) ->
      let%bind es = all es in
      node (Construct (located loc (constructor_path c), es))
    | Record { fields = fs; record = _ } ->
      let%bind fs = fields fs ~key:field_path in
      node (Record fs)
    | Field (e, f) ->
      let%bind e = go names e in
      node (Field (e, field_path f))
    | Record_update { expr = e; fields = fs; record = _ } ->
      let%bind e = go names e in
      let%bind fs = fields fs ~key:field_path in
      node (Record_update (e, fs))
    | Coroutine { id = _; arg; arg_annot; ret_annot; unboxed_closure; body } ->
      let names = Names.bind names (Typed.Pattern.idents arg) in
      let%bind arg = pattern names arg in
      let%bind body = go names body in
      node (Coroutine { arg; arg_annot; ret_annot; body; unboxed_closure })
    | Yield value ->
      let%bind value = go names value in
      node (Yield value)
    | Yield_from
        { child
        ; child_is_ptr = _
        ; arg
        ; local_instance = _
        ; resume = _
        ; yield_ty = _
        } ->
      let%bind child = go names child in
      let%bind arg = go names arg in
      node (Yield_from (child, arg))
    | Match { scrutinee; cases; exception_cases } ->
      let%bind scrutinee = go names scrutinee in
      let case ~exception_ (p, body) =
        let names = Names.bind names (Typed.Pattern.idents p) in
        let%bind p = pattern names p in
        let%map body = go names body in
        ( (if exception_ then located p.loc (Syntax.Pattern.Exception p) else p)
        , body )
      in
      let%bind cases =
        List.map cases ~f:(case ~exception_:false) |> Or_error.all
      in
      let%bind exception_cases =
        List.map exception_cases ~f:(case ~exception_:true) |> Or_error.all
      in
      node (Match (scrutinee, cases @ exception_cases))
    | Poly_record fs ->
      let%bind fs = fields fs ~key:label in
      node (Poly_record fs)
    | Poly_field (e, l) ->
      let%bind e = go names e in
      node (Poly_field (e, label l))
    | Poly_extend (fs, e) ->
      let%bind fs = fields fs ~key:label in
      let%bind e = go names e in
      node (Poly_extend (fs, e))
    | Poly_restrict (e, l) ->
      let%bind e = go names e in
      node (Poly_restrict (e, label l))
    | Poly_update (e, fs) ->
      let%bind e = go names e in
      let%bind fs = fields fs ~key:label in
      node (Poly_update (e, fs))
    | Poly_variant (tag, e) ->
      let%bind e =
        match e with
        | None -> Ok None
        | Some e -> go names e >>| Option.some
      in
      node (Poly_variant (label tag, e))
    | Expect expected -> node (Expect expected)
    | Pack _
    | Package_get _
    | Package_get_mut _
    | Package_set_mut _
    | Package_addr _
    | Package_addr_mut _
    | Fresh_exn _
    | Dynamic_exn_construct _ ->
      Or_error.error_s
        [%message "A first-class module operation cannot be erased to syntax"]
    | External { symbol; signature = _; at_compile_time = _ } ->
      Or_error.error_s [%message "An external is not code" (symbol : string)]
    | Coroutine_frame { op; _ } ->
      Or_error.error_s
        [%message
          "A frame's synthesised operation is not code" (op : Typed.Frame_op.t)]
    | Type ty -> node (Type ty)
    | Error (_ : Typed.Expr.t list) -> raise Reached
  in
  go (Names.create expr) expr
;;

let expr ?embedded ?should_seal expr : (_, Error.t) Result.t =
  match expr_or_error ?embedded ?should_seal expr with
  | Ok expr -> Ok expr
  | Error error -> Error (Inexpressible error)
  | exception Reached -> Error Reached_error
;;

let code
  ?(seal : Viewpoint_seal.t option)
  ~code_vp
  ~caller_vp
  ~sealed_ty
  typed_expr
  =
  let sealed_ty =
    match seal, sealed_ty with
    | Some seal, Some ty -> Some (seal.normalize_sealed_ty ~caller_vp ty)
    | _ -> sealed_ty
  in
  let should_seal_from ~caller ~viewpoint ~sealed_ty =
    match seal with
    | None -> true
    | Some seal ->
      Viewpoint_seal.should_seal
        seal
        ~code_vp:viewpoint
        ~caller_vp:caller
        ~sealed_ty
  in
  let wrap_outer =
    match seal with
    | None -> false
    | Some seal ->
      Viewpoint_seal.should_seal seal ~code_vp ~caller_vp ~sealed_ty
  in
  if wrap_outer
  then (
    let%map.Result erased =
      expr ~should_seal:(should_seal_from ~caller:(Some code_vp)) typed_expr
    in
    match erased.txt with
    | In_viewpoint { viewpoint; sealed_ty = inner_ty; expr = _ }
      when Module_path.equal viewpoint code_vp
           && Option.equal Syntax.Sealed_ty.equal inner_ty sealed_ty -> erased
    | _ ->
      Located.create
        ~loc:erased.loc
        (Syntax.Expr.In_viewpoint
           { viewpoint = code_vp; sealed_ty; expr = erased }))
  else expr ~should_seal:(should_seal_from ~caller:caller_vp) typed_expr
;;
