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
    let take (i : Typed.Ident.t) = Hash_set.add taken i.name in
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
      let captures =
        Set.mem scope.free ident.name
        || Map.find t.named ident.name
           |> Option.value_map ~default:false ~f:(fun others ->
             Set.exists others ~f:(fun other ->
               (not (Typed.Ident.equal other ident))
               && Set.mem scope.idents other
               && not (List.mem idents other ~equal:Typed.Ident.equal)))
      in
      let name = if captures then fresh t ident.name else ident.name in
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
           ident.name)
  ;;
end

let resolved ?own name ~views : Syntax.Decl_path.t =
  Resolved (Seen_through.name ?own name views)
;;

let type_expr ~views ty = Seen_through.type_expr views ty

let annot ~views (annot : Syntax.Annot.t) : Syntax.Annot.t =
  { annot with ty = Option.map annot.ty ~f:(type_expr ~views) }
;;

let ty_annot ~views ty : Syntax.Annot.t =
  { ty = Option.map ty ~f:(type_expr ~views); mode = None }
;;

let constructor_path (c : Typed.Constructor_ref.t) ~views =
  resolved c.name ~own:c.views ~views
;;

let merge_views outer inner =
  outer
  @ List.filter inner ~f:(fun view ->
    not (List.mem outer view ~equal:Syntax.Decl_name.View.equal))
;;

(* [views] holds the code-level views the code value (and any enclosing
   [In_viewpoint] spliced sub-quotes) were obtained through, outermost first. *)
let expr_or_error ~views (expr : Typed.Expr.t) =
  let open Or_error.Let_syntax in
  let located loc txt = Located.create ~loc txt in
  let rec pattern names ~views (p : Typed.Pattern.t) : Syntax.Pattern.t =
    let go = pattern names ~views in
    let decl_path name = located p.loc (resolved name ~views) in
    located
      p.loc
      (match p.desc with
       | Any -> Syntax.Pattern.Any
       | Error (_ : Typed.Pattern.t list) -> raise Reached
       | Or (left, right) -> Or (go left, go right)
       | Var ident -> Var (Names.binder names ident)
       | Lit lit -> Lit lit
       | Tuple ps -> Tuple (List.map ps ~f:go)
       | Array { items; open_ } -> Array { items = List.map items ~f:go; open_ }
       | Deref p -> Deref (go p)
       | Construct (c, ps) ->
         Construct (located p.loc (constructor_path c ~views), List.map ps ~f:go)
       | Record fields ->
         Record
           (List.map fields ~f:(fun (f, p) ->
              decl_path (Typed.Field_ref.name f), go p))
       | Poly_variant (tag, arg) ->
         Poly_variant (located p.loc tag, Option.map arg ~f:go)
       | Poly_record { fields; rest } ->
         Poly_record
           { fields =
               List.map fields ~f:(fun (l, field) -> located p.loc l, go field)
           ; rest =
               (match rest with
                | Closed -> Closed
                | Open -> Open
                | Bind ident -> Bind (located p.loc (Names.binder names ident)))
           })
  in
  let var_path (names : Names.t) ?(own = []) ~views : Typed.Var_ref.t -> _ =
    let resolved name = resolved ~own name ~views in
    function
    | Bound (Local ident) | Persistent (Local ident) ->
      let%map name = Names.local names ident in
      Syntax.Decl_path.Path (Syntax.Path.name name)
    | Bound (Toplevel ident) | Persistent (Toplevel ident) ->
      Ok (resolved ident.name)
    | Free name -> Ok (Path (Syntax.Path.of_string name))
    | Prim prim -> Ok (resolved (Prim.canonical_name prim))
    | Intrinsic Ptr_make -> Ok (resolved (Prelude_path.canonical "Ptr.make"))
    | Intrinsic Box_make -> Ok (resolved (Prelude_path.canonical "Box.make"))
    | Intrinsic Assume_global ->
      Ok (resolved (Prelude_path.canonical "Unsafe.assume_global"))
    | Intrinsic Opaque_identity ->
      Ok (resolved (Prelude_path.canonical "Sys.opaque_identity"))
    | Intrinsic
        (( Array_length
         | Array_get
         | Array_set
         | Array_make
         | Array_push
         | Array_pop
         | Array_clear
         | Array_copy
         | Int_lsl
         | Int_lsr
         | Int_asr
         | Int_udiv
         | Int_urem
         | Int_sdiv
         | Int_srem
         | Raw_ptr_of_int
         | Raw_ptr_to_int
         | Raw_ptr_is_null
         | Raw_ptr_equal
         | Raw_ptr_lt
         | Raw_ptr_le
         | Raw_ptr_add
         | Raw_ptr_sub
         | Offset_compose
         | Raw_ptr_load_u8
         | Raw_ptr_store_u8
         | Raw_ptr_load_u16
         | Raw_ptr_store_u16
         | Raw_ptr_load_u32
         | Raw_ptr_store_u32
         | Raw_ptr_load_i64
         | Raw_ptr_store_i64
         | Raw_ptr_load_ptr
         | Raw_ptr_store_ptr
         | Raw_ptr_memcpy
         | Raw_ptr_memzero
         | Raw_ptr_static_buf
         | Transmute ) as intrinsic) ->
      Ok (resolved (Prelude_path.canonical (Intrinsic.public_name intrinsic)))
    | Intrinsic intrinsic ->
      Or_error.error_s
        [%message
          "intrinsics are named only in the prelude, which quotes none"
            (intrinsic : Intrinsic.t)]
  in
  let rec go (names : Names.t) ~views (e : Typed.Expr.t)
    : Syntax.Expr.t Or_error.t
    =
    let go names e = go names ~views e in
    let ty_annot = ty_annot ~views in
    let pattern = pattern ~views in
    let resolved name = resolved name ~views in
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
    let annot' = annot ~views in
    let binding names annots ident : Syntax.Binding.t =
      ( label (Names.binder names ident)
      , List.Assoc.find annots ident ~equal:Typed.Ident.equal
        |> Option.value_map ~default:Syntax.Annot.none ~f:annot' )
    in
    match e.desc with
    | Lit lit -> node (Lit lit)
    | Var (var_ref, own) ->
      let%bind path = var_path names var_ref ~own ~views in
      node (Var (path, Syntax.Annot.none))
    | Assign (var_ref, own, value) ->
      let%bind path = var_path names var_ref ~own ~views in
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
        (Let_mut
           ( label (Names.binder names ident)
           , { (ty_annot annot) with mode }
           , body
           , in_ ))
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
      let annot = annot' annot in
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
           ( label (Names.binder outer ident)
           , List.map args ~f:(binding inner annots)
           , { (ty_annot result_annot) with mode }
           , body
           , in_ ))
    | Fun { args; annots; body } ->
      let args = Nonempty_list.to_list args in
      let names = Names.bind names args in
      let%bind body = go names body in
      node (Fun (List.map args ~f:(binding names annots), body))
    | Splice { code; subs } ->
      let%bind code = go names code in
      let%bind subs =
        match subs with
        | Implicit providers ->
          let%bind providers =
            Map.map providers ~f:(fun (binder : Typed.Binder.t) ->
              match binder with
              | Local ident ->
                let%map name = Names.local names ident in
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
          (* Toplevels free by canonical name are provided even so. *)
          let sub ~key = function
            | `Local name ->
              Some (Syntax.Decl_path.Path (Syntax.Path.name name))
            | `Toplevel _ when String.mem key '.' -> None
            | `Toplevel (ident : Typed.Ident.t) -> Some (resolved ident.name)
          in
          if not renamed
          then Ok None
          else
            Ok
              (Some
                 (Map.to_alist providers
                  |> List.filter_map ~f:(fun (key, binder) ->
                    let%map.Option path = sub ~key binder in
                    ( label key
                    , Some
                        (located
                           loc
                           (Syntax.Expr.Var (path, Syntax.Annot.none))) ))))
        | Explicit subs ->
          let%map subs = fields subs ~key:label in
          Some (List.map subs ~f:(fun (name, e) -> name, Some e))
      in
      node (Splice { expr = code; subs })
    | Toplevel_splice { expansion; code = _ } -> go names expansion
    | Quote { body; viewpoint = _ } ->
      let%bind body = go names body in
      node (Quote body)
    | In_viewpoint { viewpoint = _; views = inner_views; sealed_ty = _; expr }
      -> go_with_views names ~views:(merge_views views inner_views) expr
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
      node (Construct (located loc (constructor_path c ~views), es))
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
    | Match { scrutinee; cases; exception_cases } ->
      let%bind scrutinee = go names scrutinee in
      let case ~exception_ (p, body) =
        let names = Names.bind names (Typed.Pattern.idents p) in
        let%map body = go names body in
        let p = pattern names p in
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
    | External { symbol; signature = _; at_compile_time = _ } ->
      Or_error.error_s [%message "An external is not code" (symbol : string)]
    | Type ty -> node (Type (type_expr ~views ty))
    | Error (_ : Typed.Expr.t list) -> raise Reached
  and go_with_views names ~views e = go names ~views e in
  go (Names.create expr) ~views expr
;;

let expr ?(views = []) expr : (_, Error.t) Result.t =
  match expr_or_error ~views expr with
  | Ok expr -> Ok expr
  | Error error -> Error (Inexpressible error)
  | exception Reached -> Error Reached_error
;;
