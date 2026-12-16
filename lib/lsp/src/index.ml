open! Import

module Span = struct
  type t =
    { file : Loc.File.t
    ; start : int
    ; stop : int
    }
  [@@deriving compare, equal, hash, sexp_of]

  include functor Hashable.Make_plain

  let of_loc (loc : Loc.t) =
    { file = loc.file; start = loc.start.#offset; stop = loc.stop.#offset }
  ;;
end

module File_key = struct
  type t = Loc.File.t [@@deriving compare, equal, hash, sexp_of]

  include functor Hashable.Make_plain
end

module Decl_key = struct
  module Namespace = struct
    type t =
      | Value
      | Type
      | Member
      | Module
      | Module_type
    [@@deriving compare, equal, hash, sexp_of]
  end

  type t =
    { namespace : Namespace.t
    ; name : Canonical_name.t
    }
  [@@deriving compare, equal, hash, sexp_of]

  include functor Hashable.Make_plain
end

module Target = struct
  type t =
    | Loc of Loc.t
    | Local of Typed.Ident.t
    | Value of Canonical_name.t
    | Module of Canonical_name.t
    | Member of Canonical_name.t
end

module Label = struct
  type t =
    | Value of Value_name.t
    | Member of Canonical_name.t (** A constructor or field. *)
    | Type of Canonical_name.t
    | Written_type of string list
    (** A type of no declaration found (eg. within a quote), as written. *)
    | Module of string * Canonical_name.t option
    | Module_type of Canonical_name.t
    | Written_module_type of string list
    | Builtin of string (** A prim or intrinsic, as written. *)
end

module Entry = struct
  type t =
    { loc : Loc.t
    ; label : Label.t option
    ; ty : Type.ty option
    ; target : Target.t option
    ; decl_key : Decl_key.t option
    }
end

module Hover = struct
  type t =
    { loc : Loc.t
    ; text : string
    }
  [@@deriving sexp_of]
end

type t =
  { entries : Entry.t Queue.t String.Table.t
  ; locals : Loc.t Typed.Ident.Table.t
  ; values : Loc.t Canonical_name.Table.t
  ; modules : Loc.t Canonical_name.Table.t
  ; members : Loc.t Canonical_name.Table.t
  ; sig_decls : Loc.t Decl_key.Table.t
  ; functions : Int.Hash_set.t String.Table.t
  ; splices : Span.Hash_set.t
  ; self_paths : Module_path.t Int.Table.t
  ; module_self_paths : Module_path.t Int.Table.t
  ; of_prelude : bool
  }

(* The syntax at a typed node's location that names what it doesn't keep. *)
module Syntax_at = struct
  type t =
    { lets : (Syntax.Binder.t * Syntax.Binding.t list) Span.Table.t
    ; funs : Syntax.Binding.t list Span.Table.t
    ; vars : Syntax.Decl_path.t Span.Table.t
    ; constructors : Syntax.Decl_path.t Located.t Span.Table.t
    ; fields : Syntax.Decl_path.t Located.t list Span.Table.t
    ; rests : Syntax.Name.t Span.Table.t
    ; assigned : Syntax.Decl_path.t Located.t Span.Table.t
    ; unpacks : (Syntax.Name.t * bool) option Span.Table.t
    ; local_modules : (Syntax.Name.t * Canonical_name.t option) Queue.t
    ; references : Name_reference.t Span.Table.t
    ; known_files : File_key.Hash_set.t
    (** Of the program and [create]'s prelude, in which declarations are found. *)
    }

  let create ~references ~known_files =
    { references =
        (let table = Span.Table.create () in
         List.iter references ~f:(fun (loc, reference) ->
           Hashtbl.set table ~key:(Span.of_loc loc) ~data:reference);
         table)
    ; known_files
    ; lets = Span.Table.create ()
    ; funs = Span.Table.create ()
    ; vars = Span.Table.create ()
    ; constructors = Span.Table.create ()
    ; fields = Span.Table.create ()
    ; rests = Span.Table.create ()
    ; assigned = Span.Table.create ()
    ; unpacks = Span.Table.create ()
    ; local_modules = Queue.create ()
    }
  ;;

  let set table loc data = Hashtbl.set table ~key:(Span.of_loc loc) ~data

  let named_mty_target t (mty : Syntax.Module_type.t option) =
    match mty with
    | Some { txt = Path _; loc } ->
      Option.map
        (Hashtbl.find t.references (Span.of_loc loc))
        ~f:(fun reference -> reference.name)
    | Some { txt = Sig _ | Functor _ | With _; _ } | None -> None
  ;;

  (* Where the type, constructor or field named at [loc] is declared, if found. *)
  let declaration t loc =
    let%bind.Option reference = Hashtbl.find t.references (Span.of_loc loc) in
    Option.some_if
      (Hash_set.mem t.known_files reference.declaration.file)
      (Target.Loc reference.declaration)
  ;;

  (* A [Resolved] one, of a list literal, is not written. *)
  let set_constructor t loc (path : Syntax.Decl_path.t Located.t) =
    match path.txt with
    | Resolved _ | Resolved_module _ -> ()
    | Path _ | Root _ -> set t.constructors loc path
  ;;

  let rec pattern t (p : Syntax.Pattern.t) =
    match p.txt with
    | Any | Var _ | Lit _ -> ()
    | Deref p -> pattern t p
    | Tuple ps | Array { items = ps; open_ = _ } -> List.iter ps ~f:(pattern t)
    | Construct (path, ps) ->
      set_constructor t p.loc path;
      List.iter ps ~f:(pattern t)
    | Record fields ->
      set t.fields p.loc (List.map fields ~f:fst);
      List.iter fields ~f:(fun (_, p) -> pattern t p)
    | Poly_variant (_, p) -> Option.iter p ~f:(pattern t)
    | Poly_record { fields; rest } ->
      (match rest with
       | Bind name -> set t.rests p.loc name
       | Closed | Open -> ());
      List.iter fields ~f:(fun (_, p) -> pattern t p)
    | Exception p -> pattern t p
    | Or (p, q) ->
      pattern t p;
      pattern t q
  ;;

  let rec expr t (e : Syntax.Expr.t) =
    let recurse = expr t in
    let snds list = List.iter list ~f:(fun (_, e) -> recurse e) in
    match e.txt with
    | Lit _ | Type _ | Expect _ | Antiquote _ | Error -> ()
    | Var (path, _) -> set t.vars e.loc path
    | App (a, b) | Seq (a, b) ->
      recurse a;
      recurse b
    | Implicit_app (f, _) -> recurse f
    | Let (name, _, bindings, _, body, in_)
    | Let_nonrec (name, _, bindings, _, body, in_) ->
      set t.lets e.loc (name, bindings);
      recurse body;
      recurse in_
    | Let_mut (name, _, body, in_) ->
      set t.lets e.loc (name, []);
      recurse body;
      recurse in_
    | Assign (path, value) ->
      set t.assigned e.loc path;
      recurse value
    | Store (target, value) ->
      recurse target;
      recurse value
    | Fun (_, bindings, body) ->
      set t.funs e.loc bindings;
      recurse body
    | Splice { expr; subs } ->
      recurse expr;
      Option.iter
        subs
        ~f:(List.iter ~f:(fun (_, e) -> Option.iter e ~f:recurse))
    | Deref e | Addr e | Quote e -> recurse e
    | Offset steps ->
      List.iter steps ~f:(fun (step : Syntax.Offset_step.t) ->
        match step with
        | Field path -> set t.fields path.loc [ path ]
        | Poly_field _ -> ())
    | At_offset (e, offset) ->
      recurse e;
      recurse offset
    | Struct_quote toplevels ->
      Antiquote.iter toplevels ~f:(fun antiquote -> recurse antiquote.expr)
    | Tuple es | Array es -> List.iter es ~f:recurse
    | Index (arr, idx) ->
      recurse arr;
      recurse idx
    | Index_set (arr, idx, value) ->
      recurse arr;
      recurse idx;
      recurse value
    | Construct (path, es) ->
      set_constructor t e.loc path;
      List.iter es ~f:recurse
    | Record fields ->
      set t.fields e.loc (List.map fields ~f:fst);
      snds fields
    | Field (inner, path) ->
      set t.fields e.loc [ path ];
      recurse inner
    | Record_update (inner, fields) ->
      set t.fields e.loc (List.map fields ~f:fst);
      recurse inner;
      snds fields
    | Match (scrutinee, cases) ->
      recurse scrutinee;
      List.iter cases ~f:(fun (p, e) ->
        pattern t p;
        recurse e)
    | Poly_record fields -> snds fields
    | Poly_field (e, _) | Poly_restrict (e, _) -> recurse e
    | Poly_extend (fields, e) | Poly_update (e, fields) ->
      recurse e;
      snds fields
    | Poly_variant (_, e) -> Option.iter e ~f:recurse
    | Stack e | Exclave e | Region e | Nontail e | Attributed (e, _) ->
      recurse e
    | Annotated (e, _) -> recurse e
    | Forget (_, e) | In_viewpoint { expr = e; _ } -> recurse e
    | Pack (mod_expr, _) -> module_expr t ~bound_as:None mod_expr
    | Let_module { name; mty; mod_expr; body; implicit_ = _ } ->
      let mty_target = named_mty_target t mty in
      Queue.enqueue t.local_modules (name, mty_target);
      module_expr t ~bound_as:(Some (name, Option.is_some mty_target)) mod_expr;
      recurse body
    | Apply_macro (m, inner) ->
      recurse (Syntax.Macro.to_expr m);
      recurse inner
    | Coroutine { arg; arg_annot = _; ret_annot = _; body; unboxed_closure = _ }
      ->
      pattern t arg;
      recurse body
    | Yield inner -> recurse inner
    | Yield_from (co, arg) ->
      recurse co;
      recurse arg

  and module_expr t ~bound_as (m : Syntax.Module_expr.t) =
    match m.txt with
    | Struct items -> List.iter items ~f:(local_struct_item t)
    | Path _ -> ()
    | Apply (f, arg) ->
      module_expr t ~bound_as:None f;
      module_expr t ~bound_as:None arg
    | Unpack (e, _) ->
      set t.unpacks m.loc bound_as;
      expr t e
    | Constrained (inner, _) -> module_expr t ~bound_as inner

  and local_struct_item t (item : Syntax.Toplevel.t) =
    match item.txt with
    | Attributed (inner, _) -> local_struct_item t inner
    | Let (name, _, bindings, _, rhs) | Let_nonrec (name, _, bindings, _, rhs)
      ->
      set t.lets item.loc (Syntax.Binder.Name name, bindings);
      expr t rhs
    | Let_mut (name, _, rhs) ->
      set t.lets item.loc (Syntax.Binder.Name name, []);
      expr t rhs
    | Module (name, items) ->
      Queue.enqueue t.local_modules (name, None);
      List.iter items ~f:(local_struct_item t)
    | Sealed_module (name, mty, body) ->
      Queue.enqueue t.local_modules (name, named_mty_target t (Some mty));
      List.iter (Syntax.Sealed_body.toplevels body) ~f:(local_struct_item t)
    | Module_alias (name, mty, _) ->
      Queue.enqueue t.local_modules (name, named_mty_target t mty)
    | Implicit_module { name; type_params = _; implicit_params = _; mty; rhs }
      ->
      Queue.enqueue t.local_modules (name, named_mty_target t mty);
      (match rhs with
       | Implicit_struct items -> List.iter items ~f:(local_struct_item t)
       | Implicit_alias _ -> ()
       | Implicit_apply { args; _ } ->
         List.iter args ~f:(function
           | Arg_path _ -> ()
           | Arg_struct items -> List.iter items.txt ~f:(local_struct_item t)))
    | Type _
    | Exception _
    | Malformed_exception _
    | External _
    | Module_type _
    | Functor _
    | Module_apply _
    | Module_splice _
    | Include _
    | Expect_test _
    | Bench _
    | Attribute _ -> ()
    | Apply (m, inner) ->
      expr t (Syntax.Macro.to_expr m);
      local_struct_item t inner
    | Include_apply (m, items) ->
      expr t (Syntax.Macro.to_expr m);
      List.iter items ~f:(local_struct_item t)
    | Default_apply m | Apply_rest m -> expr t (Syntax.Macro.to_expr m)
  ;;
end

(* Generated declarations are located at their splice, so nothing there is
   indexed but the splice's own expression. *)
let at_splice t loc = Hash_set.mem t.splices (Span.of_loc loc)

let add_function t (loc : Loc.t) =
  if not (at_splice t loc)
  then
    Hash_set.add
      (Hashtbl.find_or_add
         t.functions
         (Loc.file_name loc)
         ~default:Int.Hash_set.create)
      loc.start.#offset
;;

let add t (entry : Entry.t) =
  if not (Loc.is_none entry.loc || at_splice t entry.loc)
  then
    Queue.enqueue
      (Hashtbl.find_or_add
         t.entries
         (Loc.file_name entry.loc)
         ~default:Queue.create)
      entry
;;

let is_arrow ty =
  match Type.canonical_ty ty with
  | TArrow _ -> true
  | _ -> false
;;

let register_implicit_self_paths table (ty : Type.ty) =
  let seen = Int.Hash_set.create () in
  let rec go_ty (ty : Type.ty) =
    match ty with
    | TVar { state = Link target; id; _ } ->
      if Hash_set.strict_add seen id |> Hash_set.Ok_or_duplicate.is_ok
      then go_ty target
    | TVar _ -> ()
    | TImplicit { param; body } ->
      Hashtbl.set
        table
        ~key:param.self
        ~data:(Module_path.program [ Name param.param ]);
      List.iter param.with_types ~f:(fun wt ->
        List.iter wt.params ~f:go_arg;
        go_ty wt.rhs);
      List.iter param.sig_types ~f:(fun (_, ty_opt) ->
        Option.iter ty_opt ~f:go_ty);
      Option.iter param.inline_sig ~f:go_package_sig;
      go_ty body
    | TArrow (arg, res, _) ->
      go_ty arg;
      go_ty res
    | TTuple tys -> List.iter tys ~f:go_ty
    | TCoroutine { arg; yield; ret; frame; modes = _ } ->
      List.iter [ arg; yield; ret; frame ] ~f:go_ty
    | TFrame { id = _; args } -> List.iter args ~f:go_ty
    | TCon (_, args) -> List.iter args ~f:go_arg
    | TCode { inner; context; mode = _ } ->
      go_ty inner;
      go_row context
    | TRecord { id; row } | TVariant { id; row } ->
      if Hash_set.strict_add seen id |> Hash_set.Ok_or_duplicate.is_ok
      then go_row row
    | TPackage psig -> go_package_sig psig
  and go_arg = function
    | Type.ATy ty -> go_ty ty
    | ARow row -> go_row row
    | AMode _ -> ()
  and go_row (row : Type.row) =
    match row with
    | REmpty -> ()
    | RExtend (_, presence, _, _, field_ty, rest) ->
      (match Type.canonical_presence presence with
       | Absent -> ()
       | Present | PVar _ -> go_ty field_ty);
      go_row rest
    | RVar { state = Link target; id; _ } ->
      if Hash_set.strict_add seen id |> Hash_set.Ok_or_duplicate.is_ok
      then go_row target
    | RVar _ -> ()
  and go_package_sig (psig : Type.package_sig) =
    List.iter psig.items ~f:(function
      | Type.PType { kind; params; name = _ } ->
        List.iter params ~f:go_arg;
        (match kind with
         | PAbstract -> ()
         | PAlias ty -> go_ty ty
         | PVariant ctors ->
           List.iter ctors ~f:(fun (_, args, _) -> List.iter args ~f:go_ty)
         | PRecord fields -> List.iter fields ~f:(fun (_, ty, _) -> go_ty ty))
      | PVal { ty; _ } -> go_ty ty
      | PException { args; _ } -> List.iter args ~f:go_ty
      | PModule { sig_; _ } | PModule_type { sig_; _ } -> go_package_sig sig_
      | PModule_alias _ -> ())
  in
  go_ty ty
;;

let add_binder t (name : Syntax.Name.t) ~label ~ty ~ident =
  register_implicit_self_paths t.self_paths ty;
  Option.iter ident ~f:(fun ident ->
    (* An or-pattern binds an ident on each side: the first is its definition. *)
    ignore
      (Hashtbl.add t.locals ~key:ident ~data:name.loc : [ `Ok | `Duplicate ]));
  if is_arrow ty then add_function t name.loc;
  let decl_key =
    match (label : Value_name.t) with
    | Toplevel name -> Some { Decl_key.namespace = Value; name }
    | Local _ -> None
  in
  add
    t
    { loc = name.loc
    ; label = Some (Label.Value label)
    ; ty = Some ty
    ; target = Some (Loc name.loc)
    ; decl_key
    }
;;

let local_binders t (program : Typed.Program.t) binders idents =
  match List.zip binders idents with
  | Unequal_lengths -> ()
  | Ok pairs ->
    List.iter
      pairs
      ~f:(fun ((binder : Syntax.Binder.t), (ident : Typed.Ident.t)) ->
        let name =
          Located.create
            ~loc:(Syntax.Binder.loc binder)
            (Syntax.Binder.to_string binder)
        in
        Option.iter (Typed.Ident.find_info ident) ~f:(fun info ->
          add_binder t name ~label:ident.name ~ty:info.ty ~ident:(Some ident)))
;;

let last_name (path : Syntax.Decl_path.t) =
  match path with
  | Path path | Root path -> Syntax.Path.last path
  | Resolved { name; views = _ } -> name.name
  | Resolved_module path ->
    Option.value_map
      (Module_path.split_last path)
      ~default:""
      ~f:(fun (_, last) -> Module_path.Segment.name last)
;;

(* The written field of [fields] that is [field]. *)
let field_path fields (field : Typed.Field_ref.t) =
  let short_name = (Typed.Field_ref.name field).name in
  List.find fields ~f:(fun (path : Syntax.Decl_path.t Located.t) ->
    String.equal (last_name path.txt) short_name)
;;

let rec pattern t ~syntax ~program (p : Typed.Pattern.t) =
  let recurse = pattern t ~syntax ~program in
  let at table = Hashtbl.find table (Span.of_loc p.loc) in
  let typed () =
    add
      t
      { loc = p.loc
      ; label = None
      ; ty = Some p.ty
      ; target = None
      ; decl_key = None
      }
  in
  match p.desc with
  | Var ident ->
    add_binder
      t
      (Located.create ~loc:p.loc (Typed.Ident.to_string ident))
      ~label:ident.name
      ~ty:p.ty
      ~ident:(Some ident)
  | Any | Lit _ -> typed ()
  | Error ps -> List.iter ps ~f:recurse
  | Or (p, q) ->
    typed ();
    recurse p;
    recurse q
  | Deref p ->
    typed ();
    recurse p
  | Tuple ps | Array { items = ps; open_ = _ } ->
    typed ();
    List.iter ps ~f:recurse
  | Poly_variant (_, p) ->
    typed ();
    Option.iter p ~f:recurse
  | Construct (constructor, ps) ->
    typed ();
    Option.iter (at syntax.Syntax_at.constructors) ~f:(fun path ->
      add
        t
        { loc = path.loc
        ; label = Some (Label.Member constructor.name)
        ; ty = Some p.ty
        ; target = Syntax_at.declaration syntax path.loc
        ; decl_key = Some { namespace = Member; name = constructor.name }
        });
    List.iter ps ~f:recurse
  | Record fields ->
    typed ();
    let paths = at syntax.fields |> Option.value ~default:[] in
    List.iter fields ~f:(fun (field, p) ->
      Option.iter (field_path paths field) ~f:(fun path ->
        let name = Typed.Field_ref.name field in
        add
          t
          { loc = path.loc
          ; label = Some (Label.Member name)
          ; ty = Some p.ty
          ; target = Syntax_at.declaration syntax path.loc
          ; decl_key = Some { namespace = Member; name }
          });
      recurse p)
  | Poly_record { fields; rest } ->
    typed ();
    (match rest, at syntax.rests with
     | Bind ident, Some name ->
       local_binders t program [ Syntax.Binder.Name name ] [ ident ]
     | (Bind _ | Closed | Open), _ -> ());
    List.iter fields ~f:(fun (_, p) -> recurse p)
  | Dynamic_exception { tag; arg_tys = _; modalities = _; args } ->
    typed ();
    Option.iter (at syntax.Syntax_at.constructors) ~f:(fun path ->
      let target =
        match tag with
        | Local (Bound (Local ident) | Persistent (Local ident))
        | Package_slot
            { pkg = Bound (Local ident) | Persistent (Local ident); _ } ->
          Some (Target.Local ident)
        | _ -> None
      in
      add
        t
        { loc = path.loc
        ; label =
            Some (Label.Value (Local (Syntax.Decl_path.to_string path.txt)))
        ; ty = Some p.ty
        ; target
        ; decl_key = None
        });
    List.iter args ~f:recurse
;;

let package_target (pkg : Typed.Expr.t) =
  match pkg.desc with
  | Var ((Bound (Local ident) | Persistent (Local ident)), _) ->
    Some (Target.Local ident)
  | _ -> None
;;

let package_slot_label syntax loc ~index ~slot_kinds =
  match Hashtbl.find syntax.Syntax_at.vars (Span.of_loc loc) with
  | Some path -> Some (Label.Value (Local (Syntax.Decl_path.to_string path)))
  | None ->
    Option.map
      (List.nth slot_kinds index)
      ~f:(fun (slot : Type.Package_slot.t) ->
        Label.Value (Local (String.concat ~sep:"." slot.path)))
;;

let rec expr t ~syntax ~program (e : Typed.Expr.t) =
  let recurse = expr t ~syntax ~program in
  let at table = Hashtbl.find table (Span.of_loc e.loc) in
  let typed ?label ?target ?decl_key () =
    add t { loc = e.loc; label; ty = Some e.ty; target; decl_key }
  in
  let fields paths fields =
    List.iter
      fields
      ~f:(fun ((field : Typed.Field_ref.t), (value : Typed.Expr.t)) ->
        Option.iter (field_path paths field) ~f:(fun path ->
          let name = Typed.Field_ref.name field in
          add
            t
            { loc = path.loc
            ; label = Some (Label.Member name)
            ; ty = Some value.ty
            ; target = Syntax_at.declaration syntax path.loc
            ; decl_key = Some { namespace = Member; name }
            }))
  in
  let var_target : Typed.Var_ref.t -> _ = function
    | Bound binder | Persistent binder ->
      (match binder with
       | Local ident -> Label.Value ident.name, Some (Target.Local ident), None
       | Toplevel ident ->
         let name = Typed.Toplevel_ident.name ident in
         ( Label.Value (Toplevel name)
         , Some (Value name)
         , Some { Decl_key.namespace = Value; name } ))
    | By_symbol ident ->
      let name = Typed.Toplevel_ident.name ident in
      ( Label.Value (Toplevel name)
      , Some (Value name)
      , Some { Decl_key.namespace = Value; name } )
    | Free name -> Label.Value (Local name), None, None
    | Prim prim ->
      Label.Builtin (Sexp.to_string (Prim.sexp_of_t prim)), None, None
    | Intrinsic intrinsic ->
      Label.Builtin (Intrinsic.public_name intrinsic), None, None
  in
  (match e.desc with
   | Var (var, _) ->
     let label, target, decl_key = var_target var in
     if is_arrow e.ty then add_function t e.loc;
     typed ~label ?target ?decl_key ()
   | Let { ident; args; body; _ } ->
     (match at syntax.Syntax_at.unpacks with
      | Some bound_opt ->
        add
          t
          { loc = e.loc
          ; label = None
          ; ty = Some body.ty
          ; target = None
          ; decl_key = None
          };
        Option.iter bound_opt ~f:(fun (name, has_named_mty) ->
          ignore
            (Hashtbl.add t.locals ~key:ident ~data:name.loc
             : [ `Ok | `Duplicate ]);
          if not has_named_mty
          then
            add
              t
              { loc = name.loc
              ; label = Some (Label.Module (name.txt, None))
              ; ty = Some body.ty
              ; target = Some (Loc name.loc)
              ; decl_key = None
              })
      | None ->
        typed ();
        Option.iter (at syntax.Syntax_at.lets) ~f:(fun (name, bindings) ->
          local_binders
            t
            program
            (name :: List.map bindings ~f:fst)
            (ident :: args)))
   | Let_mut { ident; _ } ->
     typed ();
     Option.iter (at syntax.Syntax_at.lets) ~f:(fun (name, _) ->
       local_binders t program [ name ] [ ident ])
   | Assign (var, _, value) ->
     typed ();
     Option.iter (at syntax.assigned) ~f:(fun path ->
       let label, target, decl_key = var_target var in
       add
         t
         { loc = path.loc
         ; label = Some label
         ; ty = Some value.ty
         ; target
         ; decl_key
         })
   | Fun { args; _ } ->
     typed ();
     Option.iter (at syntax.funs) ~f:(fun bindings ->
       local_binders
         t
         program
         (List.map bindings ~f:fst)
         (Nonempty_list.to_list args))
   | Construct (constructor, _) ->
     typed ();
     Option.iter (at syntax.constructors) ~f:(fun path ->
       add
         t
         { loc = path.loc
         ; label = Some (Label.Member constructor.name)
         ; ty = Some e.ty
         ; target = Syntax_at.declaration syntax path.loc
         ; decl_key = Some { namespace = Member; name = constructor.name }
         })
   | Record { fields = record; record = _ }
   | Record_update { fields = record; record = _; expr = _ } ->
     typed ();
     fields (Option.value (at syntax.fields) ~default:[]) record
   | Field (_, field) ->
     typed ();
     Option.iter (at syntax.fields) ~f:(fun paths ->
       Option.iter (field_path paths field) ~f:(fun path ->
         let name = Typed.Field_ref.name field in
         add
           t
           { loc = path.loc
           ; label = Some (Label.Member name)
           ; ty = Some e.ty
           ; target = Syntax_at.declaration syntax path.loc
           ; decl_key = Some { namespace = Member; name }
           }))
   | Match { cases; exception_cases; _ } ->
     typed ();
     List.iter (cases @ exception_cases) ~f:(fun (p, _) ->
       pattern t ~syntax ~program p)
   | Coroutine { arg; _ } ->
     typed ();
     pattern t ~syntax ~program arg
   | Yield _ | Yield_from _ | Coroutine_frame _ -> typed ()
   | Annotated _ | Marked _ | Settled_splice _ | In_viewpoint _ | Offset_base ->
     ()
   | Package_get { pkg; index; slot_kinds }
   | Package_get_mut { pkg; index; slot_kinds; content_ty = _ } ->
     if is_arrow e.ty then add_function t e.loc;
     let label = package_slot_label syntax e.loc ~index ~slot_kinds in
     let target = package_target pkg in
     typed ?label ?target ()
   | Package_set_mut { pkg; content_ty; _ } ->
     typed ();
     Option.iter (at syntax.assigned) ~f:(fun path ->
       add
         t
         { loc = path.loc
         ; label =
             Some (Label.Value (Local (Syntax.Decl_path.to_string path.txt)))
         ; ty = Some content_ty
         ; target = package_target pkg
         ; decl_key = None
         })
   | Package_addr { pkg; index; slot_kinds; content_ty }
   | Package_addr_mut { pkg; index; slot_kinds; content_ty } ->
     typed ();
     let label = package_slot_label syntax pkg.loc ~index ~slot_kinds in
     add
       t
       { loc = pkg.loc
       ; label
       ; ty = Some content_ty
       ; target = package_target pkg
       ; decl_key = None
       }
   | Dynamic_exn_construct { source; _ } ->
     typed ();
     Option.iter (at syntax.constructors) ~f:(fun path ->
       let target =
         match source with
         | Static _ -> None
         | Local (Bound (Local ident) | Persistent (Local ident)) ->
           Some (Target.Local ident)
         | Local _ -> None
         | Package_slot { pkg; _ } -> package_target pkg
       in
       add
         t
         { loc = path.loc
         ; label =
             Some (Label.Value (Local (Syntax.Decl_path.to_string path.txt)))
         ; ty = Some e.ty
         ; target
         ; decl_key = None
         })
   | Fresh_exn _
   | Lit _
   | Store _
   | Seq _
   | App _
   | Splice _
   | Toplevel_splice _
   | Quote _
   | Deref _
   | Addr _
   | Offset _
   | At_offset _
   | Tuple _
   | Array _
   | Index _
   | Index_set _
   | Poly_record _
   | Poly_field _
   | Poly_extend _
   | Poly_restrict _
   | Poly_update _
   | Poly_variant _
   | Expect _
   | External _
   | Type _
   | Pack _
   | Error _ -> typed ());
  match e.desc with
  | Toplevel_splice { code; expansion } ->
    recurse code;
    let splice_loc = e.loc in
    let let_at_splice =
      Hashtbl.find syntax.Syntax_at.lets (Span.of_loc splice_loc)
    in
    let matches_binder (binder : Syntax.Binder.t) (ident : Typed.Ident.t) =
      match binder, ident.name with
      | Name n, Local s -> String.equal n.txt s
      | Wildcard _, _ | Name _, Toplevel _ -> false
    in
    let rec walk_inside (sub : Typed.Expr.t) =
      if Loc.File.equal sub.loc.file splice_loc.file
         && sub.loc.start.#offset >= splice_loc.start.#offset
         && sub.loc.stop.#offset <= splice_loc.stop.#offset
         && not (Loc.equal sub.loc splice_loc)
      then recurse sub
      else (
        if Loc.equal sub.loc splice_loc
        then (
          match sub.desc, let_at_splice with
          | Let { ident; args; _ }, Some (name, bindings)
            when matches_binder name ident ->
            local_binders
              t
              program
              (name :: List.map bindings ~f:fst)
              (ident :: args)
          | Let_mut { ident; _ }, Some (name, _) when matches_binder name ident
            -> local_binders t program [ name ] [ ident ]
          | Fun { args; _ }, Some (name, [])
            when matches_binder name (Nonempty_list.hd args) ->
            local_binders t program [ name ] [ Nonempty_list.hd args ]
          | Match { cases; exception_cases; _ }, Some (name, []) ->
            let rec find_var (p : Typed.Pattern.t) =
              match p.desc with
              | Var ident when matches_binder name ident ->
                local_binders t program [ name ] [ ident ]
              | Or (p, q) ->
                find_var p;
                find_var q
              | Deref p -> find_var p
              | Tuple ps | Array { items = ps; open_ = _ } | Construct (_, ps)
                -> List.iter ps ~f:find_var
              | Poly_variant (_, p) -> Option.iter p ~f:find_var
              | Record fields -> List.iter fields ~f:(fun (_, p) -> find_var p)
              | Poly_record { fields; rest } ->
                (match rest with
                 | Bind ident when matches_binder name ident ->
                   local_binders t program [ name ] [ ident ]
                 | Bind _ | Closed | Open -> ());
                List.iter fields ~f:(fun (_, p) -> find_var p)
              | Dynamic_exception { args; _ } -> List.iter args ~f:find_var
              | Any | Lit _ | Error _ | Var _ -> ()
            in
            List.iter (cases @ exception_cases) ~f:(fun (p, _) -> find_var p)
          | _ -> ());
        List.iter (Typed.Expr.sub_exprs sub) ~f:walk_inside)
    in
    walk_inside expansion
  | Pack _
  | Package_get _
  | Package_get_mut _
  | Package_addr _
  | Package_addr_mut _
  | Fresh_exn _ -> ()
  | Package_set_mut { value; _ } -> recurse value
  | Dynamic_exn_construct { args; _ } -> List.iter args ~f:recurse
  (* [resume] is generated, at the whole [yield_from]'s location. *)
  | Yield_from
      { child
      ; arg
      ; local_instance = _
      ; resume = _
      ; child_is_ptr = _
      ; yield_ty = _
      } ->
    recurse child;
    recurse arg
  | _ -> List.iter (Typed.Expr.sub_exprs e) ~f:recurse
;;

(* The declarations written in an inline expansion are those generated, located
   as written, if it is up to date. *)
let up_to_date_expansion ~up_to_date (toplevel : Syntax.Toplevel.t) =
  match toplevel.txt with
  | (Include (_, Some expansion) | Module_splice (_, _, Some expansion))
    when Hash_set.mem up_to_date (Span.of_loc expansion.loc) -> expansion.txt
  | _ -> []
;;

(* Where the declarations generated by a splice are located, unless relocated to
   its expansion: as [Module_scope.Splice.loc]. *)
let splice_span (toplevel : Syntax.Toplevel.t) =
  match toplevel.txt with
  | Include (e, Some _) | Module_splice (_, e, Some _) ->
    Span.of_loc { toplevel.loc with stop = e.loc.stop }
  | _ -> Span.of_loc toplevel.loc
;;

let rec sig_value_decls t ~prefix (mty : Syntax.Module_type.t) =
  match mty.txt with
  | Sig items ->
    List.iter items ~f:(fun (item : Syntax.Module_type.Item.t) ->
      match item.txt with
      | Val { name; _ } ->
        Hashtbl.set
          t.values
          ~key:(Canonical_name.create prefix name.txt)
          ~data:name.loc
      | Module (name, mty) ->
        sig_value_decls t ~prefix:(Module_path.child prefix (Name name.txt)) mty
      | Implicit_module
          { name; type_params = _; implicit_params; mty; fallback = _ } ->
        let prefix = Module_path.child prefix (Name name.txt) in
        List.iter implicit_params ~f:(fun (param, param_mty) ->
          sig_value_decls
            t
            ~prefix:(Module_path.child prefix (Name param.txt))
            param_mty);
        sig_value_decls t ~prefix mty
      | Type _
      | Exception _
      | Module_alias _
      | Module_type _
      | Include _
      | Include_splice _
      | Default_apply _
      | Apply_rest _ -> ()
      | Apply (_, inner) ->
        sig_value_decls
          t
          ~prefix
          (Located.create ~loc:inner.loc (Syntax.Module_type.Sig [ inner ]))
      | Include_apply (_, items) ->
        sig_value_decls
          t
          ~prefix
          (Located.create ~loc:mty.loc (Syntax.Module_type.Sig items)))
  | With (mty, _) -> sig_value_decls t ~prefix mty
  | Functor ((param, param_mty), result) ->
    sig_value_decls
      t
      ~prefix:(Module_path.child prefix (Name param.txt))
      param_mty;
    sig_value_decls t ~prefix result
  | Path _ -> ()
;;

(* The declarations of [toplevels], in the module [prefix], by canonical name. *)
let rec declarations
  t
  ~record_entries
  ~up_to_date
  ~values
  ~prefix
  (toplevels : Syntax.Toplevel.t list)
  =
  let canonical (name : Syntax.Name.t) =
    Canonical_name.create prefix name.txt
  in
  let set table (name : Syntax.Name.t) =
    Hashtbl.set table ~key:(canonical name) ~data:name.loc
  in
  let is_written (loc : Loc.t) = loc.start.#offset < loc.stop.#offset in
  let record_module (name : Syntax.Name.t) =
    if not (Loc.is_none name.loc) then set t.modules name;
    if record_entries && is_written name.loc
    then
      add
        t
        { loc = name.loc
        ; label = None
        ; ty = None
        ; target = Some (Loc name.loc)
        ; decl_key = Some { namespace = Module; name = canonical name }
        }
  in
  let record_member (name : Syntax.Name.t) =
    set t.members name;
    if record_entries && is_written name.loc
    then
      add
        t
        { loc = name.loc
        ; label = None
        ; ty = None
        ; target = Some (Loc name.loc)
        ; decl_key = Some { namespace = Member; name = canonical name }
        }
  in
  let rec item (toplevel : Syntax.Toplevel.t) =
    match toplevel.txt with
    | Attributed (toplevel, _) -> item toplevel
    | Attribute _ -> ()
    | Let (name, _, bindings, _, _) | Let_nonrec (name, _, bindings, _, _) ->
      set t.values name;
      Hashtbl.set values ~key:(canonical name) ~data:(name, bindings)
    | Let_mut (name, _, _) ->
      set t.values name;
      Hashtbl.set values ~key:(canonical name) ~data:(name, [])
    | Type decl ->
      let rec decl_kind : Syntax.Type_decl.Kind.t -> unit = function
        | Variant constructors ->
          List.iter constructors ~f:(fun (ctor, _) -> record_member ctor)
        | Record fields ->
          List.iter fields ~f:(fun (field, _) -> record_member field)
        | Malformed kind -> decl_kind kind
        | Alias _ | Abstract | Abstract_unsized | Splice _ -> ()
      in
      decl_kind decl.kind
    | Exception (name, _) -> record_member name
    | Malformed_exception _ -> ()
    | External { name; ty = _; symbol = _ } ->
      set t.values name;
      Hashtbl.set values ~key:(canonical name) ~data:(name, [])
    | Module (name, toplevels) ->
      record_module name;
      declarations
        t
        ~record_entries
        ~up_to_date
        ~values
        ~prefix:(Module_path.child prefix (Name name.txt))
        toplevels
    | Sealed_module (name, _, body) ->
      (match body with
       | Struct toplevels ->
         record_module name;
         declarations
           t
           ~record_entries
           ~up_to_date
           ~values
           ~prefix:(Module_path.child prefix (Name name.txt))
           toplevels
       | Interface_stub -> ())
    | Functor { name; params; result = _; body } ->
      record_module name;
      let prefix = Module_path.child prefix (Name name.txt) in
      List.iter params ~f:(fun (param, mty) ->
        sig_value_decls
          t
          ~prefix:(Module_path.child prefix (Name param.txt))
          mty);
      declarations t ~record_entries ~up_to_date ~values ~prefix body
    | Module_alias (name, _, _) -> record_module name
    | Module_apply { name; args; _ } ->
      record_module name;
      List.iteri args ~f:(fun i arg ->
        match arg with
        | Arg_path _ -> ()
        | Arg_struct toplevels ->
          declarations
            t
            ~record_entries
            ~up_to_date
            ~values
            ~prefix:(Module_path.child prefix (Struct_arg (name.txt, i)))
            toplevels.txt)
    | Module_splice (name, _, _) ->
      Hash_set.add t.splices (splice_span toplevel);
      declarations
        t
        ~record_entries
        ~up_to_date
        ~values
        ~prefix:(Module_path.child prefix (Name name.txt))
        (up_to_date_expansion ~up_to_date toplevel)
    | Include _ ->
      Hash_set.add t.splices (splice_span toplevel);
      declarations
        t
        ~record_entries
        ~up_to_date
        ~values
        ~prefix
        (up_to_date_expansion ~up_to_date toplevel)
    | Apply (_, inner) ->
      Hash_set.add t.splices (Span.of_loc toplevel.loc);
      declarations t ~record_entries ~up_to_date ~values ~prefix [ inner ]
    | Include_apply (_, items) ->
      Hash_set.add t.splices (Span.of_loc toplevel.loc);
      declarations t ~record_entries ~up_to_date ~values ~prefix items
    | Default_apply _ | Apply_rest _ ->
      Hash_set.add t.splices (Span.of_loc toplevel.loc)
    | Implicit_module { name; type_params = _; implicit_params; mty = _; rhs }
      ->
      record_module name;
      let sub_prefix = Module_path.child prefix (Name name.txt) in
      List.iter implicit_params ~f:(fun (param, param_mty) ->
        sig_value_decls
          t
          ~prefix:(Module_path.child sub_prefix (Name param.txt))
          param_mty);
      (match rhs with
       | Implicit_struct toplevels ->
         declarations
           t
           ~record_entries
           ~up_to_date
           ~values
           ~prefix:sub_prefix
           toplevels
       | Implicit_alias _ -> ()
       | Implicit_apply { args; _ } ->
         List.iteri args ~f:(fun i arg ->
           match arg with
           | Arg_path _ -> ()
           | Arg_struct toplevels ->
             declarations
               t
               ~record_entries
               ~up_to_date
               ~values
               ~prefix:(Module_path.child prefix (Struct_arg (name.txt, i)))
               toplevels.txt))
    | Expect_test _ | Bench _ | Module_type _ -> ()
  in
  List.iter toplevels ~f:item
;;

let rec collect_sig_mty ~known_files table ~prefix (mty : Syntax.Module_type.t) =
  let add namespace (name : Syntax.Name.t) =
    if (not (Loc.is_none name.loc)) && Hash_set.mem known_files name.loc.file
    then
      Hashtbl.set
        table
        ~key:
          { Decl_key.namespace; name = Canonical_name.create prefix name.txt }
        ~data:name.loc
  in
  match mty.txt with
  | Sig items ->
    List.iter items ~f:(fun (item : Syntax.Module_type.Item.t) ->
      match item.txt with
      | Val { name; _ } -> add Value name
      | Type decl ->
        add Type decl.name;
        let rec decl_kind : Syntax.Type_decl.Kind.t -> unit = function
          | Variant constructors ->
            List.iter constructors ~f:(fun (ctor, _) -> add Member ctor)
          | Record fields ->
            List.iter fields ~f:(fun (field, _) -> add Member field)
          | Malformed kind -> decl_kind kind
          | Alias _ | Abstract | Abstract_unsized | Splice _ -> ()
        in
        decl_kind decl.kind
      | Exception (name, _) -> add Member name
      | Module (name, sub_mty) ->
        add Module name;
        collect_sig_mty
          ~known_files
          table
          ~prefix:(Module_path.child prefix (Name name.txt))
          sub_mty
      | Module_alias (name, _) -> add Module name
      | Implicit_module
          { name
          ; type_params = _
          ; implicit_params
          ; mty = sub_mty
          ; fallback = _
          } ->
        add Module name;
        let sub_prefix = Module_path.child prefix (Name name.txt) in
        List.iter implicit_params ~f:(fun (param, param_mty) ->
          collect_sig_mty
            ~known_files
            table
            ~prefix:(Module_path.child sub_prefix (Name param.txt))
            param_mty);
        collect_sig_mty ~known_files table ~prefix:sub_prefix sub_mty
      | Module_type (name, _) -> add Module_type name
      | Include sub_mty -> collect_sig_mty ~known_files table ~prefix sub_mty
      | Apply (_, inner) ->
        collect_sig_mty
          ~known_files
          table
          ~prefix
          (Located.create ~loc:inner.loc (Syntax.Module_type.Sig [ inner ]))
      | Include_apply (_, items) ->
        collect_sig_mty
          ~known_files
          table
          ~prefix
          (Located.create ~loc:mty.loc (Syntax.Module_type.Sig items))
      | Include_splice _ | Default_apply _ | Apply_rest _ -> ())
  | With (sub_mty, _) -> collect_sig_mty ~known_files table ~prefix sub_mty
  | Functor ((param, param_mty), result) ->
    collect_sig_mty
      ~known_files
      table
      ~prefix:(Module_path.child prefix (Name param.txt))
      param_mty;
    collect_sig_mty ~known_files table ~prefix result
  | Path _ -> ()
;;

(* Walks signatures nested in [toplevels], visiting bodies before sealing
   signatures so outer signatures override inner inline ones. *)
let rec collect_sig_toplevels
  ~known_files
  ~up_to_date
  table
  ~prefix
  (toplevels : Syntax.Toplevel.t list)
  =
  List.iter toplevels ~f:(fun (toplevel : Syntax.Toplevel.t) ->
    match toplevel.txt with
    | Attributed (inner, _) ->
      collect_sig_toplevels ~known_files ~up_to_date table ~prefix [ inner ]
    | Module (name, members) ->
      collect_sig_toplevels
        ~known_files
        ~up_to_date
        table
        ~prefix:(Module_path.child prefix (Name name.txt))
        members
    | Sealed_module (name, mty, body) ->
      let sub_prefix = Module_path.child prefix (Name name.txt) in
      collect_sig_toplevels
        ~known_files
        ~up_to_date
        table
        ~prefix:sub_prefix
        (Syntax.Sealed_body.toplevels body);
      collect_sig_mty ~known_files table ~prefix:sub_prefix mty
    | Module_alias (name, Some mty, _) ->
      collect_sig_mty
        ~known_files
        table
        ~prefix:(Module_path.child prefix (Name name.txt))
        mty
    | Functor { name; params; result; body } ->
      let sub_prefix = Module_path.child prefix (Name name.txt) in
      collect_sig_toplevels
        ~known_files
        ~up_to_date
        table
        ~prefix:sub_prefix
        body;
      List.iter params ~f:(fun (param, param_mty) ->
        collect_sig_mty
          ~known_files
          table
          ~prefix:(Module_path.child sub_prefix (Name param.txt))
          param_mty);
      Option.iter
        result
        ~f:(collect_sig_mty ~known_files table ~prefix:sub_prefix)
    | Module_apply { name; mty; args; _ } ->
      List.iteri args ~f:(fun i arg ->
        match arg with
        | Arg_path _ -> ()
        | Arg_struct members ->
          collect_sig_toplevels
            ~known_files
            ~up_to_date
            table
            ~prefix:(Module_path.child prefix (Struct_arg (name.txt, i)))
            members.txt);
      Option.iter
        mty
        ~f:
          (collect_sig_mty
             ~known_files
             table
             ~prefix:(Module_path.child prefix (Name name.txt)))
    | Implicit_module { name; type_params = _; implicit_params; mty; rhs } ->
      let sub_prefix = Module_path.child prefix (Name name.txt) in
      (match rhs with
       | Implicit_struct members ->
         collect_sig_toplevels
           ~known_files
           ~up_to_date
           table
           ~prefix:sub_prefix
           members
       | Implicit_alias _ -> ()
       | Implicit_apply { args; _ } ->
         List.iteri args ~f:(fun i arg ->
           match arg with
           | Arg_path _ -> ()
           | Arg_struct members ->
             collect_sig_toplevels
               ~known_files
               ~up_to_date
               table
               ~prefix:(Module_path.child prefix (Struct_arg (name.txt, i)))
               members.txt));
      List.iter implicit_params ~f:(fun (param, param_mty) ->
        collect_sig_mty
          ~known_files
          table
          ~prefix:(Module_path.child sub_prefix (Name param.txt))
          param_mty);
      Option.iter mty ~f:(collect_sig_mty ~known_files table ~prefix:sub_prefix)
    | Module_splice (name, _, _) ->
      collect_sig_toplevels
        ~known_files
        ~up_to_date
        table
        ~prefix:(Module_path.child prefix (Name name.txt))
        (up_to_date_expansion ~up_to_date toplevel)
    | Include _ ->
      collect_sig_toplevels
        ~known_files
        ~up_to_date
        table
        ~prefix
        (up_to_date_expansion ~up_to_date toplevel)
    | Apply (_, inner) ->
      collect_sig_toplevels ~known_files ~up_to_date table ~prefix [ inner ]
    | Include_apply (_, items) ->
      collect_sig_toplevels ~known_files ~up_to_date table ~prefix items
    | Default_apply _ | Apply_rest _ -> ()
    | Let _
    | Let_nonrec _
    | Let_mut _
    | Type _
    | Exception _
    | External _
    | Malformed_exception _
    | Module_alias (_, None, _)
    | Module_type _ | Expect_test _ | Bench _ | Attribute _ -> ())
;;

module Sig_target = struct
  type t =
    | Items of Signature.t
    | Functor of (string * Signature.t) list * Signature.t
    | Module_type of Signature.Module_type.t
end

let find_sig_val (items : Signature.t) name =
  List.find_map items ~f:(function
    | Signature.Item.Value value when String.equal value.name name ->
      Some value.scheme
    | Value _
    | Type _
    | Exception _
    | Module _
    | Module_alias _
    | Module_type _
    | Module_functor _
    | Functor _
    | Implicit_module _ -> None)
;;

let implicit_mty_items : Signature.Implicit_module_type.t -> Signature.t option
  = function
  | Anonymous (Sig { items; _ }) -> Some items
  | Anonymous (Functor _) | Named _ | Include_bundle _ -> None
;;

let implicit_mty_target
  : Signature.Implicit_module_type.t -> Sig_target.t option
  = function
  | Anonymous mty -> Some (Sig_target.Module_type mty)
  | Named _ | Include_bundle _ -> None
;;

let find_sig_module (items : Signature.t) name =
  List.find_map items ~f:(function
    | Signature.Item.Module { name = n; items; _ } when String.equal n name ->
      Some items
    | Implicit_module { name = n; implicit_params = []; body; _ }
      when String.equal n name -> implicit_mty_items body
    | Module _
    | Functor _
    | Module_functor _
    | Implicit_module _
    | Module_alias _
    | Module_type _
    | Value _
    | Type _
    | Exception _ -> None)
;;

let find_sig_module_or_functor (items : Signature.t) name =
  List.find_map items ~f:(function
    | Signature.Item.Module { name = n; items; _ } when String.equal n name ->
      Some (Sig_target.Items items)
    | Functor { name = n; params; items; _ } when String.equal n name ->
      Some (Sig_target.Functor (params, items))
    | Module_functor { name = n; params; result } when String.equal n name ->
      Some (Sig_target.Module_type (Functor { params; result }))
    | Implicit_module { name = n; implicit_params; body; _ }
      when String.equal n name ->
      (match implicit_params with
       | [] -> implicit_mty_target body
       | _ :: _ ->
         Option.map (implicit_mty_items body) ~f:(fun items ->
           let params =
             List.filter_map implicit_params ~f:(fun (p, _, pm) ->
               Option.map (implicit_mty_items pm) ~f:(fun pitems -> p, pitems))
           in
           Sig_target.Functor (params, items)))
    | Module _
    | Functor _
    | Module_functor _
    | Implicit_module _
    | Module_alias _
    | Module_type _
    | Value _
    | Type _
    | Exception _ -> None)
;;

let find_sig_implicit_module (items : Signature.t) name =
  List.find_map items ~f:(function
    | Signature.Item.Implicit_module { name = n; implicit_params; body; _ }
      when String.equal n name ->
      Some
        ( List.map implicit_params ~f:(fun (param, _, param_mty) ->
            param, param_mty)
        , body )
    | Module _
    | Functor _
    | Module_functor _
    | Implicit_module _
    | Module_alias _
    | Module_type _
    | Value _
    | Type _
    | Exception _ -> None)
;;

let find_sig_functor (items : Signature.t) name =
  List.find_map items ~f:(function
    | Signature.Item.Functor { name = n; params; items; _ }
      when String.equal n name -> Some (params, items)
    | Module _
    | Functor _
    | Module_functor _
    | Implicit_module _
    | Module_alias _
    | Module_type _
    | Value _
    | Type _
    | Exception _ -> None)
;;

let find_sig_module_type (items : Signature.t) name =
  List.find_map items ~f:(function
    | Signature.Item.Module_type { name = n; body } when String.equal n name ->
      Some (Sig_target.Module_type body)
    | Module _
    | Functor _
    | Module_functor _
    | Implicit_module _
    | Module_alias _
    | Module_type _
    | Value _
    | Type _
    | Exception _ -> None)
;;

let signature_at_module_path (signature : Signature.t) (path : Module_path.t) =
  List.fold_until
    path.segments
    ~init:signature
    ~f:(fun items segment ->
      match find_sig_module items (Module_path.Segment.name segment) with
      | Some sub -> Continue sub
      | None -> Stop None)
    ~finish:Option.some
;;

(* The [val]s of signatures (sealing modules, functor parameters/results, and
   module type declarations), paired directly with the corresponding signature
   items in the same namespace. Only signatures with an implementation link to
   [t.values]. *)
let rec sig_mty
  t
  ~has_implementation
  ~(target : Sig_target.t option)
  ~prefix
  (mty : Syntax.Module_type.t)
  =
  match mty.txt with
  | Sig items ->
    let sig_items_opt =
      match target with
      | Some (Items items | Functor (_, items)) -> Some items
      | Some (Module_type (Sig { items; _ })) -> Some items
      | Some (Module_type (Functor { result = Sig { items; _ }; _ })) ->
        Some items
      | Some (Module_type (Functor { result = Functor _; _ })) | None -> None
    in
    sig_items t ~has_implementation ~sig_items:sig_items_opt ~prefix items
  | Functor ((param, param_mty), result) ->
    let param_target, result_target =
      match target with
      | Some (Functor (params, result_items)) ->
        ( Option.map
            (List.Assoc.find params param.txt ~equal:String.equal)
            ~f:(fun items -> Sig_target.Items items)
        , Some (Sig_target.Functor (params, result_items)) )
      | Some (Module_type (Functor { params; result = res_mty })) ->
        let param_target =
          List.find_map params ~f:(fun (n, _, pm) ->
            Option.some_if
              (String.equal n param.txt)
              (Sig_target.Module_type pm))
        in
        let rest_params =
          List.filter params ~f:(fun (n, _, _) ->
            not (String.equal n param.txt))
        in
        let result_target =
          match rest_params with
          | [] -> Some (Sig_target.Module_type res_mty)
          | _ :: _ ->
            Some
              (Sig_target.Module_type
                 (Functor { params = rest_params; result = res_mty }))
        in
        param_target, result_target
      | Some (Items _ | Module_type (Sig _)) | None -> None, None
    in
    sig_mty
      t
      ~has_implementation
      ~target:param_target
      ~prefix:(Module_path.child prefix (Name param.txt))
      param_mty;
    sig_mty t ~has_implementation ~target:result_target ~prefix result
  | With (mty, _) -> sig_mty t ~has_implementation ~target ~prefix mty
  | Path _ -> ()

and sig_items t ~has_implementation ~sig_items ~prefix items =
  sig_items_loop t ~has_implementation ~sig_items ~prefix items

and sig_items_loop t ~has_implementation ~sig_items ~prefix items =
  let add_sig_entry namespace (name : Syntax.Name.t) ~target =
    let canonical = Canonical_name.create prefix name.txt in
    add
      t
      { loc = name.loc
      ; label = None
      ; ty = None
      ; target = Option.some_if has_implementation (target canonical)
      ; decl_key =
          Option.some_if
            has_implementation
            { Decl_key.namespace; name = canonical }
      }
  in
  List.iter items ~f:(fun (item : Syntax.Module_type.Item.t) ->
    match item.txt with
    | Val { name; _ } ->
      let canonical = Canonical_name.create prefix name.txt in
      add
        t
        { loc = name.loc
        ; label = Some (Label.Value (Toplevel canonical))
        ; ty =
            Option.bind sig_items ~f:(fun items -> find_sig_val items name.txt)
        ; target = Option.some_if has_implementation (Target.Value canonical)
        ; decl_key =
            Option.some_if
              has_implementation
              { Decl_key.namespace = Value; name = canonical }
        }
    | Module (name, mty) ->
      add_sig_entry Module name ~target:(fun cn -> Target.Module cn);
      let sub_target =
        Option.bind sig_items ~f:(fun items ->
          find_sig_module_or_functor items name.txt)
      in
      sig_mty
        t
        ~has_implementation
        ~target:sub_target
        ~prefix:(Module_path.child prefix (Name name.txt))
        mty
    | Module_alias (name, _) ->
      add_sig_entry Module name ~target:(fun cn -> Target.Module cn)
    | Module_type (name, mty) ->
      let sub_target =
        Option.bind sig_items ~f:(fun items ->
          find_sig_module_type items name.txt)
      in
      sig_mty
        t
        ~has_implementation:false
        ~target:sub_target
        ~prefix:(Module_path.child prefix (Name name.txt))
        mty
    | Implicit_module
        { name; type_params = _; implicit_params; mty; fallback = _ } ->
      add_sig_entry Module name ~target:(fun cn -> Target.Module cn);
      let sub_prefix = Module_path.child prefix (Name name.txt) in
      let implicit_sig =
        Option.bind sig_items ~f:(fun items ->
          find_sig_implicit_module items name.txt)
      in
      let sig_params = Option.map implicit_sig ~f:fst in
      let sig_body = Option.map implicit_sig ~f:snd in
      List.iter implicit_params ~f:(fun (param, param_mty) ->
        let param_target =
          Option.bind sig_params ~f:(fun params ->
            List.Assoc.find params param.txt ~equal:String.equal
            |> Option.bind ~f:implicit_mty_target)
        in
        sig_mty
          t
          ~has_implementation
          ~target:param_target
          ~prefix:(Module_path.child sub_prefix (Name param.txt))
          param_mty);
      sig_mty
        t
        ~has_implementation
        ~target:(Option.bind sig_body ~f:implicit_mty_target)
        ~prefix:sub_prefix
        mty
    | Type decl ->
      let rec decl_kind : Syntax.Type_decl.Kind.t -> unit = function
        | Variant constructors ->
          List.iter constructors ~f:(fun (ctor, _) ->
            add_sig_entry Member ctor ~target:(fun cn -> Target.Member cn))
        | Record fields ->
          List.iter fields ~f:(fun (field, _) ->
            add_sig_entry Member field ~target:(fun cn -> Target.Member cn))
        | Malformed kind -> decl_kind kind
        | Alias _ | Abstract | Abstract_unsized | Splice _ -> ()
      in
      decl_kind decl.kind
    | Exception (name, _) ->
      add_sig_entry Member name ~target:(fun cn -> Target.Member cn)
    | Apply (_, inner) ->
      sig_items_loop t ~has_implementation ~sig_items ~prefix [ inner ]
    | Include_apply (_, items) ->
      sig_items_loop t ~has_implementation ~sig_items ~prefix items
    | Include _ | Include_splice _ | Default_apply _ | Apply_rest _ -> ())
;;

let rec sig_vals
  t
  ~(sig_items : Signature.t option)
  ~prefix
  (toplevels : Syntax.Toplevel.t list)
  =
  List.iter toplevels ~f:(fun (toplevel : Syntax.Toplevel.t) ->
    match toplevel.txt with
    | Attributed (toplevel, _) -> sig_vals t ~sig_items ~prefix [ toplevel ]
    | Sealed_module (name, mty, body) ->
      let prefix = Module_path.child prefix (Name name.txt) in
      let sub_items =
        Option.bind sig_items ~f:(fun items -> find_sig_module items name.txt)
      in
      sig_mty
        t
        ~has_implementation:true
        ~target:(Option.map sub_items ~f:(fun items -> Sig_target.Items items))
        ~prefix
        mty;
      sig_vals
        t
        ~sig_items:sub_items
        ~prefix
        (Syntax.Sealed_body.toplevels body)
    | Module (name, toplevels) ->
      let sub_items =
        Option.bind sig_items ~f:(fun items -> find_sig_module items name.txt)
      in
      sig_vals
        t
        ~sig_items:sub_items
        ~prefix:(Module_path.child prefix (Name name.txt))
        toplevels
    | Module_alias (name, Some mty, _) ->
      let prefix = Module_path.child prefix (Name name.txt) in
      let sub_target =
        Option.bind sig_items ~f:(fun items ->
          find_sig_module_or_functor items name.txt)
      in
      sig_mty t ~has_implementation:true ~target:sub_target ~prefix mty
    | Module_type (name, mty) ->
      let prefix = Module_path.child prefix (Name name.txt) in
      let sub_target =
        Option.bind sig_items ~f:(fun items ->
          find_sig_module_type items name.txt)
      in
      sig_mty t ~has_implementation:false ~target:sub_target ~prefix mty
    | Functor { name; params; result; body } ->
      let prefix = Module_path.child prefix (Name name.txt) in
      let functor_sig =
        Option.bind sig_items ~f:(fun items -> find_sig_functor items name.txt)
      in
      let sig_params = Option.map functor_sig ~f:fst in
      let sig_result = Option.map functor_sig ~f:snd in
      List.iter params ~f:(fun (param, mty) ->
        let param_target =
          Option.bind sig_params ~f:(fun params ->
            List.Assoc.find params param.txt ~equal:String.equal
            |> Option.map ~f:(fun items -> Sig_target.Items items))
        in
        sig_mty
          t
          ~has_implementation:true
          ~target:param_target
          ~prefix:(Module_path.child prefix (Name param.txt))
          mty);
      Option.iter
        result
        ~f:
          (sig_mty
             t
             ~has_implementation:true
             ~target:
               (Option.map sig_result ~f:(fun items -> Sig_target.Items items))
             ~prefix);
      sig_vals t ~sig_items:sig_result ~prefix body
    | Module_apply { name; mty; args; _ } ->
      let app_prefix = Module_path.child prefix (Name name.txt) in
      let app_target =
        Option.bind sig_items ~f:(fun items ->
          find_sig_module_or_functor items name.txt)
      in
      Option.iter
        mty
        ~f:
          (sig_mty
             t
             ~has_implementation:true
             ~target:app_target
             ~prefix:app_prefix);
      List.iteri args ~f:(fun i arg ->
        match arg with
        | Arg_path _ -> ()
        | Arg_struct toplevels ->
          sig_vals
            t
            ~sig_items:None
            ~prefix:(Module_path.child prefix (Struct_arg (name.txt, i)))
            toplevels.txt)
    | Implicit_module { name; type_params = _; implicit_params; mty; rhs } ->
      let sub_prefix = Module_path.child prefix (Name name.txt) in
      let implicit_sig =
        Option.bind sig_items ~f:(fun items ->
          find_sig_implicit_module items name.txt)
      in
      let sig_params = Option.map implicit_sig ~f:fst in
      let sig_body = Option.map implicit_sig ~f:snd in
      List.iter implicit_params ~f:(fun (param, param_mty) ->
        let param_target =
          Option.bind sig_params ~f:(fun params ->
            List.Assoc.find params param.txt ~equal:String.equal
            |> Option.bind ~f:implicit_mty_target)
        in
        sig_mty
          t
          ~has_implementation:true
          ~target:param_target
          ~prefix:(Module_path.child sub_prefix (Name param.txt))
          param_mty);
      Option.iter
        mty
        ~f:
          (sig_mty
             t
             ~has_implementation:true
             ~target:(Option.bind sig_body ~f:implicit_mty_target)
             ~prefix:sub_prefix);
      (match rhs with
       | Implicit_struct body ->
         sig_vals
           t
           ~sig_items:(Option.bind sig_body ~f:implicit_mty_items)
           ~prefix:sub_prefix
           body
       | Implicit_alias _ -> ()
       | Implicit_apply { args; _ } ->
         List.iteri args ~f:(fun i arg ->
           match arg with
           | Arg_path _ -> ()
           | Arg_struct toplevels ->
             sig_vals
               t
               ~sig_items:None
               ~prefix:(Module_path.child prefix (Struct_arg (name.txt, i)))
               toplevels.txt))
    | Let _
    | Let_nonrec _
    | Let_mut _
    | Type _
    | Exception _
    | External _
    | Malformed_exception _
    | Module_alias (_, None, _)
    | Module_splice _
    | Include _
    | Expect_test _
    | Bench _
    | Attribute _
    | Default_apply _
    | Apply_rest _ -> ()
    | Apply (_, inner) -> sig_vals t ~sig_items ~prefix [ inner ]
    | Include_apply (_, items) -> sig_vals t ~sig_items ~prefix items)
;;

let enter_module (prefix : Module_path.t) name =
  match prefix with
  | { root = Program; segments = [] } when String.equal name Prelude_path.root
    -> Module_path.prelude []
  | _ -> Module_path.child prefix (Name name)
;;

(* The interfaces of the groups, with the paths of their modules. *)
let rec group_interfaces ~prefix (group : Driver.Module_group.t) =
  match group with
  | File _ -> []
  | Group (name, interface, members) ->
    let prefix = enter_module prefix name.txt in
    (match interface with
     | Some mty -> [ prefix, mty ]
     | None -> [])
    @ List.concat_map members ~f:(group_interfaces ~prefix)
;;

let rec files ~prefix (group : Driver.Module_group.t) =
  match group with
  | File toplevel -> [ prefix, toplevel ]
  | Group (name, _, members) ->
    List.concat_map members ~f:(files ~prefix:(enter_module prefix name.txt))
;;

let has_apply (path : Module_path.t) =
  List.exists path.segments ~f:(function
    | Apply _ -> true
    | Name _ | Struct_arg _ -> false)
;;

let rec unapply_segment : Module_path.Segment.t -> Module_path.Segment.t
  = function
  | Apply (functor_, _) -> unapply_segment functor_
  | (Name _ | Struct_arg _) as segment -> segment
;;

let unapply_path (path : Module_path.t) =
  { path with segments = List.map path.segments ~f:unapply_segment }
;;

let collect_self_paths ~of_prelude (signature : Signature.t) =
  let display = Int.Table.create () in
  let real = Int.Table.create () in
  let root =
    if of_prelude then Module_path.prelude [] else Module_path.program []
  in
  let add_self ~is_real (self : Module_path.t) ~prefix =
    match self with
    | { root = Self id; segments = [] } ->
      Hashtbl.set display ~key:id ~data:prefix;
      if is_real then Hashtbl.set real ~key:id ~data:prefix
    | { root = Self _ | Program | Prelude | Local _; segments = _ } -> ()
  in
  let rec walk_items ~is_real ~prefix (items : Signature.t) =
    List.iter items ~f:(function
      | Signature.Item.Module { name; items; implementation = _ } ->
        walk_items ~is_real ~prefix:(Module_path.child prefix (Name name)) items
      | Functor { name; params; items; implementation = _ } ->
        let prefix = Module_path.child prefix (Name name) in
        List.iter params ~f:(fun (param, param_items) ->
          walk_items
            ~is_real
            ~prefix:(Module_path.child prefix (Name param))
            param_items);
        walk_items ~is_real ~prefix items
      | Module_type { name; body } ->
        walk_mty
          ~is_real:false
          ~prefix:(Module_path.child prefix (Name name))
          body
      | Module_functor { name; params; result } ->
        walk_mty
          ~is_real
          ~prefix:(Module_path.child prefix (Name name))
          (Functor { params; result })
      | Implicit_module { name; implicit_params; body; _ } ->
        let prefix = Module_path.child prefix (Name name) in
        List.iter implicit_params ~f:(fun (param, param_self, param_mty) ->
          let param_prefix = Module_path.child prefix (Name param) in
          add_self ~is_real param_self ~prefix:param_prefix;
          walk_implicit_mty ~is_real ~prefix:param_prefix param_mty);
        walk_implicit_mty ~is_real ~prefix body
      | Value { scheme; _ } -> register_implicit_self_paths display scheme
      | Type _ | Exception _ | Module_alias _ -> ())
  and walk_implicit_mty
    ~is_real
    ~prefix
    (imty : Signature.Implicit_module_type.t)
    =
    match imty with
    | Anonymous mty -> walk_mty ~is_real ~prefix mty
    | Named _ | Include_bundle _ -> ()
  and walk_mty ~is_real ~prefix (mty : Signature.Module_type.t) =
    match mty with
    | Sig { self; items } ->
      add_self ~is_real self ~prefix;
      walk_items ~is_real ~prefix items
    | Functor { params; result } ->
      List.iter params ~f:(fun (param, param_self, param_mty) ->
        let param_prefix = Module_path.child prefix (Name param) in
        add_self ~is_real param_self ~prefix:param_prefix;
        walk_mty ~is_real ~prefix:param_prefix param_mty);
      walk_mty ~is_real ~prefix result
  in
  walk_items ~is_real:true ~prefix:root signature;
  display, real
;;

let create
  ?(prelude = [])
  ?(of_prelude = false)
  ~groups
  ~(checked : Typecheck.Checked.t)
  ()
  =
  let program = checked.program in
  let up_to_date =
    List.filter_map checked.expansions ~f:(fun (expansion : Expansion.t) ->
      match expansion.status with
      | Up_to_date -> Some (Span.of_loc expansion.expansion.loc)
      | Stale _ -> None)
    |> Span.Hash_set.of_list
  in
  let root = Module_path.program [] in
  let files = List.concat_map groups ~f:(files ~prefix:root) in
  let interfaces = List.concat_map groups ~f:(group_interfaces ~prefix:root) in
  let file_of (loc : Loc.t) = if Loc.is_none loc then [] else [ loc.file ] in
  let mty_file (mty : Syntax.Module_type.t) = file_of mty.loc in
  let rec toplevel_files (toplevel : Syntax.Toplevel.t) =
    match toplevel.txt with
    | Sealed_module (_, mty, Interface_stub) -> mty_file mty
    | Module (_, members) ->
      file_of toplevel.loc @ List.concat_map members ~f:toplevel_files
    | Sealed_module (_, mty, Struct members) ->
      file_of toplevel.loc
      @ mty_file mty
      @ List.concat_map members ~f:toplevel_files
    | Module_alias (_, Some mty, _) | Module_type (_, mty) ->
      file_of toplevel.loc @ mty_file mty
    | Functor { params; result; body = members; _ } ->
      file_of toplevel.loc
      @ List.concat_map params ~f:(fun (_, mty) -> mty_file mty)
      @ Option.value_map result ~default:[] ~f:mty_file
      @ List.concat_map members ~f:toplevel_files
    | Module_apply { mty; args; _ } ->
      file_of toplevel.loc
      @ Option.value_map mty ~default:[] ~f:mty_file
      @ List.concat_map args ~f:(function
        | Arg_path _ -> []
        | Arg_struct toplevels ->
          List.concat_map toplevels.txt ~f:toplevel_files)
    | Implicit_module { implicit_params; mty; rhs; _ } ->
      file_of toplevel.loc
      @ List.concat_map implicit_params ~f:(fun (_, mty) -> mty_file mty)
      @ Option.value_map mty ~default:[] ~f:mty_file
      @
        (match rhs with
        | Implicit_struct members -> List.concat_map members ~f:toplevel_files
        | Implicit_alias _ -> []
        | Implicit_apply { args; _ } ->
          List.concat_map args ~f:(function
            | Arg_path _ -> []
            | Arg_struct toplevels ->
              List.concat_map toplevels.txt ~f:toplevel_files))
    | Attributed (toplevel, _) -> file_of toplevel.loc @ toplevel_files toplevel
    | Let _
    | Let_nonrec _
    | Let_mut _
    | Type _
    | Exception _
    | External _
    | Malformed_exception _
    | Module_alias (_, None, _)
    | Module_splice _
    | Include _
    | Expect_test _
    | Bench _
    | Attribute _
    | Apply _
    | Include_apply _
    | Default_apply _
    | Apply_rest _ -> file_of toplevel.loc
  in
  let self_paths, module_self_paths =
    collect_self_paths ~of_prelude checked.signature
  in
  let t =
    { entries = String.Table.create ()
    ; locals = Typed.Ident.Table.create ()
    ; values = Canonical_name.Table.create ()
    ; modules = Canonical_name.Table.create ()
    ; members = Canonical_name.Table.create ()
    ; sig_decls = Decl_key.Table.create ()
    ; functions = String.Table.create ()
    ; splices = Span.Hash_set.create ()
    ; self_paths
    ; module_self_paths
    ; of_prelude
    }
  in
  declarations
    t
    ~record_entries:false
    ~up_to_date
    ~values:(Canonical_name.Table.create ())
    ~prefix:(Module_path.prelude [])
    prelude;
  let values = Canonical_name.Table.create () in
  List.iter files ~f:(fun (prefix, toplevel) ->
    declarations t ~record_entries:true ~up_to_date ~values ~prefix [ toplevel ]);
  let known_files =
    List.concat_map (List.map files ~f:snd @ prelude) ~f:toplevel_files
    @ List.concat_map interfaces ~f:(fun (_, mty) -> mty_file mty)
    |> File_key.Hash_set.of_list
  in
  (* Precedence for [sig_decls] (later writes win):
     1. Inline sealing signatures inside [.stag] bodies
     2. Library [.stagi] interfaces (outer before inner)
     3. Module [.stagi] interfaces (highest precedence) *)
  collect_sig_toplevels
    ~known_files
    ~up_to_date
    t.sig_decls
    ~prefix:(Module_path.prelude [])
    prelude;
  List.iter files ~f:(fun (prefix, toplevel) ->
    match toplevel.txt with
    | Sealed_module (name, _, body) ->
      collect_sig_toplevels
        ~known_files
        ~up_to_date
        t.sig_decls
        ~prefix:(Module_path.child prefix (Name name.txt))
        (Syntax.Sealed_body.toplevels body)
    | _ ->
      collect_sig_toplevels
        ~known_files
        ~up_to_date
        t.sig_decls
        ~prefix
        [ toplevel ]);
  List.iter interfaces ~f:(fun (prefix, mty) ->
    collect_sig_mty ~known_files t.sig_decls ~prefix mty);
  List.iter files ~f:(fun (prefix, toplevel) ->
    match toplevel.txt with
    | Sealed_module (name, mty, _) ->
      collect_sig_mty
        ~known_files
        t.sig_decls
        ~prefix:(Module_path.child prefix (Name name.txt))
        mty
    | _ -> ());
  let syntax =
    Syntax_at.create
      ~references:
        (Option.value_exn
           checked.references
           ~message:"Index.create: [checked] did not record its references")
      ~known_files
  in
  let bench_params = Span.Table.create () in
  let rec syntax_of_mty (mty : Syntax.Module_type.t) =
    match mty.txt with
    | Path _ -> ()
    | With (mty, _) -> syntax_of_mty mty
    | Functor ((_, param_mty), result_mty) ->
      syntax_of_mty param_mty;
      syntax_of_mty result_mty
    | Sig items -> List.iter items ~f:syntax_of_sig_item
  and syntax_of_sig_item (item : Syntax.Module_type.Item.t) =
    match item.txt with
    | Module (_, mty) | Module_type (_, mty) | Include mty -> syntax_of_mty mty
    | Implicit_module { implicit_params; mty; _ } ->
      List.iter implicit_params ~f:(fun (_, pmty) -> syntax_of_mty pmty);
      syntax_of_mty mty
    | Include_splice e -> Syntax_at.expr syntax e
    | Apply (m, inner) ->
      Syntax_at.expr syntax (Syntax.Macro.to_expr m);
      syntax_of_sig_item inner
    | Include_apply (m, items) ->
      Syntax_at.expr syntax (Syntax.Macro.to_expr m);
      List.iter items ~f:syntax_of_sig_item
    | Default_apply m | Apply_rest m ->
      Syntax_at.expr syntax (Syntax.Macro.to_expr m)
    | Val _ | Type _ | Exception _ | Module_alias _ -> ()
  in
  let rec syntax_of_toplevel (toplevel : Syntax.Toplevel.t) =
    match toplevel.txt with
    | Module_splice (_, e, _) | Include (e, _) ->
      Syntax_at.expr syntax e;
      List.iter
        (up_to_date_expansion ~up_to_date toplevel)
        ~f:syntax_of_toplevel
    | Let (_, _, _, _, e)
    | Let_nonrec (_, _, _, _, e)
    | Let_mut (_, _, e)
    | Expect_test { body = e; _ } -> Syntax_at.expr syntax e
    | Bench { param; body; name = _ } ->
      Option.iter param ~f:(fun { args; name } ->
        Hashtbl.set bench_params ~key:(Span.of_loc toplevel.loc) ~data:name;
        List.iter args ~f:(Syntax_at.expr syntax));
      Syntax_at.expr syntax body
    | Module (_, toplevels) -> List.iter toplevels ~f:syntax_of_toplevel
    | Sealed_module (_, mty, Struct toplevels) ->
      syntax_of_mty mty;
      List.iter toplevels ~f:syntax_of_toplevel
    | Sealed_module (_, mty, Interface_stub) -> syntax_of_mty mty
    | Functor { params; result; body = toplevels; _ } ->
      List.iter params ~f:(fun (_, pmty) -> syntax_of_mty pmty);
      Option.iter result ~f:syntax_of_mty;
      List.iter toplevels ~f:syntax_of_toplevel
    | Module_apply { mty; args; _ } ->
      Option.iter mty ~f:syntax_of_mty;
      List.iter args ~f:(function
        | Arg_path _ -> ()
        | Arg_struct toplevels -> List.iter toplevels.txt ~f:syntax_of_toplevel)
    | Implicit_module { implicit_params; mty; rhs; _ } ->
      List.iter implicit_params ~f:(fun (_, pmty) -> syntax_of_mty pmty);
      Option.iter mty ~f:syntax_of_mty;
      (match rhs with
       | Implicit_struct toplevels -> List.iter toplevels ~f:syntax_of_toplevel
       | Implicit_alias _ -> ()
       | Implicit_apply { args; _ } ->
         List.iter args ~f:(function
           | Arg_path _ -> ()
           | Arg_struct toplevels ->
             List.iter toplevels.txt ~f:syntax_of_toplevel))
    | Module_alias (_, mty, _) -> Option.iter mty ~f:syntax_of_mty
    | Module_type (_, mty) -> syntax_of_mty mty
    | Attributed (toplevel, _) -> syntax_of_toplevel toplevel
    | Apply (m, inner) ->
      Syntax_at.expr syntax (Syntax.Macro.to_expr m);
      syntax_of_toplevel inner
    | Include_apply (m, items) ->
      Syntax_at.expr syntax (Syntax.Macro.to_expr m);
      List.iter items ~f:syntax_of_toplevel
    | Default_apply m | Apply_rest m ->
      Syntax_at.expr syntax (Syntax.Macro.to_expr m)
    | Type _ | Exception _ | External _ | Malformed_exception _ | Attribute _ ->
      ()
  in
  List.iter interfaces ~f:(fun (_, mty) -> syntax_of_mty mty);
  List.iter files ~f:(fun (_, toplevel) -> syntax_of_toplevel toplevel);
  Queue.iter syntax.local_modules ~f:(fun (name, mty_target) ->
    add
      t
      { loc = name.loc
      ; label = Some (Label.Module (name.txt, mty_target))
      ; ty = None
      ; target = Some (Loc name.loc)
      ; decl_key = None
      });
  let index_occurrence
    ({ loc; kind; path; declaration; quoted } : Syntax_names.Occurrence.t)
    =
    match kind with
    | Type ->
      let target =
        if quoted
        then None
        else
          Option.map
            (Hashtbl.find syntax.references (Span.of_loc loc))
            ~f:(fun reference -> reference.name)
      in
      let label : Label.t =
        match target with
        | Some target ->
          (match target.module_.root with
           | Local _ -> Written_type path
           | Prelude when not t.of_prelude -> Written_type path
           | Program | Prelude | Self _ ->
             Type
               (Option.value_exn
                  (Canonical_name.of_path (Canonical_name.path target))))
        | None -> Written_type path
      in
      add
        t
        { loc
        ; label = Some label
        ; ty = None
        ; target = (if quoted then None else Syntax_at.declaration syntax loc)
        ; decl_key =
            Option.map target ~f:(fun name ->
              { Decl_key.namespace = Type; name })
        }
    | Module_type ->
      let target =
        if quoted
        then None
        else
          Option.map
            (Hashtbl.find syntax.references (Span.of_loc loc))
            ~f:(fun reference -> reference.name)
      in
      let label : Label.t =
        match target with
        | Some target ->
          (match target.module_.root with
           | Program -> Module_type target
           | Prelude when t.of_prelude -> Module_type target
           | Prelude | Self _ | Local _ -> Written_module_type path)
        | None -> Written_module_type path
      in
      add
        t
        { loc
        ; label = Some label
        ; ty = None
        ; target =
            (if quoted
             then None
             else
               Option.first_some
                 (Syntax_at.declaration syntax loc)
                 (Option.some_if declaration (Target.Loc loc)))
        ; decl_key =
            Option.map target ~f:(fun name ->
              { Decl_key.namespace = Module_type; name })
        }
    | Module
    | Constructor
    | Field
    | Poly_field
    | Poly_tag
    | Value
    | Forgotten
    | Let _
    | Parameter
    | Pattern_var -> ()
  in
  List.iter files ~f:(fun (_, toplevel) ->
    List.iter
      (Syntax_names.of_toplevels
         ~walk_expansion:(fun expansion ->
           Hash_set.mem up_to_date (Span.of_loc expansion.loc))
         [ toplevel ])
      ~f:index_occurrence);
  List.iter interfaces ~f:(fun (_, mty) ->
    List.iter (Syntax_names.of_module_type mty) ~f:index_occurrence);
  let index_toplevel
    ({ ident; kind; scheme; body; name_loc; partials = _ } : Typed.Toplevel.t)
    =
    register_implicit_self_paths t.self_paths scheme;
    let canonical = Typed.Toplevel_ident.name ident in
    if at_splice t body.loc
    then Hashtbl.add t.values ~key:canonical ~data:body.loc |> ignore;
    if not (has_apply canonical.module_)
    then (
      if not (at_splice t body.loc)
      then
        Option.iter (Hashtbl.find values canonical) ~f:(fun (name, bindings) ->
          if Span.equal (Span.of_loc name.loc) (Span.of_loc name_loc)
          then (
            add_binder
              t
              name
              ~label:(Toplevel (Typed.Toplevel_ident.name ident))
              ~ty:scheme
              ~ident:None;
            local_binders
              t
              program
              (List.map bindings ~f:fst)
              (match kind with
               | Function args -> Nonempty_list.to_list args
               | Value | Mut -> [])));
      expr t ~syntax ~program body)
  in
  List.iter program.sccs ~f:(fun scc -> List.iter scc.members ~f:index_toplevel);
  List.iter program.implicit_templates ~f:index_toplevel;
  List.iter files ~f:(fun (prefix, toplevel) ->
    sig_vals
      t
      ~sig_items:(signature_at_module_path checked.signature prefix)
      ~prefix
      [ toplevel ]);
  List.iter interfaces ~f:(fun (prefix, mty) ->
    sig_mty
      t
      ~has_implementation:true
      ~target:
        (Option.map
           (signature_at_module_path checked.signature prefix)
           ~f:(fun items -> Sig_target.Items items))
      ~prefix
      mty);
  List.iter program.declaration_splices ~f:(expr t ~syntax ~program);
  List.iter program.expect_tests ~f:(fun test ->
    expr t ~syntax ~program test.body);
  List.iter program.benches ~f:(fun bench ->
    Option.iter bench.param ~f:(fun (ident, args) ->
      List.iter args ~f:(expr t ~syntax ~program);
      Option.iter (Typed.Ident.find_info ident) ~f:(fun info ->
        Option.iter
          (Hashtbl.find bench_params (Span.of_loc bench.loc))
          ~f:(fun name ->
            add_binder t name ~label:ident.name ~ty:info.ty ~ident:(Some ident))));
    expr t ~syntax ~program bench.body);
  t
;;

let relocate t ~f =
  let entries = String.Table.create () in
  Hashtbl.iter t.entries ~f:(fun queue ->
    Queue.iter queue ~f:(fun (entry : Entry.t) ->
      let loc = f entry.loc in
      let target : Target.t option =
        match entry.target with
        | Some (Loc target) -> Some (Loc (f target))
        | target -> target
      in
      add { t with entries } { entry with loc; target }));
  let relocate_file file = (f (Loc.start_of_file file)).file in
  let file name = Loc.File.(to_string (relocate_file (of_string name))) in
  let functions = String.Table.create () in
  Hashtbl.iteri t.functions ~f:(fun ~key ~data ->
    Hashtbl.set functions ~key:(file key) ~data);
  { entries
  ; locals = Hashtbl.map t.locals ~f
  ; values = Hashtbl.map t.values ~f
  ; modules = Hashtbl.map t.modules ~f
  ; members = Hashtbl.map t.members ~f
  ; sig_decls = Hashtbl.map t.sig_decls ~f
  ; functions
  ; splices =
      Hash_set.to_list t.splices
      |> List.map ~f:(fun span ->
        { span with Span.file = relocate_file span.file })
      |> Span.Hash_set.of_list
  ; self_paths = t.self_paths
  ; module_self_paths = t.module_self_paths
  ; of_prelude = t.of_prelude
  }
;;

let contains (loc : Loc.t) offset =
  loc.start.#offset <= offset && offset <= loc.stop.#offset
;;

(* The innermost entry at [offset], the last added of those as small. *)
let entry_at t ~file ~offset =
  let%bind.Option entries = Hashtbl.find t.entries file in
  Queue.fold entries ~init:None ~f:(fun best (entry : Entry.t) ->
    if not (contains entry.loc offset)
    then best
    else (
      let size (entry : Entry.t) =
        entry.loc.stop.#offset - entry.loc.start.#offset
      in
      match best with
      | Some best when size best < size entry -> Some best
      | Some _ | None -> Some entry))
;;

let resolve_module_path
  (self_paths : Module_path.t Int.Table.t)
  (path : Module_path.t)
  =
  let rec resolve_path (path : Module_path.t) =
    let segments = List.map path.segments ~f:resolve_segment in
    let path = { path with segments } in
    match path.root with
    | Self id ->
      (match Hashtbl.find self_paths id with
       | Some replacement ->
         { replacement with segments = replacement.segments @ path.segments }
       | None -> path)
    | Program | Prelude | Local _ -> path
  and resolve_segment : Module_path.Segment.t -> Module_path.Segment.t
    = function
    | (Name _ | Struct_arg _) as seg -> seg
    | Apply (f, args) -> Apply (resolve_segment f, List.map args ~f:resolve_path)
  in
  resolve_path path
;;

let hover t ~file ~offset =
  let%bind.Option entry = entry_at t ~file ~offset in
  let resolve_module_path = resolve_module_path t.self_paths in
  (* In the prelude's own sources, its names are relative to it. *)
  let name (cn : Canonical_name.t) =
    let module_ = resolve_module_path cn.module_ in
    let cn = { cn with module_ } in
    match cn.module_.root with
    | Prelude when t.of_prelude ->
      Canonical_name.to_string
        { cn with module_ = { cn.module_ with root = Program } }
    | Local _ -> Canonical_name.to_string_hum cn
    | Prelude | Program | Self _ -> Canonical_name.to_string cn
  in
  let type_name (cn : Canonical_name.t) =
    if t.of_prelude
    then name cn
    else
      Canonical_name.to_string_hum
        { cn with module_ = resolve_module_path cn.module_ }
  in
  let ty ty =
    let printer = Type.Printer.create ~type_name ~unsized:true () in
    Type.Printer.ty printer ty ^ Type.Printer.where printer
  in
  let format_label = function
    | Label.Type type_ -> "type " ^ name type_
    | Written_type path -> "type " ^ String.concat ~sep:"." path
    | Module (m, Some mty) -> sprintf "module %s : %s" m (name mty)
    | Module (m, None) -> "module " ^ m
    | Module_type mty -> "module type " ^ name mty
    | Written_module_type path -> "module type " ^ String.concat ~sep:"." path
    | Value (Toplevel value) | Member value -> name value
    | Value (Local local) -> local
    | Builtin builtin -> builtin
  in
  let text =
    match entry.label, entry.ty with
    | Some (Label.Module (m, None)), Some ty' ->
      (match Type.canonical_ty ty' with
       | TPackage psig ->
         let printer = Type.Printer.create ~type_name ~unsized:true () in
         Some
           (sprintf
              "module %s : %s%s"
              m
              (Type.Printer.package_sig printer psig)
              (Type.Printer.where printer))
       | _ -> Some (sprintf "module %s : %s" m (ty ty')))
    | Some label, Some ty' ->
      Some (sprintf "%s : %s" (format_label label) (ty ty'))
    | None, Some ty' -> Some (ty ty')
    | Some label, None -> Some (format_label label)
    | None, None -> None
  in
  let%map.Option text in
  { Hover.loc = entry.loc; text = sprintf "```stag\n%s\n```" text }
;;

let find_canonical table (canonical : Canonical_name.t) =
  match Hashtbl.find table canonical with
  | Some _ as loc -> loc
  | None ->
    Hashtbl.find
      table
      (Canonical_name.create (unapply_path canonical.module_) canonical.name)
;;

let definition_of_entry t (entry : Entry.t) =
  let%bind.Option target = entry.target in
  match target with
  | Loc loc -> Some loc
  | Local ident -> Hashtbl.find t.locals ident
  | Value canonical -> find_canonical t.values canonical
  | Module canonical -> find_canonical t.modules canonical
  | Member canonical -> find_canonical t.members canonical
;;

let definition t ~file ~offset =
  let%bind.Option entry = entry_at t ~file ~offset in
  definition_of_entry t entry
;;

let find_sig_decl t ({ Decl_key.namespace; name } as key) =
  match Hashtbl.find t.sig_decls key with
  | Some _ as loc -> loc
  | None ->
    let resolved =
      Canonical_name.create
        (resolve_module_path t.module_self_paths name.module_)
        name.name
    in
    let resolved_key = { Decl_key.namespace; name = resolved } in
    (match Hashtbl.find t.sig_decls resolved_key with
     | Some _ as loc -> loc
     | None ->
       let unapplied =
         Canonical_name.create (unapply_path resolved.module_) resolved.name
       in
       Hashtbl.find t.sig_decls { Decl_key.namespace; name = unapplied })
;;

let declaration t ~file ~offset =
  let%bind.Option entry = entry_at t ~file ~offset in
  match Option.bind entry.decl_key ~f:(find_sig_decl t) with
  | Some _ as loc -> loc
  | None -> definition_of_entry t entry
;;

let is_function t ~file ~offset =
  match Hashtbl.find t.functions file with
  | Some offsets -> Hash_set.mem offsets offset
  | None -> false
;;
