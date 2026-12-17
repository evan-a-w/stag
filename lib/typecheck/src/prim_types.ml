open! Import

let prim_type (scope : Scope.t) prim =
  List.fold_right2_exn
    (Prim.args prim)
    (Mode_rules.prim (Scope.modes scope) ~args:(Prim.args prim))
    ~init:(Prim.result prim)
    ~f:(fun arg modes res -> Type.TArrow (arg, res, modes))
;;

(* The intrinsic [var] is, through toplevels defined as one ([Box.make] is
   [Intrinsic.box_make]). *)
let intrinsic_of (scope : Scope.t) (var : Typed.Var_ref.t) =
  let rec go (var : Typed.Var_ref.t) ~seen =
    match var with
    | Intrinsic intrinsic -> Some intrinsic
    | (Bound (Toplevel ident) | Persistent (Toplevel ident) | By_symbol ident)
      when not (List.mem seen ident ~equal:Typed.Toplevel_ident.equal) ->
      (match
         Program_env.find_toplevel
           scope.program
           (Typed.Toplevel_ident.name ident)
       with
       | Some
           { state =
               Done
                 { typed =
                     { kind = Value; body = { desc = Var (var, _); _ }; _ }
                 ; _
                 }
           ; _
           } -> go var ~seen:(ident :: seen)
       | Some _ | None -> None)
    | Bound _ | Persistent _ | By_symbol _ | Free _ | Prim _ -> None
  in
  go var ~seen:[]
;;

let value_allocation scope (var : Typed.Var_ref.t)
  : Typed.Allocation.Kind.t option
  =
  match var with
  | Prim prim when Prim.arity prim > 1 -> Some Partial_application
  | _ ->
    (match intrinsic_of scope var with
     | Some Box_make -> Some Box
     | Some Ptr_make -> Some Pointer
     | Some Array_copy -> Some Array
     | Some intrinsic when Intrinsic.arity intrinsic > 1 ->
       Some Partial_application
     | Some _ | None -> None)
;;

let rec prim_head (expr : Typed.Expr.t) =
  match expr.desc with
  | Var (Prim prim, _) -> Some (prim, expr, 0)
  | App (f, _) ->
    Option.map (prim_head f) ~f:(fun (prim, head, args) -> prim, head, args + 1)
  | _ -> None
;;

let rec intrinsic_head scope (expr : Typed.Expr.t) =
  match expr.desc with
  | Var (var, _) ->
    Option.map (intrinsic_of scope var) ~f:(fun intrinsic -> intrinsic, expr, 0)
  | App (f, _) ->
    Option.map (intrinsic_head scope f) ~f:(fun (intrinsic, head, args) ->
      intrinsic, head, args + 1)
  | _ -> None
;;

let intrinsic_result_allocation (intrinsic : Intrinsic.t)
  : Typed.Allocation.Kind.t option
  =
  match intrinsic with
  | Box_make -> Some Box
  | Ptr_make -> Some Pointer
  | Array_make | Array_copy -> Some Array
  | _ -> None
;;

let prim_partial ty ~args =
  let rec go ty args =
    match Type.canonical_ty ty with
    | Type.TArrow (_, res, modes) ->
      if args = 1
      then (
        match modes.res with
        | Var var -> Some var
        | Fixed _ | Var_at _ -> None)
      else go res (args - 1)
    | _ -> None
  in
  go ty args
;;

let value_sites ?(alias = false) (scope : Scope.t) (expr : Typed.Expr.t) =
  match expr.desc with
  | Var (var, _) ->
    (match value_allocation scope var with
     | None -> expr
     | Some kind ->
       let is_intrinsic_alias =
         alias && Option.is_some (intrinsic_of scope var)
       in
       let held =
         match kind, Type.canonical_ty expr.ty with
         | Box, TArrow (arg_ty, _, { arg; _ }) when not is_intrinsic_alias ->
           [ arg, Some arg_ty ]
         | Array, TArrow (_, _, { res; _ }) when not is_intrinsic_alias ->
           [ res, None ]
         | Partial_application, ty when not is_intrinsic_alias ->
           let rec partials ty =
             match Type.canonical_ty ty with
             | TArrow (_, res, { res = partial; _ }) ->
               (partial, None) :: partials res
             | _ -> []
           in
           partials ty
         | _ -> []
       in
       { expr with
         made =
           { Typed.Expr.Made.none with
             made =
               Mode_rules.Alloc.on_heap
                 ~held
                 (Scope.modes scope)
                 ~loc:expr.loc
                 ~kind
           }
       })
  | _ -> expr
;;

let intrinsic_type t (scope : Scope.t) (intrinsic : Intrinsic.t) ~loc =
  let fresh_sized_ty () =
    let ty = Scope.fresh_ty t scope in
    (match Type.canonical_ty ty with
     | TVar var -> Package_sig.attach_sized_ty var
     | _ -> ());
    ty
  in
  let fresh_sized_row () =
    let row = Scope.fresh_row t scope in
    (match Type.canonical_row row with
     | RVar var -> Package_sig.attach_sized_row var
     | _ -> ());
    row
  in
  match intrinsic with
  | Offset_compose ->
    let modes = Scope.modes scope in
    let s = Scope.fresh_ty t scope in
    let a = Scope.fresh_ty t scope in
    let b = Scope.fresh_ty t scope in
    let first = Mode_rules.fresh_held modes in
    let second = Mode_rules.fresh_held modes in
    Type.arrow
      (Type.offset ~modality:first s a)
      (Type.arrow
         (Type.offset ~modality:second a b)
         (Type.offset
            ~modality:(Mode_rules.meet_cells modes first second ~loc)
            s
            b))
  | Coroutine_resume ->
    let arg = fresh_sized_ty () in
    let yield = fresh_sized_ty () in
    let ret = fresh_sized_ty () in
    let modes = Coroutine_modes.fresh (Fresh.modes t) ~rank:scope.rank in
    let ptr_modes, call_modes =
      Mode_rules.coroutine_resume (Scope.modes scope) ~modes
    in
    Type.TArrow
      ( Type.ptr
          (TCoroutine { arg; yield; ret; frame = Scope.fresh_ty t scope; modes })
      , Type.TArrow
          ( arg
          , Type.TCon (Prelude_name.step, [ ATy yield; ATy ret ])
          , call_modes )
      , ptr_modes )
  | Assume_owned ->
    (* Only its ownership is assumed. *)
    let ty = fresh_sized_ty () in
    let arg, res = Mode_rules.assume_owned (Scope.modes scope) in
    Type.TArrow
      ( ty
      , ty
      , { arg = Var arg; res = Var res; curry = Arrow_modes.default_curry } )
  | Assume_global ->
    (* Only its locality is assumed. *)
    let ty = fresh_sized_ty () in
    let arg, res = Mode_rules.assume_global (Scope.modes scope) in
    Type.TArrow
      ( ty
      , ty
      , { arg = Var arg; res = Var res; curry = Arrow_modes.default_curry } )
  | Transmute ->
    let arg, res = Mode_rules.transmute (Scope.modes scope) in
    Type.TArrow
      ( fresh_sized_ty ()
      , fresh_sized_ty ()
      , { arg = Var arg; res = Var res; curry = Arrow_modes.default_curry } )
  | Opaque_identity ->
    let ty = fresh_sized_ty () in
    let arg, res = Mode_rules.opaque_identity (Scope.modes scope) in
    Type.TArrow
      ( ty
      , ty
      , { arg = Var arg; res = Var res; curry = Arrow_modes.default_curry } )
  | Ptr_make ->
    let pointee = fresh_sized_ty () in
    let arg, res, held = Mode_rules.ptr_make (Scope.modes scope) in
    Type.TArrow
      ( pointee
      , Type.ptr ~held pointee
      , { arg = Var arg; res = Var res; curry = Arrow_modes.default_curry } )
  | Box_make ->
    let contents = fresh_sized_ty () in
    let arg, res = Mode_rules.box_make (Scope.modes scope) in
    Type.TArrow
      ( contents
      , Type.box contents
      , { arg = Var arg; res = Var res; curry = Arrow_modes.default_curry } )
  | Array_length ->
    let elem = fresh_sized_ty () in
    Type.TArrow
      (Type.array elem, Type.int, Mode_rules.array_length (Scope.modes scope))
  | Array_pop ->
    let elem = fresh_sized_ty () in
    let option_elem = Type.TCon (Prelude_name.option, [ ATy elem ]) in
    Type.TArrow
      (Type.array elem, option_elem, Mode_rules.array_pop (Scope.modes scope))
  | Array_clear ->
    let elem = fresh_sized_ty () in
    Type.TArrow
      (Type.array elem, Type.unit, Mode_rules.array_clear (Scope.modes scope))
  | Array_copy ->
    let elem = fresh_sized_ty () in
    Type.TArrow
      ( Type.array elem
      , Type.array elem
      , Mode_rules.array_copy (Scope.modes scope) )
  | Array_get ->
    let elem = fresh_sized_ty () in
    List.fold_right2_exn
      [ Type.array elem; Type.int ]
      (Mode_rules.array_get (Scope.modes scope))
      ~init:elem
      ~f:(fun arg modes res -> Type.TArrow (arg, res, modes))
  | Array_set ->
    let elem = fresh_sized_ty () in
    List.fold_right2_exn
      [ Type.array elem; Type.int; elem ]
      (Mode_rules.array_set (Scope.modes scope))
      ~init:Type.unit
      ~f:(fun arg modes res -> Type.TArrow (arg, res, modes))
  | Array_push ->
    let elem = fresh_sized_ty () in
    List.fold_right2_exn
      [ Type.array elem; elem ]
      (Mode_rules.array_push (Scope.modes scope))
      ~init:Type.unit
      ~f:(fun arg modes res -> Type.TArrow (arg, res, modes))
  | Array_make ->
    let elem = fresh_sized_ty () in
    List.fold_right2_exn
      [ Type.int; elem ]
      (Mode_rules.array_make (Scope.modes scope))
      ~init:(Type.array elem)
      ~f:(fun arg modes res -> Type.TArrow (arg, res, modes))
  | Type_expr ->
    Intrinsic.ty
      intrinsic
      ~var:(fun () -> Scope.fresh_ty t scope)
      ~row:(fun () -> Scope.fresh_row t scope)
      ~mode:(fun () -> Mode_rules.arrow_mode (Scope.modes scope))
  | _ ->
    Intrinsic.ty
      intrinsic
      ~var:fresh_sized_ty
      ~row:fresh_sized_row
      ~mode:(fun () -> Mode_rules.arrow_mode (Scope.modes scope))
;;
