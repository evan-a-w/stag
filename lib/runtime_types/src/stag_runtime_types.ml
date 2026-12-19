open! Import
open Type
module Error = Shape_error
module Resolver = Resolver
module Repr = Repr

let concrete_vars =
  { Type.Iter.ty = (fun ~guarded:_ _ -> Error ())
  ; row = (fun ~guarded:_ _ -> Error ())
  ; presence = (fun ~guarded:_ _ -> Error ())
  ; mode = (fun _ -> Ok ())
  }
;;

let concretize ~fresh_id ~ty_map ~row_map ~pres_map ty =
  let concrete_ty mapper ty =
    if Result.is_ok (Type.iter_ty concrete_vars ty)
    then Type.canonical_ty ty
    else Type.map_ty mapper ty
  in
  let defaults : Type.Mapper.t =
    { keeps = (fun _ -> false)
    ; ty = (fun _ -> Type.unit)
    ; row = (fun _ -> Type.REmpty)
    ; presence = (fun _ -> Type.Absent)
    ; mode = Fn.id
    ; id = fresh_id
    }
  in
  let instance : Type.Mapper.t =
    { defaults with
      ty =
        (fun var ->
          match Map.find ty_map var.id with
          | Some bound_ty -> concrete_ty defaults bound_ty
          | None -> Type.unit)
    ; row =
        (fun var ->
          match Map.find row_map var.id with
          | Some row ->
            if Result.is_ok (Type.iter_row concrete_vars row)
            then Type.canonical_row row
            else Type.map_row defaults row
          | None -> Type.REmpty)
    ; presence =
        (fun var ->
          match Map.find pres_map var.id with
          | Some bound_pres ->
            (match Type.canonical_presence bound_pres with
             | Present -> Type.Present
             | Absent | PVar _ -> Type.Absent)
          | None -> Type.Absent)
    }
  in
  concrete_ty instance ty
;;

let rec map_result list ~f =
  match list with
  | [] -> Ok []
  | x :: xs ->
    let%bind.Result x = f x in
    let%map.Result xs = map_result xs ~f in
    x :: xs
;;

let default_ptr_name = Builtin_type.name Ptr
let ptr_name = default_ptr_name

(* How a declaration's parameter is instantiated. A row has the id of the record
   a type parameter bound to it stands for, made once per binding: records are
   compared by id. *)
module Binding = struct
  type t =
    | Ty of Type.ty
    | Row of
        { id : Type.Id.t
        ; row : Type.row
        }
    | Presence of Type.presence
  [@@deriving sexp_of]
end

(* Raised while substituting a variable bound, through other variables, to
   itself: the type is not concrete. *)
exception Cycle of Type.Id.t

(* A row variable bound to a type: the parameter and argument disagree, which
   [bind_parameters] rejects. *)
exception Not_a_row of Type.Id.t

(* The expansions whose bodies are being mapped, innermost first. Arguments and
   rows are substituted through the bindings in effect before a step is
   recorded, so that the same instantiation is the same step however it was
   reached: [r['a] = u['a]] gives ['a] the value it has where the step is, not
   the name it has there. *)
module Path = struct
  module Step = struct
    type t =
      | Declaration of
          { name : Canonical_name.t
          ; args : Type.arg list
          }
      | Record of Type.Id.t * Type.row
      | Variant of Type.Id.t * Type.row
      | Frame of
          { id : Frame_id.t
          ; args : Type.ty list
          }
  end

  type t = Step.t list

  let name (step : Step.t) =
    match step with
    | Declaration { name; _ } -> Canonical_name.to_string name
    | Record (id, _) -> sprintf "record %d" id
    | Variant (id, _) -> sprintf "variant %d" id
    | Frame { id = Literal { id; _ }; _ } -> sprintf "frame %d" id
    | Frame { id = Sealed { value; index; ability = _ }; _ } ->
      sprintf "frame %s.%d" (Canonical_name.to_string value) index
  ;;

  let same_arguments arguments1 arguments2 =
    List.length arguments1 = List.length arguments2
    && List.for_all2_exn arguments1 arguments2 ~f:(fun argument1 argument2 ->
      match argument1, argument2 with
      | ATy ty1, ATy ty2 -> Type.same_ty ty1 ty2
      | ARow row1, ARow row2 -> Type.same_row row1 row2
      | AMode mode1, AMode mode2 -> Stag_types.Mode_arg.same mode1 mode2
      | (ATy _ | ARow _ | AMode _), _ -> false)
  ;;

  (* Re-entering the same declaration at the same instantiation, or a structural
     type, would expand for ever. Another application of a declaration is
     finite: the expansion of [pair[pair[int]]] maps [pair[int]], which is not
     its own expansion. *)
  let same (step : Step.t) (step' : Step.t) =
    match step, step' with
    | Declaration { name; args }, Declaration { name = name'; args = args' } ->
      Canonical_name.equal name name' && same_arguments args args'
    | Record (id, row), Record (id', row')
    | Variant (id, row), Variant (id', row') ->
      Int.equal id id' && Type.same_row row row'
    | Frame { id; args }, Frame { id = id'; args = args' } ->
      Frame_id.equal id id'
      && same_arguments
           (List.map args ~f:(fun ty -> Type.ATy ty))
           (List.map args' ~f:(fun ty -> Type.ATy ty))
    | Declaration _, (Record _ | Variant _ | Frame _)
    | Record _, (Declaration _ | Variant _ | Frame _)
    | Variant _, (Declaration _ | Record _ | Frame _)
    | Frame _, (Declaration _ | Record _ | Variant _) -> false
  ;;

  let rec repeats step = function
    | [] -> false
    | step' :: rest -> same step step' || repeats step rest
  ;;

  let names path = List.rev (List.map path ~f:name)
end

(* Shapes of declarations already mapped, by canonical name and instantiation,
   for every [shape] of a [t]: an expansion depends only on those. Only a shape
   that was computed is stored, never one that was refused, and [declared] looks
   for a cycle first: a shape computed outside a cycle would not be the one
   inside it. A shape keeps the work it took, which a hit charges again, and how
   deep its expansion went below it, which a hit checks again: the result of a
   [shape] does not depend on what earlier calls cached, and the work bounds the
   size of the shape as a tree, which shares the cached subtrees. *)
module Cache = struct
  module Entry = struct
    type t =
      { args : Type.arg list
      ; repr : Repr.t
      ; work : int
      ; depth : int
      }
  end

  type t = Entry.t list Canonical_name.Table.t

  let create () = Canonical_name.Table.create ()

  let find t ~name ~args =
    Option.bind (Hashtbl.find t name) ~f:(fun entries ->
      List.find entries ~f:(fun (entry : Entry.t) ->
        Path.same_arguments args entry.args))
  ;;

  let add t (entry : Entry.t) ~name =
    Hashtbl.update t name ~f:(fun entries ->
      entry :: Option.value entries ~default:[])
  ;;
end

module Context = struct
  type t =
    { bindings : Binding.t Int.Map.t
    ; resolving : Int.Set.t
        (* The variables whose bindings are being substituted. *)
    ; path : Path.t
    ; ids : int ref
        (* For the ids of the copies substitution makes: negative, so distinct
           from [Fresh]'s, which a key compares records by, and shared by a
           [t]'s calls, as its cache keeps copies. *)
    ; work : int ref
    ; deepest : int ref (* The longest path a step was checked at. *)
    ; open_ : bool
    (* Whether a generic variable no binding gives is a leaf of the [Repr.t]
       ([repr_open]) rather than an error. *)
    }
end

(* Deeper than any value's type, and bounds the expansions of polymorphic
   recursion, whose types have no finite layout. *)
let max_expansions = 1000

(* Bounds the time of a type that expands without repeating, but whose shape
   grows exponentially with the depth. *)
let max_work = 100_000

type t =
  { mutable resolver : Resolver.t
  ; mutable frames : Frames.t
  ; ptr_name : Canonical_name.t
  ; cache : Cache.t
  ; open_cache : Cache.t
  ; layouts : Layout.t Or_error.t Shape.Table.t
  ; ids : int ref
  ; declared_ids : int ref
  ; shapes : Shape.t Int.Table.t
  }

let create ?(ptr_name = default_ptr_name) resolver =
  { resolver
  ; frames = Frames.create ()
  ; ptr_name
  ; cache = Cache.create ()
  ; open_cache = Cache.create ()
  ; layouts = Shape.Table.create ()
  ; ids = ref 0
  ; declared_ids = ref 0
  ; shapes = Int.Table.create ()
  }
;;

let add_decl t ~name ~decl =
  t.resolver <- Resolver.add_decl t.resolver ~name ~decl
;;

let resolver t = t.resolver
let set_frames t frames = t.frames <- frames
let frames t = t.frames

let fresh_id ids =
  decr ids;
  !ids
;;

(* Substitution through the bindings. [Type.map_ty] keeps what does not change
   and closes the copies of cycles, and only bound variables reach the
   callbacks, so this terminates on any type it is given. Bindings cannot cycle
   in a checked program: an argument is substituted before it is bound, so a
   parameter is never bound to itself. The guard is for types built by hand. *)
let rec subst_ty ~bindings ~ids ~resolving ty =
  if Map.is_empty bindings
  then ty
  else Type.map_ty (mapper ~bindings ~ids ~resolving) ty

and subst_row ~bindings ~ids ~resolving row =
  if Map.is_empty bindings
  then row
  else Type.map_row (mapper ~bindings ~ids ~resolving) row

and mapper ~bindings ~ids ~resolving : Type.Mapper.t =
  let bound id f value =
    if Set.mem resolving id
    then raise (Cycle id)
    else f ~bindings ~ids ~resolving:(Set.add resolving id) value
  in
  { keeps = (fun var -> not (Map.mem bindings var.id))
  ; ty =
      (fun var ->
        match Map.find bindings var.id with
        | Some (Binding.Ty ty) -> bound var.id subst_ty ty
        | Some (Binding.Row { id; row }) ->
          (* A parameter instantiated with a row is the record of that row. *)
          Type.TRecord { id; row = bound var.id subst_row row }
        | Some (Binding.Presence _) | None -> TVar var)
  ; row =
      (fun var ->
        match Map.find bindings var.id with
        | Some (Binding.Row { row; _ }) -> bound var.id subst_row row
        | Some (Binding.Ty _) -> raise (Not_a_row var.id)
        | Some (Binding.Presence _) | None -> RVar var)
  ; presence =
      (fun var ->
        match Map.find bindings var.id with
        | Some (Binding.Presence presence) -> presence
        | Some (Binding.Ty _ | Binding.Row _) | None -> PVar var)
  ; mode = Fn.id
  ; id = (fun () -> fresh_id ids)
  }
;;

(* Substitute the bindings into a type, or a row: each call starts its own
   guard, as [shape]'s own descent into bindings is unrelated. *)
let substitute_ty context ty =
  subst_ty
    ~bindings:context.Context.bindings
    ~ids:context.ids
    ~resolving:Int.Set.empty
    ty
;;

let substitute_row context row =
  subst_row
    ~bindings:context.Context.bindings
    ~ids:context.ids
    ~resolving:Int.Set.empty
    row
;;

let is_open context (state : _ Type.var_state) =
  context.Context.open_
  &&
  match state with
  | Generic -> true
  | Unbound _ | Link _ -> false
;;

let rec fields t context tys = map_result tys ~f:(shape t context)

(* The entries of [row] that may be present, first of each label (which shadows
   later ones), in row order, each with the generic presence variable it is
   present by, if it is not known to be, and the generic row variable its tail
   is, if [row] is open ([repr_open]). *)
and entries context row =
  let rec go seen_labels seen_vars acc row =
    match Type.canonical_row row with
    | REmpty -> Ok (List.rev acc, None)
    | RVar { id; state; _ } ->
      (match Map.find context.Context.bindings id with
       | Some (Binding.Row { row; _ }) ->
         if Set.mem seen_vars id
         then Error (Error.Recursive_row id)
         else go seen_labels (Set.add seen_vars id) acc row
       | Some (Binding.Ty _) -> Error (Error.Row_expected id)
       | Some (Binding.Presence _) -> Error (Error.Unresolved_row id)
       | None ->
         if is_open context state
         then Ok (List.rev acc, Some id)
         else Error (Error.Unresolved_row id))
    | RExtend (label, presence, _assigned, _mode, entry, rest) ->
      if Set.mem seen_labels label
      then go seen_labels seen_vars acc rest
      else (
        let seen_labels = Set.add seen_labels label in
        match presence_of context presence with
        | Error error -> Error error
        | Ok `Absent -> go seen_labels seen_vars acc rest
        | Ok `Present ->
          go seen_labels seen_vars ((label, None, entry) :: acc) rest
        | Ok (`Var var) ->
          go seen_labels seen_vars ((label, Some var, entry) :: acc) rest)
  in
  go String.Set.empty Int.Set.empty [] row

and presence_of context p
  : ([ `Present | `Absent | `Var of Type.Id.t ], Error.t) Result.t
  =
  let unbound id (state : _ Type.var_state) =
    if is_open context state
    then Ok (`Var id)
    else Error (Error.Unresolved_presence id)
  in
  match Type.canonical_presence p with
  | Present -> Ok `Present
  | Absent -> Ok `Absent
  | PVar { id; state; _ } ->
    (match Map.find context.Context.bindings id with
     | Some (Binding.Presence p) ->
       (match Type.canonical_presence p with
        | Present -> Ok `Present
        | Absent -> Ok `Absent
        | PVar { id; state; _ } -> unbound id state)
     | None -> unbound id state
     | Some (Binding.Ty _ | Binding.Row _) ->
       Error (Error.Unresolved_presence id))

(* Labels are sorted, so the layout does not depend on the order of a row, and
   matches the maps that hold structural records and variants. An open row's
   tail is last. *)
and sorted_entries t context row =
  let%bind.Result entries, tail = entries context row in
  let entries =
    List.sort entries ~compare:(fun (label1, _, _) (label2, _, _) ->
      String.compare label1 label2)
  in
  let%map.Result reprs =
    map_result entries ~f:(fun (_, presence, ty) ->
      let%map.Result repr = shape t context ty in
      match presence with
      | None -> repr
      | Some presence -> Repr.Maybe { presence; repr })
  in
  reprs @ Option.to_list (Option.map tail ~f:(fun id -> Repr.Row id))

and record t context row =
  let%map.Result fields = sorted_entries t context row in
  Repr.Record fields

and variant t context row =
  let%map.Result cases = sorted_entries t context row in
  Repr.Structural_variant cases

(* Whether [step] closes a cycle, or is deeper than [max_expansions]. *)
and cycle_check context step =
  if Path.repeats step context.Context.path
  then Error (Error.Recursive (Path.names (step :: context.path)))
  else reach context (List.length context.path)

and reach context depth =
  if depth >= max_expansions
  then Error (Error.Too_deep max_expansions)
  else (
    context.Context.deepest := Int.max !(context.deepest) depth;
    Ok ())

and arity ~name ~args expected =
  if List.length args = expected
  then Ok ()
  else Error (Error.Wrong_arity { name; expected; got = List.length args })

(* Builtin types and prelude meta types handled directly as scalars or pointers.
   [bool] is a byte with only 0 and 1, so has [option]'s niche. *)
and builtin ~name ~args : (Repr.t, Error.t) Result.t option =
  let scalar scalar = Repr.Scalar { scalar; valid = None } in
  let with_arity expected shape =
    Some (Result.map (arity ~name ~args expected) ~f:(fun () -> shape))
  in
  let ptr_with_arity () =
    let args =
      List.filter args ~f:(function
        | AMode _ -> false
        | ATy _ | ARow _ -> true)
    in
    Some (Result.map (arity ~name ~args 1) ~f:(fun () -> Repr.Ptr))
  in
  match Builtin_type.find name with
  | Some builtin ->
    (match builtin.kind with
     | Int -> with_arity 0 (scalar I64)
     | Char -> with_arity 0 (scalar I8)
     | Bool -> with_arity 0 (Repr.Scalar { scalar = I8; valid = Some (0, 1) })
     | Unit -> with_arity 0 Repr.Unit
     | String | Exn -> with_arity 0 Repr.Ptr
     | Exn_tag -> with_arity 0 (scalar I64)
     | Raw_ptr -> with_arity 0 (scalar I64)
     | Offset -> with_arity 3 (scalar I64)
     | Box | Array -> ptr_with_arity ()
     | Ptr -> None
     | Error -> Some (Error Error.Error_type))
  | None ->
    (match Prelude_type.find name with
     | Some Stag_type -> with_arity 1 Repr.Ptr
     | Some
         ( Type_ref
         | Constructor_ref
         | Field_ref
         | Value_ref
         | Module_ref
         | Sealed_expr ) -> with_arity 0 Repr.Ptr
     | Some (List | Option) | None -> None)

and subst_args context args =
  map_result args ~f:(function
    | ATy ty -> Ok (ATy (substitute_ty context ty))
    | ARow row -> Ok (ARow (substitute_row context row))
    | AMode _ as mode -> Ok mode)

and declared t context ~name ~args =
  match Resolver.find t.resolver name with
  | None -> Error (Error.Unknown_type name)
  | Some declaration ->
    let%bind.Result args = subst_args context args in
    (match cycle_check context (Path.Step.Declaration { name; args }) with
     | Error error -> Error error
     | Ok () ->
       (* A hit too deep for this path is expanded afresh, so the error is the
          one a fresh expansion gives (it may run out of work first). *)
       let cache = if context.open_ then t.open_cache else t.cache in
       let cached =
         match Cache.find cache ~name ~args with
         | Some { repr; work; depth; _ } ->
           (match reach context (List.length context.path + depth) with
            | Ok () -> Some (repr, work)
            | Error _ -> None)
         | None -> None
       in
       (match cached with
        | Some (repr, work) ->
          let%map.Result () = charge context work in
          repr
        | None ->
          let work_before = !(context.work) in
          let length = List.length context.path in
          let deepest_before = !(context.deepest) in
          context.deepest := length;
          let path = Path.Step.Declaration { name; args } :: context.path in
          let%bind.Result bindings =
            bind_parameters context declaration ~name ~args
          in
          (* Only the declaration's own parameters: [args] are substituted, and
             the cache keys an expansion by them alone. *)
          let context =
            { context with path; bindings; resolving = Int.Set.empty }
          in
          let%bind.Result repr =
            match declaration.kind with
            | Abstract | Abstract_unsized -> Error (Error.Abstract_type name)
            | Alias body -> shape t context body
            | Variant constructors ->
              let%map.Result cases =
                map_result
                  constructors
                  ~f:(fun (constructor : Signature.Constructor.t) ->
                    fields t context constructor.args)
              in
              Repr.Variant cases
            | Record record_fields ->
              let%map.Result fields =
                map_result record_fields ~f:(fun (field : Signature.Field.t) ->
                  shape t context field.ty)
              in
              Repr.Record fields
          in
          incr t.declared_ids;
          let repr = Repr.Declared { id = !(t.declared_ids); repr } in
          Cache.add
            cache
            ~name
            { args
            ; repr
            ; work = !(context.work) - work_before
            ; depth = !(context.deepest) - length
            };
          context.deepest := Int.max deepest_before !(context.deepest);
          Ok repr))

(* A parameter is bound to its argument as it stands, which [declared] has
   substituted: a type parameter takes a type, or a row (the record of that
   row), and a row parameter takes a row. *)
and bind_parameters context (declaration : Signature.Type_decl.t) ~name ~args =
  if List.length declaration.params <> List.length args
  then
    Error
      (Error.Wrong_arity
         { name
         ; expected = List.length declaration.params
         ; got = List.length args
         })
  else
    List.fold2_exn
      declaration.params
      args
      ~init:(Ok Int.Map.empty)
      ~f:(fun bindings parameter argument ->
        let%bind.Result bindings in
        match parameter, argument with
        | _, AMode _ | AMode _, _ ->
          Ok bindings (* Modes don't change shapes. *)
        | ATy ty, ATy argument ->
          (match Type.canonical_ty ty with
           | TVar { id; _ } ->
             Ok (Map.set bindings ~key:id ~data:(Binding.Ty argument))
           | _ -> Ok bindings)
        | ATy ty, ARow row ->
          (match Type.canonical_ty ty with
           | TVar { id; _ } ->
             Ok
               (Map.set
                  bindings
                  ~key:id
                  ~data:(Binding.Row { id = fresh_id context.ids; row }))
           | _ -> Ok bindings (* Not a variable: the body already has it. *))
        | ARow row, ARow row' ->
          (match Type.canonical_row row with
           | RVar { id; _ } ->
             Ok
               (Map.set
                  bindings
                  ~key:id
                  ~data:(Binding.Row { id = fresh_id context.ids; row = row' }))
           | _ -> Ok bindings)
        | ARow row, ATy _ ->
          (match Type.canonical_row row with
           | RVar { id; _ } -> Error (Error.Row_expected id)
           | _ -> Ok bindings))

and charge context work =
  context.Context.work := !(context.work) + work;
  if !(context.work) > max_work then Error (Error.Too_large max_work) else Ok ()

and shape t context ty =
  let%bind.Result () = charge context 1 in
  expand t context ty

and expand t context (ty : Type.ty) : (Repr.t, Error.t) Result.t =
  match Type.canonical_ty ty with
  | TVar { id; state; _ } ->
    (match Map.find context.Context.bindings id with
     | Some (Binding.Ty ty) ->
       if Set.mem context.resolving id
       then Error (Error.Recursive_ty id)
       else shape t { context with resolving = Set.add context.resolving id } ty
     | Some (Binding.Row { row; _ }) ->
       if Set.mem context.resolving id
       then Error (Error.Recursive_ty id)
       else
         record t { context with resolving = Set.add context.resolving id } row
     | None when is_open context state -> Ok (Repr.Var id)
     | Some (Binding.Presence _) | None -> Error (Error.Unresolved_ty id))
  | TCon (name, args) ->
    if Canonical_name.equal name t.ptr_name
    then (
      let args =
        List.filter args ~f:(function
          | AMode _ -> false
          | ATy _ | ARow _ -> true)
      in
      Result.map (arity ~name ~args 1) ~f:(fun () -> Repr.Ptr))
    else (
      match builtin ~name ~args with
      | Some shape -> shape
      | None -> declared t context ~name ~args)
  | TArrow _ | TCode _ | TPackage _ | TImplicit _ -> Ok Repr.Ptr
  | TCoroutine { frame; _ } -> shape t context frame
  | TFrame { id; args } -> frame t context ~id ~args
  | TTuple tys ->
    let%map.Result fields = fields t context tys in
    Repr.Tuple fields
  | TRecord { id; row } ->
    let row = substitute_row context row in
    (match cycle_check context (Path.Step.Record (id, row)) with
     | Error error -> Error error
     | Ok () ->
       record
         t
         { context with path = Path.Step.Record (id, row) :: context.path }
         row)
  | TVariant { id; row } ->
    let row = substitute_row context row in
    (match cycle_check context (Path.Step.Variant (id, row)) with
     | Error error -> Error error
     | Ok () ->
       variant
         t
         { context with path = Path.Step.Variant (id, row) :: context.path }
         row)

(* A literal's frame is its resume's closure, then the union of its
   [frame_cases]. *)
and frame t context ~id ~args =
  let args = List.map args ~f:(substitute_ty context) in
  let step = Path.Step.Frame { id; args } in
  let%bind.Result () = cycle_check context step in
  let context = { context with path = step :: context.path } in
  match id with
  | Sealed _ ->
    let%bind.Result ty = expand_sealed t ~id ~args in
    shape t context ty
  | Literal literal ->
    let%bind.Result decl, held =
      literal_held t ~ids:context.ids literal ~args
    in
    let context =
      { context with bindings = Int.Map.empty; resolving = Int.Set.empty }
    in
    let%map.Result held =
      map_result held ~f:(fun ((storage : Frame_decl.Held.Storage.t), ty) ->
        match storage with
        | Value ->
          let%map.Result repr = shape t context ty in
          Repr.Frame.Held.Value repr
        | Instance ->
          let%map.Result repr = shape t context ty in
          Repr.Frame.Held.Instance repr
        | Cell | Pending -> Ok Repr.Frame.Held.Cell
        | Static -> Ok Repr.Frame.Held.Static)
    in
    Repr.Frame
      { held; layout = decl.Frame_decl.layout; cases = Frame_decl.cases decl }

and expand_sealed t ~id ~args =
  match
    Frames.expand_sealed t.frames ~id:(fun () -> fresh_id t.ids) id args
  with
  | Some ty -> Ok ty
  | None -> Error (Error.Unknown_frame id)

(* The storage of each of the literal's [held] values, and its type at the
   instance [args] give. *)
and literal_held t ~ids literal ~args =
  match Frames.find_literal t.frames literal with
  | None -> Error (Error.Unknown_frame (Literal literal))
  | Some decl ->
    let%map.Result bindings = bind_frame ~ids decl ~args in
    ( decl
    , List.map decl.held ~f:(fun ({ ty; storage; _ } : Frame_decl.Held.t) ->
        storage, subst_ty ~bindings ~ids ~resolving:Int.Set.empty ty) )

(* The variables of the literal's frame arguments, by what [args] have in their
   place. *)
and bind_frame ~ids (decl : Frame_decl.t) ~args =
  if List.length decl.args <> List.length args
  then
    Error
      (Error.Frame_arity
         { expected = List.length decl.args; got = List.length args })
  else (
    let matched =
      List.fold2_exn
        decl.args
        args
        ~init:
          { Type_match.Matched.ty_map = Int.Map.empty
          ; row_map = Int.Map.empty
          ; pres_map = Int.Map.empty
          }
        ~f:(fun init scheme instance ->
          Type_match.match_all_vars
            ~expand:(fun _ _ -> None)
            ~preserve_tail:true
            ~init
            ~scheme
            ~instance)
    in
    let bindings = Map.map matched.ty_map ~f:(fun ty -> Binding.Ty ty) in
    let bindings =
      Map.fold matched.row_map ~init:bindings ~f:(fun ~key ~data bindings ->
        Map.set
          bindings
          ~key
          ~data:(Binding.Row { id = fresh_id ids; row = data }))
    in
    Ok
      (Map.fold matched.pres_map ~init:bindings ~f:(fun ~key ~data bindings ->
         Map.set bindings ~key ~data:(Binding.Presence data))))
;;

let context ?(open_ = false) t =
  { Context.bindings = Int.Map.empty
  ; resolving = Int.Set.empty
  ; path = []
  ; ids = t.ids
  ; work = ref 0
  ; deepest = ref 0
  ; open_
  }
;;

let guard f =
  match f () with
  | result -> result
  | exception Cycle id -> Error (Error.Recursive_ty id)
  | exception Not_a_row id -> Error (Error.Row_expected id)
;;

let repr t ty = guard (fun () -> shape t (context t) ty)
let repr_open t ty = guard (fun () -> shape t (context ~open_:true t) ty)
let shape t ty = Result.map (repr t ty) ~f:(Repr.to_shape t.shapes)

module Frame_parts = struct
  type t =
    { resume : Type.ty
    ; cases : Type.ty list list
    }
end

let frame_parts t coroutine =
  guard (fun () ->
    match Type.canonical_ty coroutine, Frame_decl.Resume.closure coroutine with
    | TCoroutine { frame; _ }, Some resume ->
      let rec literal (frame : Type.ty) =
        match Type.canonical_ty frame with
        | TFrame { id = Sealed _ as id; args } ->
          let%bind.Result ty = expand_sealed t ~id ~args in
          literal ty
        | TFrame { id = Literal literal; args } ->
          let%map.Result decl, held = literal_held t ~ids:t.ids literal ~args in
          let held = Array.of_list held in
          (* [Frame_decl.cases] stores no [Static] value. *)
          List.map (Frame_decl.cases decl) ~f:(fun (_, indices) ->
            List.filter_map indices ~f:(fun index ->
              match held.(index) with
              | (Cell | Pending), ty -> Some (Type.ptr ty)
              | (Value | Instance), ty -> Some ty
              | Static, _ -> None))
        | _ -> Error Error.Not_a_coroutine
      in
      let%map.Result cases = literal frame in
      { Frame_parts.resume; cases }
    | _, _ -> Error Error.Not_a_coroutine)
;;

let layout t ty =
  let%bind.Result shape = shape t ty in
  Hashtbl.find_or_add t.layouts shape ~default:(fun () -> Layout.of_shape shape)
  |> Result.map_error ~f:(fun error ->
    Error.Layout (Core.Error.sexp_of_t error))
;;
