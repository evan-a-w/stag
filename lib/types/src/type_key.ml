open! Import

module Presence = struct
  type t =
    | Present
    | Absent
    | Var of int
  [@@deriving compare, equal, hash, sexp_of]
end

module Mode_arg_key = struct
  type t =
    | Fixed of
        { stage : int
        ; provenance : int
        }
    | Var of int
  [@@deriving compare, equal, hash, sexp_of]
end

module Member_modality_key = struct
  type t =
    | Id
    | Meet of
        { stage : int
        ; provenance : int
        ; locality : int
        ; access : int
        }
    | Param of int
  [@@deriving compare, equal, hash, sexp_of]

  let of_modality : Member_modality.t -> t = function
    | Id -> Id
    | Meet { stage; provenance; locality; access } ->
      Meet
        { stage = Mode.Stage.index stage
        ; provenance = Mode.Provenance.index provenance
        ; locality = Mode.Locality.index locality
        ; access = Mode.Access.index access
        }
    | Param i -> Param i
  ;;
end

module Mode_key = struct
  type t =
    | Fixed of Mode.Const.t
    | Var_at of
        { var : int
        ; locality : Mode.Locality.t
        }
    | Var of int
  [@@deriving compare, equal, sexp_of]
end

type t =
  | Con of Canonical_name.t * arg list
  | Abbrev of Canonical_name.t * arg list
  | Arrow of t * t
  | Tuple of t list
  | Code of t * row
  | Coroutine of
      { arg : t
      ; yield : t
      ; ret : t
      ; frame : t
      }
  | Frame of Frame_id.t * t list
  | Record of row
  | Variant of row
  | Package of package_sig
  | Implicit of
      { sig_name : Canonical_name.t option
      ; named_sigs : Canonical_name.t list
      ; with_types : (string list * string * arg list * t) list
      ; sig_types : (string * t option) list
      ; inline_sig : package_sig option
      ; body : t
      }
  | Var of int
  | Cycle of int
  | Struct_cycle of int

and package_sig =
  { self : Module_path.t
  ; items : package_item list
  }

and package_item =
  | PType of
      { name : string
      ; params : arg list
      ; kind : package_type_kind
      }
  | PVal of
      { name : string
      ; mut_ : bool
      ; unsized : bool
      ; ty : t
      ; stage : int
      ; provenance : int
      ; access : int
      }
  | PException of
      { name : string
      ; args : t list
      ; modalities : Member_modality_key.t list
      }
  | PModule of
      { name : string
      ; sig_ : package_sig
      }
  | PModule_alias of
      { name : string
      ; target : Module_path.t
      }
  | PModule_type of
      { name : string
      ; sig_ : package_sig
      }

and package_type_kind =
  | PAbstract
  | PAlias of t
  | PVariant of (string * t list * Member_modality_key.t list) list
  | PRecord of (string * t * Member_modality_key.t) list

and row =
  { entries : (string * Presence.t * Presence.t * t) list
  ; tail : row_tail
  }

and row_tail =
  | Empty
  | Var of int
  | Cycle of int

and arg =
  | Ty of t
  | Row of row
  | Mode of Mode_arg_key.t
[@@deriving compare, equal, hash, sexp_of]

module Lock_key = struct
  type t =
    | Closure of Mode_key.t
    | Region
    | Exclave
  [@@deriving compare, equal, sexp_of]
end

module Assign_key = struct
  type nonrec t =
    { name : string
    ; ty : t
    ; outer : Mode_key.t
    ; inner : Mode_key.t
    ; locks : Lock_key.t list
    ; viewpoint : Module_path.t option
    }
  [@@deriving compare, equal, sexp_of]
end

module Bound_key = struct
  type nonrec t =
    | Row_bound of
        { row : row
        ; shadowed : String.Set.t
        ; locks : Lock_key.t list
        ; viewpoint : Module_path.t option
        }
    | At_most of Presence.t
    | At_least of Presence.t
    | If_present of t * t
    | If_assigned of Assign_key.t
  [@@deriving compare, equal, sexp_of]
end

module Kept_key = struct
  type nonrec t =
    | Row_bound of
        { lower : row
        ; bound : Bound_key.t
        }
    | If_present_kept of
        { presence : Presence.t
        ; ty1 : t
        ; ty2 : t
        }
    | If_assigned_kept of
        { presence : Presence.t
        ; assign : Assign_key.t
        }
  [@@deriving compare, equal, sexp_of]
end

module Var_state = struct
  type t =
    | Unbound
    | Generic of
        { in_record : bool
        ; bounds : Bound_key.t list
        ; kept : Kept_key.t list
        }
  [@@deriving compare, equal, sexp_of]
end

module Moded_ctx = struct
  type t =
    { mutable modes : Mode_key.t Queue.t
    ; vars : Var_state.t option ref Queue.t
    ; bounded_by : Type.bounded Queue.t
    (** The [in_bounds_of] of the generic variables. *)
    }
end

module Ctx = struct
  type t =
    { ty_vars : int Int.Table.t
    ; struct_ids : int Int.Table.t
    ; row_vars : int Int.Table.t
    ; pres_vars : int Int.Table.t
    ; mode_vars : (int * Mode.Var.t) Int.Table.t
    ; self_ids : int Int.Table.t
    ; mutable bound_ty_params : int Int.Map.t
    ; mutable bound_row_params : int Int.Map.t
    ; mutable bound_mode_params : int Int.Map.t
    ; mutable next_param : int
    ; active_tys : Int.Hash_set.t
    ; active_structs : Int.Hash_set.t
    ; active_rows : Int.Hash_set.t
    ; expand_abbreviations : bool
    ; moded : Moded_ctx.t option
    ; fix : Mode.Var.t -> Mode.Const.t option
    }

  let create ?(expand_abbreviations = false) ?moded ?(fix = fun _ -> None) () =
    { ty_vars = Int.Table.create ()
    ; struct_ids = Int.Table.create ()
    ; row_vars = Int.Table.create ()
    ; pres_vars = Int.Table.create ()
    ; mode_vars = Int.Table.create ()
    ; self_ids = Int.Table.create ()
    ; bound_ty_params = Int.Map.empty
    ; bound_row_params = Int.Map.empty
    ; bound_mode_params = Int.Map.empty
    ; next_param = 0
    ; active_tys = Int.Hash_set.create ()
    ; active_structs = Int.Hash_set.create ()
    ; active_rows = Int.Hash_set.create ()
    ; expand_abbreviations
    ; moded
    ; fix
    }
  ;;

  let intern table id =
    Hashtbl.find_or_add table id ~default:(fun () -> Hashtbl.length table)
  ;;

  let rec normalize_module_path t (path : Module_path.t) : Module_path.t =
    if Hashtbl.is_empty t.self_ids
    then path
    else (
      let root : Module_path.Root.t =
        match path.root with
        | Self id ->
          (match Hashtbl.find t.self_ids id with
           | Some normalized -> Self normalized
           | None -> path.root)
        | Prelude | Program | Local _ -> path.root
      in
      let segments = List.map path.segments ~f:(normalize_segment t) in
      { root; segments })

  and normalize_segment t (seg : Module_path.segment) : Module_path.segment =
    match seg with
    | Name _ | Struct_arg _ -> seg
    | Apply (f, args) ->
      Apply (normalize_segment t f, List.map args ~f:(normalize_module_path t))
  ;;

  let normalize_canonical_name t (cn : Canonical_name.t) : Canonical_name.t =
    if Hashtbl.is_empty t.self_ids
    then cn
    else Canonical_name.create (normalize_module_path t cn.module_) cn.name
  ;;

  let alloc_param t =
    t.next_param <- t.next_param - 1;
    t.next_param
  ;;

  (* As [intern], noting a variable's state the first time, when moded: a
     generic variable with what [generic] keys of its constraints, which it keys
     only after numbering the variable, as they may refer back to it. An unbound
     variable's constraints are not keyed: a key with one is not closed, and
     only closed keys are meant to identify their types. *)
  let intern_var t table id ~(state : _ Type.Var.state) ~generic =
    match Hashtbl.find table id with
    | Some i -> i
    | None ->
      let i = Hashtbl.length table in
      Hashtbl.set table ~key:id ~data:i;
      Option.iter t.moded ~f:(fun (moded : Moded_ctx.t) ->
        let slot = ref None in
        Queue.enqueue moded.vars slot;
        slot
        := Some
             (match state with
              | Generic -> generic ()
              | Unbound _ | Link _ -> Var_state.Unbound));
      i
  ;;

  let mode_index t var =
    fst
      (Hashtbl.find_or_add t.mode_vars (Mode.Var.id var) ~default:(fun () ->
         Hashtbl.length t.mode_vars, var))
  ;;

  let side_key t ~fix (side : Arrow_modes.Side.t) : Mode_key.t =
    match Arrow_modes.Side.fix side ~fix with
    | Fixed const -> Fixed const
    | Var var ->
      let id = Mode.Var.id var in
      let n =
        match Map.find t.bound_mode_params id with
        | Some n -> n
        | None -> mode_index t var
      in
      Var n
    | Var_at { var; locality; why = _ } ->
      let id = Mode.Var.id var in
      let n =
        match Map.find t.bound_mode_params id with
        | Some n -> n
        | None -> mode_index t var
      in
      Var_at { var = n; locality }
  ;;

  let side t (side : Arrow_modes.Side.t) =
    Option.iter t.moded ~f:(fun (moded : Moded_ctx.t) ->
      Queue.enqueue moded.modes (side_key t ~fix:t.fix side))
  ;;

  (* The modes of a variable's constraints, which [Type.fix_modes] leaves as
     they are, so they are not fixed here either. *)
  let constraint_side t side = side_key t ~fix:(fun _ -> None) side

  let lock t : Mode.Lock_chain.Lock.t -> Lock_key.t = function
    | Closure var -> Closure (constraint_side t (Var var))
    | Region -> Region
    | Exclave -> Exclave
  ;;

  (* Row entries are keyed in label order, not traversal order, so each entry's
     modes are recorded apart and appended in that order. *)
  let with_own_modes t ~f =
    match t.moded with
    | None -> f (), None
    | Some moded ->
      let outer = moded.modes in
      let own = Queue.create () in
      moded.modes <- own;
      let result = Exn.protect ~f ~finally:(fun () -> moded.modes <- outer) in
      result, Some own
  ;;

  let append_modes t own =
    match t.moded, own with
    | Some moded, Some own -> Queue.blit_transfer ~src:own ~dst:moded.modes ()
    | None, _ | Some _, None -> ()
  ;;
end

let rec presence (ctx : Ctx.t) (p : Type.presence) : Presence.t =
  match Type.canonical_presence p with
  | Present -> Present
  | Absent -> Absent
  | PVar v ->
    Var
      (Ctx.intern_var ctx ctx.pres_vars v.id ~state:v.state ~generic:(fun () ->
         generic ctx v ~bound:(presence_bound ctx)))

and mode_arg (ctx : Ctx.t) (m : Mode_arg.t) : Mode_arg_key.t =
  let m = Mode_arg.fix m ~fix:ctx.fix in
  match Mode_arg.known m with
  | Some { stage; provenance } ->
    Fixed
      { stage = Mode.Stage.index stage
      ; provenance = Mode.Provenance.index provenance
      }
  | None ->
    (match m with
     | Fixed { stage; provenance } ->
       Fixed
         { stage = Mode.Stage.index stage
         ; provenance = Mode.Provenance.index provenance
         }
     | Var v ->
       let id = Mode.Var.id v in
       let n =
         match Map.find ctx.bound_mode_params id with
         | Some n -> n
         | None -> Ctx.mode_index ctx v
       in
       Var n)

and arg (ctx : Ctx.t) (a : Type.arg) : arg =
  match a with
  | ATy t -> Ty (ty ctx t)
  | ARow r -> Row (row ctx r)
  | AMode m -> Mode (mode_arg ctx m)

and ty (ctx : Ctx.t) (t : Type.ty) : t =
  match t with
  | TVar v ->
    (match v.state with
     | Unbound _ | Generic ->
       (match Map.find ctx.bound_ty_params v.id with
        | Some n -> Var n
        | None ->
          Var
            (Ctx.intern_var
               ctx
               ctx.ty_vars
               v.id
               ~state:v.state
               ~generic:(fun () ->
                 generic ctx v ~bound:Nothing.unreachable_code)))
     | Link target ->
       if Hash_set.mem ctx.active_tys v.id
       then Cycle (Ctx.intern ctx.ty_vars v.id)
       else (
         Hash_set.add ctx.active_tys v.id;
         let result =
           match if ctx.expand_abbreviations then None else v.abbreviation with
           | Some { name; args } ->
             let args = List.map args ~f:(arg ctx) in
             (* The arguments fix the expansion only up to its modes. *)
             if Option.is_some ctx.moded then ignore (ty ctx target : t);
             Abbrev (Ctx.normalize_canonical_name ctx name, args)
           | None -> ty ctx target
         in
         Hash_set.remove ctx.active_tys v.id;
         result))
  | TCon (name, args) ->
    Con (Ctx.normalize_canonical_name ctx name, List.map args ~f:(arg ctx))
  | TArrow (a, b, modes) ->
    let a = ty ctx a in
    let b = ty ctx b in
    Ctx.side ctx modes.arg;
    Ctx.side ctx modes.res;
    Ctx.side ctx modes.curry;
    Arrow (a, b)
  | TTuple ts -> Tuple (List.map ts ~f:(ty ctx))
  | TCode { inner; context; mode } ->
    let inner = ty ctx inner in
    let context = row ctx context in
    Ctx.side ctx mode;
    Code (inner, context)
  | TCoroutine { arg; yield; ret; frame; modes } ->
    let arg = ty ctx arg in
    let yield = ty ctx yield in
    let ret = ty ctx ret in
    let frame = ty ctx frame in
    Ctx.side ctx modes.arg;
    Ctx.side ctx modes.yield;
    Ctx.side ctx modes.ret;
    Coroutine { arg; yield; ret; frame }
  | TFrame { id; args } -> Frame (id, List.map args ~f:(ty ctx))
  | TRecord { id; row = r } ->
    if Hash_set.mem ctx.active_structs id
    then Struct_cycle (Ctx.intern ctx.struct_ids id)
    else (
      Hash_set.add ctx.active_structs id;
      let result = Record (row ctx r) in
      Hash_set.remove ctx.active_structs id;
      result)
  | TVariant { id; row = r } ->
    if Hash_set.mem ctx.active_structs id
    then Struct_cycle (Ctx.intern ctx.struct_ids id)
    else (
      Hash_set.add ctx.active_structs id;
      let result = Variant (row ctx r) in
      Hash_set.remove ctx.active_structs id;
      result)
  | TPackage pkg -> Package (package_sig ctx pkg)
  | TImplicit { param; body } ->
    let sig_name =
      Option.map param.sig_name ~f:(Ctx.normalize_canonical_name ctx)
    in
    let named_sigs =
      Set.to_list param.named_sigs
      |> List.map ~f:(Ctx.normalize_canonical_name ctx)
    in
    let with_types =
      List.map param.with_types ~f:(fun w ->
        w.module_path, w.name, List.map w.params ~f:(arg ctx), ty ctx w.rhs)
    in
    let sig_types =
      List.map param.sig_types ~f:(fun (n, st) -> n, Option.map st ~f:(ty ctx))
    in
    let prev = Hashtbl.find ctx.self_ids param.self in
    let normalized = Hashtbl.length ctx.self_ids in
    Hashtbl.set ctx.self_ids ~key:param.self ~data:normalized;
    let inline_sig = Option.map param.inline_sig ~f:(package_sig ctx) in
    let body = ty ctx body in
    (match prev with
     | Some prev -> Hashtbl.set ctx.self_ids ~key:param.self ~data:prev
     | None -> Hashtbl.remove ctx.self_ids param.self);
    Implicit { sig_name; named_sigs; with_types; sig_types; inline_sig; body }

and package_sig (ctx : Ctx.t) (pkg : Type.package_sig) : package_sig =
  let prev_self =
    match pkg.self with
    | { root = Self id; segments = [] } ->
      let prev = Hashtbl.find ctx.self_ids id in
      let normalized = Hashtbl.length ctx.self_ids in
      Hashtbl.set ctx.self_ids ~key:id ~data:normalized;
      Some (id, prev)
    | _ -> None
  in
  let self = Ctx.normalize_module_path ctx pkg.self in
  let items = List.map pkg.items ~f:(package_item ctx) in
  Option.iter prev_self ~f:(fun (id, prev) ->
    match prev with
    | Some prev -> Hashtbl.set ctx.self_ids ~key:id ~data:prev
    | None -> Hashtbl.remove ctx.self_ids id);
  { self; items }

and package_item (ctx : Ctx.t) (item : Type.package_item) : package_item =
  match item with
  | PType { name; params; kind } ->
    let prev_ty = ctx.bound_ty_params in
    let prev_row = ctx.bound_row_params in
    let prev_mode = ctx.bound_mode_params in
    let params =
      List.map params ~f:(fun (p : Type.arg) ->
        match p with
        | ATy (TVar v) ->
          let n = Ctx.alloc_param ctx in
          ctx.bound_ty_params <- Map.set ctx.bound_ty_params ~key:v.id ~data:n;
          Ty (Var n)
        | ARow (RVar v) ->
          let n = Ctx.alloc_param ctx in
          ctx.bound_row_params <- Map.set ctx.bound_row_params ~key:v.id ~data:n;
          Row { entries = []; tail = Var n }
        | AMode (Var m) ->
          let n = Ctx.alloc_param ctx in
          ctx.bound_mode_params
          <- Map.set ctx.bound_mode_params ~key:(Mode.Var.id m) ~data:n;
          Mode (Var n)
        | _ -> arg ctx p)
    in
    let kind : package_type_kind =
      match kind with
      | PAbstract -> PAbstract
      | PAlias t -> PAlias (ty ctx t)
      | PVariant ctors ->
        PVariant
          (List.map ctors ~f:(fun (cname, args, mods) ->
             ( cname
             , List.map args ~f:(ty ctx)
             , List.map mods ~f:Member_modality_key.of_modality )))
      | PRecord fields ->
        PRecord
          (List.map fields ~f:(fun (fname, fty, fmod) ->
             fname, ty ctx fty, Member_modality_key.of_modality fmod))
    in
    ctx.bound_ty_params <- prev_ty;
    ctx.bound_row_params <- prev_row;
    ctx.bound_mode_params <- prev_mode;
    PType { name; params; kind }
  | PVal { name; mut_; unsized; ty = ty'; stage; provenance; access } ->
    PVal
      { name
      ; mut_
      ; unsized
      ; ty = ty ctx ty'
      ; stage = Mode.Stage.index stage
      ; provenance = Mode.Provenance.index provenance
      ; access = Mode.Access.index access
      }
  | PException { name; args; modalities } ->
    PException
      { name
      ; args = List.map args ~f:(ty ctx)
      ; modalities = List.map modalities ~f:Member_modality_key.of_modality
      }
  | PModule { name; sig_ } -> PModule { name; sig_ = package_sig ctx sig_ }
  | PModule_alias { name; target } ->
    PModule_alias { name; target = Ctx.normalize_module_path ctx target }
  | PModule_type { name; sig_ } ->
    PModule_type { name; sig_ = package_sig ctx sig_ }

and row (ctx : Ctx.t) (r : Type.row) : row =
  let seen = String.Hash_set.create () in
  let entries = Queue.create () in
  let rec walk (r : Type.row) : row_tail =
    match r with
    | REmpty -> Empty
    | RVar v ->
      (match v.state with
       | Unbound _ | Generic ->
         (match Map.find ctx.bound_row_params v.id with
          | Some n -> Var n
          | None ->
            Var
              (Ctx.intern_var
                 ctx
                 ctx.row_vars
                 v.id
                 ~state:v.state
                 ~generic:(fun () -> generic ctx v ~bound:(row_bound ctx))))
       | Link target ->
         if Hash_set.mem ctx.active_rows v.id
         then Cycle (Ctx.intern ctx.row_vars v.id)
         else (
           Hash_set.add ctx.active_rows v.id;
           let tail = walk target in
           Hash_set.remove ctx.active_rows v.id;
           tail))
    | RExtend (label, pres, assigned, mode, field_ty, rest) ->
      if Hash_set.strict_add seen label |> Hash_set.Ok_or_duplicate.is_ok
      then (
        let pres_k = presence ctx pres in
        match pres_k with
        | Absent -> ()
        | Present | Var _ ->
          let entry, modes =
            Ctx.with_own_modes ctx ~f:(fun () ->
              let entry =
                label, pres_k, presence ctx assigned, ty ctx field_ty
              in
              Option.iter mode ~f:(fun ({ read; write } : Entry_modes.t) ->
                Ctx.side ctx read;
                Ctx.side ctx write);
              entry)
          in
          Queue.enqueue entries (entry, modes));
      walk rest
  in
  let tail = walk r in
  let entries =
    Queue.to_list entries
    |> List.sort ~compare:(fun ((a, _, _, _), _) ((b, _, _, _), _) ->
      String.compare a b)
    |> List.map ~f:(fun (entry, modes) ->
      Ctx.append_modes ctx modes;
      entry)
  in
  { entries; tail }

and generic
  : 'a 'b.
  Ctx.t -> ('a, 'b) Type.var -> bound:('b -> Bound_key.t) -> Var_state.t
  =
  fun ctx var ~bound ->
  Option.iter ctx.moded ~f:(fun moded ->
    Queue.enqueue_all moded.bounded_by var.in_bounds_of);
  let bounds = List.map var.bounds ~f:bound in
  let kept = List.map var.kept ~f:(kept ctx) in
  Generic { in_record = var.in_record; bounds; kept }

and row_bound
  ctx
  ({ row = r; shadowed; locks; loc = _; viewpoint } : Type.bound)
  : Bound_key.t
  =
  Row_bound
    { row = row ctx r
    ; shadowed
    ; locks = List.map locks ~f:(Ctx.lock ctx)
    ; viewpoint
    }

and presence_bound ctx : Type.presence_bound -> Bound_key.t = function
  | At_most p -> At_most (presence ctx p)
  | At_least p -> At_least (presence ctx p)
  | If_present (a, b) -> If_present (ty ctx a, ty ctx b)
  | If_assigned assign -> If_assigned (assign_key ctx assign)

and assign_key
  ctx
  ({ name; ty = t; outer; inner; locks; loc = _; viewpoint } :
    Type.assign_constraint)
  : Assign_key.t
  =
  { name
  ; ty = ty ctx t
  ; outer = Ctx.constraint_side ctx outer
  ; inner = Ctx.constraint_side ctx inner
  ; locks = List.map locks ~f:(Ctx.lock ctx)
  ; viewpoint
  }

and kept ctx : Type.kept -> Kept_key.t = function
  | Row_bound { id = _; lower; bound } ->
    Row_bound { lower = row ctx (RVar lower); bound = row_bound ctx bound }
  | If_present_kept { id = _; presence = p; ty1; ty2 } ->
    If_present_kept
      { presence = presence ctx (PVar p); ty1 = ty ctx ty1; ty2 = ty ctx ty2 }
  | If_assigned_kept { id = _; presence = p; assign } ->
    If_assigned_kept
      { presence = presence ctx (PVar p); assign = assign_key ctx assign }
;;

let of_ty t = ty (Ctx.create ()) t
let of_row r = row (Ctx.create ()) r

module Moded = struct
  module T = struct
    type nonrec t =
      { ty : t
      ; modes : Mode_key.t list
      ; vars : Var_state.t list
      ; mode_vars : int
      ; bounded_from_outside : bool
      }
    [@@deriving compare, equal, sexp_of]
  end

  include T
  include Comparator.Make (T)

  (* Whether a generic variable of the type is in the bounds of a row or
     presence variable the key has not reached, once its links are followed (to
     its tail, for a row): one outside the type, whose bounds the key does not
     have. *)
  let bounded_from_outside (ctx : Ctx.t) (moded : Moded_ctx.t) =
    Queue.exists moded.bounded_by ~f:(function
      | Row_var var ->
        (match Type.tail_var (RVar var) with
         | Some var -> not (Hashtbl.mem ctx.row_vars var.id)
         | None -> false)
      | Presence_var var ->
        (match Type.canonical_presence (PVar var) with
         | PVar var -> not (Hashtbl.mem ctx.pres_vars var.id)
         | Present | Absent -> false))
  ;;

  let build ?expand_abbreviations ?fix t =
    let moded =
      { Moded_ctx.modes = Queue.create ()
      ; vars = Queue.create ()
      ; bounded_by = Queue.create ()
      }
    in
    let ctx = Ctx.create ?expand_abbreviations ~moded ?fix () in
    let ty = ty ctx t in
    ( ctx
    , { ty
      ; modes = Queue.to_list moded.modes
      ; vars =
          Queue.to_list moded.vars
          |> List.map ~f:(fun slot -> Option.value_exn !slot)
      ; mode_vars = Hashtbl.length ctx.mode_vars
      ; bounded_from_outside = bounded_from_outside ctx moded
      } )
  ;;

  let of_ty ?expand_abbreviations ?fix t =
    snd (build ?expand_abbreviations ?fix t)
  ;;

  let closed_variables { vars; bounded_from_outside; _ } =
    (not bounded_from_outside)
    && List.for_all vars ~f:(function
      | Var_state.Generic _ -> true
      | Unbound -> false)
  ;;

  let is_closed key = key.mode_vars = 0 && closed_variables key

  let closed_scheme ty =
    let ctx, key = build ~expand_abbreviations:true ty in
    let modes =
      Hashtbl.data ctx.mode_vars
      |> List.sort ~compare:(fun (i, _) (j, _) -> Int.compare i j)
      |> List.map ~f:snd
    in
    if List.for_all modes ~f:Mode.Var.is_generic && closed_variables key
    then Some (key, Mode.Var.Scheme_key.create modes)
    else None
  ;;
end

module Unification_error_key = struct
  module Type_mismatch_reason = struct
    type t =
      | Base_types_not_equal of Canonical_name.t * Canonical_name.t
      | Args_length_mismatch of int * int
      | Mismatch_arg_kind of arg * arg
      | Structural_mismatch
      | Modes of Mode.Error.t
      | Unknown_variances of Canonical_name.t * Mode.Error.t
      | Distinct_coroutine_frames of Frame_id.t * Frame_id.t
    [@@deriving compare, equal, hash, sexp_of]

    let of_reason ctx (r : Unification_error.Type_mismatch_reason.t) : t =
      match r with
      | Base_types_not_equal (a, b) -> Base_types_not_equal (a, b)
      | Args_length_mismatch (a, b) -> Args_length_mismatch (a, b)
      | Mismatch_arg_kind (a, b) -> Mismatch_arg_kind (arg ctx a, arg ctx b)
      | Structural_mismatch -> Structural_mismatch
      | Modes e -> Modes e
      | Unknown_variances (name, e) -> Unknown_variances (name, e)
      | Distinct_coroutine_frames (a, b) -> Distinct_coroutine_frames (a, b)
    ;;
  end

  module Row_mismatch_reason = struct
    type t =
      | Missing_label of string
      | Presence_mismatch of string
      | Assigned of string
      | Modes of string * Mode.Error.t
      | Cyclic_row
      | Structural_mismatch
    [@@deriving compare, equal, hash, sexp_of]

    let of_reason (r : Unification_error.Row_mismatch_reason.t) : t =
      match r with
      | Missing_label s -> Missing_label s
      | Presence_mismatch s -> Presence_mismatch s
      | Assigned s -> Assigned s
      | Modes (s, e) -> Modes (s, e)
      | Cyclic_row -> Cyclic_row
      | Structural_mismatch -> Structural_mismatch
    ;;
  end

  type nonrec t =
    | Type_mismatch of t * t * Type_mismatch_reason.t
    | Row_mismatch of row * row * Row_mismatch_reason.t
    | Occurs_check_failed of arg
    | Assigned_in_record of string * row
    | Bound_var of Mode.Error.t
    | Abstract_type_escapes of Module_path.t
    | Unsized_type of t
  [@@deriving compare, equal, hash, sexp_of]

  let of_error (e : Unification_error.t) : t =
    let ctx = Ctx.create () in
    match e with
    | Type_mismatch (t1, t2, reason) ->
      Type_mismatch
        (ty ctx t1, ty ctx t2, Type_mismatch_reason.of_reason ctx reason)
    | Row_mismatch (r1, r2, reason) ->
      Row_mismatch (row ctx r1, row ctx r2, Row_mismatch_reason.of_reason reason)
    | Occurs_check_failed a -> Occurs_check_failed (arg ctx a)
    | Assigned_in_record (name, r) -> Assigned_in_record (name, row ctx r)
    | Bound_var e -> Bound_var e
    | Abstract_type_escapes path -> Abstract_type_escapes path
    | Unsized_type t -> Unsized_type (ty ctx t)
  ;;
end
