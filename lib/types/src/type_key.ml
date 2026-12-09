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

module Var_state = struct
  type t =
    | Unbound
    | Generic
  [@@deriving compare, equal, sexp_of]
end

type t =
  | Con of Canonical_name.t * arg list
  | Abbrev of Canonical_name.t * arg list
  | Arrow of t * t
  | Tuple of t list
  | Code of t * row
  | Record of row
  | Variant of row
  | Var of int
  | Cycle of int
  | Struct_cycle of int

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

module Moded_ctx = struct
  type t =
    { mutable modes : Mode_key.t Queue.t
    ; vars : Var_state.t Queue.t
    }
end

module Ctx = struct
  type t =
    { ty_vars : int Int.Table.t
    ; struct_ids : int Int.Table.t
    ; row_vars : int Int.Table.t
    ; pres_vars : int Int.Table.t
    ; mode_vars : int Int.Table.t
    ; active_tys : Int.Hash_set.t
    ; active_structs : Int.Hash_set.t
    ; active_rows : Int.Hash_set.t
    ; moded : Moded_ctx.t option
    ; fix : Mode.Var.t -> Mode.Const.t option
    }

  let create ?moded ?(fix = fun _ -> None) () =
    { ty_vars = Int.Table.create ()
    ; struct_ids = Int.Table.create ()
    ; row_vars = Int.Table.create ()
    ; pres_vars = Int.Table.create ()
    ; mode_vars = Int.Table.create ()
    ; active_tys = Int.Hash_set.create ()
    ; active_structs = Int.Hash_set.create ()
    ; active_rows = Int.Hash_set.create ()
    ; moded
    ; fix
    }
  ;;

  let intern table id =
    Hashtbl.find_or_add table id ~default:(fun () -> Hashtbl.length table)
  ;;

  (* As [intern], noting a variable's state the first time, when moded. *)
  let intern_var t table id ~(state : _ Type.Var.state) =
    match Hashtbl.find table id with
    | Some i -> i
    | None ->
      let i = Hashtbl.length table in
      Hashtbl.set table ~key:id ~data:i;
      Option.iter t.moded ~f:(fun (moded : Moded_ctx.t) ->
        Queue.enqueue
          moded.vars
          (match state with
           | Generic -> Var_state.Generic
           | Unbound _ | Link _ -> Unbound));
      i
  ;;

  let side t (side : Arrow_modes.Side.t) =
    Option.iter t.moded ~f:(fun (moded : Moded_ctx.t) ->
      Queue.enqueue
        moded.modes
        (match Arrow_modes.Side.fix side ~fix:t.fix with
         | Fixed const -> Mode_key.Fixed const
         | Var var -> Var (intern t.mode_vars (Mode.Var.id var))
         | Var_at { var; locality; why = _ } ->
           Var_at { var = intern t.mode_vars (Mode.Var.id var); locality }))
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
  | PVar v -> Var (Ctx.intern_var ctx ctx.pres_vars v.id ~state:v.state)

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
     | Var v -> Var (Ctx.intern ctx.mode_vars (Mode.Var.id v)))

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
       Var (Ctx.intern_var ctx ctx.ty_vars v.id ~state:v.state)
     | Link target ->
       if Hash_set.mem ctx.active_tys v.id
       then Cycle (Ctx.intern ctx.ty_vars v.id)
       else (
         Hash_set.add ctx.active_tys v.id;
         let result =
           match v.abbreviation with
           | Some { name; args } ->
             let args = List.map args ~f:(arg ctx) in
             (* The arguments fix the expansion only up to its modes. *)
             if Option.is_some ctx.moded then ignore (ty ctx target : t);
             Abbrev (name, args)
           | None -> ty ctx target
         in
         Hash_set.remove ctx.active_tys v.id;
         result))
  | TCon (name, args) -> Con (name, List.map args ~f:(arg ctx))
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

and row (ctx : Ctx.t) (r : Type.row) : row =
  let seen = String.Hash_set.create () in
  let entries = Queue.create () in
  let rec walk (r : Type.row) : row_tail =
    match r with
    | REmpty -> Empty
    | RVar v ->
      (match v.state with
       | Unbound _ | Generic ->
         Var (Ctx.intern_var ctx ctx.row_vars v.id ~state:v.state)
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
;;

let of_ty t = ty (Ctx.create ()) t

module Moded = struct
  module T = struct
    type nonrec t =
      { ty : t
      ; modes : Mode_key.t list
      ; vars : Var_state.t list
      ; mode_vars : int
      }
    [@@deriving compare, equal, sexp_of]
  end

  include T
  include Comparator.Make (T)

  let of_ty ?fix t =
    let moded = { Moded_ctx.modes = Queue.create (); vars = Queue.create () } in
    let ctx = Ctx.create ~moded ?fix () in
    let ty = ty ctx t in
    { ty
    ; modes = Queue.to_list moded.modes
    ; vars = Queue.to_list moded.vars
    ; mode_vars = Hashtbl.length ctx.mode_vars
    }
  ;;

  let is_closed { ty = _; modes = _; vars; mode_vars } =
    mode_vars = 0
    && List.for_all vars ~f:(function
      | Var_state.Generic -> true
      | Unbound -> false)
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
    [@@deriving compare, equal, hash, sexp_of]

    let of_reason ctx (r : Unification_error.Type_mismatch_reason.t) : t =
      match r with
      | Base_types_not_equal (a, b) -> Base_types_not_equal (a, b)
      | Args_length_mismatch (a, b) -> Args_length_mismatch (a, b)
      | Mismatch_arg_kind (a, b) -> Mismatch_arg_kind (arg ctx a, arg ctx b)
      | Structural_mismatch -> Structural_mismatch
      | Modes e -> Modes e
      | Unknown_variances (name, e) -> Unknown_variances (name, e)
    ;;
  end

  module Row_mismatch_reason = struct
    type t =
      | Missing_label of string
      | Presence_mismatch of string
      | Assigned of string
      | Modes of string * Mode.Error.t
      | Cyclic_row
    [@@deriving compare, equal, hash, sexp_of]

    let of_reason (r : Unification_error.Row_mismatch_reason.t) : t =
      match r with
      | Missing_label s -> Missing_label s
      | Presence_mismatch s -> Presence_mismatch s
      | Assigned s -> Assigned s
      | Modes (s, e) -> Modes (s, e)
      | Cyclic_row -> Cyclic_row
    ;;
  end

  type nonrec t =
    | Type_mismatch of t * t * Type_mismatch_reason.t
    | Row_mismatch of row * row * Row_mismatch_reason.t
    | Occurs_check_failed of arg
    | Assigned_in_record of string * row
    | Bound_var of Mode.Error.t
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
  ;;
end
