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
    }

  let create () =
    { ty_vars = Int.Table.create ()
    ; struct_ids = Int.Table.create ()
    ; row_vars = Int.Table.create ()
    ; pres_vars = Int.Table.create ()
    ; mode_vars = Int.Table.create ()
    ; active_tys = Int.Hash_set.create ()
    ; active_structs = Int.Hash_set.create ()
    ; active_rows = Int.Hash_set.create ()
    }
  ;;

  let intern table id =
    Hashtbl.find_or_add table id ~default:(fun () -> Hashtbl.length table)
  ;;
end

let rec presence (ctx : Ctx.t) (p : Type.presence) : Presence.t =
  match Type.canonical_presence p with
  | Present -> Present
  | Absent -> Absent
  | PVar v -> Var (Ctx.intern ctx.pres_vars v.id)

and mode_arg (ctx : Ctx.t) (m : Mode_arg.t) : Mode_arg_key.t =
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
     | Unbound _ | Generic -> Var (Ctx.intern ctx.ty_vars v.id)
     | Link target ->
       if Hash_set.mem ctx.active_tys v.id
       then Cycle (Ctx.intern ctx.ty_vars v.id)
       else (
         Hash_set.add ctx.active_tys v.id;
         let result =
           match v.abbreviation with
           | Some { name; args } -> Abbrev (name, List.map args ~f:(arg ctx))
           | None -> ty ctx target
         in
         Hash_set.remove ctx.active_tys v.id;
         result))
  | TCon (name, args) -> Con (name, List.map args ~f:(arg ctx))
  | TArrow (a, b, _) -> Arrow (ty ctx a, ty ctx b)
  | TTuple ts -> Tuple (List.map ts ~f:(ty ctx))
  | TCode { inner; context; mode = _ } -> Code (ty ctx inner, row ctx context)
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
       | Unbound _ | Generic -> Var (Ctx.intern ctx.row_vars v.id)
       | Link target ->
         if Hash_set.mem ctx.active_rows v.id
         then Cycle (Ctx.intern ctx.row_vars v.id)
         else (
           Hash_set.add ctx.active_rows v.id;
           let tail = walk target in
           Hash_set.remove ctx.active_rows v.id;
           tail))
    | RExtend (label, pres, assigned, _mode, field_ty, rest) ->
      if Hash_set.strict_add seen label |> Hash_set.Ok_or_duplicate.is_ok
      then (
        let pres_k = presence ctx pres in
        match pres_k with
        | Absent -> ()
        | Present | Var _ ->
          Queue.enqueue
            entries
            (label, pres_k, presence ctx assigned, ty ctx field_ty));
      walk rest
  in
  let tail = walk r in
  let entries =
    Queue.to_list entries
    |> List.sort ~compare:(fun (a, _, _, _) (b, _, _, _) -> String.compare a b)
  in
  { entries; tail }
;;

let of_ty t = ty (Ctx.create ()) t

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
    | Captured_late of
        { name : string
        ; splice : Loc.t
        }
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
    | Captured_late { name; splice } -> Captured_late { name; splice }
  ;;
end
