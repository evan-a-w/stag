open! Import

module Owner_key = struct
  module T = struct
    type t =
      { toplevel : Canonical_name.t
      ; lets : Typed.Allocation.Id.t list
      }
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Comparable.Make_plain (T)
  include Hashable.Make_plain (T)

  let of_owner ({ toplevel; lets } : Typed.Allocation.Owner.t) =
    { toplevel = Typed.Toplevel_ident.name toplevel
    ; lets = List.map lets ~f:(fun (l : Typed.Allocation.Owner.Let.t) -> l.id)
    }
  ;;
end

let hash_fold_step state (step : Typed.Allocation.Side.Step.t) =
  match step with
  | Arg -> Int.hash_fold_t state 0
  | Res -> Int.hash_fold_t state 1
  | Component i -> Int.hash_fold_t (Int.hash_fold_t state 2) i
  | Type_arg i -> Int.hash_fold_t (Int.hash_fold_t state 3) i
  | Field name -> String.hash_fold_t (Int.hash_fold_t state 4) name
  | Code -> Int.hash_fold_t state 5
;;

let hash_fold_side state ({ steps; side } : Typed.Allocation.Side.t) =
  let state = List.fold steps ~init:state ~f:hash_fold_step in
  Int.hash_fold_t
    state
    (match side with
     | `Arg -> 0
     | `Res -> 1)
;;

module Owner_side = struct
  module T = struct
    type t =
      { owner : Owner_key.t
      ; side : Typed.Allocation.Side.t
      }
    [@@deriving compare, equal, sexp_of]

    let hash_fold_t state { owner; side } =
      hash_fold_side (Owner_key.hash_fold_t state owner) side
    ;;

    let hash = Ppx_hash_lib.Std.Hash.of_fold hash_fold_t
  end

  include T
  include Comparable.Make_plain (T)
  include Hashable.Make_plain (T)
end

module Local_sides = struct
  module T = struct
    type t = Owner_side.Set.t [@@deriving compare, equal, sexp_of]

    let hash_fold_t state t =
      Set.fold t ~init:state ~f:(fun state elt ->
        Owner_side.hash_fold_t state elt)
    ;;

    let hash = Ppx_hash_lib.Std.Hash.of_fold hash_fold_t
  end

  include T
  include Comparable.Make_plain (T)
  include Hashable.Make_plain (T)

  let empty = Owner_side.Set.empty

  let of_list pairs =
    List.map pairs ~f:(fun (owner, side) -> { Owner_side.owner; side })
    |> Owner_side.Set.of_list
  ;;

  let is_local t ~owner ~side = Core.Set.mem t { Owner_side.owner; side }

  let replace_owner t ~owner ~sides =
    let without =
      Core.Set.filter t ~f:(fun (elt : Owner_side.t) ->
        not (Owner_key.equal elt.owner owner))
    in
    List.fold sides ~init:without ~f:(fun acc side ->
      Core.Set.add acc { Owner_side.owner; side })
  ;;
end

module Key = struct
  module Label = struct
    (* [Weak_tail] labels an open row's weak tail. *)
    type t =
      | Field of string
      | Weak_tail
      | Generic_tail
    [@@deriving compare, equal, hash, sexp_of]
  end

  module Graph_node = struct
    module T = struct
      type arg =
        | Ty of int
        | Row of int
      [@@deriving compare, equal, hash, sexp_of]

      type pkg_slot_kind =
        | Pkg_val of int
        | Pkg_unsized_val of int
        | Pkg_mut of int
        | Pkg_unsized_mut of int
        | Pkg_exn
      [@@deriving compare, equal, hash, sexp_of]

      type pkg_param_kind =
        | Param_ty
        | Param_row
        | Param_mode
      [@@deriving compare, equal, hash, sexp_of]

      type pkg_type_kind =
        | Pkg_type_abstract
        | Pkg_type_alias of int
        | Pkg_type_variant of (string * int list) list
        | Pkg_type_record of (string * int) list
      [@@deriving compare, equal, hash, sexp_of]

      type t =
        | Con of Canonical_name.t * arg list
        | Arrow of int * int
        | Tuple of int list
        | Coroutine of
            { arg : int
            ; yield : int
            ; ret : int
            ; frame : int
            }
        | Frame of Frame_id.t * int list
        | Code of
            { inner : int
            ; context : int
            }
        | Record of int
        | Variant of int
        | Package of
            { slots : (string list * pkg_slot_kind) list
            ; types : (string list * pkg_param_kind list * pkg_type_kind) list
            }
        | Weak of int
        | Weak_pres of int * int
        | Generic of int
        | Generic_pres of int * int
        | Row of (Label.t * int) list
      [@@deriving compare, equal, hash, sexp_of]
    end

    include T
    include Hashable.Make_plain (T)
  end

  module T = struct
    type pkg_slot_kind =
      | Pkg_val of t
      | Pkg_unsized_val of t
      | Pkg_mut of t
      | Pkg_unsized_mut of t
      | Pkg_exn
    [@@deriving compare, equal, hash, sexp_of]

    and pkg_type_kind =
      | Pkg_type_abstract
      | Pkg_type_alias of t
      | Pkg_type_variant of (string * t list) list
      | Pkg_type_record of (string * t) list
    [@@deriving compare, equal, hash, sexp_of]

    and t =
      | Con of Canonical_name.t * arg list
      | Arrow of t * t
      | Tuple of t list
      | Coroutine of
          { arg : t
          ; yield : t
          ; ret : t
          ; frame : t
          }
      | Frame of Frame_id.t * t list
      | Code of
          { inner : t
          ; context : (Label.t * t) list
          }
      | Record of (Label.t * t) list
      | Variant of (Label.t * t) list
      | Package of
          { slots : (string list * pkg_slot_kind) list
          ; types :
              (string list * Graph_node.pkg_param_kind list * pkg_type_kind)
                list
          }
      | Weak of int
      | Weak_pres of int * t
      | Generic of int
      | Generic_pres of int * t
      | Cyclic of Graph_node.t Iarray.t
    [@@deriving compare, equal, hash, sexp_of]

    and arg =
      | Ty of t
      | Row of (Label.t * t) list
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Comparable.Make_plain (T)
  include Hashable.Make_plain (T)
end

(* Variables are keyed by identity: their ids are only unique within one
   [Fresh], and a type may mix synthetic and checker ids. *)
module By_identity = struct
  type ('k, 'v) t =
    { id : 'k -> int
    ; table : ('k * 'v) list Int.Table.t
    }

  let create ~id = { id; table = Int.Table.create () }

  let find t key =
    Option.bind
      (Hashtbl.find t.table (t.id key))
      ~f:(fun bucket -> List.Assoc.find bucket key ~equal:phys_equal)
  ;;

  let set t key data =
    Hashtbl.update t.table (t.id key) ~f:(fun bucket ->
      (key, data)
      :: List.Assoc.remove
           (Option.value bucket ~default:[])
           key
           ~equal:phys_equal)
  ;;
end

let local_index = Mode.Locality.index Local

let side_of (ty : Type.ty) (side : Typed.Allocation.Side.t)
  : Arrow_modes.Side.t option
  =
  let rec field (row : Type.row) name =
    match Type.canonical_row row with
    | RExtend (name', _, _, _, ty, rest) ->
      if String.equal name name' then Some ty else field rest name
    | REmpty | RVar _ -> None
  in
  let rec walk (at : [ `Ty of Type.ty | `Row of Type.row ]) steps =
    match steps, at with
    | [], `Ty ty -> Some ty
    | (step : Typed.Allocation.Side.Step.t) :: steps, `Ty ty ->
      (match step, Type.canonical_ty ty with
       | Arg, TArrow (arg, _, _) -> walk (`Ty arg) steps
       | Res, TArrow (_, res, _) -> walk (`Ty res) steps
       | Component i, TTuple tys ->
         Option.bind (List.nth tys i) ~f:(fun ty -> walk (`Ty ty) steps)
       | Type_arg i, TCon (_, args) ->
         Option.bind (List.nth args i) ~f:(function
           | ATy ty -> walk (`Ty ty) steps
           | ARow row -> walk (`Row row) steps
           | AMode _ -> None)
       | Field name, (TRecord { row; _ } | TVariant { row; _ }) ->
         Option.bind (field row name) ~f:(fun ty -> walk (`Ty ty) steps)
       | Code, TCode { inner; _ } -> walk (`Ty inner) steps
       | Field name, TCode { context; _ } ->
         Option.bind (field context name) ~f:(fun ty -> walk (`Ty ty) steps)
       | _ -> None)
    | Field name :: steps, `Row row ->
      Option.bind (field row name) ~f:(fun ty -> walk (`Ty ty) steps)
    | _, `Row _ -> None
  in
  match walk (`Ty ty) side.steps with
  | None -> None
  | Some ty ->
    (match Type.canonical_ty ty with
     | TArrow (_, _, modes) ->
       Some
         (match side.side with
          | `Arg -> modes.arg
          | `Res -> modes.res)
     | _ -> None)
;;

let expand_alias_once (resolver : Runtime_types.Resolver.t) ~fresh_id name args =
  Alias_expansion.expand_once
    ~find:(Runtime_types.Resolver.find resolver)
    ~fresh_id
    name
    args
;;

let expand_aliases (resolver : Runtime_types.Resolver.t) ~fresh_id ty =
  let rec go ~fuel ty =
    let canonical = Type.canonical_ty ty in
    if fuel <= 0
    then canonical
    else (
      match canonical with
      | TCon (name, args) ->
        (match expand_alias_once resolver ~fresh_id name args with
         | Some expanded -> go ~fuel:(fuel - 1) expanded
         | None -> canonical)
      | _ -> canonical)
  in
  go ~fuel:128 ty
;;

module Subst = struct
  type t =
    { ty_map : Type.ty Int.Map.t
    ; row_map : Type.row Int.Map.t
    ; pres_map : Type.presence Int.Map.t
    ; exact_ty_map : Type.ty Int.Map.t
    ; exact_row_map : Type.row Int.Map.t
    ; exact_pres_map : Type.presence Int.Map.t
    ; modes : Mode_instance.t
    ; atoms : Mode_instance.Atoms.t
    ; observed : bool
    ; local_sides : Local_sides.t
    }

  let empty =
    { ty_map = Int.Map.empty
    ; row_map = Int.Map.empty
    ; pres_map = Int.Map.empty
    ; exact_ty_map = Int.Map.empty
    ; exact_row_map = Int.Map.empty
    ; exact_pres_map = Int.Map.empty
    ; modes = Mode_instance.empty
    ; atoms = Mode_instance.Atoms.empty
    ; observed = false
    ; local_sides = Local_sides.empty
    }
  ;;

  let empty_global =
    { empty with modes = Mode_instance.empty_global; observed = true }
  ;;

  let clear_unpinned_to_lower t =
    if Mode_instance.unpinned_to_lower t.modes
    then { t with modes = Mode_instance.clear_unpinned_to_lower t.modes }
    else t
  ;;

  let local_sides t = t.local_sides
  let mode_pins t = Mode_instance.key t.modes
  let mode_atoms t = t.atoms
  let modes t = t.modes
  let observed t = t.observed

  let sexp_of_t t =
    [%message
      ""
        ~local_sides:(t.local_sides : Local_sides.t)
        ~mode_pins:(mode_pins t : Mode_instance.Key.t)
        ~mode_atoms:(t.atoms : Mode_instance.Atoms.t)]
  ;;

  let concretize t ~fresh_id ty =
    Runtime_types.concretize
      ~fresh_id
      ~ty_map:t.ty_map
      ~row_map:t.row_map
      ~pres_map:t.pres_map
      ty
  ;;

  let instantiate t ~fresh_id ty =
    if Map.is_empty t.exact_ty_map
       && Map.is_empty t.exact_row_map
       && Map.is_empty t.exact_pres_map
    then ty
    else
      Type.map_ty
        { keeps =
            (fun var ->
              (not (Map.mem t.exact_ty_map var.id))
              && (not (Map.mem t.exact_row_map var.id))
              && not (Map.mem t.exact_pres_map var.id))
        ; ty =
            (fun var ->
              match Map.find t.exact_ty_map var.id with
              | Some bound_ty -> bound_ty
              | None -> TVar var)
        ; row =
            (fun var ->
              match Map.find t.exact_row_map var.id with
              | Some bound_row -> bound_row
              | None -> RVar var)
        ; presence =
            (fun var ->
              match Map.find t.exact_pres_map var.id with
              | Some bound_pres -> bound_pres
              | None -> PVar var)
        ; mode = Fn.id
        ; id = fresh_id
        }
        ty
  ;;

  let instantiate_concrete t ~fresh_id ty =
    let generic (var : (_, _) Type.Var.t) =
      match var.state with
      | Generic -> true
      | Unbound _ | Link _ -> false
    in
    Type.map_ty
      { keeps = (fun var -> not (generic var))
      ; ty = (fun var -> if generic var then Type.unit else TVar var)
      ; row = (fun var -> if generic var then REmpty else RVar var)
      ; presence = (fun var -> if generic var then Absent else PVar var)
      ; mode = Fn.id
      ; id = fresh_id
      }
      (instantiate t ~fresh_id ty)
  ;;

  let unconstrained t ty =
    match Type.canonical_ty ty with
    | TVar { id; state = Unbound _; _ } ->
      (match Map.find t.ty_map id with
       | None -> true
       | Some bound ->
         (match Type.canonical_ty bound with
          | TVar _ -> true
          | _ -> false))
    | _ -> false
  ;;

  let sorted_concrete_row_entries (row : Type.row) =
    let rec go seen spine acc (row : Type.row) =
      match row with
      | REmpty -> acc
      | RVar { id; state = Link target; _ } ->
        if Set.mem spine id then acc else go seen (Set.add spine id) acc target
      | RVar _ -> acc
      | RExtend (label, pres, _assigned, _mode, ty, rest) ->
        if Set.mem seen label
        then go seen spine acc rest
        else (
          let seen = Set.add seen label in
          match Type.canonical_presence pres with
          | Present -> go seen spine ((label, ty) :: acc) rest
          | Absent | PVar _ -> go seen spine acc rest)
    in
    go String.Set.empty Int.Set.empty [] row
    |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
  ;;

  let unit_key = Key.Con (Builtin_type.name Unit, [])
  let unit_graph_node = Key.Graph_node.Con (Builtin_type.name Unit, [])

  let remap_node (node : Key.Graph_node.t) ~state ~weak : Key.Graph_node.t =
    match node with
    | Con (name, args) ->
      Con
        ( name
        , List.map args ~f:(function
            | Key.Graph_node.Ty s -> Key.Graph_node.Ty (state s)
            | Row s -> Row (state s)) )
    | Arrow (a, r) ->
      let a = state a in
      let r = state r in
      Arrow (a, r)
    | Tuple ts -> Tuple (List.map ts ~f:state)
    | Coroutine { arg; yield; ret; frame } ->
      let arg = state arg in
      let yield = state yield in
      let ret = state ret in
      let frame = state frame in
      Coroutine { arg; yield; ret; frame }
    | Frame (id, args) -> Frame (id, List.map args ~f:state)
    | Code { inner; context } ->
      let inner = state inner in
      let context = state context in
      Code { inner; context }
    | Record r -> Record (state r)
    | Variant r -> Variant (state r)
    | Package { slots; types } ->
      let slots =
        List.map slots ~f:(fun (path, kind) ->
          let kind : Key.Graph_node.pkg_slot_kind =
            match kind with
            | Pkg_val s -> Pkg_val (state s)
            | Pkg_unsized_val s -> Pkg_unsized_val (state s)
            | Pkg_mut s -> Pkg_mut (state s)
            | Pkg_unsized_mut s -> Pkg_unsized_mut (state s)
            | Pkg_exn -> Pkg_exn
          in
          path, kind)
      in
      let types =
        List.map types ~f:(fun (path, params, kind) ->
          let kind : Key.Graph_node.pkg_type_kind =
            match kind with
            | Pkg_type_abstract -> Pkg_type_abstract
            | Pkg_type_alias s -> Pkg_type_alias (state s)
            | Pkg_type_variant ctors ->
              Pkg_type_variant
                (List.map ctors ~f:(fun (name, args) ->
                   name, List.map args ~f:state))
            | Pkg_type_record fields ->
              Pkg_type_record
                (List.map fields ~f:(fun (name, fty) -> name, state fty))
          in
          path, params, kind)
      in
      Package { slots; types }
    | Weak id -> Weak (weak id)
    | Weak_pres (id, inner) ->
      let id = weak id in
      let inner = state inner in
      Weak_pres (id, inner)
    | Generic id -> Generic (weak id)
    | Generic_pres (id, inner) ->
      let id = weak id in
      let inner = state inner in
      Generic_pres (id, inner)
    | Row entries -> Row (List.map entries ~f:(fun (l, s) -> l, state s))
  ;;

  let minimize_graph (nodes : Key.Graph_node.t array) ~root =
    let n = Array.length nodes in
    let part = ref (Array.create ~len:n 0) in
    let prev_classes = ref 0 in
    let rec loop () =
      let table = Key.Graph_node.Table.create ~size:n () in
      let next_part = Array.create ~len:n 0 in
      let cur = !part in
      for i = 0 to n - 1 do
        let sig_i =
          remap_node nodes.(i) ~state:(fun j -> cur.(j)) ~weak:Fn.id
        in
        let cls =
          Hashtbl.find_or_add table sig_i ~default:(fun () ->
            Hashtbl.length table)
        in
        next_part.(i) <- cls
      done;
      let next_classes = Hashtbl.length table in
      if next_classes = !prev_classes
      then cur, next_classes
      else (
        part := next_part;
        prev_classes := next_classes;
        loop ())
    in
    let part, num_classes = loop () in
    let rep = Array.create ~len:num_classes (-1) in
    for i = 0 to n - 1 do
      let cls = part.(i) in
      if rep.(cls) < 0 then rep.(cls) <- i
    done;
    let class_to_canon = Array.create ~len:num_classes (-1) in
    let out = Queue.create () in
    let weak_ids = Int.Table.create () in
    let canon_weak id =
      Hashtbl.find_or_add weak_ids id ~default:(fun () ->
        Hashtbl.length weak_ids)
    in
    let rec visit cls =
      let existing = class_to_canon.(cls) in
      if existing >= 0
      then existing
      else (
        let canon = Queue.length out in
        class_to_canon.(cls) <- canon;
        Queue.enqueue out None;
        let node =
          remap_node
            nodes.(rep.(cls))
            ~state:(fun j -> visit part.(j))
            ~weak:canon_weak
        in
        Queue.set out canon (Some node);
        canon)
    in
    ignore (visit part.(root) : int);
    Key.Cyclic
      (Iarray.init (Queue.length out) ~f:(fun i ->
         Option.value_exn (Queue.get out i)))
  ;;

  let package_key_parts ~next_id ~depth (psig : Type.package_sig) =
    let id () =
      let n = !next_id in
      decr next_id;
      n
    in
    let self_num = -(depth + 1) in
    let target = Module_path.self self_num [] in
    let slots = Type.package_slots ~target ~id psig in
    let param_path = Module_path.self self_num [ Module_path.Name "$param" ] in
    let subst_params (params : Type.arg list) (ty : Type.ty) : Type.ty =
      if List.is_empty params
      then ty
      else (
        let ty_map = Int.Table.create () in
        let row_map = Int.Table.create () in
        List.iteri params ~f:(fun i arg ->
          match arg with
          | Type.ATy pty ->
            (match Type.canonical_ty pty with
             | TVar v ->
               Hashtbl.set
                 ty_map
                 ~key:v.id
                 ~data:
                   (Type.TCon
                      (Canonical_name.create param_path (Int.to_string i), []))
             | _ -> ())
          | ARow prow ->
            (match Type.canonical_row prow with
             | RVar v ->
               let marker =
                 Type.RExtend
                   ( sprintf "$rparam%d" i
                   , Present
                   , Absent
                   , None
                   , Type.unit
                   , REmpty )
               in
               Hashtbl.set row_map ~key:v.id ~data:marker
             | _ -> ())
          | AMode _ -> ());
        if Hashtbl.is_empty ty_map && Hashtbl.is_empty row_map
        then ty
        else
          Type.map_ty
            { ty =
                (fun var ->
                  match Hashtbl.find ty_map var.id with
                  | Some replacement -> replacement
                  | None -> TVar var)
            ; row =
                (fun var ->
                  match Hashtbl.find row_map var.id with
                  | Some replacement -> replacement
                  | None -> RVar var)
            ; presence = (fun var -> PVar var)
            ; keeps =
                (fun var ->
                  not (Hashtbl.mem ty_map var.id || Hashtbl.mem row_map var.id))
            ; id
            ; mode = Fn.id
            }
            ty)
    in
    let param_kind : Type.arg -> Key.Graph_node.pkg_param_kind = function
      | ATy _ -> Param_ty
      | ARow _ -> Param_row
      | AMode _ -> Param_mode
    in
    let rec collect_types ~prefix ~subst_self (s : Type.package_sig) acc =
      let subst_self ty =
        let ty = subst_self ty in
        match s.self with
        | { root = Self self_id; segments = [] } ->
          let sub_target =
            Module_path.self
              self_num
              (List.rev_map prefix ~f:(fun seg -> Module_path.Name seg))
          in
          Type.substitute_package_self ~self:self_id ~target:sub_target ~id ty
        | _ -> ty
      in
      List.fold s.items ~init:acc ~f:(fun acc item ->
        match item with
        | PType { name; params; kind } ->
          let norm ty = subst_params params (subst_self ty) in
          let kind =
            match kind with
            | PAbstract -> `Abstract
            | PAlias ty -> `Alias (norm ty)
            | PVariant ctors ->
              `Variant
                (List.map ctors ~f:(fun (cname, cargs, _) ->
                   cname, List.map cargs ~f:norm))
            | PRecord fields ->
              `Record
                (List.map fields ~f:(fun (fname, fty, _) -> fname, norm fty))
          in
          (List.rev (name :: prefix), List.map params ~f:param_kind, kind)
          :: acc
        | PModule { name; sig_ } ->
          collect_types ~prefix:(name :: prefix) ~subst_self sig_ acc
        | PVal _ | PException _ | PModule_alias _ | PModule_type _ -> acc)
    in
    let types =
      collect_types ~prefix:[] ~subst_self:Fn.id psig [] |> List.rev
    in
    slots, types
  ;;

  let key_of_cyclic_ty ~preserve_weak ~preserve_generic ty =
    let var_id (v : (_, _) Type.Var.t) = v.id in
    let nodes = Queue.create () in
    let records = Int.Table.create () in
    let variants = Int.Table.create () in
    let linked_tys = By_identity.create ~id:var_id in
    let linked_rows = By_identity.create ~id:var_id in
    let extend_rows = String.Table.create () in
    let weak_tys = By_identity.create ~id:var_id in
    let weak_rows = By_identity.create ~id:var_id in
    let weak_pres = By_identity.create ~id:var_id in
    let next_weak = ref 0 in
    let pkg_depth = ref 0 in
    let next_id = ref (-1) in
    let weak_num table var =
      match By_identity.find table var with
      | Some n -> n
      | None ->
        let n = !next_weak in
        incr next_weak;
        By_identity.set table var n;
        n
    in
    let reserve () =
      let idx = Queue.length nodes in
      Queue.enqueue nodes None;
      idx
    in
    let fill idx node = Queue.set nodes idx (Some node) in
    let add node =
      let idx = Queue.length nodes in
      Queue.enqueue nodes (Some node);
      idx
    in
    let memo_chain table chain idx =
      List.iter chain ~f:(fun v -> By_identity.set table v idx);
      idx
    in
    let rec build_ty ty = linked_ty ty ~chain:[]
    and linked_ty (ty : Type.ty) ~chain =
      match ty with
      | TVar ({ state = Link target; _ } as var) ->
        (match By_identity.find linked_tys var with
         | Some idx -> memo_chain linked_tys chain idx
         | None ->
           if List.mem chain var ~equal:phys_equal
           then memo_chain linked_tys chain (add unit_graph_node)
           else linked_ty target ~chain:(var :: chain))
      | TRecord { id; row } ->
        (match Hashtbl.find records id with
         | Some idx -> memo_chain linked_tys chain idx
         | None ->
           let idx = reserve () in
           Hashtbl.set records ~key:id ~data:idx;
           ignore (memo_chain linked_tys chain idx : int);
           fill idx (Record (build_row row));
           idx)
      | TVariant { id; row } ->
        (match Hashtbl.find variants id with
         | Some idx -> memo_chain linked_tys chain idx
         | None ->
           let idx = reserve () in
           Hashtbl.set variants ~key:id ~data:idx;
           ignore (memo_chain linked_tys chain idx : int);
           fill idx (Variant (build_row row));
           idx)
      | TVar _
      | TCon _
      | TArrow _
      | TTuple _
      | TCode _
      | TPackage _
      | TImplicit _
      | TCoroutine _
      | TFrame _ ->
        (match chain with
         | [] -> add (build_ty_struct ty)
         | _ :: _ ->
           let idx = reserve () in
           ignore (memo_chain linked_tys chain idx : int);
           fill idx (build_ty_struct ty);
           idx)
    and build_ty_struct (ty : Type.ty) : Key.Graph_node.t =
      match ty with
      | TVar ({ state = Unbound _; _ } as var) when preserve_weak ->
        Weak (weak_num weak_tys var)
      | TVar ({ state = Generic; _ } as var) when preserve_generic ->
        Generic (weak_num weak_tys var)
      | TVar _ -> unit_graph_node
      | TCon (name, args) ->
        let args =
          List.filter_map args ~f:(function
            | ATy t -> Some (Key.Graph_node.Ty (build_ty t))
            | ARow r -> Some (Row (build_row r))
            | AMode _ -> None)
        in
        Con (name, args)
      | TArrow (a, r, _) ->
        let a = build_ty a in
        let r = build_ty r in
        Arrow (a, r)
      | TTuple tys -> Tuple (List.map tys ~f:build_ty)
      | TCoroutine { arg; yield; ret; frame; modes = _ } ->
        let arg = build_ty arg in
        let yield = build_ty yield in
        let ret = build_ty ret in
        let frame = build_ty frame in
        Coroutine { arg; yield; ret; frame }
      | TFrame { id; args } -> Frame (id, List.map args ~f:build_ty)
      | TCode { inner; context; mode = _ } ->
        let inner = build_ty inner in
        let context = build_row context in
        Code { inner; context }
      | TPackage psig ->
        let depth = !pkg_depth in
        pkg_depth := depth + 1;
        let slots, types = package_key_parts ~next_id ~depth psig in
        let slots =
          List.map slots ~f:(fun ({ path; kind } : Type.Package_slot.t) ->
            let kind : Key.Graph_node.pkg_slot_kind =
              match kind with
              | Val ty -> Pkg_val (build_ty ty)
              | Unsized_val ty -> Pkg_unsized_val (build_ty ty)
              | Mut ty -> Pkg_mut (build_ty ty)
              | Unsized_mut ty -> Pkg_unsized_mut (build_ty ty)
              | Exn -> Pkg_exn
            in
            path, kind)
        in
        let types =
          List.map types ~f:(fun (path, params, kind) ->
            let kind : Key.Graph_node.pkg_type_kind =
              match kind with
              | `Abstract -> Pkg_type_abstract
              | `Alias ty -> Pkg_type_alias (build_ty ty)
              | `Variant ctors ->
                Pkg_type_variant
                  (List.map ctors ~f:(fun (cname, cargs) ->
                     cname, List.map cargs ~f:build_ty))
              | `Record fields ->
                Pkg_type_record
                  (List.map fields ~f:(fun (fname, fty) -> fname, build_ty fty))
            in
            path, params, kind)
        in
        pkg_depth := depth;
        Package { slots; types }
      | TImplicit { body; _ } -> build_ty_struct (Type.canonical_ty body)
      | TRecord _ | TVariant _ -> assert false
    and build_row row = linked_row row ~chain:[]
    and linked_row (row : Type.row) ~chain =
      match row with
      | RVar ({ state = Link target; _ } as var) ->
        (match By_identity.find linked_rows var with
         | Some idx -> memo_chain linked_rows chain idx
         | None ->
           if List.mem chain var ~equal:phys_equal
           then memo_chain linked_rows chain (add (Row []))
           else linked_row target ~chain:(var :: chain))
      | RExtend (label, _, _, _, _, _) ->
        let bucket = Hashtbl.find_multi extend_rows label in
        (match List.Assoc.find bucket ~equal:phys_equal row with
         | Some idx -> memo_chain linked_rows chain idx
         | None ->
           let idx = reserve () in
           Hashtbl.add_multi extend_rows ~key:label ~data:(row, idx);
           ignore (memo_chain linked_rows chain idx : int);
           fill idx (Row (collect_row_entries row));
           idx)
      | REmpty | RVar _ ->
        (match chain with
         | [] -> add (Row (collect_row_entries row))
         | _ :: _ ->
           let idx = reserve () in
           ignore (memo_chain linked_rows chain idx : int);
           fill idx (Row (collect_row_entries row));
           idx)
    and collect_row_entries row =
      let rec go seen spine acc (row : Type.row) =
        match row with
        | REmpty -> acc
        | RVar ({ state = Link target; _ } as var) ->
          if List.mem spine var ~equal:phys_equal
          then acc
          else go seen (var :: spine) acc target
        | RVar ({ state = Unbound _; _ } as var) when preserve_weak ->
          (Key.Label.Weak_tail, add (Weak (weak_num weak_rows var))) :: acc
        | RVar ({ state = Generic; _ } as var) when preserve_generic ->
          (Key.Label.Generic_tail, add (Generic (weak_num weak_rows var)))
          :: acc
        | RVar _ -> acc
        | RExtend (label, pres, _assigned, _mode, ty, rest) ->
          if Set.mem seen label
          then go seen spine acc rest
          else (
            let seen = Set.add seen label in
            match Type.canonical_presence pres with
            | Present ->
              go seen spine ((Key.Label.Field label, build_ty ty) :: acc) rest
            | PVar ({ state = Unbound _; _ } as pvar) when preserve_weak ->
              let w = weak_num weak_pres pvar in
              let entry = add (Weak_pres (w, build_ty ty)) in
              go seen spine ((Key.Label.Field label, entry) :: acc) rest
            | PVar ({ state = Generic; _ } as pvar) when preserve_generic ->
              let w = weak_num weak_pres pvar in
              let entry = add (Generic_pres (w, build_ty ty)) in
              go seen spine ((Key.Label.Field label, entry) :: acc) rest
            | Absent | PVar _ -> go seen spine acc rest)
      in
      go String.Set.empty [] [] row
      |> List.sort ~compare:(fun (a, _) (b, _) -> Key.Label.compare a b)
    in
    let root = build_ty ty in
    let nodes =
      Array.init (Queue.length nodes) ~f:(fun i ->
        Option.value_exn (Queue.get nodes i))
    in
    minimize_graph nodes ~root
  ;;

  exception Cyclic

  let ancestor_mem map (var : (_, _) Type.Var.t) =
    match Map.find map var.id with
    | None -> false
    | Some bucket -> List.mem bucket var ~equal:phys_equal
  ;;

  let ancestor_add map (var : (_, _) Type.Var.t) =
    Map.add_multi map ~key:var.id ~data:var
  ;;

  let key_of_ty_with ~preserve_weak ~preserve_generic ty =
    let var_id (v : (_, _) Type.Var.t) = v.id in
    let weak_tys = By_identity.create ~id:var_id in
    let weak_rows = By_identity.create ~id:var_id in
    let weak_pres = By_identity.create ~id:var_id in
    let next_weak = ref 0 in
    let pkg_depth = ref 0 in
    let next_id = ref (-1) in
    let canon_weak table var =
      match By_identity.find table var with
      | Some n -> n
      | None ->
        let n = !next_weak in
        incr next_weak;
        By_identity.set table var n;
        n
    in
    let rec go_ty ~ty_links ~row_links ~nodes (ty : Type.ty) : Key.t =
      match ty with
      | TVar ({ state = Link target; _ } as var) ->
        if ancestor_mem ty_links var
        then raise_notrace Cyclic
        else
          go_ty ~ty_links:(ancestor_add ty_links var) ~row_links ~nodes target
      | TVar ({ state = Unbound _; _ } as var) when preserve_weak ->
        Key.Weak (canon_weak weak_tys var)
      | TVar ({ state = Generic; _ } as var) when preserve_generic ->
        Key.Generic (canon_weak weak_tys var)
      | TVar _ -> unit_key
      | TCon (name, args) ->
        let args =
          List.filter_map args ~f:(function
            | ATy t -> Some (Key.Ty (go_ty ~ty_links ~row_links ~nodes t))
            | ARow r -> Some (Key.Row (go_row ~ty_links ~row_links ~nodes r))
            | AMode _ -> None)
        in
        Key.Con (name, args)
      | TArrow (a, r, _) ->
        let a = go_ty ~ty_links ~row_links ~nodes a in
        let r = go_ty ~ty_links ~row_links ~nodes r in
        Key.Arrow (a, r)
      | TTuple tys ->
        Key.Tuple (List.map tys ~f:(go_ty ~ty_links ~row_links ~nodes))
      | TCoroutine { arg; yield; ret; frame; modes = _ } ->
        let go = go_ty ~ty_links ~row_links ~nodes in
        let arg = go arg in
        let yield = go yield in
        let ret = go ret in
        let frame = go frame in
        Key.Coroutine { arg; yield; ret; frame }
      | TFrame { id; args } ->
        Key.Frame (id, List.map args ~f:(go_ty ~ty_links ~row_links ~nodes))
      | TCode { inner; context; mode = _ } ->
        let inner = go_ty ~ty_links ~row_links ~nodes inner in
        let context = go_row ~ty_links ~row_links ~nodes context in
        Key.Code { inner; context }
      | TRecord { id; row } ->
        if Set.mem nodes id
        then raise_notrace Cyclic
        else
          Key.Record (go_row ~ty_links ~row_links ~nodes:(Set.add nodes id) row)
      | TVariant { id; row } ->
        if Set.mem nodes id
        then raise_notrace Cyclic
        else
          Key.Variant
            (go_row ~ty_links ~row_links ~nodes:(Set.add nodes id) row)
      | TPackage psig ->
        let depth = !pkg_depth in
        pkg_depth := depth + 1;
        let slots, types = package_key_parts ~next_id ~depth psig in
        let slots =
          List.map slots ~f:(fun ({ path; kind } : Type.Package_slot.t) ->
            let kind : Key.pkg_slot_kind =
              match kind with
              | Val ty -> Pkg_val (go_ty ~ty_links ~row_links ~nodes ty)
              | Unsized_val ty ->
                Pkg_unsized_val (go_ty ~ty_links ~row_links ~nodes ty)
              | Mut ty -> Pkg_mut (go_ty ~ty_links ~row_links ~nodes ty)
              | Unsized_mut ty ->
                Pkg_unsized_mut (go_ty ~ty_links ~row_links ~nodes ty)
              | Exn -> Pkg_exn
            in
            path, kind)
        in
        let types =
          List.map types ~f:(fun (path, params, kind) ->
            let kind : Key.pkg_type_kind =
              match kind with
              | `Abstract -> Pkg_type_abstract
              | `Alias ty ->
                Pkg_type_alias (go_ty ~ty_links ~row_links ~nodes ty)
              | `Variant ctors ->
                Pkg_type_variant
                  (List.map ctors ~f:(fun (cname, cargs) ->
                     ( cname
                     , List.map cargs ~f:(go_ty ~ty_links ~row_links ~nodes) )))
              | `Record fields ->
                Pkg_type_record
                  (List.map fields ~f:(fun (fname, fty) ->
                     fname, go_ty ~ty_links ~row_links ~nodes fty))
            in
            path, params, kind)
        in
        pkg_depth := depth;
        Key.Package { slots; types }
      | TImplicit { body; _ } -> go_ty ~ty_links ~row_links ~nodes body
    and go_row ~ty_links ~row_links:outer_row_links ~nodes (row : Type.row) =
      let rec collect seen ~spine ~field_row_links acc (row : Type.row) =
        match row with
        | REmpty -> acc
        | RVar ({ state = Link target; _ } as var) ->
          if ancestor_mem outer_row_links var
          then raise_notrace Cyclic
          else if ancestor_mem spine var
          then acc
          else
            collect
              seen
              ~spine:(ancestor_add spine var)
              ~field_row_links:(ancestor_add field_row_links var)
              acc
              target
        | RVar ({ state = Unbound _; _ } as var) when preserve_weak ->
          (Key.Label.Weak_tail, `Weak_tail var) :: acc
        | RVar ({ state = Generic; _ } as var) when preserve_generic ->
          (Key.Label.Generic_tail, `Generic_tail var) :: acc
        | RVar _ -> acc
        | RExtend (label, pres, _assigned, _mode, ty, rest) ->
          if Set.mem seen label
          then collect seen ~spine ~field_row_links acc rest
          else (
            let seen = Set.add seen label in
            match Type.canonical_presence pres with
            | Present ->
              collect
                seen
                ~spine
                ~field_row_links
                ((Key.Label.Field label, `Present (field_row_links, ty)) :: acc)
                rest
            | PVar ({ state = Unbound _; _ } as pvar) when preserve_weak ->
              collect
                seen
                ~spine
                ~field_row_links
                ((Key.Label.Field label, `Weak_pres (field_row_links, pvar, ty))
                 :: acc)
                rest
            | PVar ({ state = Generic; _ } as pvar) when preserve_generic ->
              collect
                seen
                ~spine
                ~field_row_links
                (( Key.Label.Field label
                 , `Generic_pres (field_row_links, pvar, ty) )
                 :: acc)
                rest
            | Absent | PVar _ -> collect seen ~spine ~field_row_links acc rest)
      in
      collect
        String.Set.empty
        ~spine:Int.Map.empty
        ~field_row_links:outer_row_links
        []
        row
      |> List.sort ~compare:(fun (a, _) (b, _) -> Key.Label.compare a b)
      |> List.map ~f:(fun (label, entry) ->
        let k =
          match entry with
          | `Weak_tail var -> Key.Weak (canon_weak weak_rows var)
          | `Generic_tail var -> Key.Generic (canon_weak weak_rows var)
          | `Present (row_links, ty) -> go_ty ~ty_links ~row_links ~nodes ty
          | `Weak_pres (row_links, pvar, ty) ->
            let cid = canon_weak weak_pres pvar in
            Key.Weak_pres (cid, go_ty ~ty_links ~row_links ~nodes ty)
          | `Generic_pres (row_links, pvar, ty) ->
            let cid = canon_weak weak_pres pvar in
            Key.Generic_pres (cid, go_ty ~ty_links ~row_links ~nodes ty)
        in
        label, k)
    in
    try
      go_ty
        ~ty_links:Int.Map.empty
        ~row_links:Int.Map.empty
        ~nodes:Int.Set.empty
        ty
    with
    | Cyclic -> key_of_cyclic_ty ~preserve_weak ~preserve_generic ty
  ;;

  let key_of_concrete_ty ty =
    key_of_ty_with ~preserve_weak:false ~preserve_generic:false ty
  ;;

  let key_of_ty t ~fresh_id ty = key_of_concrete_ty (concretize t ~fresh_id ty)

  let has_unresolved_var ~preserve_generic ty =
    let unresolved (var : _ Type.Var.t) =
      match var.state with
      | Unbound _ -> Error ()
      | Generic when preserve_generic -> Error ()
      | Generic | Link _ -> Ok ()
    in
    Type.iter_ty
      { ty = (fun ~guarded:_ var -> unresolved var)
      ; row = (fun ~guarded:_ var -> unresolved var)
      ; presence = (fun ~guarded:_ var -> unresolved var)
      ; mode = (fun _ -> Ok ())
      }
      ty
    |> Result.is_error
  ;;

  let weak_key ?(preserve_generic = false) t ~fresh_id ty =
    let ty = instantiate t ~fresh_id ty in
    if not (has_unresolved_var ~preserve_generic ty)
    then None
    else Some (key_of_ty_with ~preserve_weak:true ~preserve_generic ty)
  ;;

  let expand_aliases = expand_aliases

  let is_monomorphic t ~scheme ~owner ~owner_sides =
    Mode_instance.reading t.modes ~f:(fun bounds ->
      not
        (Captures.is_polymorphic
           scheme
           ~instance:
             { fixes =
                 (fun id ->
                   Map.mem t.ty_map id
                   || Map.mem t.row_map id
                   || Map.mem t.pres_map id)
             ; bounds
             }
           ~followed:
             (match owner with
              | None -> false
              | Some owner ->
                not (List.is_empty (owner_sides (Owner_key.of_owner owner))))))
  ;;

  let compute_local_sides
    ~owner
    ~owner_sides
    ~scheme
    ~modes
    ~is_toplevel
    ~parent_local_sides
    =
    match owner with
    | None -> if is_toplevel then Local_sides.empty else parent_local_sides
    | Some owner ->
      let owner_key = Owner_key.of_owner owner in
      let sides = owner_sides owner_key in
      let new_local_sides =
        List.filter_map sides ~f:(fun side ->
          match side_of scheme side with
          | None -> None
          | Some arrow_side ->
            let value =
              match arrow_side with
              | Fixed { locality; _ } | Var_at { locality; _ } ->
                Mode.Locality.index locality
              | Var var ->
                snd (Mode_instance.bounds modes (Mode.Var.node var Locality))
            in
            if value >= local_index then Some side else None)
      in
      if is_toplevel
      then
        Local_sides.of_list
          (List.map new_local_sides ~f:(fun side -> owner_key, side))
      else
        Local_sides.replace_owner
          parent_local_sides
          ~owner:owner_key
          ~sides:new_local_sides
  ;;

  let least_instance ~owner ~owner_sides ~observed ~scheme =
    let modes = Mode_instance.least ~observed scheme in
    let local_sides =
      compute_local_sides
        ~owner:(Some owner)
        ~owner_sides
        ~scheme
        ~modes
        ~is_toplevel:true
        ~parent_local_sides:Local_sides.empty
    in
    { empty with modes; observed; local_sides }
  ;;

  let binding_mode t mode = Mode_instance.binding t.modes mode

  let capture t ~fresh_id ty ~polymorphic ~binding =
    let ty = instantiate t ~fresh_id ty in
    ( ty
    , { Captures.Modes.binding = Mode_instance.binding t.modes binding
      ; fixed = Mode_instance.fixed t.modes ty ~polymorphic
      ; bounds =
          (if polymorphic
           then Mode_instance.bounds_fixed t.modes ty
           else Int.Map.empty)
      } )
  ;;

  let match_scheme
    ~resolver
    ~fresh_id
    ~is_toplevel
    ~inherit_pins
    ~owner
    ~owner_sides
    ~caller
    ~observed
    ~parent
    ~scheme
    ~instance
    =
    let exact_instance = instantiate parent ~fresh_id instance in
    let modes =
      Mode_instance.match_
        ~expand:(expand_alias_once resolver ~fresh_id)
        ~parent:parent.modes
        ~caller:caller.modes
        ~nested:inherit_pins
        ~observed
        ~scheme
        ~instance:exact_instance
    in
    let local_sides =
      compute_local_sides
        ~owner
        ~owner_sides
        ~scheme
        ~modes
        ~is_toplevel
        ~parent_local_sides:parent.local_sides
    in
    (* Match type, row, and presence variables against both the concretized
       [instance] (for monomorphic layouts) and the un-defaulted [instance]
       (preserving weak variables for embedded-value checks). *)
    let expand = expand_alias_once resolver ~fresh_id in
    let concrete_instance = concretize parent ~fresh_id instance in
    let concrete =
      Type_match.match_vars
        ~expand
        ~preserve_tail:false
        ~init:
          { ty_map = (if is_toplevel then Int.Map.empty else parent.ty_map)
          ; row_map = (if is_toplevel then Int.Map.empty else parent.row_map)
          ; pres_map = (if is_toplevel then Int.Map.empty else parent.pres_map)
          }
        ~scheme
        ~instance:concrete_instance
    in
    let exact =
      Type_match.match_vars
        ~expand
        ~preserve_tail:true
        ~init:
          { ty_map =
              (if is_toplevel then Int.Map.empty else parent.exact_ty_map)
          ; row_map =
              (if is_toplevel then Int.Map.empty else parent.exact_row_map)
          ; pres_map =
              (if is_toplevel then Int.Map.empty else parent.exact_pres_map)
          }
        ~scheme
        ~instance:exact_instance
    in
    let atoms =
      if not observed
      then Mode_instance.Atoms.empty
      else (
        let substituted = Queue.create () in
        let seen = Int.Hash_set.create () in
        let generic (var : _ Type.Var.t) find wrap =
          (match var.state, find var.id with
           | Generic, Some sub when not (Hash_set.mem seen var.id) ->
             Hash_set.add seen var.id;
             Queue.enqueue substituted (wrap sub)
           | _ -> ());
          Ok ()
        in
        let (_ : (unit, Nothing.t) Result.t) =
          Type.iter_ty
            { ty =
                (fun ~guarded:_ var ->
                  generic var (Map.find exact.ty_map) (fun ty -> Type.ATy ty))
            ; row =
                (fun ~guarded:_ var ->
                  generic var (Map.find exact.row_map) (fun row ->
                    Type.ARow row))
            ; presence = (fun ~guarded:_ _ -> Ok ())
            ; mode = (fun _ -> Ok ())
            }
            scheme
        in
        Mode_instance.atoms caller.modes (Queue.to_list substituted))
    in
    { ty_map = concrete.ty_map
    ; row_map = concrete.row_map
    ; pres_map = concrete.pres_map
    ; exact_ty_map = exact.ty_map
    ; exact_row_map = exact.row_map
    ; exact_pres_map = exact.pres_map
    ; modes
    ; atoms
    ; observed
    ; local_sides
    }
  ;;
end

module Mono_ty = struct
  type t = Type.ty

  let sexp_of_t ty = Sexp.Atom (Type.to_string_hum ty)

  let compare a b =
    Key.compare (Subst.key_of_concrete_ty a) (Subst.key_of_concrete_ty b)
  ;;

  let equal a b =
    Key.equal (Subst.key_of_concrete_ty a) (Subst.key_of_concrete_ty b)
  ;;

  let hash_fold_t state ty = Key.hash_fold_t state (Subst.key_of_concrete_ty ty)
  let hash ty = Key.hash (Subst.key_of_concrete_ty ty)
end
