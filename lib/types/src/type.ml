open! Import

module Id = struct
  type t = int [@@deriving sexp, compare, equal]
end

module Rank = struct
  type t = int [@@deriving sexp, compare, equal]
end

type 'a var_state =
  | Unbound of Rank.t
  | Generic
  | Link of 'a

type ('a, 'bound) var =
  { id : Id.t
  ; mutable state : 'a var_state
  ; mutable bounds : 'bound list
  ; mutable in_bounds_of : bounded list
  ; mutable kept : kept list
  ; mutable in_record : bool
  ; mutable watchers : ('a, unification_error) Watcher.t list
  ; mutable frontier : 'a frontier
  ; mutable abbreviation : abbreviation option
  }

and abbreviation =
  { name : Canonical_name.t
  ; args : arg list
  }

(** What is cached of a [Link]'s target: see [Type.frontier]. *)
and 'a frontier =
  | Not_computed
  | Variables of
      { target : 'a
      ; vars : (ty, Nothing.t) var list
      }
  | Not_only_variables of 'a

and ty =
  | TCon of Canonical_name.t * arg list
  | TArrow of ty * ty * Arrow_modes.t
  | TTuple of ty list
  | TCode of
      { inner : ty
      ; context : row
      ; mode : Arrow_modes.Side.t
      }
  | TRecord of
      { id : Id.t
      ; row : row
      }
  | TVariant of
      { id : Id.t
      ; row : row
      }
  | TVar of (ty, Nothing.t) var
  | TPackage of package_sig
  | TImplicit of
      { param : implicit_sig
      ; body : ty
      }
  | TCoroutine of
      { arg : ty
      ; yield : ty
      ; ret : ty
      ; frame : ty
      ; modes : Coroutine_modes.t
      }
  | TFrame of
      { id : Frame_id.t
      ; args : ty list
      }

and implicit_with_type =
  { module_path : string list
  ; name : string
  ; params : arg list
  ; rhs : ty
  }

and implicit_sig =
  { param : string
  ; self : int
  ; sig_name : Canonical_name.t option
  ; named_sigs : Canonical_name.Set.t
  ; with_types : implicit_with_type list
  ; sig_types : (string * ty option) list
  ; inline_sig : package_sig option
  }

and package_sig =
  { self : Module_path.t
  ; items : package_item list
  ; name : Canonical_name.t option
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
      ; ty : ty
      ; stage : Mode.Stage.t
      ; provenance : Mode.Provenance.t
      ; access : Mode.Access.t
      }
  | PException of
      { name : string
      ; args : ty list
      ; modalities : Member_modality.t list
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
  | PAlias of ty
  | PVariant of (string * ty list * Member_modality.t list) list
  | PRecord of (string * ty * Member_modality.t) list

and row =
  | REmpty
  | RExtend of string * presence * presence * Entry_modes.t option * ty * row
  | RVar of (row, bound) var

and presence =
  | Present
  | Absent
  | PVar of (presence, presence_bound) var

and assign_constraint =
  { name : string
  ; ty : ty
  ; outer : Arrow_modes.Side.t
  ; inner : Arrow_modes.Side.t
  ; locks : Mode.Lock_chain.Lock.t list
  ; loc : Loc.t
  ; viewpoint : Module_path.t option
  }

and presence_bound =
  | At_most of presence
  | At_least of presence
  | If_present of ty * ty
  | If_assigned of assign_constraint

and arg =
  | ATy of ty
  | ARow of row
  | AMode of Mode_arg.t

and bound =
  { row : row
  ; shadowed : String.Set.t
  ; locks : Mode.Lock_chain.Lock.t list
  ; loc : Loc.t
  ; viewpoint : Module_path.t option
  }

and bounded =
  | Row_var of (row, bound) var
  | Presence_var of (presence, presence_bound) var

and kept =
  | Row_bound of
      { id : Id.t
      ; lower : (row, bound) var
      ; bound : bound
      }
  | If_present_kept of
      { id : Id.t
      ; presence : (presence, presence_bound) var
      ; ty1 : ty
      ; ty2 : ty
      }
  | If_assigned_kept of
      { id : Id.t
      ; presence : (presence, presence_bound) var
      ; assign : assign_constraint
      }

and unification_error =
  | Type_mismatch of ty * ty * type_mismatch_reason
  | Row_mismatch of row * row * row_mismatch_reason
  | Occurs_check_failed of arg
  | Assigned_in_record of string * row
  | Bound_var of Mode.Error.t
  | Abstract_type_escapes of Module_path.t
  | Unsized_type of ty

and type_mismatch_reason =
  | Base_types_not_equal of Canonical_name.t * Canonical_name.t
  | Args_length_mismatch of int * int
  | Mismatch_arg_kind of arg * arg
  | Structural_mismatch
  | Modes of Mode.Error.t
  | Unknown_variances of Canonical_name.t * Mode.Error.t
  | Distinct_coroutine_frames of Frame_id.t * Frame_id.t

and row_mismatch_reason =
  | Missing_label of string
  | Presence_mismatch of string
  | Assigned of string
  | Modes of string * Mode.Error.t
  | Cyclic_row
  | Structural_mismatch

let kept_id = function
  | Row_bound { id; _ } | If_present_kept { id; _ } | If_assigned_kept { id; _ }
    -> id
;;

module Var = struct
  type 'a state = 'a var_state =
    | Unbound of Rank.t
    | Generic
    | Link of 'a

  type ('a, 'bound) t = ('a, 'bound) var =
    { id : Id.t
    ; mutable state : 'a state
    ; mutable bounds : 'bound list
    ; mutable in_bounds_of : bounded list
    ; mutable kept : kept list
    ; mutable in_record : bool
    ; mutable watchers : ('a, unification_error) Watcher.t list
    ; mutable frontier : 'a frontier
    ; mutable abbreviation : abbreviation option
    }

  let create id state =
    { id
    ; state
    ; bounds = []
    ; in_bounds_of = []
    ; kept = []
    ; in_record = false
    ; watchers = []
    ; frontier = Not_computed
    ; abbreviation = None
    }
  ;;

  let abbreviation id abbreviation ~target =
    let var = create id (Link target) in
    var.abbreviation <- Some abbreviation;
    var
  ;;

  let change ~undo f = Mode.Private.Undo.change ~undo f

  let set_state t state =
    let old = t.state in
    change ~undo:(fun () -> t.state <- old) (fun () -> t.state <- state)
  ;;

  let set_abbreviation t abbreviation =
    let old = t.abbreviation in
    change
      ~undo:(fun () -> t.abbreviation <- old)
      (fun () -> t.abbreviation <- abbreviation)
  ;;

  let lower_rank t ~rank =
    match t.state with
    | Unbound rank' when rank' > rank -> set_state t (Unbound rank)
    | Unbound _ | Generic | Link _ -> ()
  ;;

  let set_bounds t bounds =
    let old = t.bounds in
    change ~undo:(fun () -> t.bounds <- old) (fun () -> t.bounds <- bounds)
  ;;

  let add_bound t bound = set_bounds t (bound :: t.bounds)

  let set_in_bounds_of t in_bounds_of =
    let old = t.in_bounds_of in
    change
      ~undo:(fun () -> t.in_bounds_of <- old)
      (fun () -> t.in_bounds_of <- in_bounds_of)
  ;;

  let set_kept t kept =
    let old = t.kept in
    change ~undo:(fun () -> t.kept <- old) (fun () -> t.kept <- kept)
  ;;

  let mark_in_record t =
    if not t.in_record
    then
      change
        ~undo:(fun () -> t.in_record <- false)
        (fun () -> t.in_record <- true)
  ;;

  let set_watchers t watchers =
    let old = t.watchers in
    change
      ~undo:(fun () -> t.watchers <- old)
      (fun () -> t.watchers <- watchers)
  ;;

  let layout_key = Type_equal.Id.create ~name:"layout" sexp_of_opaque
  let layouts t = Watcher.find_all t.watchers layout_key

  let layout_at t ~viewpoint =
    List.Assoc.find (layouts t) viewpoint ~equal:[%equal: Module_path.t option]
  ;;

  let sized_ty_key : unit Type_equal.Id.t =
    Type_equal.Id.create ~name:"sized_ty" sexp_of_unit
  ;;

  let sized_row_key : unit Type_equal.Id.t =
    Type_equal.Id.create ~name:"sized_row" sexp_of_unit
  ;;

  let is_sized_ty (t : (ty, Nothing.t) t) =
    Option.is_some (Watcher.find t.watchers sized_ty_key)
  ;;

  let is_sized_row (t : (row, bound) t) =
    Option.is_some (Watcher.find t.watchers sized_row_key)
  ;;

  let row_implicit_key : Canonical_name.t Type_equal.Id.t =
    Type_equal.Id.create ~name:"row_implicit" Canonical_name.sexp_of_t
  ;;

  let row_implicits (t : (row, bound) t) =
    let all =
      Watcher.find_all t.watchers row_implicit_key
      |> List.dedup_and_sort ~compare:Canonical_name.compare
    in
    if List.mem all Prelude_name.copy ~equal:Canonical_name.equal
    then
      List.filter all ~f:(fun cn ->
        not (Canonical_name.equal cn Prelude_name.free))
    else all
  ;;

  let rec add_row_implicit (t : (row, bound) t) (sig_name : Canonical_name.t) =
    let existing = Watcher.find_all t.watchers row_implicit_key in
    let already_satisfied =
      List.mem existing sig_name ~equal:Canonical_name.equal
      || (Canonical_name.equal sig_name Prelude_name.free
          && List.mem existing Prelude_name.copy ~equal:Canonical_name.equal)
    in
    if not already_satisfied
    then (
      let rec propagate_row (row : row) =
        match row with
        | REmpty -> Ok ()
        | RVar { state = Link target; _ } -> propagate_row target
        | RVar other ->
          add_row_implicit other sig_name;
          Ok ()
        | RExtend (_, _, _, _, _, rest) -> propagate_row rest
      in
      let watcher =
        Watcher.create
          row_implicit_key
          sig_name
          ~bind:(fun _ row -> propagate_row row)
          ~instantiate:(fun cn ~at:_ -> Some cn)
          ~generalize:(fun _ -> Ok ())
      in
      set_watchers t (watcher :: t.watchers))
  ;;

  let rank_exn t =
    match t.state with
    | Unbound rank -> rank
    | Generic | Link _ ->
      raise_s [%message "Type.Var.rank_exn: variable not unbound" (t.id : Id.t)]
  ;;

  let sexp_of_t sexp_of_a _ t =
    match t.state with
    | Unbound rank -> [%sexp "Unbound", (t.id : Id.t), (rank : Rank.t)]
    | Generic -> [%sexp "Generic", (t.id : Id.t)]
    | Link a -> [%sexp "Link", (a : a)]
  ;;
end

let int = TCon (Builtin_type.name Int, [])
let bool = TCon (Builtin_type.name Bool, [])
let string = TCon (Builtin_type.name String, [])
let char = TCon (Builtin_type.name Char, [])
let unit = TCon (Builtin_type.name Unit, [])
let never = TCon (Prelude_name.never, [])
let exn_name = Builtin_type.name Exn
let exn = TCon (exn_name, [])
let exn_tag = TCon (Builtin_type.name Exn_tag, [])
let error_name = Builtin_type.name Error
let error = TCon (error_name, [])
let arrow arg res = TArrow (arg, res, Arrow_modes.default)

let code ~inner ~context =
  TCode { inner; context; mode = Fixed Arrow_modes.default_const }
;;

(* Path compression, for a [Link] not already to the canonical value. Its new
   [Link] is the only allocation of the [canonical_*] functions, and rare once
   paths are compressed, so it is not checked. *)
let[@cold] [@zero_alloc assume] relink (var : (_, _) Var.t) target =
  Var.set_state var (Link target)
;;

let[@zero_alloc] rec canonical_ty ty =
  match ty with
  | TVar ({ state = Link target; _ } as var) ->
    let canonical = canonical_ty target in
    (match target with
     | TVar { abbreviation = Some _; _ } -> ()
     | _ -> if not (phys_equal canonical target) then relink var canonical);
    canonical
  | TVar _
  | TCon _
  | TArrow _
  | TTuple _
  | TCode _
  | TRecord _
  | TVariant _
  | TPackage _
  | TImplicit _
  | TCoroutine _
  | TFrame _ -> ty
;;

(* [ty], a [TCoroutine] or [TFrame], with its types mapped by [f] (and a
   coroutine's modes by [modes]): [ty] itself if none changes. *)
let map_coroutine_children ?(modes = Fn.id) ?(frame_id = Fn.id) ty ~f =
  match ty with
  | TCoroutine c ->
    let arg = f c.arg in
    let yield = f c.yield in
    let ret = f c.ret in
    let frame = f c.frame in
    let modes = modes c.modes in
    if phys_equal arg c.arg
       && phys_equal yield c.yield
       && phys_equal ret c.ret
       && phys_equal frame c.frame
       && phys_equal modes c.modes
    then ty
    else TCoroutine { arg; yield; ret; frame; modes }
  | TFrame { id; args } ->
    let id' = frame_id id in
    let args' = List.map args ~f in
    if phys_equal id' id && List.for_all2_exn args args' ~f:phys_equal
    then ty
    else TFrame { id = id'; args = args' }
  | TVar _
  | TCon _
  | TArrow _
  | TTuple _
  | TCode _
  | TRecord _
  | TVariant _
  | TPackage _
  | TImplicit _ -> ty
;;

let is_never ty =
  match canonical_ty ty with
  | TCon (name, []) -> Canonical_name.equal name Prelude_name.never
  | _ -> false
;;

let[@zero_alloc] rec canonical_row row =
  match row with
  | RVar ({ state = Link target; _ } as var) ->
    let canonical = canonical_row target in
    if not (phys_equal canonical target) then relink var canonical;
    canonical
  | RVar _ | REmpty | RExtend _ -> row
;;

let[@zero_alloc] rec canonical_presence presence =
  match presence with
  | PVar ({ state = Link target; _ } as var) ->
    let canonical = canonical_presence target in
    if not (phys_equal canonical target) then relink var canonical;
    canonical
  | PVar _ | Present | Absent -> presence
;;

let is_error ty =
  match canonical_ty ty with
  | TCon (name, []) -> Canonical_name.equal name error_name
  | _ -> false
;;

let ptr_name = Builtin_type.name Ptr

let ptr ?(held = Mode_arg.gc) pointee =
  TCon (ptr_name, [ ATy pointee; AMode held ])
;;

let of_ptr ty =
  match canonical_ty ty with
  | TCon (name, [ ATy pointee; AMode held ])
    when Canonical_name.equal name ptr_name -> Some (pointee, held)
  | _ -> None
;;

let box_name = Builtin_type.name Box
let array_name = Builtin_type.name Array
let raw_ptr_name = Builtin_type.name Raw_ptr
let raw_ptr = TCon (raw_ptr_name, [])
let box contents = TCon (box_name, [ ATy contents ])

let of_box ty =
  match canonical_ty ty with
  | TCon (name, [ ATy contents ]) when Canonical_name.equal name box_name ->
    Some contents
  | _ -> None
;;

let offset_name = Builtin_type.name Offset
let stag_type_name = Prelude_type.canonical_name Stag_type

let is_always_sized_con (name : Canonical_name.t) =
  Canonical_name.equal name box_name
  || Canonical_name.equal name ptr_name
  || Canonical_name.equal name stag_type_name
  || Canonical_name.equal name raw_ptr_name
  || Canonical_name.equal name offset_name
;;

let offset ?(modality = Mode_arg.Fixed Mode_arg.Const.top) whole part =
  TCon (offset_name, [ ATy whole; ATy part; AMode modality ])
;;

let of_offset ty =
  match canonical_ty ty with
  | TCon (name, [ ATy whole; ATy part; AMode modality ])
    when Canonical_name.equal name offset_name -> Some (whole, part, modality)
  | _ -> None
;;

let array elem = TCon (array_name, [ ATy elem ])

let of_array ty =
  match canonical_ty ty with
  | TCon (name, [ ATy elem ]) when Canonical_name.equal name array_name ->
    Some elem
  | _ -> None
;;

let rec tail_var row =
  match row with
  | REmpty -> None
  | RExtend (_, _, _, _, _, row') | RVar { state = Link row'; _ } ->
    tail_var row'
  | RVar var -> Some var
;;

let presence_bound_var = function
  | At_most presence | At_least presence ->
    (match canonical_presence presence with
     | PVar var -> Some var
     | Present | Absent -> None)
  | If_present _ | If_assigned _ -> None
;;

(* Each part of a type a traversal looks at. *)
let work = Work.create "types.traversal"

(* A type's structure only grows, as its variables are linked, so what a [Link]
   reaches is kept with it: if it is only tuples and constructors applied to
   types around a few variables, traversals reaching it again (as uses of a
   binding do, each time its type is instantiated or generalized) see the
   variables at once, rather than its whole structure. Kept with undo, as an
   undone link would bring back a variable it reached through. *)
module Frontier = struct
  let max_vars = 16

  let set (var : (ty, _) var) frontier =
    let old = var.frontier in
    Var.change
      ~undo:(fun () -> var.frontier <- old)
      (fun () -> var.frontier <- frontier)
  ;;

  exception Not_only_variables

  let rec of_link (var : (ty, _) var) ~target =
    match var.frontier with
    | Variables { target = target'; vars }
      when phys_equal target target'
           && List.for_all vars ~f:(fun (var : _ Var.t) ->
             match var.state with
             | Link _ -> false
             | Unbound _ | Generic -> true) -> Some vars
    | Not_only_variables target' when phys_equal target target' -> None
    | (Variables _ | Not_only_variables _ | Not_computed)
      when not (Mode.Private.Undo.cacheable ()) -> None
    | Variables _ | Not_only_variables _ | Not_computed ->
      (* Not in place until known, so a cycle is found as not only variables. *)
      set var (Not_only_variables target);
      let vars =
        match collect target ~into:[] with
        | vars -> Some vars
        | exception Not_only_variables -> None
      in
      Option.iter vars ~f:(fun vars -> set var (Variables { target; vars }));
      vars

  and collect ty ~into =
    Work.incr work;
    match ty with
    | TVar ({ state = Link target; _ } as var) ->
      (match of_link var ~target with
       | None -> raise Not_only_variables
       | Some vars ->
         List.fold vars ~init:into ~f:(fun into var -> add var ~into))
    | TVar var -> add var ~into
    | TCon (cn, args) ->
      if Module_path.mentions_self cn.module_
         || Option.is_some (Module_path.max_local_rank cn.module_)
      then raise Not_only_variables;
      List.fold args ~init:into ~f:(fun into -> function
        | ATy ty -> collect ty ~into
        | ARow _ | AMode _ -> raise Not_only_variables)
    | TTuple tys ->
      List.fold tys ~init:into ~f:(fun into ty -> collect ty ~into)
    | TArrow _
    | TCode _
    | TRecord _
    | TVariant _
    | TPackage _
    | TImplicit _
    | TCoroutine _
    | TFrame _ -> raise Not_only_variables

  and add (var : (ty, Nothing.t) var) ~into =
    if List.exists into ~f:(fun (var' : _ Var.t) -> var'.id = var.id)
    then into
    else if List.length into >= max_vars
    then raise Not_only_variables
    else var :: into
  ;;
end

let frontier (var : (ty, Nothing.t) var) =
  match var.state with
  | Link target -> Frontier.of_link var ~target
  | Unbound _ | Generic -> None
;;

module Link_pairs = struct
  type 'a t = 'a list Int.Table.t option ref

  let create () = ref None

  let seen t id other =
    let table =
      match !t with
      | Some table -> table
      | None ->
        let table = Int.Table.create () in
        t := Some table;
        table
    in
    if List.exists (Hashtbl.find_multi table id) ~f:(phys_equal other)
    then true
    else (
      Hashtbl.add_multi table ~key:id ~data:other;
      false)
  ;;

  let ty t ty1 ty2 =
    match ty1, ty2 with
    | TVar { id; state = Link _; _ }, other
    | other, TVar { id; state = Link _; _ } -> seen t id other
    | _ -> false
  ;;

  let row t row1 row2 =
    match row1, row2 with
    | RVar { id; state = Link _; _ }, other
    | other, RVar { id; state = Link _; _ } -> seen t id other
    | _ -> false
  ;;

  module Directional = struct
    type 'a t =
      { both : Int.Hash_set.t Int.Table.t option ref
      ; left : 'a list Int.Table.t option ref
      ; right : 'a list Int.Table.t option ref
      }

    let create () = { both = ref None; left = ref None; right = ref None }

    let seen_ids t id1 id2 =
      let table =
        match !t with
        | Some table -> table
        | None ->
          let table = Int.Table.create () in
          t := Some table;
          table
      in
      let uppers = Hashtbl.find_or_add table id1 ~default:Int.Hash_set.create in
      Hash_set.mem uppers id2
      ||
      (Hash_set.add uppers id2;
       false)
    ;;

    let ty t (ty1 : ty) (ty2 : ty) =
      match ty1, ty2 with
      | ( TVar { id = id1; state = Link _; _ }
        , TVar { id = id2; state = Link _; _ } ) -> seen_ids t.both id1 id2
      | TVar { id; state = Link _; _ }, _ -> seen t.left id ty2
      | _, TVar { id; state = Link _; _ } -> seen t.right id ty1
      | _ -> false
    ;;

    let row t (row1 : row) (row2 : row) =
      match row1, row2 with
      | ( RVar { id = id1; state = Link _; _ }
        , RVar { id = id2; state = Link _; _ } ) -> seen_ids t.both id1 id2
      | RVar { id; state = Link _; _ }, _ -> seen t.left id row2
      | _, RVar { id; state = Link _; _ } -> seen t.right id row1
      | _ -> false
    ;;
  end
end

(* How records, variants and rows compare: [By_entries] coinductively, with the
   pairs of record and variant nodes assumed the same. *)
module Records = struct
  type t =
    | By_node
    | By_entries of ty Link_pairs.t
end

let never_generic (_ : Id.t) (_ : Id.t) = false

module Comparison = struct
  type t =
    { tys : ty Link_pairs.t
    ; rows : row Link_pairs.t
    ; same_var : Mode.Var.t -> Mode.Var.t -> bool
    ; generic : Id.t -> Id.t -> bool
    ; decide : ((arg -> arg -> bool) -> ty -> ty -> bool option) option
    ; records : Records.t
    ; self_map : (int * int) list
    ; ty_params : (int * int) list
    ; row_params : (int * int) list
    ; mode_params : (int * int) list
    }

  let create
    ?(same_var = Arrow_modes.same_var)
    ?(generic = never_generic)
    ?decide
    ?(by_entries = false)
    ()
    =
    { tys = Link_pairs.create ()
    ; rows = Link_pairs.create ()
    ; same_var
    ; generic
    ; decide
    ; records =
        (if by_entries then By_entries (Link_pairs.create ()) else By_node)
    ; self_map = []
    ; ty_params = []
    ; row_params = []
    ; mode_params = []
    }
  ;;

  let same_mode_var t v1 v2 =
    let id1 = Mode.Var.id v1 in
    let id2 = Mode.Var.id v2 in
    match
      List.find t.mode_params ~f:(fun (a, b) ->
        Int.equal a id1 || Int.equal b id2)
    with
    | Some (a, b) -> Int.equal a id1 && Int.equal b id2
    | None -> t.same_var v1 v2
  ;;
end

let same_bound_id map id1 id2 ~fallback =
  match List.find map ~f:(fun (a, b) -> Int.equal a id1 || Int.equal b id2) with
  | Some (a, b) -> Int.equal a id1 && Int.equal b id2
  | None -> fallback ()
;;

let rec same_module_path ~self_map (p1 : Module_path.t) (p2 : Module_path.t) =
  if List.is_empty self_map
  then Module_path.equal p1 p2
  else
    same_root ~self_map p1.root p2.root
    && List.equal (same_segment ~self_map) p1.segments p2.segments

and same_root ~self_map (r1 : Module_path.Root.t) (r2 : Module_path.Root.t) =
  match r1, r2 with
  | Self id1, Self id2 ->
    same_bound_id self_map id1 id2 ~fallback:(fun () -> Int.equal id1 id2)
  | _ -> Module_path.Root.equal r1 r2

and same_segment ~self_map (s1 : Module_path.segment) (s2 : Module_path.segment)
  =
  match s1, s2 with
  | Name a, Name b -> String.equal a b
  | Struct_arg (a, i), Struct_arg (b, j) -> String.equal a b && Int.equal i j
  | Apply (f1, args1), Apply (f2, args2) ->
    same_segment ~self_map f1 f2
    && List.equal (same_module_path ~self_map) args1 args2
  | (Name _ | Struct_arg _ | Apply _), _ -> false
;;

let same_canonical_name
  ~self_map
  (n1 : Canonical_name.t)
  (n2 : Canonical_name.t)
  =
  String.equal n1.name n2.name
  && same_module_path ~self_map n1.module_ n2.module_
;;

let same_var_ids ~generic (var1 : (_, _) var) (var2 : (_, _) var) =
  var1.id = var2.id
  ||
  match var1.state, var2.state with
  | Generic, Generic -> generic var1.id var2.id
  | (Unbound _ | Generic | Link _), _ -> false
;;

let same_presence_vars ~generic p1 p2 =
  match canonical_presence p1, canonical_presence p2 with
  | Present, Present | Absent, Absent -> true
  | PVar var1, PVar var2 -> same_var_ids ~generic var1 var2
  | (Present | Absent | PVar _), _ -> false
;;

(* The entries of a record's or variant's row that count, each label's first, by
   label, and its tail: [Absent] entries of a closed row are as if not there. *)
let row_entries row =
  let rec go entries row =
    match canonical_row row with
    | RExtend (name, presence, assigned, modes, ty, rest) ->
      let entries =
        if Map.mem entries name
        then entries
        else Map.set entries ~key:name ~data:(presence, assigned, modes, ty)
      in
      go entries rest
    | (REmpty | RVar _) as tail -> entries, tail
  in
  let entries, tail = go String.Map.empty row in
  match tail with
  | REmpty ->
    ( Map.filter entries ~f:(fun (presence, _, _, _) ->
        match canonical_presence presence with
        | Absent -> false
        | Present | PVar _ -> true)
    , tail )
  | RVar _ | RExtend _ -> entries, tail
;;

let rec same_ty' (comparison : Comparison.t) ty1 ty2 =
  phys_equal ty1 ty2
  ||
  let left = canonical_ty ty1 in
  let right = canonical_ty ty2 in
  phys_equal left right
  || (match left, right with
      | TRecord _, TRecord _ | TVariant _, TVariant _ -> false
      | _ -> Link_pairs.ty comparison.tys ty1 ty2)
  ||
  match
    match comparison.decide with
    | None -> None
    | Some decide -> decide (same_arg comparison) left right
  with
  | Some same -> same
  | None ->
    (match left, right with
     | TVar var1, TVar var2 ->
       same_bound_id comparison.ty_params var1.id var2.id ~fallback:(fun () ->
         same_var_ids ~generic:comparison.generic var1 var2)
     | TCon (name1, args1), TCon (name2, args2) ->
       same_canonical_name ~self_map:comparison.self_map name1 name2
       && List.equal (same_arg comparison) args1 args2
     | TArrow (a1, b1, m1), TArrow (a2, b2, m2) ->
       Arrow_modes.same ~same_var:(Comparison.same_mode_var comparison) m1 m2
       && same_ty' comparison a1 a2
       && same_ty' comparison b1 b2
     | TTuple tys1, TTuple tys2 -> List.equal (same_ty' comparison) tys1 tys2
     | TCode c1, TCode c2 ->
       Arrow_modes.same_side
         ~same_var:(Comparison.same_mode_var comparison)
         c1.mode
         c2.mode
       && same_ty' comparison c1.inner c2.inner
       && same_row' comparison c1.context c2.context
     | TRecord { id = id1; row = row1 }, TRecord { id = id2; row = row2 }
     | TVariant { id = id1; row = row1 }, TVariant { id = id2; row = row2 } ->
       id1 = id2
       ||
         (match comparison.records with
         | By_node -> false
         | By_entries nodes ->
           Link_pairs.seen nodes id1 right || same_entries comparison row1 row2)
     | TPackage p1, TPackage p2 -> same_package_sig comparison p1 p2
     | TImplicit { param = p1; body = b1 }, TImplicit { param = p2; body = b2 }
       -> same_implicit_sig_and_body comparison p1 b1 p2 b2
     | TCoroutine c1, TCoroutine c2 ->
       Coroutine_modes.same
         ~same_var:(Comparison.same_mode_var comparison)
         c1.modes
         c2.modes
       && same_ty' comparison c1.arg c2.arg
       && same_ty' comparison c1.yield c2.yield
       && same_ty' comparison c1.ret c2.ret
       && same_ty' comparison c1.frame c2.frame
     | TFrame f1, TFrame f2 ->
       Frame_id.equal f1.id f2.id
       && List.equal (same_ty' comparison) f1.args f2.args
     | ( ( TVar _
         | TCon _
         | TArrow _
         | TTuple _
         | TCode _
         | TRecord _
         | TVariant _
         | TPackage _
         | TImplicit _
         | TCoroutine _
         | TFrame _ )
       , _ ) -> false)

and same_implicit_with_type (comparison : Comparison.t) w1 w2 =
  List.equal String.equal w1.module_path w2.module_path
  && String.equal w1.name w2.name
  &&
  match List.zip w1.params w2.params with
  | Unequal_lengths -> false
  | Ok pairs ->
    let extended =
      List.fold_until
        pairs
        ~init:comparison
        ~f:(fun acc -> function
          | ATy (TVar v1), ATy (TVar v2) ->
            Continue { acc with ty_params = (v1.id, v2.id) :: acc.ty_params }
          | ARow (RVar v1), ARow (RVar v2) ->
            Continue { acc with row_params = (v1.id, v2.id) :: acc.row_params }
          | AMode (Var m1), AMode (Var m2) ->
            Continue
              { acc with
                mode_params =
                  (Mode.Var.id m1, Mode.Var.id m2) :: acc.mode_params
              }
          | _ -> Stop None)
        ~finish:Option.some
    in
    (match extended with
     | Some extended -> same_ty' extended w1.rhs w2.rhs
     | None ->
       List.equal (same_arg comparison) w1.params w2.params
       && same_ty' comparison w1.rhs w2.rhs)

and same_implicit_sig_and_body comparison p1 b1 p2 b2 =
  Option.equal
    (same_canonical_name ~self_map:comparison.self_map)
    p1.sig_name
    p2.sig_name
  && (let s1 = Set.to_list p1.named_sigs in
      let s2 = Set.to_list p2.named_sigs in
      List.equal (same_canonical_name ~self_map:comparison.self_map) s1 s2)
  && List.equal (same_implicit_with_type comparison) p1.with_types p2.with_types
  && List.equal
       (fun (n1, t1) (n2, t2) ->
         String.equal n1 n2 && Option.equal (same_ty' comparison) t1 t2)
       p1.sig_types
       p2.sig_types
  &&
  let comparison' =
    { comparison with self_map = (p1.self, p2.self) :: comparison.self_map }
  in
  Option.equal (same_package_sig comparison') p1.inline_sig p2.inline_sig
  && same_ty' comparison' b1 b2

and same_package_sig (comparison : Comparison.t) p1 p2 =
  let comparison_opt =
    match p1.self, p2.self with
    | { root = Self id1; segments = [] }, { root = Self id2; segments = [] } ->
      Some { comparison with self_map = (id1, id2) :: comparison.self_map }
    | _ ->
      Option.some_if
        (same_module_path ~self_map:comparison.self_map p1.self p2.self)
        comparison
  in
  match comparison_opt with
  | None -> false
  | Some comparison ->
    List.equal (same_package_item comparison) p1.items p2.items

and same_package_item comparison item1 item2 =
  match item1, item2 with
  | ( PType { name = n1; params = params1; kind = k1 }
    , PType { name = n2; params = params2; kind = k2 } ) ->
    String.equal n1 n2
    &&
      (match List.zip params1 params2 with
      | Unequal_lengths -> false
      | Ok pairs ->
        let extended =
          List.fold_until
            pairs
            ~init:comparison
            ~f:(fun acc -> function
              | ATy (TVar v1), ATy (TVar v2) ->
                Continue
                  { acc with ty_params = (v1.id, v2.id) :: acc.ty_params }
              | ARow (RVar v1), ARow (RVar v2) ->
                Continue
                  { acc with row_params = (v1.id, v2.id) :: acc.row_params }
              | AMode (Var m1), AMode (Var m2) ->
                Continue
                  { acc with
                    mode_params =
                      (Mode.Var.id m1, Mode.Var.id m2) :: acc.mode_params
                  }
              | _ -> Stop None)
            ~finish:Option.some
        in
        (match extended with
         | None -> false
         | Some comparison -> same_package_type_kind comparison k1 k2))
  | ( PVal
        { name = n1
        ; mut_ = m1
        ; unsized = u1
        ; ty = t1
        ; stage = s1
        ; provenance = pr1
        ; access = a1
        }
    , PVal
        { name = n2
        ; mut_ = m2
        ; unsized = u2
        ; ty = t2
        ; stage = s2
        ; provenance = pr2
        ; access = a2
        } ) ->
    String.equal n1 n2
    && Bool.equal m1 m2
    && Bool.equal u1 u2
    && Mode.Stage.equal s1 s2
    && Mode.Provenance.equal pr1 pr2
    && Mode.Access.equal a1 a2
    && same_ty' comparison t1 t2
  | ( PException { name = n1; args = a1; modalities = m1 }
    , PException { name = n2; args = a2; modalities = m2 } ) ->
    String.equal n1 n2
    && List.equal Member_modality.equal m1 m2
    && List.equal (same_ty' comparison) a1 a2
  | PModule { name = n1; sig_ = s1 }, PModule { name = n2; sig_ = s2 }
  | PModule_type { name = n1; sig_ = s1 }, PModule_type { name = n2; sig_ = s2 }
    -> String.equal n1 n2 && same_package_sig comparison s1 s2
  | ( PModule_alias { name = n1; target = t1 }
    , PModule_alias { name = n2; target = t2 } ) ->
    String.equal n1 n2 && same_module_path ~self_map:comparison.self_map t1 t2
  | ( ( PType _
      | PVal _
      | PException _
      | PModule _
      | PModule_alias _
      | PModule_type _ )
    , _ ) -> false

and same_package_type_kind comparison k1 k2 =
  match k1, k2 with
  | PAbstract, PAbstract -> true
  | PAlias t1, PAlias t2 -> same_ty' comparison t1 t2
  | PVariant cs1, PVariant cs2 ->
    List.equal
      (fun (n1, args1, mods1) (n2, args2, mods2) ->
        String.equal n1 n2
        && List.equal Member_modality.equal mods1 mods2
        && List.equal (same_ty' comparison) args1 args2)
      cs1
      cs2
  | PRecord fs1, PRecord fs2 ->
    List.equal
      (fun (n1, t1, m1) (n2, t2, m2) ->
        String.equal n1 n2
        && Member_modality.equal m1 m2
        && same_ty' comparison t1 t2)
      fs1
      fs2
  | (PAbstract | PAlias _ | PVariant _ | PRecord _), _ -> false

and same_entries comparison row1 row2 =
  let entries1, tail1 = row_entries row1 in
  let entries2, tail2 = row_entries row2 in
  Map.equal
    (fun (p1, a1, m1, ty1) (p2, a2, m2, ty2) ->
      same_presence' comparison p1 p2
      && same_presence' comparison a1 a2
      && Option.equal
           (Entry_modes.same ~same_var:(Comparison.same_mode_var comparison))
           m1
           m2
      && same_ty' comparison ty1 ty2)
    entries1
    entries2
  && same_row_nodes comparison tail1 tail2

and same_row' (comparison : Comparison.t) row1 row2 =
  phys_equal row1 row2
  || Link_pairs.row comparison.rows row1 row2
  ||
  match comparison.records with
  | By_entries _ -> same_entries comparison row1 row2
  | By_node -> same_row_nodes comparison row1 row2

and same_row_nodes (comparison : Comparison.t) row1 row2 =
  phys_equal row1 row2
  || Link_pairs.row comparison.rows row1 row2
  ||
  match canonical_row row1, canonical_row row2 with
  | REmpty, REmpty -> true
  | RVar var1, RVar var2 ->
    same_bound_id comparison.row_params var1.id var2.id ~fallback:(fun () ->
      same_var_ids ~generic:comparison.generic var1 var2)
  | ( RExtend (name1, p1, a1, m1, ty1, rest1)
    , RExtend (name2, p2, a2, m2, ty2, rest2) ) ->
    String.equal name1 name2
    && same_presence' comparison p1 p2
    && same_presence' comparison a1 a2
    && Option.equal
         (Entry_modes.same ~same_var:(Comparison.same_mode_var comparison))
         m1
         m2
    && same_ty' comparison ty1 ty2
    && same_row_nodes comparison rest1 rest2
  | (REmpty | RVar _ | RExtend _), _ -> false

and same_presence' (comparison : Comparison.t) p1 p2 =
  same_presence_vars ~generic:comparison.generic p1 p2

and same_arg (comparison : Comparison.t) arg1 arg2 =
  match arg1, arg2 with
  | ATy ty1, ATy ty2 -> same_ty' comparison ty1 ty2
  | ARow row1, ARow row2 -> same_row' comparison row1 row2
  | AMode mode1, AMode mode2 ->
    Mode_arg.same ~same_var:(Comparison.same_mode_var comparison) mode1 mode2
  | (ATy _ | ARow _ | AMode _), _ -> false
;;

let same_ty ?same_var ty1 ty2 =
  same_ty' (Comparison.create ?same_var ()) ty1 ty2
;;

let same_row ?same_var row1 row2 =
  same_row' (Comparison.create ?same_var ()) row1 row2
;;

let same_presence p1 p2 = same_presence_vars ~generic:never_generic p1 p2

let same_ty_structurally ?same_var ?generic ?decide ty1 ty2 =
  same_ty'
    (Comparison.create ?same_var ?generic ?decide ~by_entries:true ())
    ty1
    ty2
;;

let compare_bound_id (left_map, right_map) id1 id2 =
  match Map.find left_map id1, Map.find right_map id2 with
  | Some d1, Some d2 -> Int.compare d1 d2
  | Some _, None -> -1
  | None, Some _ -> 1
  | None, None -> Int.compare id1 id2
;;

let compare_mode_side
  ~mode_maps
  (a : Arrow_modes.Side.t)
  (b : Arrow_modes.Side.t)
  =
  let tag = function
    | Arrow_modes.Side.Fixed _ -> 0
    | Var _ -> 1
    | Var_at _ -> 2
  in
  match a, b with
  | Fixed a, Fixed b -> Mode.Const.compare a b
  | Var a, Var b -> compare_bound_id mode_maps (Mode.Var.id a) (Mode.Var.id b)
  | Var_at a, Var_at b ->
    let c =
      compare_bound_id mode_maps (Mode.Var.id a.var) (Mode.Var.id b.var)
    in
    if c <> 0 then c else Mode.Locality.compare a.locality b.locality
  | (Fixed _ | Var _ | Var_at _), _ -> Int.compare (tag a) (tag b)
;;

let compare_arrow_modes ~mode_maps (a : Arrow_modes.t) (b : Arrow_modes.t) =
  let c = compare_mode_side ~mode_maps a.arg b.arg in
  if c <> 0
  then c
  else (
    let c = compare_mode_side ~mode_maps a.res b.res in
    if c <> 0 then c else compare_mode_side ~mode_maps a.curry b.curry)
;;

let compare_coroutine_modes
  ~mode_maps
  (a : Coroutine_modes.t)
  (b : Coroutine_modes.t)
  =
  let c = compare_mode_side ~mode_maps a.arg b.arg in
  if c <> 0
  then c
  else (
    let c = compare_mode_side ~mode_maps a.yield b.yield in
    if c <> 0 then c else compare_mode_side ~mode_maps a.ret b.ret)
;;

let compare_entry_modes ~mode_maps (a : Entry_modes.t) (b : Entry_modes.t) =
  let c = compare_mode_side ~mode_maps a.read b.read in
  if c <> 0 then c else compare_mode_side ~mode_maps a.write b.write
;;

let compare_mode_arg ~mode_maps (a : Mode_arg.t) (b : Mode_arg.t) =
  match a, b with
  | Fixed a, Fixed b ->
    let c = Mode.Stage.compare a.stage b.stage in
    if c <> 0 then c else Mode.Provenance.compare a.provenance b.provenance
  | Var a, Var b -> compare_bound_id mode_maps (Mode.Var.id a) (Mode.Var.id b)
  | Fixed _, Var _ -> -1
  | Var _, Fixed _ -> 1
;;

let compare_presence p1 p2 =
  let tag = function
    | Present -> 0
    | Absent -> 1
    | PVar _ -> 2
  in
  match canonical_presence p1, canonical_presence p2 with
  | Present, Present | Absent, Absent -> 0
  | PVar v1, PVar v2 -> Int.compare v1.id v2.id
  | p1, p2 -> Int.compare (tag p1) (tag p2)
;;

let rec compare_module_path ~self_maps (p1 : Module_path.t) (p2 : Module_path.t)
  =
  if Map.is_empty (fst self_maps) && Map.is_empty (snd self_maps)
  then Module_path.compare p1 p2
  else (
    let c = compare_root ~self_maps p1.root p2.root in
    if c <> 0
    then c
    else List.compare (compare_segment ~self_maps) p1.segments p2.segments)

and compare_root ~self_maps (r1 : Module_path.Root.t) (r2 : Module_path.Root.t) =
  match r1, r2 with
  | Self id1, Self id2 -> compare_bound_id self_maps id1 id2
  | _ -> Module_path.Root.compare r1 r2

and compare_segment
  ~self_maps
  (s1 : Module_path.segment)
  (s2 : Module_path.segment)
  =
  match s1, s2 with
  | Name a, Name b -> String.compare a b
  | Struct_arg (a, i), Struct_arg (b, j) ->
    let c = String.compare a b in
    if c <> 0 then c else Int.compare i j
  | Apply (f1, args1), Apply (f2, args2) ->
    let c = compare_segment ~self_maps f1 f2 in
    if c <> 0
    then c
    else List.compare (compare_module_path ~self_maps) args1 args2
  | Name _, (Apply _ | Struct_arg _) -> -1
  | Apply _, Struct_arg _ -> -1
  | Apply _, Name _ -> 1
  | Struct_arg _, (Name _ | Apply _) -> 1
;;

let compare_canonical_name
  ~self_maps
  (n1 : Canonical_name.t)
  (n2 : Canonical_name.t)
  =
  let c = compare_module_path ~self_maps n1.module_ n2.module_ in
  if c <> 0 then c else String.compare n1.name n2.name
;;

module Compare_env = struct
  type t =
    { self_maps : int Int.Map.t * int Int.Map.t
    ; ty_maps : int Int.Map.t * int Int.Map.t
    ; row_maps : int Int.Map.t * int Int.Map.t
    ; mode_maps : int Int.Map.t * int Int.Map.t
    ; depth : int
    }

  let empty =
    { self_maps = Int.Map.empty, Int.Map.empty
    ; ty_maps = Int.Map.empty, Int.Map.empty
    ; row_maps = Int.Map.empty, Int.Map.empty
    ; mode_maps = Int.Map.empty, Int.Map.empty
    ; depth = 0
    }
  ;;

  let bind (l, r) id1 id2 depth =
    Map.set l ~key:id1 ~data:depth, Map.set r ~key:id2 ~data:depth
  ;;
end

let compare_ty ty1 ty2 =
  let tys = Link_pairs.create () in
  let rows = Link_pairs.create () in
  let ty_tag = function
    | TVar _ -> 0
    | TCon _ -> 1
    | TArrow _ -> 2
    | TTuple _ -> 3
    | TCode _ -> 4
    | TRecord _ -> 5
    | TVariant _ -> 6
    | TPackage _ -> 7
    | TImplicit _ -> 8
    | TCoroutine _ -> 9
    | TFrame _ -> 10
  in
  let rec go_ty (env : Compare_env.t) ty1 ty2 =
    if phys_equal ty1 ty2
    then 0
    else (
      let left = canonical_ty ty1 in
      let right = canonical_ty ty2 in
      if phys_equal left right
      then 0
      else if match left, right with
              | TRecord _, TRecord _ | TVariant _, TVariant _ -> false
              | _ -> Link_pairs.ty tys ty1 ty2
      then 0
      else (
        match left, right with
        | TVar v1, TVar v2 -> compare_bound_id env.ty_maps v1.id v2.id
        | TCon (n1, args1), TCon (n2, args2) ->
          let c = compare_canonical_name ~self_maps:env.self_maps n1 n2 in
          if c <> 0 then c else List.compare (go_arg env) args1 args2
        | TArrow (a1, b1, m1), TArrow (a2, b2, m2) ->
          let c = compare_arrow_modes ~mode_maps:env.mode_maps m1 m2 in
          if c <> 0
          then c
          else (
            let c = go_ty env a1 a2 in
            if c <> 0 then c else go_ty env b1 b2)
        | TTuple ts1, TTuple ts2 -> List.compare (go_ty env) ts1 ts2
        | TCode c1, TCode c2 ->
          let c = compare_mode_side ~mode_maps:env.mode_maps c1.mode c2.mode in
          if c <> 0
          then c
          else (
            let c = go_ty env c1.inner c2.inner in
            if c <> 0 then c else go_row env c1.context c2.context)
        | TRecord { id = id1; _ }, TRecord { id = id2; _ }
        | TVariant { id = id1; _ }, TVariant { id = id2; _ } ->
          Int.compare id1 id2
        | TPackage p1, TPackage p2 -> go_package_sig env p1 p2
        | ( TImplicit { param = p1; body = b1 }
          , TImplicit { param = p2; body = b2 } ) -> go_implicit env p1 b1 p2 b2
        | TCoroutine c1, TCoroutine c2 ->
          let c =
            compare_coroutine_modes ~mode_maps:env.mode_maps c1.modes c2.modes
          in
          if c <> 0
          then c
          else
            List.compare
              (go_ty env)
              [ c1.arg; c1.yield; c1.ret; c1.frame ]
              [ c2.arg; c2.yield; c2.ret; c2.frame ]
        | TFrame f1, TFrame f2 ->
          let c = Frame_id.compare f1.id f2.id in
          if c <> 0 then c else List.compare (go_ty env) f1.args f2.args
        | ( ( TVar _
            | TCon _
            | TArrow _
            | TTuple _
            | TCode _
            | TRecord _
            | TVariant _
            | TPackage _
            | TImplicit _
            | TCoroutine _
            | TFrame _ )
          , _ ) -> Int.compare (ty_tag left) (ty_tag right)))
  and go_implicit_with_type env w1 w2 =
    let c = List.compare String.compare w1.module_path w2.module_path in
    if c <> 0
    then c
    else (
      let c = String.compare w1.name w2.name in
      if c <> 0
      then c
      else (
        let c = List.compare (go_arg env) w1.params w2.params in
        if c <> 0 then c else go_ty env w1.rhs w2.rhs))
  and go_implicit env p1 b1 p2 b2 =
    let c =
      Option.compare
        (compare_canonical_name ~self_maps:env.self_maps)
        p1.sig_name
        p2.sig_name
    in
    if c <> 0
    then c
    else (
      let c =
        List.compare
          (compare_canonical_name ~self_maps:env.self_maps)
          (Set.to_list p1.named_sigs)
          (Set.to_list p2.named_sigs)
      in
      if c <> 0
      then c
      else (
        let c =
          List.compare (go_implicit_with_type env) p1.with_types p2.with_types
        in
        if c <> 0
        then c
        else (
          let c =
            List.compare
              (fun (n1, t1) (n2, t2) ->
                let c = String.compare n1 n2 in
                if c <> 0 then c else Option.compare (go_ty env) t1 t2)
              p1.sig_types
              p2.sig_types
          in
          if c <> 0
          then c
          else (
            let env' =
              { env with
                self_maps =
                  Compare_env.bind env.self_maps p1.self p2.self env.depth
              ; depth = env.depth + 1
              }
            in
            let c =
              Option.compare (go_package_sig env') p1.inline_sig p2.inline_sig
            in
            if c <> 0 then c else go_ty env' b1 b2))))
  and go_package_sig env p1 p2 =
    match p1.self, p2.self with
    | { root = Self id1; segments = [] }, { root = Self id2; segments = [] } ->
      let env =
        { env with
          self_maps = Compare_env.bind env.self_maps id1 id2 env.depth
        ; depth = env.depth + 1
        }
      in
      List.compare (go_package_item env) p1.items p2.items
    | _ ->
      let c = compare_module_path ~self_maps:env.self_maps p1.self p2.self in
      if c <> 0 then c else List.compare (go_package_item env) p1.items p2.items
  and go_package_item env item1 item2 =
    let item_tag = function
      | PType _ -> 0
      | PVal _ -> 1
      | PException _ -> 2
      | PModule _ -> 3
      | PModule_alias _ -> 4
      | PModule_type _ -> 5
    in
    match item1, item2 with
    | ( PType { name = n1; params = params1; kind = k1 }
      , PType { name = n2; params = params2; kind = k2 } ) ->
      let c = String.compare n1 n2 in
      if c <> 0
      then c
      else (
        let c = Int.compare (List.length params1) (List.length params2) in
        if c <> 0
        then c
        else (
          let param_tag = function
            | ATy _ -> 0
            | ARow _ -> 1
            | AMode _ -> 2
          in
          let rec bind_params (env : Compare_env.t) ps1 ps2 =
            match ps1, ps2 with
            | [], [] -> go_package_type_kind env k1 k2
            | ATy (TVar v1) :: r1, ATy (TVar v2) :: r2 ->
              let env =
                { env with
                  ty_maps = Compare_env.bind env.ty_maps v1.id v2.id env.depth
                ; depth = env.depth + 1
                }
              in
              bind_params env r1 r2
            | ARow (RVar v1) :: r1, ARow (RVar v2) :: r2 ->
              let env =
                { env with
                  row_maps = Compare_env.bind env.row_maps v1.id v2.id env.depth
                ; depth = env.depth + 1
                }
              in
              bind_params env r1 r2
            | AMode (Var m1) :: r1, AMode (Var m2) :: r2 ->
              let env =
                { env with
                  mode_maps =
                    Compare_env.bind
                      env.mode_maps
                      (Mode.Var.id m1)
                      (Mode.Var.id m2)
                      env.depth
                ; depth = env.depth + 1
                }
              in
              bind_params env r1 r2
            | p1 :: r1, p2 :: r2 ->
              let c = Int.compare (param_tag p1) (param_tag p2) in
              if c <> 0 then c else bind_params env r1 r2
            | [], _ :: _ | _ :: _, [] -> assert false
          in
          bind_params env params1 params2))
    | ( PVal
          { name = n1
          ; mut_ = m1
          ; unsized = u1
          ; ty = t1
          ; stage = s1
          ; provenance = pr1
          ; access = a1
          }
      , PVal
          { name = n2
          ; mut_ = m2
          ; unsized = u2
          ; ty = t2
          ; stage = s2
          ; provenance = pr2
          ; access = a2
          } ) ->
      let c = String.compare n1 n2 in
      if c <> 0
      then c
      else (
        let c = Bool.compare m1 m2 in
        if c <> 0
        then c
        else (
          let c = Bool.compare u1 u2 in
          if c <> 0
          then c
          else (
            let c = Mode.Stage.compare s1 s2 in
            if c <> 0
            then c
            else (
              let c = Mode.Provenance.compare pr1 pr2 in
              if c <> 0
              then c
              else (
                let c = Mode.Access.compare a1 a2 in
                if c <> 0 then c else go_ty env t1 t2)))))
    | ( PException { name = n1; args = a1; modalities = m1 }
      , PException { name = n2; args = a2; modalities = m2 } ) ->
      let c = String.compare n1 n2 in
      if c <> 0
      then c
      else (
        let c = List.compare Member_modality.compare m1 m2 in
        if c <> 0 then c else List.compare (go_ty env) a1 a2)
    | PModule { name = n1; sig_ = s1 }, PModule { name = n2; sig_ = s2 }
    | ( PModule_type { name = n1; sig_ = s1 }
      , PModule_type { name = n2; sig_ = s2 } ) ->
      let c = String.compare n1 n2 in
      if c <> 0 then c else go_package_sig env s1 s2
    | ( PModule_alias { name = n1; target = t1 }
      , PModule_alias { name = n2; target = t2 } ) ->
      let c = String.compare n1 n2 in
      if c <> 0 then c else compare_module_path ~self_maps:env.self_maps t1 t2
    | ( ( PType _
        | PVal _
        | PException _
        | PModule _
        | PModule_alias _
        | PModule_type _ )
      , _ ) -> Int.compare (item_tag item1) (item_tag item2)
  and go_package_type_kind env k1 k2 =
    let kind_tag = function
      | PAbstract -> 0
      | PAlias _ -> 1
      | PVariant _ -> 2
      | PRecord _ -> 3
    in
    match k1, k2 with
    | PAbstract, PAbstract -> 0
    | PAlias t1, PAlias t2 -> go_ty env t1 t2
    | PVariant cs1, PVariant cs2 ->
      List.compare
        (fun (n1, args1, mods1) (n2, args2, mods2) ->
          let c = String.compare n1 n2 in
          if c <> 0
          then c
          else (
            let c = List.compare Member_modality.compare mods1 mods2 in
            if c <> 0 then c else List.compare (go_ty env) args1 args2))
        cs1
        cs2
    | PRecord fs1, PRecord fs2 ->
      List.compare
        (fun (n1, t1, m1) (n2, t2, m2) ->
          let c = String.compare n1 n2 in
          if c <> 0
          then c
          else (
            let c = Member_modality.compare m1 m2 in
            if c <> 0 then c else go_ty env t1 t2))
        fs1
        fs2
    | (PAbstract | PAlias _ | PVariant _ | PRecord _), _ ->
      Int.compare (kind_tag k1) (kind_tag k2)
  and go_row env row1 row2 =
    let row_tag = function
      | REmpty -> 0
      | RVar _ -> 1
      | RExtend _ -> 2
    in
    if phys_equal row1 row2 || Link_pairs.row rows row1 row2
    then 0
    else (
      match canonical_row row1, canonical_row row2 with
      | REmpty, REmpty -> 0
      | RVar v1, RVar v2 -> compare_bound_id env.row_maps v1.id v2.id
      | RExtend (n1, p1, a1, m1, t1, r1), RExtend (n2, p2, a2, m2, t2, r2) ->
        let c = String.compare n1 n2 in
        if c <> 0
        then c
        else (
          let c = compare_presence p1 p2 in
          if c <> 0
          then c
          else (
            let c = compare_presence a1 a2 in
            if c <> 0
            then c
            else (
              let c =
                Option.compare
                  (compare_entry_modes ~mode_maps:env.mode_maps)
                  m1
                  m2
              in
              if c <> 0
              then c
              else (
                let c = go_ty env t1 t2 in
                if c <> 0 then c else go_row env r1 r2))))
      | r1, r2 -> Int.compare (row_tag r1) (row_tag r2))
  and go_arg env a1 a2 =
    match a1, a2 with
    | ATy t1, ATy t2 -> go_ty env t1 t2
    | ARow r1, ARow r2 -> go_row env r1 r2
    | AMode m1, AMode m2 -> compare_mode_arg ~mode_maps:env.mode_maps m1 m2
    | ATy _, (ARow _ | AMode _) -> -1
    | ARow _, AMode _ -> -1
    | ARow _, ATy _ -> 1
    | AMode _, (ATy _ | ARow _) -> 1
  in
  go_ty Compare_env.empty ty1 ty2
;;

let same_lock
  ~same_var
  (a : Mode.Lock_chain.Lock.t)
  (b : Mode.Lock_chain.Lock.t)
  =
  match a, b with
  | Closure x, Closure y -> same_var x y
  | Region, Region | Exclave, Exclave -> true
  | (Closure _ | Region | Exclave), _ -> false
;;

let same_assign_constraint
  ?(same_var = Arrow_modes.same_var)
  (a : assign_constraint)
  (b : assign_constraint)
  =
  String.equal a.name b.name
  && same_ty ~same_var a.ty b.ty
  && Arrow_modes.same_side ~same_var a.outer b.outer
  && Arrow_modes.same_side ~same_var a.inner b.inner
  && List.equal (same_lock ~same_var) a.locks b.locks
;;

let same_bound
  ?(same_var = Arrow_modes.same_var)
  ?(same_entry_ty = fun (_ : presence) -> same_ty ~same_var)
  bound1
  bound2
  =
  let rec same_rows row1 row2 =
    match canonical_row row1, canonical_row row2 with
    | ( RExtend (name1, p1, a1, m1, ty1, rest1)
      , RExtend (name2, p2, a2, m2, ty2, rest2) ) ->
      String.equal name1 name2
      && same_presence p1 p2
      && same_presence a1 a2
      && Option.equal (Entry_modes.same ~same_var) m1 m2
      && (same_ty ~same_var ty1 ty2 || same_entry_ty p1 ty1 ty2)
      && same_rows rest1 rest2
    | row1, row2 -> same_row ~same_var row1 row2
  in
  same_rows bound1.row bound2.row
  && Set.equal bound1.shadowed bound2.shadowed
  && List.equal (same_lock ~same_var) bound1.locks bound2.locks
;;

module Iter = struct
  type 'e t =
    { ty : guarded:bool -> (ty, Nothing.t) Var.t -> (unit, 'e) Result.t
    ; row : guarded:bool -> (row, bound) Var.t -> (unit, 'e) Result.t
    ; presence :
        guarded:bool -> (presence, presence_bound) Var.t -> (unit, 'e) Result.t
    ; mode : Mode.Var.t -> (unit, 'e) Result.t
    }
end

module Iter_start = struct
  type t =
    | Ty of ty @@ global
    | Row of row @@ global
end

module Visited = struct
  (* The first [Link]s, records and variants reached are followed without
     remembering them: most types are small, and visiting a variable again is
     harmless. Only past those is a table of their ids, which are distinct,
     needed for cycles. Whether each [Link] was only visited guarded: an
     unguarded visit covers a guarded one. *)
  type t =
    { mutable unremembered : int
    ; mutable table : bool Int.Table.t or_null
    }

  let table t =
    match t.table with
    | This table -> table
    | Null ->
      let table = Int.Table.create () in
      t.table <- This table;
      table
  ;;

  let enter_link t ~id ~guarded =
    if t.unremembered > 0
    then (
      t.unremembered <- t.unremembered - 1;
      true)
    else (
      let table = table t in
      match Hashtbl.find table id with
      | Some was_guarded when guarded || not was_guarded -> false
      | Some _ | None ->
        Hashtbl.set table ~key:id ~data:guarded;
        true)
  ;;

  let enter_node t id =
    if t.unremembered > 0
    then (
      t.unremembered <- t.unremembered - 1;
      true)
    else (
      let table = table t in
      if Hashtbl.mem table id
      then false
      else (
        Hashtbl.set table ~key:id ~data:true;
        true))
  ;;
end

module Bound_params = struct
  type t =
    { ty : Int.Set.t
    ; row : Int.Set.t
    ; mode : Int.Set.t
    }

  let empty = { ty = Int.Set.empty; row = Int.Set.empty; mode = Int.Set.empty }

  let is_empty t =
    Set.is_empty t.ty && Set.is_empty t.row && Set.is_empty t.mode
  ;;

  let extend t params =
    List.fold params ~init:t ~f:(fun acc -> function
      | ATy (TVar var) -> { acc with ty = Set.add acc.ty var.id }
      | ARow (RVar var) -> { acc with row = Set.add acc.row var.id }
      | AMode (Var var) ->
        { acc with mode = Set.add acc.mode (Mode.Var.id var) }
      | ATy _ | ARow _ | AMode (Fixed _) -> acc)
  ;;
end

let rec iter_package_sig_result
  ~(local_ on_path : Module_path.t -> (unit, 'e) Result.t)
  ~(local_ on_ty : 'ctx -> ty -> (unit, 'e) Result.t)
  ~extend_params
  (ctx : 'ctx)
  (pkg : package_sig)
  : (unit, 'e) Result.t
  =
  match on_path pkg.self with
  | Error _ as err -> err
  | Ok () ->
    iter_package_items_result ~on_path ~on_ty ~extend_params ctx pkg.items

and iter_package_items_result ~on_path ~on_ty ~extend_params ctx = function
  | [] -> Ok ()
  | item :: rest ->
    (match iter_package_item_result ~on_path ~on_ty ~extend_params ctx item with
     | Ok () ->
       iter_package_items_result ~on_path ~on_ty ~extend_params ctx rest
     | Error _ as err -> err)

and iter_package_item_result ~on_path ~on_ty ~extend_params ctx = function
  | PType { name = _; params; kind } ->
    let ctx = extend_params ctx params in
    (match kind with
     | PAbstract -> Ok ()
     | PAlias ty -> on_ty ctx ty
     | PVariant ctors -> iter_package_ctors_result ~on_ty ctx ctors
     | PRecord fields -> iter_package_fields_result ~on_ty ctx fields)
  | PVal { ty; _ } -> on_ty ctx ty
  | PException { args; _ } -> iter_tys_result ~on_ty ctx args
  | PModule { sig_; _ } | PModule_type { sig_; _ } ->
    iter_package_sig_result ~on_path ~on_ty ~extend_params ctx sig_
  | PModule_alias { target; _ } -> on_path target

and iter_package_ctors_result ~on_ty ctx = function
  | [] -> Ok ()
  | (_, args, _) :: rest ->
    (match iter_tys_result ~on_ty ctx args with
     | Ok () -> iter_package_ctors_result ~on_ty ctx rest
     | Error _ as err -> err)

and iter_package_fields_result ~on_ty ctx = function
  | [] -> Ok ()
  | (_, ty, _) :: rest ->
    (match on_ty ctx ty with
     | Ok () -> iter_package_fields_result ~on_ty ctx rest
     | Error _ as err -> err)

and iter_tys_result ~on_ty ctx = function
  | [] -> Ok ()
  | ty :: rest ->
    (match on_ty ctx ty with
     | Ok () -> iter_tys_result ~on_ty ctx rest
     | Error _ as err -> err)
;;

let rec exists_package_sig ~(local_ on_ty : ty -> bool) (pkg : package_sig) =
  exists_package_items ~on_ty pkg.items

and exists_package_items ~on_ty = function
  | [] -> false
  | item :: rest ->
    exists_package_item ~on_ty item || exists_package_items ~on_ty rest

and exists_package_item ~on_ty = function
  | PType { kind = PAbstract; _ } -> false
  | PType { kind = PAlias ty; _ } -> on_ty ty
  | PType { kind = PVariant ctors; _ } -> exists_package_ctors ~on_ty ctors
  | PType { kind = PRecord fields; _ } -> exists_package_fields ~on_ty fields
  | PVal { ty; _ } -> on_ty ty
  | PException { args; _ } -> exists_tys ~on_ty args
  | PModule { sig_; _ } | PModule_type { sig_; _ } ->
    exists_package_sig ~on_ty sig_
  | PModule_alias _ -> false

and exists_package_ctors ~on_ty = function
  | [] -> false
  | (_, args, _) :: rest ->
    exists_tys ~on_ty args || exists_package_ctors ~on_ty rest

and exists_package_fields ~on_ty = function
  | [] -> false
  | (_, ty, _) :: rest -> on_ty ty || exists_package_fields ~on_ty rest

and exists_tys ~on_ty = function
  | [] -> false
  | ty :: rest -> on_ty ty || exists_tys ~on_ty rest
;;

let rec fold_package_sig
  ~init
  ~combine
  ~(on_ty : 'ctx -> ty -> 'acc)
  ~extend_params
  ctx
  (pkg : package_sig)
  =
  List.fold pkg.items ~init ~f:(fun acc item ->
    combine
      acc
      (fold_package_item ~init ~combine ~on_ty ~extend_params ctx item))

and fold_package_item ~init ~combine ~on_ty ~extend_params ctx = function
  | PType { name = _; params; kind } ->
    let ctx = extend_params ctx params in
    (match kind with
     | PAbstract -> init
     | PAlias ty -> on_ty ctx ty
     | PVariant ctors ->
       List.fold ctors ~init ~f:(fun acc (_, args, _) ->
         List.fold args ~init:acc ~f:(fun acc arg ->
           combine acc (on_ty ctx arg)))
     | PRecord fields ->
       List.fold fields ~init ~f:(fun acc (_, ty, _) ->
         combine acc (on_ty ctx ty)))
  | PVal { ty; _ } -> on_ty ctx ty
  | PException { args; _ } ->
    List.fold args ~init ~f:(fun acc ty -> combine acc (on_ty ctx ty))
  | PModule { sig_; _ } | PModule_type { sig_; _ } ->
    fold_package_sig ~init ~combine ~on_ty ~extend_params ctx sig_
  | PModule_alias _ -> init
;;

let map_package_type_kind_preserving ~(on_ty : ty -> ty) kind =
  match kind with
  | PAbstract -> kind
  | PAlias t ->
    let t' = on_ty t in
    if phys_equal t' t then kind else PAlias t'
  | PVariant ctors ->
    let ctors' =
      List.map ctors ~f:(fun ((cname, args, mods) as ctor) ->
        let args' = List.map args ~f:on_ty in
        if List.for_all2_exn args args' ~f:phys_equal
        then ctor
        else cname, args', mods)
    in
    if List.for_all2_exn ctors ctors' ~f:phys_equal
    then kind
    else PVariant ctors'
  | PRecord fields ->
    let fields' =
      List.map fields ~f:(fun ((fname, fty, fmod) as field) ->
        let fty' = on_ty fty in
        if phys_equal fty' fty then field else fname, fty', fmod)
    in
    if List.for_all2_exn fields fields' ~f:phys_equal
    then kind
    else PRecord fields'
;;

let rec map_package_sig_preserving
  ~(on_ty : 'ctx -> ty -> ty)
  ~extend_params
  ctx
  (pkg : package_sig)
  =
  let items' =
    List.map
      pkg.items
      ~f:(map_package_item_preserving ~on_ty ~extend_params ctx)
  in
  if List.for_all2_exn pkg.items items' ~f:phys_equal
  then pkg
  else { pkg with items = items' }

and map_package_item_preserving ~on_ty ~extend_params ctx item =
  match item with
  | PType { name; params; kind } ->
    let ctx = extend_params ctx params in
    let kind' =
      map_package_type_kind_preserving ~on_ty:(fun t -> on_ty ctx t) kind
    in
    if phys_equal kind' kind then item else PType { name; params; kind = kind' }
  | PVal ({ ty; _ } as v) ->
    let ty' = on_ty ctx ty in
    if phys_equal ty' ty then item else PVal { v with ty = ty' }
  | PException ({ args; _ } as e) ->
    let args' = List.map args ~f:(fun t -> on_ty ctx t) in
    if List.for_all2_exn args args' ~f:phys_equal
    then item
    else PException { e with args = args' }
  | PModule { name; sig_ } ->
    let sig_' = map_package_sig_preserving ~on_ty ~extend_params ctx sig_ in
    if phys_equal sig_' sig_ then item else PModule { name; sig_ = sig_' }
  | PModule_type { name; sig_ } ->
    let sig_' = map_package_sig_preserving ~on_ty ~extend_params ctx sig_ in
    if phys_equal sig_' sig_ then item else PModule_type { name; sig_ = sig_' }
  | PModule_alias _ -> item
;;

let iterate
  (local_ (f : _ Iter.t))
  ~(local_ held : Mode.Var.t -> _)
  (local_ (start : Iter_start.t))
  =
  let visited = stack_ { Visited.unremembered = 64; table = Null } in
  let call_mode ~(bound : Bound_params.t) var =
    if Set.mem bound.mode (Mode.Var.id var) then Ok () else f.mode var
  in
  let call_held ~(bound : Bound_params.t) var =
    if Set.mem bound.mode (Mode.Var.id var) then Ok () else held var
  in
  let iter_modes ~bound (modes : Arrow_modes.t) =
    Arrow_modes.iter_result modes ~f:(fun var -> call_mode ~bound var)
    [@nontail]
  in
  let rec iter_ty ~guarded ~(bound : Bound_params.t) ty =
    Work.incr work;
    match ty with
    | TVar ({ state = Link target; _ } as var) ->
      if Visited.enter_link visited ~id:var.id ~guarded
      then (
        match frontier var with
        | Some vars -> iter_vars ~guarded ~bound vars
        | None -> iter_ty ~guarded ~bound target)
      else Ok ()
    | TVar var -> if Set.mem bound.ty var.id then Ok () else (f.ty ~guarded) var
    | TCon (_, args) -> iter_args ~guarded ~bound args
    | TArrow (ty1, ty2, modes) ->
      (match iter_modes ~bound modes with
       | Error _ as error -> error
       | Ok () ->
         (match iter_ty ~guarded ~bound ty1 with
          | Ok () -> iter_ty ~guarded ~bound ty2
          | Error _ as error -> error))
    | TTuple tys -> iter_tys ~guarded ~bound tys
    | TCoroutine { arg; yield; ret; frame; modes } ->
      (match
         Coroutine_modes.iter_result modes ~f:(fun var -> call_mode ~bound var)
       with
       | Error _ as error -> error
       | Ok () -> iter_tys ~guarded ~bound [ arg; yield; ret; frame ])
    | TFrame { id = _; args } -> iter_tys ~guarded ~bound args
    | TCode { inner; context; mode } ->
      (match
         Arrow_modes.iter_side mode ~f:(fun var -> call_mode ~bound var)
       with
       | Error _ as error -> error
       | Ok () ->
         (match iter_ty ~guarded ~bound inner with
          | Ok () -> iter_row ~guarded ~bound context
          | Error _ as error -> error))
    | TRecord { id; row } | TVariant { id; row } ->
      if Visited.enter_node visited id
      then iter_row ~guarded:true ~bound row
      else Ok ()
    | TPackage pkg ->
      iter_package_sig_result
        ~on_path:(fun _ -> Ok ())
        ~on_ty:(fun bound ty -> iter_ty ~guarded:true ~bound ty)
        ~extend_params:Bound_params.extend
        bound
        pkg [@nontail]
    | TImplicit { param; body } ->
      let rec iter_with_types = function
        | [] -> Ok ()
        | w :: rest ->
          let bound' = Bound_params.extend bound w.params in
          (match iter_ty ~guarded:true ~bound:bound' w.rhs with
           | Ok () -> iter_with_types rest
           | Error _ as err -> err)
      in
      let rec iter_sig_types = function
        | [] -> Ok ()
        | (_, None) :: rest -> iter_sig_types rest
        | (_, Some t) :: rest ->
          (match iter_ty ~guarded:true ~bound t with
           | Ok () -> iter_sig_types rest
           | Error _ as err -> err)
      in
      (match iter_with_types param.with_types with
       | Error _ as err -> err
       | Ok () ->
         (match iter_sig_types param.sig_types with
          | Error _ as err -> err
          | Ok () ->
            (match param.inline_sig with
             | None -> iter_ty ~guarded ~bound body
             | Some pkg ->
               (match
                  iter_package_sig_result
                    ~on_path:(fun _ -> Ok ())
                    ~on_ty:(fun bound ty -> iter_ty ~guarded:true ~bound ty)
                    ~extend_params:Bound_params.extend
                    bound
                    pkg
                with
                | Ok () -> iter_ty ~guarded ~bound body
                | Error _ as err -> err))))
  and iter_args ~guarded ~bound args =
    match args with
    | [] -> Ok ()
    | ATy ty :: args ->
      (match iter_ty ~guarded ~bound ty with
       | Ok () -> iter_args ~guarded ~bound args
       | Error _ as error -> error)
    | ARow row :: args ->
      (match iter_row ~guarded ~bound row with
       | Ok () -> iter_args ~guarded ~bound args
       | Error _ as error -> error)
    | AMode mode :: args ->
      (match Mode_arg.iter_result mode ~f:(fun var -> call_held ~bound var) with
       | Ok () -> iter_args ~guarded ~bound args
       | Error _ as error -> error)
  and iter_vars ~guarded ~bound vars =
    match vars with
    | [] -> Ok ()
    | var :: vars ->
      (match if Set.mem bound.ty var.id then Ok () else (f.ty ~guarded) var with
       | Ok () -> iter_vars ~guarded ~bound vars
       | Error _ as error -> error)
  and iter_tys ~guarded ~bound tys =
    match tys with
    | [] -> Ok ()
    | ty :: tys ->
      (match iter_ty ~guarded ~bound ty with
       | Ok () -> iter_tys ~guarded ~bound tys
       | Error _ as error -> error)
  and iter_row ~guarded ~(bound : Bound_params.t) row =
    match row with
    | REmpty -> Ok ()
    | RExtend (_, presence, assigned, mode, ty, rest) ->
      (match iter_presence ~guarded presence with
       | Error _ as error -> error
       | Ok () ->
         (match iter_presence ~guarded assigned with
          | Error _ as error -> error
          | Ok () ->
            (match
               match mode with
               | None -> Ok ()
               | Some mode ->
                 Entry_modes.iter_result mode ~f:(fun var ->
                   call_mode ~bound var)
             with
             | Error _ as error -> error
             | Ok () ->
               (match iter_ty ~guarded ~bound ty with
                | Ok () -> iter_row ~guarded ~bound rest
                | Error _ as error -> error))))
    | RVar ({ state = Link target; _ } as var) ->
      if Visited.enter_link visited ~id:var.id ~guarded
      then iter_row ~guarded ~bound target
      else Ok ()
    | RVar var ->
      if Set.mem bound.row var.id then Ok () else (f.row ~guarded) var
  and iter_presence ~guarded presence =
    match canonical_presence presence with
    | Present | Absent -> Ok ()
    | PVar var -> (f.presence ~guarded) var
  in
  match start with
  | Ty ty -> iter_ty ~guarded:false ~bound:Bound_params.empty ty [@nontail]
  | Row row -> iter_row ~guarded:false ~bound:Bound_params.empty row [@nontail]
;;

let iter_ty f ty =
  iterate f ~held:(fun var -> f.mode var) (stack_ Iter_start.Ty ty) [@nontail]
;;

let iter_row f row =
  iterate f ~held:(fun var -> f.mode var) (stack_ Iter_start.Row row) [@nontail]
;;

let ty_vars ty =
  let seen = Int.Hash_set.create () in
  let vars = Queue.create () in
  let (_ : (unit, Nothing.t) Result.t) =
    iter_ty
      { ty =
          (fun ~guarded:_ (var : (ty, Nothing.t) Var.t) ->
            if not (Hash_set.mem seen var.id)
            then (
              Hash_set.add seen var.id;
              Queue.enqueue vars var);
            Ok ())
      ; row = (fun ~guarded:_ _ -> Ok ())
      ; presence = (fun ~guarded:_ _ -> Ok ())
      ; mode = (fun _ -> Ok ())
      }
      ty
  in
  Queue.to_list vars
;;

let iter_scoped_paths ~f (local_ (start : Iter_start.t)) =
  let visited = stack_ { Visited.unremembered = 64; table = Null } in
  let rec iter_ty ty =
    match ty with
    | TVar ({ state = Link target; _ } as var) ->
      if Visited.enter_link visited ~id:var.id ~guarded:true
      then (
        match frontier var with
        | Some _ -> Ok ()
        | None -> iter_ty target)
      else Ok ()
    | TVar _ -> Ok ()
    | TCon (cn, args) ->
      (match f (Canonical_name.path cn) with
       | Error _ as err -> err
       | Ok () -> iter_args args)
    | TArrow (ty1, ty2, _) ->
      (match iter_ty ty1 with
       | Ok () -> iter_ty ty2
       | Error _ as err -> err)
    | TTuple tys -> iter_tys tys
    | TCoroutine { arg; yield; ret; frame; modes = _ } ->
      iter_tys [ arg; yield; ret; frame ]
    | TFrame { id = _; args } -> iter_tys args
    | TCode { inner; context; mode = _ } ->
      (match iter_ty inner with
       | Ok () -> iter_row context
       | Error _ as err -> err)
    | TRecord { id; row } | TVariant { id; row } ->
      if Visited.enter_node visited id then iter_row row else Ok ()
    | TPackage pkg ->
      iter_package_sig_result
        ~on_path:f
        ~on_ty:(fun () ty -> iter_ty ty)
        ~extend_params:(fun () _ -> ())
        ()
        pkg [@nontail]
    | TImplicit { param; body } ->
      let check_opt_cn = function
        | None -> Ok ()
        | Some cn -> f (Canonical_name.path cn)
      in
      let rec check_cns = function
        | [] -> Ok ()
        | cn :: rest ->
          (match f (Canonical_name.path cn) with
           | Ok () -> check_cns rest
           | Error _ as err -> err)
      in
      let rec check_with_types = function
        | [] -> Ok ()
        | w :: rest ->
          (match iter_args w.params with
           | Error _ as err -> err
           | Ok () ->
             (match iter_ty w.rhs with
              | Ok () -> check_with_types rest
              | Error _ as err -> err))
      in
      let rec check_sig_types = function
        | [] -> Ok ()
        | (_, None) :: rest -> check_sig_types rest
        | (_, Some t) :: rest ->
          (match iter_ty t with
           | Ok () -> check_sig_types rest
           | Error _ as err -> err)
      in
      (match check_opt_cn param.sig_name with
       | Error _ as err -> err
       | Ok () ->
         (match check_cns (Set.to_list param.named_sigs) with
          | Error _ as err -> err
          | Ok () ->
            (match check_with_types param.with_types with
             | Error _ as err -> err
             | Ok () ->
               (match check_sig_types param.sig_types with
                | Error _ as err -> err
                | Ok () ->
                  (match param.inline_sig with
                   | None -> iter_ty body
                   | Some pkg ->
                     (match
                        iter_package_sig_result
                          ~on_path:f
                          ~on_ty:(fun () ty -> iter_ty ty)
                          ~extend_params:(fun () _ -> ())
                          ()
                          pkg
                      with
                      | Ok () -> iter_ty body
                      | Error _ as err -> err))))))
  and iter_args = function
    | [] -> Ok ()
    | ATy ty :: rest ->
      (match iter_ty ty with
       | Ok () -> iter_args rest
       | Error _ as err -> err)
    | ARow row :: rest ->
      (match iter_row row with
       | Ok () -> iter_args rest
       | Error _ as err -> err)
    | AMode _ :: rest -> iter_args rest
  and iter_tys = function
    | [] -> Ok ()
    | ty :: rest ->
      (match iter_ty ty with
       | Ok () -> iter_tys rest
       | Error _ as err -> err)
  and iter_row row =
    match row with
    | REmpty -> Ok ()
    | RExtend (_, presence, _, _, ty, rest) ->
      (match canonical_presence presence with
       | Absent -> iter_row rest
       | Present | PVar _ ->
         (match iter_ty ty with
          | Ok () -> iter_row rest
          | Error _ as err -> err))
    | RVar ({ state = Link target; _ } as var) ->
      if Visited.enter_link visited ~id:var.id ~guarded:true
      then iter_row target
      else Ok ()
    | RVar _ -> Ok ()
  in
  match start with
  | Ty ty -> iter_ty ty [@nontail]
  | Row row -> iter_row row [@nontail]
;;

let iter_scoped_paths_ty ty ~f =
  iter_scoped_paths ~f (stack_ Iter_start.Ty ty) [@nontail]
;;

let iter_scoped_paths_row row ~f =
  iter_scoped_paths ~f (stack_ Iter_start.Row row) [@nontail]
;;

let iter_cons_ty ty ~f =
  let visited = stack_ { Visited.unremembered = 64; table = Null } in
  let rec iter_ty ty =
    match ty with
    | TVar ({ state = Link target; _ } as var) ->
      if Visited.enter_link visited ~id:var.id ~guarded:true
      then iter_ty target
      else Ok ()
    | TVar _ -> Ok ()
    | TCon (cn, args) ->
      (match f cn with
       | Error _ as err -> err
       | Ok () -> iter_args args)
    | TArrow (ty1, ty2, _) ->
      (match iter_ty ty1 with
       | Ok () -> iter_ty ty2
       | Error _ as err -> err)
    | TTuple tys -> iter_tys tys
    | TCoroutine { arg; yield; ret; frame; modes = _ } ->
      iter_tys [ arg; yield; ret; frame ]
    | TFrame { id = _; args } -> iter_tys args
    | TCode { inner; context; mode = _ } ->
      (match iter_ty inner with
       | Ok () -> iter_row context
       | Error _ as err -> err)
    | TRecord { id; row } | TVariant { id; row } ->
      if Visited.enter_node visited id then iter_row row else Ok ()
    | TPackage pkg ->
      iter_package_sig_result
        ~on_path:(fun _ -> Ok ())
        ~on_ty:(fun () ty -> iter_ty ty)
        ~extend_params:(fun () _ -> ())
        ()
        pkg [@nontail]
    | TImplicit { param; body } ->
      let rec check_with_types = function
        | [] -> Ok ()
        | w :: rest ->
          (match iter_args w.params with
           | Error _ as err -> err
           | Ok () ->
             (match iter_ty w.rhs with
              | Ok () -> check_with_types rest
              | Error _ as err -> err))
      in
      let rec check_sig_types = function
        | [] -> Ok ()
        | (_, None) :: rest -> check_sig_types rest
        | (_, Some t) :: rest ->
          (match iter_ty t with
           | Ok () -> check_sig_types rest
           | Error _ as err -> err)
      in
      (match check_with_types param.with_types with
       | Error _ as err -> err
       | Ok () ->
         (match check_sig_types param.sig_types with
          | Error _ as err -> err
          | Ok () ->
            (match param.inline_sig with
             | None -> iter_ty body
             | Some pkg ->
               (match
                  iter_package_sig_result
                    ~on_path:(fun _ -> Ok ())
                    ~on_ty:(fun () ty -> iter_ty ty)
                    ~extend_params:(fun () _ -> ())
                    ()
                    pkg
                with
                | Ok () -> iter_ty body
                | Error _ as err -> err))))
  and iter_args = function
    | [] -> Ok ()
    | ATy ty :: rest ->
      (match iter_ty ty with
       | Ok () -> iter_args rest
       | Error _ as err -> err)
    | ARow row :: rest ->
      (match iter_row row with
       | Ok () -> iter_args rest
       | Error _ as err -> err)
    | AMode _ :: rest -> iter_args rest
  and iter_tys = function
    | [] -> Ok ()
    | ty :: rest ->
      (match iter_ty ty with
       | Ok () -> iter_tys rest
       | Error _ as err -> err)
  and iter_row row =
    match row with
    | REmpty -> Ok ()
    | RExtend (_, presence, _, _, ty, rest) ->
      (match canonical_presence presence with
       | Absent -> iter_row rest
       | Present | PVar _ ->
         (match iter_ty ty with
          | Ok () -> iter_row rest
          | Error _ as err -> err))
    | RVar ({ state = Link target; _ } as var) ->
      if Visited.enter_link visited ~id:var.id ~guarded:true
      then iter_row target
      else Ok ()
    | RVar _ -> Ok ()
  in
  iter_ty ty [@nontail]
;;

let has_weak_variable ty =
  let visited = stack_ { Visited.unremembered = 64; table = Null } in
  let rec has_ty ty =
    match ty with
    | TVar ({ state = Link target; _ } as var) ->
      Visited.enter_link visited ~id:var.id ~guarded:true && has_ty target
    | TVar { state = Unbound _; _ } -> true
    | TVar { state = Generic; _ } -> false
    | TCon (_, args) -> List.exists args ~f:has_arg
    | TArrow (ty1, ty2, _) -> has_ty ty1 || has_ty ty2
    | TTuple tys -> List.exists tys ~f:has_ty
    | TCoroutine { arg; yield; ret; frame; modes = _ } ->
      List.exists [ arg; yield; ret; frame ] ~f:has_ty
    | TFrame { id = _; args } -> List.exists args ~f:has_ty
    | TCode { inner; context; mode = _ } -> has_ty inner || has_row context
    | TRecord { id; row } | TVariant { id; row } ->
      Visited.enter_node visited id && has_row row
    | TPackage pkg -> exists_package_sig ~on_ty:has_ty pkg [@nontail]
    | TImplicit { param; body } ->
      List.exists param.with_types ~f:(fun w -> has_ty w.rhs)
      || List.exists param.sig_types ~f:(fun (_, t) ->
        Option.exists t ~f:has_ty)
      || Option.exists param.inline_sig ~f:(exists_package_sig ~on_ty:has_ty)
      || has_ty body
  and has_arg = function
    | ATy ty -> has_ty ty
    | ARow row -> has_row row
    | AMode _ -> false
  and has_row row =
    match row with
    | REmpty -> false
    | RExtend (_, presence, _assigned, _mode, ty, rest) ->
      (match canonical_presence presence with
       | PVar { state = Unbound _; _ } -> true
       | Absent -> has_row rest
       | PVar _ | Present -> has_ty ty || has_row rest)
    | RVar ({ state = Link target; _ } as var) ->
      Visited.enter_link visited ~id:var.id ~guarded:true && has_row target
    | RVar { state = Unbound _; _ } -> true
    | RVar { state = Generic; _ } -> false
  in
  has_ty ty [@nontail]
;;

let contains_error ty =
  let visited = stack_ { Visited.unremembered = 64; table = Null } in
  let rec has_ty ty =
    match ty with
    | TVar ({ state = Link target; _ } as var) ->
      Visited.enter_link visited ~id:var.id ~guarded:true && has_ty target
    | TVar _ -> false
    | TCon (name, args) ->
      Canonical_name.equal name error_name || List.exists args ~f:has_arg
    | TArrow (ty1, ty2, _) -> has_ty ty1 || has_ty ty2
    | TTuple tys -> List.exists tys ~f:has_ty
    | TCoroutine { arg; yield; ret; frame; modes = _ } ->
      List.exists [ arg; yield; ret; frame ] ~f:has_ty
    | TFrame { id = _; args } -> List.exists args ~f:has_ty
    | TCode { inner; context; mode = _ } -> has_ty inner || has_row context
    | TRecord { id; row } | TVariant { id; row } ->
      Visited.enter_node visited id && has_row row
    | TPackage pkg -> exists_package_sig ~on_ty:has_ty pkg [@nontail]
    | TImplicit { param; body } ->
      List.exists param.with_types ~f:(fun w -> has_ty w.rhs)
      || List.exists param.sig_types ~f:(fun (_, t) ->
        Option.exists t ~f:has_ty)
      || Option.exists param.inline_sig ~f:(exists_package_sig ~on_ty:has_ty)
      || has_ty body
  and has_arg = function
    | ATy ty -> has_ty ty
    | ARow row -> has_row row
    | AMode _ -> false
  and has_row row =
    match row with
    | REmpty -> false
    | RExtend (_, presence, _, _, ty, rest) ->
      (match canonical_presence presence with
       | Absent -> has_row rest
       | Present | PVar _ -> has_ty ty || has_row rest)
    | RVar ({ state = Link target; _ } as var) ->
      Visited.enter_link visited ~id:var.id ~guarded:true && has_row target
    | RVar _ -> false
  in
  has_ty ty [@nontail]
;;

module Mapper = struct
  type t =
    { ty : (ty, Nothing.t) Var.t -> ty
    ; row : (row, bound) Var.t -> row
    ; presence : (presence, presence_bound) Var.t -> presence
    ; keeps : 'a 'bound. ('a, 'bound) Var.t -> bool
    ; id : unit -> Id.t
    ; mode : Mode.Var.t -> Mode.Var.t
    }
end

(* Whether what a [Link], record or variant points to has a variable not
   satisfying [keeps], computed once for each. Those of a strongly connected
   component (found as by Tarjan's algorithm) reach each other, so share the
   answer. *)
module Changes = struct
  module Visiting = struct
    type t =
      { index : int
      ; mutable changes : bool
      }
  end

  module State = struct
    type t =
      | Visiting of Visiting.t
      | Visited of bool
  end

  type t =
    { keeps : 'a 'bound. ('a, 'bound) Var.t -> bool
    ; mode : Mode.Var.t -> Mode.Var.t
    ; fixes : Mode.Var.t -> bool
    ; renames : bool
    ; renamed : Canonical_name.t -> bool
    ; tys : State.t Int.Table.t
    ; rows : State.t Int.Table.t
    ; nodes : State.t Int.Table.t
    ; stack : (State.t Int.Table.t * Id.t * Visiting.t) Stack.t
    ; mutable next_index : int
    }

  let create (f : Mapper.t) ~fixes ~renamed ~renames =
    { keeps = f.keeps
    ; mode = f.mode
    ; fixes
    ; renames
    ; renamed
    ; tys = Int.Table.create ()
    ; rows = Int.Table.create ()
    ; nodes = Int.Table.create ()
    ; stack = Stack.create ()
    ; next_index = 0
    }
  ;;

  (* Whether there are changes, and the lowest index of a vertex still being
     visited reached. *)
  let none = false, Int.max_value

  let both (changes1, low1) (changes2, low2) =
    changes1 || changes2, min low1 low2
  ;;

  let var t var = t.keeps var |> not, Int.max_value

  let mode_changes t ~(bound : Bound_params.t) var =
    (not (Set.mem bound.mode (Mode.Var.id var)))
    && ((not (phys_equal (t.mode var) var)) || t.fixes var)
  ;;

  let vertex t table id ~target =
    match Hashtbl.find table id with
    | Some (State.Visited changes) -> changes, Int.max_value
    | Some (Visiting { index; _ }) -> false, index
    | None ->
      let index = t.next_index in
      t.next_index <- index + 1;
      let visiting = { Visiting.index; changes = false } in
      Hashtbl.set table ~key:id ~data:(Visiting visiting);
      Stack.push t.stack (table, id, visiting);
      let changes, low = target () in
      visiting.changes <- changes;
      if low < index
      then changes, low
      else (
        let rec pop component =
          let ((table', id', _) as entry) = Stack.pop_exn t.stack in
          let component = entry :: component in
          if phys_equal table table' && id = id'
          then component
          else pop component
        in
        let component = pop [] in
        let changes =
          List.exists component ~f:(fun (_, _, visiting) -> visiting.changes)
        in
        List.iter component ~f:(fun (table, id, _) ->
          Hashtbl.set table ~key:id ~data:(Visited changes));
        changes, Int.max_value)
  ;;

  let rec ty t ~(bound : Bound_params.t) ty' =
    Work.incr work;
    match ty' with
    | TVar ({ state = Link target; _ } as var') ->
      (match
         if t.renames || not (Bound_params.is_empty bound)
         then None
         else frontier var'
       with
       | Some vars ->
         List.exists vars ~f:(fun var' -> not (t.keeps var')), Int.max_value
       | None ->
         vertex t t.tys var'.id ~target:(fun () ->
           let abbreviation =
             match var'.abbreviation with
             | Some { name; args } when t.renames -> con t ~bound name args
             | Some _ | None -> none
           in
           both abbreviation (ty t ~bound target)))
    | TVar var' -> if Set.mem bound.ty var'.id then none else var t var'
    | TCon (name, args) -> con t ~bound name args
    | TArrow (ty1, ty2, modes) ->
      let changes =
        Arrow_modes.exists modes ~f:(fun var -> mode_changes t ~bound var)
      in
      both (changes, Int.max_value) (both (ty t ~bound ty1) (ty t ~bound ty2))
    | TTuple tys ->
      List.fold tys ~init:none ~f:(fun acc ty' -> both acc (ty t ~bound ty'))
    | TCoroutine { arg; yield; ret; frame; modes } ->
      let changes =
        Coroutine_modes.exists modes ~f:(fun var -> mode_changes t ~bound var)
      in
      List.fold
        [ arg; yield; ret; frame ]
        ~init:(changes, Int.max_value)
        ~f:(fun acc ty' -> both acc (ty t ~bound ty'))
    | TFrame { id = _; args } ->
      List.fold args ~init:none ~f:(fun acc ty' -> both acc (ty t ~bound ty'))
    | TCode { inner; context; mode } ->
      let changes =
        Arrow_modes.exists_side mode ~f:(fun var -> mode_changes t ~bound var)
      in
      both
        (changes, Int.max_value)
        (both (ty t ~bound inner) (row t ~bound context))
    | TRecord { id; row = row' } | TVariant { id; row = row' } ->
      vertex t t.nodes id ~target:(fun () -> row t ~bound row')
    | TPackage pkg ->
      fold_package_sig
        ~init:none
        ~combine:both
        ~on_ty:(fun bound ty' -> ty t ~bound ty')
        ~extend_params:Bound_params.extend
        bound
        pkg
    | TImplicit { param; body } ->
      let acc =
        List.fold param.with_types ~init:none ~f:(fun acc w ->
          let bound' = Bound_params.extend bound w.params in
          both acc (ty t ~bound:bound' w.rhs))
      in
      let acc =
        List.fold param.sig_types ~init:acc ~f:(fun acc (_, st) ->
          match st with
          | None -> acc
          | Some st -> both acc (ty t ~bound st))
      in
      let acc =
        match param.inline_sig with
        | None -> acc
        | Some pkg ->
          both
            acc
            (fold_package_sig
               ~init:none
               ~combine:both
               ~on_ty:(fun bound ty' -> ty t ~bound ty')
               ~extend_params:Bound_params.extend
               bound
               pkg)
      in
      both acc (ty t ~bound body)

  and con t ~bound name args =
    List.fold
      args
      ~init:(t.renamed name, Int.max_value)
      ~f:(fun acc -> function
        | ATy ty' -> both acc (ty t ~bound ty')
        | ARow row' -> both acc (row t ~bound row')
        | AMode mode ->
          both
            acc
            ( Mode_arg.exists mode ~f:(fun var -> mode_changes t ~bound var)
            , Int.max_value ))

  and row t ~(bound : Bound_params.t) row' =
    match row' with
    | REmpty -> none
    | RExtend (_, presence, assigned, mode, ty', rest) ->
      let presence_var presence =
        match canonical_presence presence with
        | Present | Absent -> none
        | PVar var' -> var t var'
      in
      let mode_changes =
        match mode with
        | None -> false
        | Some mode ->
          Entry_modes.exists mode ~f:(fun var -> mode_changes t ~bound var)
      in
      both
        (mode_changes, Int.max_value)
        (both
           (both (presence_var presence) (presence_var assigned))
           (both (ty t ~bound ty') (row t ~bound rest)))
    | RVar ({ state = Link target; _ } as var') ->
      vertex t t.rows var'.id ~target:(fun () -> row t ~bound target)
    | RVar var' -> if Set.mem bound.row var'.id then none else var t var'
  ;;
end

(* A record or variant copied, or being copied if there is no [result] yet:
   reaching it again then gives a [knot], linked to the result once known. *)
module Copy = struct
  type t =
    { mutable result : ty option
    ; mutable knot : (ty, Nothing.t) Var.t option
    }

  let memo table id ~new_id ~f =
    match Hashtbl.find table id with
    | Some { result = Some result; knot = _ } -> result
    | Some copy ->
      let knot =
        match copy.knot with
        | Some knot -> knot
        | None ->
          let knot = Var.create (new_id ()) Generic in
          copy.knot <- Some knot;
          knot
      in
      TVar knot
    | None ->
      let copy = { result = None; knot = None } in
      Hashtbl.set table ~key:id ~data:copy;
      let result = f () in
      copy.result <- Some result;
      Option.iter copy.knot ~f:(fun knot -> Var.set_state knot (Link result));
      result
  ;;
end

let mapper ?rename ?(fix = fun _ -> None) (f : Mapper.t) =
  let renames = Option.is_some rename in
  let rename, con =
    match rename with
    | Some (rename, con) -> rename, con
    | None -> (fun _ -> None), fun name args -> TCon (name, args)
  in
  let tys = Int.Table.create () in
  let rows = Int.Table.create () in
  let nodes = Int.Table.create () in
  let changes =
    Changes.create
      f
      ~fixes:(fun var -> Option.is_some (fix var))
      ~renamed:(fun name -> Option.is_some (rename name))
      ~renames
  in
  let map_mode ~(bound : Bound_params.t) var =
    if Set.mem bound.mode (Mode.Var.id var) then var else f.mode var
  in
  let fix_for ~(bound : Bound_params.t) var =
    if Set.mem bound.mode (Mode.Var.id var) then None else fix var
  in
  let fix_side ~bound side = Arrow_modes.Side.fix side ~fix:(fix_for ~bound) in
  let fix_modes ~bound (modes : Arrow_modes.t) =
    let arg = fix_side ~bound modes.arg in
    let res = fix_side ~bound modes.res in
    let curry = fix_side ~bound modes.curry in
    if phys_equal arg modes.arg
       && phys_equal res modes.res
       && phys_equal curry modes.curry
    then modes
    else { Arrow_modes.arg; res; curry }
  in
  let fix_mode_arg ~bound mode = Mode_arg.fix mode ~fix:(fix_for ~bound) in
  let fix_entry_modes ~bound ({ read; write } as modes : Entry_modes.t) =
    let read' = fix_side ~bound read in
    let write' = fix_side ~bound write in
    if phys_equal read read' && phys_equal write write'
    then modes
    else Entry_modes.create ~read:read' ~write:write'
  in
  (* A changed [Link] is copied to a new [Link], created before its target is
     copied, so the copy shares through it, and closes cycles. *)
  let link table (var : _ Var.t) ~unchanged ~changes ~wrap ~map_target =
    match Hashtbl.find table var.id with
    | Some copy -> copy
    | None when not changes ->
      Hashtbl.set table ~key:var.id ~data:unchanged;
      unchanged
    | None ->
      let var' = Var.create (f.id ()) Generic in
      let copy = wrap var' in
      Hashtbl.set table ~key:var.id ~data:copy;
      Var.set_state var' (Link (map_target ()));
      copy
  in
  (* Unchanged parts are kept as they are. *)
  let rec map_ty ~(bound : Bound_params.t) ty =
    Work.incr work;
    match ty with
    | TVar ({ state = Link target; _ } as var) ->
      let copy =
        link
          tys
          var
          ~unchanged:ty
          ~changes:(fst (Changes.ty changes ~bound ty))
          ~wrap:(fun var -> TVar var)
          ~map_target:(fun () -> map_ty ~bound target)
      in
      (match var.abbreviation, copy with
       | Some { name; args }, TVar ({ abbreviation = None; _ } as var')
         when not (phys_equal var var') ->
         var'.abbreviation
         <- Some
              { name = Option.value (rename name) ~default:name
              ; args = List.map args ~f:(map_arg ~bound)
              }
       | _ -> ());
      copy
    | TVar var ->
      if Set.mem bound.ty var.id || f.keeps var then ty else f.ty var
    | TCon (name, args) ->
      let args' = List.map args ~f:(map_arg ~bound) in
      (match rename name with
       | Some name -> con name args'
       | None ->
         if List.for_all2_exn args args' ~f:phys_equal
         then ty
         else TCon (name, args'))
    | TArrow (ty1, ty2, modes) ->
      let ty1' = map_ty ~bound ty1 in
      let ty2' = map_ty ~bound ty2 in
      let modes' =
        fix_modes ~bound (Arrow_modes.map modes ~f:(map_mode ~bound))
      in
      if phys_equal ty1 ty1' && phys_equal ty2 ty2' && phys_equal modes modes'
      then ty
      else TArrow (ty1', ty2', modes')
    | TTuple tys ->
      let tys' = List.map tys ~f:(map_ty ~bound) in
      if List.for_all2_exn tys tys' ~f:phys_equal then ty else TTuple tys'
    | TCoroutine _ | TFrame _ ->
      map_coroutine_children ty ~f:(map_ty ~bound) ~modes:(fun modes ->
        Coroutine_modes.fix
          (Coroutine_modes.map modes ~f:(map_mode ~bound))
          ~fix:(fix_for ~bound))
    | TCode { inner; context; mode } ->
      let inner' = map_ty ~bound inner in
      let context' = map_row ~bound context in
      let mode' =
        fix_side ~bound (Arrow_modes.map_side mode ~f:(map_mode ~bound))
      in
      if phys_equal inner inner'
         && phys_equal context context'
         && phys_equal mode mode'
      then ty
      else TCode { inner = inner'; context = context'; mode = mode' }
    | TRecord { id; row } | TVariant { id; row } ->
      Copy.memo nodes id ~new_id:f.id ~f:(fun () ->
        if not (fst (Changes.ty changes ~bound ty))
        then ty
        else (
          let row = map_row ~bound row in
          match ty with
          | TRecord _ -> TRecord { id = f.id (); row }
          | _ -> TVariant { id = f.id (); row }))
    | TPackage pkg ->
      let pkg' =
        map_package_sig_preserving
          ~on_ty:(fun bound ty -> map_ty ~bound ty)
          ~extend_params:Bound_params.extend
          bound
          pkg
      in
      if phys_equal pkg pkg' then ty else TPackage pkg'
    | TImplicit { param; body } ->
      let with_types' =
        List.map param.with_types ~f:(fun w ->
          let bound' = Bound_params.extend bound w.params in
          let rhs' = map_ty ~bound:bound' w.rhs in
          if phys_equal rhs' w.rhs then w else { w with rhs = rhs' })
      in
      let sig_types' =
        List.map param.sig_types ~f:(fun ((n, st) as entry) ->
          match st with
          | None -> entry
          | Some t ->
            let t' = map_ty ~bound t in
            if phys_equal t' t then entry else n, Some t')
      in
      let inline_sig' =
        match param.inline_sig with
        | None -> None
        | Some pkg ->
          let pkg' =
            map_package_sig_preserving
              ~on_ty:(fun bound ty -> map_ty ~bound ty)
              ~extend_params:Bound_params.extend
              bound
              pkg
          in
          if phys_equal pkg' pkg then param.inline_sig else Some pkg'
      in
      let body' = map_ty ~bound body in
      if List.for_all2_exn param.with_types with_types' ~f:phys_equal
         && List.for_all2_exn param.sig_types sig_types' ~f:phys_equal
         && phys_equal inline_sig' param.inline_sig
         && phys_equal body' body
      then ty
      else
        TImplicit
          { param =
              { param with
                with_types = with_types'
              ; sig_types = sig_types'
              ; inline_sig = inline_sig'
              }
          ; body = body'
          }
  and map_arg ~bound arg =
    match arg with
    | ATy ty ->
      let ty' = map_ty ~bound ty in
      if phys_equal ty ty' then arg else ATy ty'
    | ARow row ->
      let row' = map_row ~bound row in
      if phys_equal row row' then arg else ARow row'
    | AMode mode ->
      let mode' =
        fix_mode_arg ~bound (Mode_arg.map mode ~f:(map_mode ~bound))
      in
      if phys_equal mode mode' then arg else AMode mode'
  and map_row ~(bound : Bound_params.t) row =
    match row with
    | REmpty -> row
    | RExtend (name, presence, assigned, mode, ty, rest) ->
      let presence' = map_presence presence in
      let assigned' = map_presence assigned in
      let mode' =
        match mode with
        | None -> mode
        | Some entry_modes ->
          let entry_modes' =
            fix_entry_modes
              ~bound
              (Entry_modes.map entry_modes ~f:(map_mode ~bound))
          in
          if phys_equal entry_modes entry_modes'
          then mode
          else Some entry_modes'
      in
      let ty' = map_ty ~bound ty in
      let rest' = map_row ~bound rest in
      if phys_equal presence presence'
         && phys_equal assigned assigned'
         && phys_equal mode mode'
         && phys_equal ty ty'
         && phys_equal rest rest'
      then row
      else RExtend (name, presence', assigned', mode', ty', rest')
    | RVar ({ state = Link target; _ } as var) ->
      link
        rows
        var
        ~unchanged:row
        ~changes:(fst (Changes.row changes ~bound row))
        ~wrap:(fun var -> RVar var)
        ~map_target:(fun () -> map_row ~bound target)
    | RVar var ->
      if Set.mem bound.row var.id || f.keeps var then row else f.row var
  and map_presence presence =
    match canonical_presence presence with
    | Present | Absent -> presence
    | PVar var -> if f.keeps var then presence else f.presence var
  in
  map_ty ~bound:Bound_params.empty, map_row ~bound:Bound_params.empty
;;

let map_ty f ty = fst (mapper f) ty
let map_row f row = snd (mapper f) row

let fix_modes ty ~fix ~id =
  fst
    (mapper
       ~fix
       { ty = (fun var -> TVar var)
       ; row = (fun var -> RVar var)
       ; presence = (fun var -> PVar var)
       ; keeps = (fun _ -> true)
       ; id
       ; mode = Fn.id
       })
    ty
;;

let rename_cons ty ~rename ~con ~id =
  fst
    (mapper
       ~rename:(rename, con)
       { ty = (fun var -> TVar var)
       ; row = (fun var -> RVar var)
       ; presence = (fun var -> PVar var)
       ; keeps = (fun _ -> true)
       ; id
       ; mode = Fn.id
       })
    ty
;;

let rewrite
  ty
  ~id:fresh_id
  ~needs_rewrite
  ~rewrite_con
  ~needs_frame_rewrite
  ~rewrite_frame
  =
  let scan_ty_seen = Int.Hash_set.create () in
  let scan_row_seen = Int.Hash_set.create () in
  let scan_node_seen = Int.Hash_set.create () in
  let rec scan_ty (ty : ty) =
    match ty with
    | TVar { state = Link target; id; _ } ->
      if Hash_set.mem scan_ty_seen id
      then false
      else (
        Hash_set.add scan_ty_seen id;
        scan_ty target)
    | TVar { state = Unbound _ | Generic; _ } -> false
    | TCon (name, args) -> needs_rewrite name || List.exists args ~f:scan_arg
    | TArrow (a, r, _) -> scan_ty a || scan_ty r
    | TTuple ts -> List.exists ts ~f:scan_ty
    | TCoroutine { arg; yield; ret; frame; modes = _ } ->
      List.exists [ arg; yield; ret; frame ] ~f:scan_ty
    | TFrame { id; args } ->
      needs_frame_rewrite id || List.exists args ~f:scan_ty
    | TCode { inner; context; mode = _ } -> scan_ty inner || scan_row context
    | TRecord { id; row } | TVariant { id; row } ->
      if Hash_set.mem scan_node_seen id
      then false
      else (
        Hash_set.add scan_node_seen id;
        scan_row row)
    | TPackage pkg -> exists_package_sig ~on_ty:scan_ty pkg
    | TImplicit { param; body } ->
      List.exists param.with_types ~f:(fun w -> scan_ty w.rhs)
      || List.exists param.sig_types ~f:(fun (_, t) ->
        Option.exists t ~f:scan_ty)
      || Option.exists param.inline_sig ~f:(exists_package_sig ~on_ty:scan_ty)
      || scan_ty body
  and scan_arg : arg -> bool = function
    | ATy t -> scan_ty t
    | ARow r -> scan_row r
    | AMode _ -> false
  and scan_row (row : row) =
    match row with
    | REmpty | RVar { state = Unbound _ | Generic; _ } -> false
    | RVar { state = Link target; id; _ } ->
      if Hash_set.mem scan_row_seen id
      then false
      else (
        Hash_set.add scan_row_seen id;
        scan_row target)
    | RExtend (_, _, _, _, t, rest) -> scan_ty t || scan_row rest
  in
  let scan_from_ty target =
    Hash_set.clear scan_ty_seen;
    Hash_set.clear scan_row_seen;
    Hash_set.clear scan_node_seen;
    scan_ty target
  in
  let scan_from_row target =
    Hash_set.clear scan_ty_seen;
    Hash_set.clear scan_row_seen;
    Hash_set.clear scan_node_seen;
    scan_row target
  in
  if not (scan_from_ty ty)
  then ty
  else (
    let visited_ty = Int.Table.create () in
    let visited_row = Int.Table.create () in
    let visited_node = Int.Table.create () in
    let nullary_cache = Canonical_name.Table.create () in
    let any_change = ref false in
    let rec go_ty ~expanding (ty : ty) : ty =
      match ty with
      | TVar { state = Link target; id; _ } ->
        (match Hashtbl.find visited_ty id with
         | Some res -> res
         | None ->
           if not (scan_from_ty target)
           then (
             Hashtbl.set visited_ty ~key:id ~data:ty;
             ty)
           else (
             let knot_var = Var.create (fresh_id ()) Generic in
             let knot = TVar knot_var in
             Hashtbl.set visited_ty ~key:id ~data:knot;
             let target' = go_ty ~expanding target in
             let res = if phys_equal target' target then ty else knot in
             Var.set_state
               knot_var
               (Link (if phys_equal target' target then ty else target'));
             if Set.is_empty expanding
             then Hashtbl.set visited_ty ~key:id ~data:res
             else Hashtbl.remove visited_ty id;
             res))
      | TVar { state = Unbound _ | Generic; _ } -> ty
      | TCon (name, args) ->
        (match args with
         | [] when Set.is_empty expanding ->
           (match Hashtbl.find nullary_cache name with
            | Some cached -> cached
            | None ->
              let res = rewrite_tcon ~expanding ty name [] false in
              Hashtbl.set nullary_cache ~key:name ~data:res;
              res)
         | _ ->
           let args' = List.map args ~f:(go_arg ~expanding) in
           let args_changed =
             List.exists2_exn args args' ~f:(fun a b -> not (phys_equal a b))
           in
           rewrite_tcon ~expanding ty name args' args_changed)
      | TArrow (a, r, m) ->
        let a' = go_ty ~expanding a in
        let r' = if phys_equal r a then a' else go_ty ~expanding r in
        if phys_equal a' a && phys_equal r' r then ty else TArrow (a', r', m)
      | TTuple ts ->
        let rec map_dedup seen = function
          | [] -> []
          | x :: xs ->
            let y =
              match List.find seen ~f:(fun (k, _) -> phys_equal k x) with
              | Some (_, y) -> y
              | None -> go_ty ~expanding x
            in
            y :: map_dedup ((x, y) :: seen) xs
        in
        let ts' = map_dedup [] ts in
        if List.for_all2_exn ts ts' ~f:phys_equal then ty else TTuple ts'
      | TFrame { id; args } when needs_frame_rewrite id ->
        any_change := true;
        rewrite_frame id (List.map args ~f:(go_ty ~expanding))
      | TCoroutine _ | TFrame _ ->
        map_coroutine_children ty ~f:(go_ty ~expanding)
      | TCode { inner; context; mode } ->
        let inner' = go_ty ~expanding inner in
        let context' = go_row ~expanding context in
        if phys_equal inner' inner && phys_equal context' context
        then ty
        else TCode { inner = inner'; context = context'; mode }
      | TRecord { id; row } ->
        go_node ~expanding ty id row ~make:(fun id row -> TRecord { id; row })
      | TVariant { id; row } ->
        go_node ~expanding ty id row ~make:(fun id row -> TVariant { id; row })
      | TPackage pkg ->
        let pkg' =
          map_package_sig_preserving
            ~on_ty:(fun () t -> go_ty ~expanding t)
            ~extend_params:(fun () _ -> ())
            ()
            pkg
        in
        if phys_equal pkg' pkg then ty else TPackage pkg'
      | TImplicit { param; body } ->
        let with_types' =
          List.map param.with_types ~f:(fun w ->
            let rhs' = go_ty ~expanding w.rhs in
            if phys_equal rhs' w.rhs then w else { w with rhs = rhs' })
        in
        let sig_types' =
          List.map param.sig_types ~f:(fun ((n, st) as entry) ->
            match st with
            | None -> entry
            | Some t ->
              let t' = go_ty ~expanding t in
              if phys_equal t' t then entry else n, Some t')
        in
        let inline_sig' =
          match param.inline_sig with
          | None -> None
          | Some pkg ->
            let pkg' =
              map_package_sig_preserving
                ~on_ty:(fun () t -> go_ty ~expanding t)
                ~extend_params:(fun () _ -> ())
                ()
                pkg
            in
            if phys_equal pkg' pkg then param.inline_sig else Some pkg'
        in
        let body' = go_ty ~expanding body in
        if List.for_all2_exn param.with_types with_types' ~f:phys_equal
           && List.for_all2_exn param.sig_types sig_types' ~f:phys_equal
           && phys_equal inline_sig' param.inline_sig
           && phys_equal body' body
        then ty
        else
          TImplicit
            { param =
                { param with
                  with_types = with_types'
                ; sig_types = sig_types'
                ; inline_sig = inline_sig'
                }
            ; body = body'
            }
    and rewrite_tcon ~expanding orig name args' args_changed =
      match rewrite_con ~expanding name args' with
      | `Unchanged -> if args_changed then TCon (name, args') else orig
      | `Replace ty' ->
        any_change := true;
        ty'
      | `Expand (expanded_name, ty') ->
        any_change := true;
        go_ty ~expanding:(Set.add expanding expanded_name) ty'
    and go_node ~expanding orig id row ~make =
      match Hashtbl.find visited_node id with
      | Some res -> res
      | None ->
        if not (scan_from_row row)
        then (
          Hashtbl.set visited_node ~key:id ~data:orig;
          orig)
        else (
          let knot_var = Var.create (fresh_id ()) Generic in
          let knot = TVar knot_var in
          Hashtbl.set visited_node ~key:id ~data:knot;
          let row' = go_row ~expanding row in
          let res =
            if phys_equal row' row then orig else make (fresh_id ()) row'
          in
          Var.set_state knot_var (Link res);
          if Set.is_empty expanding
          then Hashtbl.set visited_node ~key:id ~data:res
          else Hashtbl.remove visited_node id;
          res)
    and go_arg ~expanding (arg : arg) : arg =
      match arg with
      | ATy t ->
        let t' = go_ty ~expanding t in
        if phys_equal t' t then arg else ATy t'
      | ARow r ->
        let r' = go_row ~expanding r in
        if phys_equal r' r then arg else ARow r'
      | AMode _ -> arg
    and go_row ~expanding (row : row) : row =
      match row with
      | REmpty -> row
      | RVar { state = Link target; id; _ } ->
        (match Hashtbl.find visited_row id with
         | Some res -> res
         | None ->
           if not (scan_from_row target)
           then (
             Hashtbl.set visited_row ~key:id ~data:row;
             row)
           else (
             let knot_var = Var.create (fresh_id ()) Generic in
             let knot = RVar knot_var in
             Hashtbl.set visited_row ~key:id ~data:knot;
             let target' = go_row ~expanding target in
             let res = if phys_equal target' target then row else knot in
             Var.set_state
               knot_var
               (Link (if phys_equal target' target then row else target'));
             if Set.is_empty expanding
             then Hashtbl.set visited_row ~key:id ~data:res
             else Hashtbl.remove visited_row id;
             res))
      | RVar { state = Unbound _ | Generic; _ } -> row
      | RExtend (l, p, a, m, t, rest) ->
        let t' = go_ty ~expanding t in
        let rest' = go_row ~expanding rest in
        if phys_equal t' t && phys_equal rest' rest
        then row
        else RExtend (l, p, a, m, t', rest')
    in
    let result = go_ty ~expanding:Canonical_name.Set.empty ty in
    if !any_change then result else ty)
;;

let rewrite_cons ty ~id ~needs_rewrite ~rewrite_con =
  rewrite
    ty
    ~id
    ~needs_rewrite
    ~rewrite_con
    ~needs_frame_rewrite:(fun _ -> false)
    ~rewrite_frame:(fun id args -> TFrame { id; args })
;;

let rewrite_frames ty ~id ~needs_rewrite ~rewrite_frame =
  rewrite
    ty
    ~id
    ~needs_rewrite:(fun _ -> false)
    ~rewrite_con:(fun ~expanding:_ _ _ -> `Unchanged)
    ~needs_frame_rewrite:needs_rewrite
    ~rewrite_frame
;;

let substitute_self_impl ~self ~target ~id:fresh_id =
  let subst_path path = Module_path.substitute_root path ~self ~target in
  let shadows_self (pkg : package_sig) =
    match pkg.self with
    | { root = Self id; segments = [] } -> Int.equal id self
    | _ -> false
  in
  let visited_ty = Int.Table.create () in
  let visited_row = Int.Table.create () in
  let visited_node = Int.Table.create () in
  let rec go_ty (ty : ty) : ty =
    match ty with
    | TVar ({ state = Link target_ty; id; _ } as var) ->
      (match Hashtbl.find visited_ty id with
       | Some res -> res
       | None ->
         let knot_var = Var.create (fresh_id ()) Generic in
         let knot = TVar knot_var in
         Hashtbl.set visited_ty ~key:id ~data:knot;
         let target_ty' = go_ty target_ty in
         let abbrev' =
           match var.abbreviation with
           | None -> None
           | Some { name; args } ->
             let mod_' = subst_path name.module_ in
             let args' = List.map args ~f:go_arg in
             if Module_path.equal mod_' name.module_
                && List.for_all2_exn args args' ~f:phys_equal
             then var.abbreviation
             else
               Some
                 { name = Canonical_name.create mod_' name.name; args = args' }
         in
         let unchanged =
           phys_equal target_ty' target_ty
           && phys_equal abbrev' var.abbreviation
         in
         let res = if unchanged then ty else knot in
         Var.set_state knot_var (Link (if unchanged then ty else target_ty'));
         if not unchanged then knot_var.abbreviation <- abbrev';
         Hashtbl.set visited_ty ~key:id ~data:res;
         res)
    | TVar { state = Unbound _ | Generic; _ } -> ty
    | TCon (cn, args) ->
      let mod_' = subst_path cn.module_ in
      let args' = List.map args ~f:go_arg in
      if Module_path.equal mod_' cn.module_
         && List.for_all2_exn args args' ~f:phys_equal
      then ty
      else TCon (Canonical_name.create mod_' cn.name, args')
    | TArrow (a, r, m) ->
      let a' = go_ty a in
      let r' = if phys_equal r a then a' else go_ty r in
      if phys_equal a' a && phys_equal r' r then ty else TArrow (a', r', m)
    | TCoroutine _ | TFrame _ ->
      map_coroutine_children
        ty
        ~f:go_ty
        ~frame_id:
          (Frame_id.map_value ~f:(fun (value : Canonical_name.t) ->
             let module_' = subst_path value.module_ in
             if Module_path.equal module_' value.module_
             then value
             else Canonical_name.create module_' value.name))
    | TTuple ts ->
      let ts' = List.map ts ~f:go_ty in
      if List.for_all2_exn ts ts' ~f:phys_equal then ty else TTuple ts'
    | TCode { inner; context; mode } ->
      let inner' = go_ty inner in
      let context' = go_row context in
      if phys_equal inner' inner && phys_equal context' context
      then ty
      else TCode { inner = inner'; context = context'; mode }
    | TRecord { id; row } ->
      go_node ty id row ~make:(fun id row -> TRecord { id; row })
    | TVariant { id; row } ->
      go_node ty id row ~make:(fun id row -> TVariant { id; row })
    | TPackage pkg ->
      if shadows_self pkg
      then ty
      else (
        let pkg' = go_package_sig pkg in
        if phys_equal pkg' pkg then ty else TPackage pkg')
    | TImplicit { param; body } ->
      let subst_cn (cn : Canonical_name.t) =
        let m' = subst_path cn.module_ in
        if phys_equal m' cn.module_ && Module_path.equal m' cn.module_
        then cn
        else Canonical_name.create m' cn.name
      in
      let sig_name' = Option.map param.sig_name ~f:subst_cn in
      let named_sigs' =
        Set.map (module Canonical_name) param.named_sigs ~f:subst_cn
      in
      let with_types' =
        List.map param.with_types ~f:(fun w ->
          let rhs' = go_ty w.rhs in
          if phys_equal rhs' w.rhs then w else { w with rhs = rhs' })
      in
      let sig_types' =
        List.map param.sig_types ~f:(fun ((n, st) as entry) ->
          match st with
          | None -> entry
          | Some t ->
            let t' = go_ty t in
            if phys_equal t' t then entry else n, Some t')
      in
      let inline_sig', body' =
        if Int.equal param.self self
        then param.inline_sig, body
        else (
          let inline_sig' =
            match param.inline_sig with
            | None -> None
            | Some pkg ->
              if shadows_self pkg
              then param.inline_sig
              else (
                let pkg' = go_package_sig pkg in
                if phys_equal pkg' pkg then param.inline_sig else Some pkg')
          in
          inline_sig', go_ty body)
      in
      if Option.equal Canonical_name.equal sig_name' param.sig_name
         && Canonical_name.Set.equal named_sigs' param.named_sigs
         && List.for_all2_exn param.with_types with_types' ~f:phys_equal
         && List.for_all2_exn param.sig_types sig_types' ~f:phys_equal
         && phys_equal inline_sig' param.inline_sig
         && phys_equal body' body
      then ty
      else
        TImplicit
          { param =
              { param with
                sig_name = sig_name'
              ; named_sigs = named_sigs'
              ; with_types = with_types'
              ; sig_types = sig_types'
              ; inline_sig = inline_sig'
              }
          ; body = body'
          }
  and go_package_sig (pkg : package_sig) : package_sig =
    let self' = subst_path pkg.self in
    let items' = List.map pkg.items ~f:go_package_item in
    if Module_path.equal self' pkg.self
       && List.for_all2_exn pkg.items items' ~f:phys_equal
    then pkg
    else { pkg with self = self'; items = items' }
  and go_package_item item =
    match item with
    | PType { name; params; kind } ->
      let kind' = map_package_type_kind_preserving ~on_ty:go_ty kind in
      if phys_equal kind' kind
      then item
      else PType { name; params; kind = kind' }
    | PVal ({ ty; _ } as v) ->
      let ty' = go_ty ty in
      if phys_equal ty' ty then item else PVal { v with ty = ty' }
    | PException ({ args; _ } as e) ->
      let args' = List.map args ~f:go_ty in
      if List.for_all2_exn args args' ~f:phys_equal
      then item
      else PException { e with args = args' }
    | PModule { name; sig_ } ->
      if shadows_self sig_
      then item
      else (
        let sig_' = go_package_sig sig_ in
        if phys_equal sig_' sig_ then item else PModule { name; sig_ = sig_' })
    | PModule_type { name; sig_ } ->
      if shadows_self sig_
      then item
      else (
        let sig_' = go_package_sig sig_ in
        if phys_equal sig_' sig_
        then item
        else PModule_type { name; sig_ = sig_' })
    | PModule_alias { name; target = alias_target } ->
      let alias_target' = subst_path alias_target in
      if Module_path.equal alias_target' alias_target
      then item
      else PModule_alias { name; target = alias_target' }
  and go_node orig id row ~make =
    match Hashtbl.find visited_node id with
    | Some res -> res
    | None ->
      let knot_var = Var.create (fresh_id ()) Generic in
      let knot = TVar knot_var in
      Hashtbl.set visited_node ~key:id ~data:knot;
      let row' = go_row row in
      let res = if phys_equal row' row then orig else make (fresh_id ()) row' in
      Var.set_state knot_var (Link res);
      Hashtbl.set visited_node ~key:id ~data:res;
      res
  and go_arg (arg : arg) : arg =
    match arg with
    | ATy t ->
      let t' = go_ty t in
      if phys_equal t' t then arg else ATy t'
    | ARow r ->
      let r' = go_row r in
      if phys_equal r' r then arg else ARow r'
    | AMode _ -> arg
  and go_row (row : row) : row =
    match row with
    | REmpty -> row
    | RVar { state = Link target_row; id; _ } ->
      (match Hashtbl.find visited_row id with
       | Some res -> res
       | None ->
         let knot_var = Var.create (fresh_id ()) Generic in
         let knot = RVar knot_var in
         Hashtbl.set visited_row ~key:id ~data:knot;
         let target_row' = go_row target_row in
         let res = if phys_equal target_row' target_row then row else knot in
         Var.set_state
           knot_var
           (Link
              (if phys_equal target_row' target_row then row else target_row'));
         Hashtbl.set visited_row ~key:id ~data:res;
         res)
    | RVar { state = Unbound _ | Generic; _ } -> row
    | RExtend (l, p, a, m, t, rest) ->
      let t' = go_ty t in
      let rest' = go_row rest in
      if phys_equal t' t && phys_equal rest' rest
      then row
      else RExtend (l, p, a, m, t', rest')
  in
  go_ty, go_package_sig
;;

let substitute_package_self ~self ~target ~id ty =
  let has_self =
    Result.is_error
      (iter_scoped_paths_ty ty ~f:(fun path ->
         if Module_path.mentions_self_id path ~self then Error () else Ok ()))
  in
  if not has_self then ty else fst (substitute_self_impl ~self ~target ~id) ty
;;

let substitute_package_sig_self ~self ~target ~id pkg =
  snd (substitute_self_impl ~self ~target ~id) pkg
;;

let has_unbound_var ty =
  let unbound ~guarded:_ (var : _ Var.t) =
    match var.state with
    | Unbound _ -> Error ()
    | Generic | Link _ -> Ok ()
  in
  Result.is_error
    (iter_ty
       { ty = unbound
       ; row = unbound
       ; presence = unbound
       ; mode = (fun _ -> Ok ())
       }
       ty)
;;

(* Only the modes of an arrow that aren't the default of a declaration's. *)
let sexp_of_side name : Arrow_modes.Side.t -> _ = function
  | Fixed const when Mode.Const.equal const Arrow_modes.default_const -> []
  | Fixed const -> [ [%sexp (name : string), (const : Mode.Const.t)] ]
  | Var _ -> []
  | Var_at { locality = Global; _ } -> []
  | Var_at { locality; _ } ->
    [ [%sexp (name : string), (locality : Mode.Locality.t)] ]
;;

let sexp_of_modes ({ arg; res; curry = _ } : Arrow_modes.t) =
  sexp_of_side "arg" arg @ sexp_of_side "res" res
;;

module Sexper = struct
  module Printing = struct
    type t =
      { depth : int
      ; mutable label : int option
      }
  end

  type t =
    { printing : Printing.t Int.Table.t
        (* Nodes and links being printed, labelled once reached again. *)
    ; nodes : Sexp.t Int.Table.t
    ; tys : Sexp.t Int.Table.t
    ; rows : Sexp.t Int.Table.t
    ; mutable depth : int
    ; mutable low : int
        (* The lowest depth of a record or variant being printed that the
           current part refers to. *)
    ; mutable next_label : int
    }

  let create () =
    { printing = Int.Table.create ()
    ; nodes = Int.Table.create ()
    ; tys = Int.Table.create ()
    ; rows = Int.Table.create ()
    ; depth = 0
    ; low = Int.max_value
    ; next_label = 0
    }
  ;;

  (* Memoizes the sexp of a part unless it refers to a record or variant being
     printed around it, as it would then print differently elsewhere. *)
  let closed t table key ~sexp =
    match Hashtbl.find table key with
    | Some sexp -> sexp
    | None ->
      let outer_low = t.low in
      let depth = t.depth + 1 in
      t.low <- Int.max_value;
      let sexp = sexp () in
      if t.low >= depth then Hashtbl.set table ~key ~data:sexp;
      t.low <- (if t.low >= depth then outer_low else min outer_low t.low);
      sexp
  ;;

  let cycle t table id ~sexp =
    match Hashtbl.find t.printing id with
    | Some printing ->
      t.low <- min t.low printing.depth;
      let label =
        match printing.label with
        | Some label -> label
        | None ->
          let next = t.next_label in
          t.next_label <- next + 1;
          printing.label <- Some next;
          next
      in
      [%sexp "Cycle_ref", (label : int)]
    | None ->
      closed t table id ~sexp:(fun () ->
        t.depth <- t.depth + 1;
        let printing = { Printing.depth = t.depth; label = None } in
        Hashtbl.set t.printing ~key:id ~data:printing;
        let sexp = sexp () in
        Hashtbl.remove t.printing id;
        t.depth <- t.depth - 1;
        match printing.label with
        | None -> sexp
        | Some label -> [%sexp "Cycle", (label : int), (sexp : Sexp.t)])
  ;;

  let var t table (var : _ Var.t) ~structural ~sexp_of_link : Sexp.t =
    match var.state with
    | Unbound rank -> [%sexp "Unbound", (var.id : Id.t), (rank : Rank.t)]
    | Generic -> [%sexp "Generic", (var.id : Id.t)]
    | Link target ->
      let memo = if structural target then closed else cycle in
      memo t table var.id ~sexp:(fun () ->
        [%sexp "Link", (sexp_of_link target : Sexp.t)])
  ;;

  let rec ty t ty' : Sexp.t =
    match ty' with
    | TCon (name, args) ->
      List
        [ Atom "TCon"
        ; Canonical_name.sexp_of_t name
        ; List (List.map args ~f:(arg t))
        ]
    | TArrow (ty1, ty2, modes) ->
      Sexp.List
        ([ Sexp.Atom "TArrow"; ty t ty1; ty t ty2 ] @ sexp_of_modes modes)
    | TTuple tys -> List [ Atom "TTuple"; List (List.map tys ~f:(ty t)) ]
    | TCoroutine { arg; yield; ret; frame; modes } ->
      List
        (Sexp.
           [ Atom "TCoroutine"
           ; List [ Atom "arg"; ty t arg ]
           ; List [ Atom "yield"; ty t yield ]
           ; List [ Atom "ret"; ty t ret ]
           ; List [ Atom "frame"; ty t frame ]
           ]
         @ sexp_of_side "arg_mode" modes.arg
         @ sexp_of_side "yield_mode" modes.yield
         @ sexp_of_side "ret_mode" modes.ret)
    | TFrame { id; args } ->
      List
        [ Atom "TFrame"; Frame_id.sexp_of_t id; List (List.map args ~f:(ty t)) ]
    | TCode { inner; context; mode } ->
      List
        (Sexp.
           [ Atom "TCode"
           ; List [ Atom "inner"; ty t inner ]
           ; List [ Atom "context"; row t context ]
           ]
         @ sexp_of_side "mode" mode)
    | TRecord { id; row = r } -> node t id ~name:"TRecord" r
    | TVariant { id; row = r } -> node t id ~name:"TVariant" r
    | TPackage pkg -> List [ Atom "TPackage"; package_sig t pkg ]
    | TImplicit { param; body } ->
      List [ Atom "TImplicit"; implicit_sig t param; ty t body ]
    | TVar { state = Link target; abbreviation = Some _; _ } -> ty t target
    | TVar v ->
      let structural target =
        match canonical_ty target with
        | TRecord _ | TVariant _ -> true
        | _ -> false
      in
      List [ Atom "TVar"; var t t.tys v ~structural ~sexp_of_link:(ty t) ]

  and implicit_with_type
    t
    ({ module_path; name; params; rhs } : implicit_with_type)
    : Sexp.t
    =
    List
      ([ Sexp.Atom "With_type"
       ; List (List.map module_path ~f:(fun s -> Sexp.Atom s))
       ; Atom name
       ]
       @ (if List.is_empty params
          then []
          else [ Sexp.List (List.map params ~f:(arg t)) ])
       @ [ ty t rhs ])

  and implicit_sig
    t
    ({ param; self; sig_name; named_sigs; with_types; sig_types; inline_sig } :
      implicit_sig)
    : Sexp.t
    =
    let fields =
      [ Sexp.List [ Atom "param"; Atom param ]
      ; List [ Atom "self"; Int.sexp_of_t self ]
      ]
      @ (match sig_name with
         | None -> []
         | Some cn ->
           [ Sexp.List [ Atom "sig_name"; Canonical_name.sexp_of_t cn ] ])
      @ (if Set.is_empty named_sigs
         then []
         else
           [ Sexp.List
               [ Atom "named_sigs"
               ; List
                   (List.map
                      (Set.to_list named_sigs)
                      ~f:Canonical_name.sexp_of_t)
               ]
           ])
      @ (if List.is_empty with_types
         then []
         else
           [ Sexp.List
               [ Atom "with_types"
               ; List (List.map with_types ~f:(implicit_with_type t))
               ]
           ])
      @ (if List.is_empty sig_types
         then []
         else
           [ Sexp.List
               [ Atom "sig_types"
               ; List
                   (List.map sig_types ~f:(fun (n, opt) ->
                      match opt with
                      | None -> Sexp.Atom n
                      | Some st -> Sexp.List [ Atom n; ty t st ]))
               ]
           ])
      @
      match inline_sig with
      | None -> []
      | Some pkg -> [ Sexp.List [ Atom "inline_sig"; package_sig t pkg ] ]
    in
    List fields

  and package_sig t ({ self; items; name } : package_sig) : Sexp.t =
    let fields =
      [ Sexp.List [ Atom "self"; Module_path.sexp_of_t self ]
      ; List [ Atom "items"; List (List.map items ~f:(package_item t)) ]
      ]
      @
      match name with
      | None -> []
      | Some name ->
        [ Sexp.List [ Atom "name"; Canonical_name.sexp_of_t name ] ]
    in
    List fields

  and package_item t : package_item -> Sexp.t = function
    | PType { name; params; kind } ->
      List
        [ Atom "PType"
        ; Atom name
        ; List (List.map params ~f:(arg t))
        ; package_type_kind t kind
        ]
    | PVal { name; mut_; unsized; ty = ty'; stage; provenance; access } ->
      List
        ([ Sexp.Atom "PVal"; Atom name ]
         @ (if mut_ then [ Sexp.Atom "mut" ] else [])
         @ (if unsized then [ Sexp.Atom "unsized" ] else [])
         @ [ ty t ty'
           ; Mode.Stage.sexp_of_t stage
           ; Mode.Provenance.sexp_of_t provenance
           ; Mode.Access.sexp_of_t access
           ])
    | PException { name; args; modalities } ->
      List
        [ Atom "PException"
        ; Atom name
        ; List (List.map args ~f:(ty t))
        ; List (List.map modalities ~f:Member_modality.sexp_of_t)
        ]
    | PModule { name; sig_ } ->
      List [ Atom "PModule"; Atom name; package_sig t sig_ ]
    | PModule_alias { name; target } ->
      List [ Atom "PModule_alias"; Atom name; Module_path.sexp_of_t target ]
    | PModule_type { name; sig_ } ->
      List [ Atom "PModule_type"; Atom name; package_sig t sig_ ]

  and package_type_kind t : package_type_kind -> Sexp.t = function
    | PAbstract -> Atom "PAbstract"
    | PAlias ty' -> List [ Atom "PAlias"; ty t ty' ]
    | PVariant ctors ->
      List
        [ Atom "PVariant"
        ; List
            (List.map ctors ~f:(fun (name, args, modalities) ->
               Sexp.List
                 [ Atom name
                 ; List (List.map args ~f:(ty t))
                 ; List (List.map modalities ~f:Member_modality.sexp_of_t)
                 ]))
        ]
    | PRecord fields ->
      List
        [ Atom "PRecord"
        ; List
            (List.map fields ~f:(fun (name, ty', modality) ->
               Sexp.List
                 [ Atom name; ty t ty'; Member_modality.sexp_of_t modality ]))
        ]

  and node t id ~name r =
    cycle t t.nodes id ~sexp:(fun () -> List [ Atom name; row t r ])

  and row t row' : Sexp.t =
    match row' with
    | REmpty -> Atom "REmpty"
    | RExtend (name, p, assigned, mode, ty', rest) ->
      (* Only [Present] is shown, as unknown is the usual case in contexts. *)
      let assigned : Sexp.t list =
        match canonical_presence assigned with
        | Present -> [ Sexp.Atom "Assigned" ]
        | Absent | PVar _ -> []
      in
      let mode =
        match mode with
        | None -> []
        | Some { Entry_modes.read; write } ->
          sexp_of_side "mode" read
          @
          if Arrow_modes.same_side read write
          then []
          else sexp_of_side "write" write
      in
      Sexp.List
        ([ Sexp.Atom "RExtend"; Atom name; presence p ]
         @ assigned
         @ mode
         @ [ ty t ty'; row t rest ])
    | RVar v ->
      List
        [ Atom "RVar"
        ; var t t.rows v ~structural:(fun _ -> false) ~sexp_of_link:(row t)
        ]

  and presence p : Sexp.t =
    match p with
    | Present -> Atom "Present"
    | Absent -> Atom "Absent"
    | PVar v ->
      List
        [ Atom "PVar"
        ; Var.sexp_of_t presence (fun (_ : presence_bound) -> Sexp.List []) v
        ]

  and arg t arg' : Sexp.t =
    match arg' with
    | ATy ty' -> List [ Atom "ATy"; ty t ty' ]
    | ARow row' -> List [ Atom "ARow"; row t row' ]
    | AMode mode -> List [ Atom "AMode"; Mode_arg.sexp_of_t mode ]
  ;;
end

let sexp_of_ty ty = Sexper.ty (Sexper.create ()) ty
let sexp_of_row row = Sexper.row (Sexper.create ()) row
let sexp_of_presence = Sexper.presence
let sexp_of_arg arg = Sexper.arg (Sexper.create ()) arg

module Implicit_with_type = struct
  type t = implicit_with_type =
    { module_path : string list
    ; name : string
    ; params : arg list
    ; rhs : ty
    }

  let sexp_of_t w = Sexper.implicit_with_type (Sexper.create ()) w
end

module Implicit_sig = struct
  type t = implicit_sig =
    { param : string
    ; self : int
    ; sig_name : Canonical_name.t option
    ; named_sigs : Canonical_name.Set.t
    ; with_types : implicit_with_type list
    ; sig_types : (string * ty option) list
    ; inline_sig : package_sig option
    }

  let sexp_of_t s = Sexper.implicit_sig (Sexper.create ()) s
end

module Package_slot = struct
  type kind =
    | Val of ty
    | Unsized_val of ty
    | Mut of ty
    | Unsized_mut of ty
    | Exn
  [@@deriving sexp_of]

  type t =
    { path : string list
    ; kind : kind
    }
  [@@deriving sexp_of]
end

let package_slots ?target ?id (pkg : package_sig) =
  let id =
    match id with
    | Some id -> id
    | None ->
      let next = ref (-1) in
      fun () ->
        let n = !next in
        next := n - 1;
        n
  in
  let apply_substs substs ty =
    List.fold substs ~init:ty ~f:(fun ty (self, target) ->
      substitute_package_self ~self ~target ~id ty)
  in
  let extend_substs substs (sig_ : package_sig) current_target =
    match current_target, sig_.self with
    | Some current_target, { root = Self self_id; segments = [] } ->
      (self_id, current_target) :: substs
    | _ -> substs
  in
  let rec collect ~prefix ~substs ~current_target (sig_ : package_sig) acc =
    let substs = extend_substs substs sig_ current_target in
    List.fold sig_.items ~init:acc ~f:(fun acc item ->
      match item with
      | PVal { name; mut_; unsized; ty; _ } ->
        let ty = apply_substs substs ty in
        let kind : Package_slot.kind =
          match mut_, unsized with
          | false, false -> Val ty
          | false, true -> Unsized_val ty
          | true, false -> Mut ty
          | true, true -> Unsized_mut ty
        in
        { Package_slot.path = List.rev (name :: prefix); kind } :: acc
      | PException { name; _ } ->
        { Package_slot.path = List.rev (name :: prefix); kind = Exn } :: acc
      | PModule { name; sig_ = sub_sig } ->
        let sub_target =
          Option.map current_target ~f:(fun t ->
            Module_path.child t (Name name))
        in
        collect
          ~prefix:(name :: prefix)
          ~substs
          ~current_target:sub_target
          sub_sig
          acc
      | PType _ | PModule_alias _ | PModule_type _ -> acc)
  in
  collect ~prefix:[] ~substs:[] ~current_target:target pkg [] |> List.rev
;;

let sexp_of_presence_bound = function
  | At_most presence -> [%sexp At_most (sexp_of_presence presence : Sexp.t)]
  | At_least presence -> [%sexp At_least (sexp_of_presence presence : Sexp.t)]
  | If_present (ty1, ty2) -> [%sexp If_present (ty1 : ty), (ty2 : ty)]
  | If_assigned
      { name; ty; outer = _; inner = _; locks; loc = _; viewpoint = _ } ->
    [%sexp
      If_assigned (name : string)
      , (ty : ty)
      , (locks : Mode.Lock_chain.Lock.t list)]
;;

let sexp_of_bound { row; shadowed; locks = _; loc = _; viewpoint = _ } =
  [%sexp { row : row; shadowed : String.Set.t }]
;;

let side_variances ?(opaque = fun _ -> None) ~con start =
  let sides = Int.Table.create () in
  let mode_var (variance : Variance.t) (var : Mode.Var.t) =
    Hashtbl.update sides (Mode.Var.id var) ~f:(fun before ->
      Variance.join (Option.value before ~default:Variance.Bivariant) variance)
  in
  let side (variance : Variance.t) (side : Arrow_modes.Side.t) =
    Option.iter (Arrow_modes.Side.var side) ~f:(mode_var variance)
  in
  let visited = Int.Table.create () in
  let first_visit id variance =
    let before =
      Option.value (Hashtbl.find visited id) ~default:Variance.Bivariant
    in
    let after = Variance.join before variance in
    Hashtbl.set visited ~key:id ~data:after;
    not (Variance.equal before after)
  in
  let rec ty (variance : Variance.t) (ty' : ty) =
    match ty' with
    | TVar { id; state = Link target; _ } ->
      if first_visit id variance
      then (
        match opaque ty' with
        | Some args -> con_args variance ~declared:None args
        | None -> ty variance target)
    | TVar _ -> ()
    | TCon (_, []) -> ()
    | TCon (name, args) -> con_args variance ~declared:(con name) args
    | TArrow (arg, res, modes) ->
      let contravariant = Variance.compose ~outer:variance Contravariant in
      side contravariant modes.arg;
      side variance modes.res;
      side contravariant modes.curry;
      ty contravariant arg;
      ty variance res
    | TTuple tys -> List.iter tys ~f:(ty variance)
    | TCoroutine { arg; yield; ret; frame; modes } ->
      let contravariant = Variance.compose ~outer:variance Contravariant in
      side contravariant modes.arg;
      side variance modes.yield;
      side variance modes.ret;
      ty contravariant arg;
      ty variance yield;
      ty variance ret;
      ty Invariant frame
    | TFrame { id = _; args } -> List.iter args ~f:(ty Invariant)
    | TCode { inner; context; mode } ->
      side variance mode;
      ty Invariant inner;
      row context
    | TRecord { id; row = r } | TVariant { id; row = r } ->
      if first_visit id Invariant then row r
    | TPackage pkg -> package_sig variance pkg
    | TImplicit { param; body } ->
      List.iter param.with_types ~f:(fun w -> ty Invariant w.rhs);
      List.iter param.sig_types ~f:(fun (_, st) ->
        Option.iter st ~f:(ty Invariant));
      Option.iter param.inline_sig ~f:(package_sig Invariant);
      ty variance body
  and package_sig variance pkg =
    List.iter pkg.items ~f:(function
      | PType { kind = PAbstract; _ } -> ()
      | PType { kind = PAlias t; _ } -> ty Invariant t
      | PType { kind = PVariant ctors; _ } ->
        List.iter ctors ~f:(fun (_, args, _) ->
          List.iter args ~f:(ty Invariant))
      | PType { kind = PRecord fields; _ } ->
        List.iter fields ~f:(fun (_, t, _) -> ty Invariant t)
      | PVal { mut_ = false; ty = t; _ } -> ty variance t
      | PVal { mut_ = true; ty = t; _ } -> ty Invariant t
      | PException { args; _ } -> List.iter args ~f:(ty Invariant)
      | PModule { sig_; _ } -> package_sig variance sig_
      | PModule_type { sig_; _ } -> package_sig Invariant sig_
      | PModule_alias _ -> ())
  and con_args variance ~declared args =
    List.iteri args ~f:(fun i arg ->
      let inner =
        Option.bind declared ~f:(fun declared -> List.nth declared i)
        |> Option.value ~default:Variance.Invariant
      in
      let composed = Variance.compose ~outer:variance inner in
      match (arg : arg) with
      | ATy t -> ty composed t
      | ARow r -> row r
      | AMode m ->
        Mode_arg.iter_result m ~f:(fun var ->
          mode_var composed var;
          Ok ())
        |> Result.ok_exn)
  and row (row' : row) =
    match row' with
    | REmpty -> ()
    | RExtend (_, _, _, _, t, rest) ->
      ty Invariant t;
      row rest
    | RVar { id; state = Link target; _ } ->
      if first_visit id Invariant then row target
    | RVar _ -> ()
  in
  ty Covariant start;
  sides
;;

module Printer = struct
  module Bounded = struct
    type t =
      | Bounds of (unit -> string list)
      | Kept of kept
  end

  type t =
    { type_name : Canonical_name.t -> string
    ; names : int Int.Table.t
    ; mutable next_index : int
    ; cycle_names : string Int.Table.t
        (* The names of the records and variants reached again within
           themselves, by id, kept across types for consistency. *)
    ; printing : bool ref Int.Table.t
        (* The records and variants being printed, and whether they were reached
           again within themselves. *)
    ; introduced : string Int.Table.t
        (* The records and variants whose name the type being printed has
           introduced, which later occurrences use. *)
    ; mutable recursive : (ty * string) option
        (* The body [recursive] prints, and the name of its occurrences. *)
    ; bounded : Bounded.t Queue.t
        (* The bounds of the variables reached, in order of appearance, to print
           after the types. *)
    ; kept : Int.Hash_set.t
    ; elided : Int.Hash_set.t
        (* The assignment variables written as an unmarked entry, as each is the
           only occurrence of an unconstrained one, so reads back as it. *)
    ; mutable counting : int Int.Table.t option
        (* Set while rendering only to count how often each presence variable is
           named. *)
    ; modes : Mode_printing.t option (* With [create ~modes:true]. *)
    ; pointer_free : string Queue.t (* Type variables annotated so. *)
    ; unsized : bool
        (* Whether to print [: unsized] on unsized-polymorphic vars. *)
    ; unsized_vars : string Queue.t (* Generic vars without sized watcher. *)
    ; row_implicits : (string * Canonical_name.t) Queue.t
        (* Row vars constrained by [..'r : Sig]. *)
    ; decl_param_ids : Int.Hash_set.t (* Type/row param ids of [PType] decls. *)
    ; layout_names : string Int.Table.t
        (* The names of the variables whose layouts are these, by id. *)
    ; mode_names : string Int.Table.t
    ; name_mode_args : bool
        (* Without [modes], whether a mode argument not known is named rather
           than left out as if the default. *)
    ; declaration : bool
        (* Whether this prints a declaration, whose mode variables are its
           parameters. *)
    ; abbreviations : Canonical_name.t -> bool
    ; crosses : ty -> bool
        (* Whether a type crosses every mode axis: a side of it written without
           a mode reads back as general as a fresh variable. *)
    ; mutable weak : bool (* Whether a weak variable is named. *)
    ; abbreviating : Int.Hash_set.t
        (* The abbreviations being printed, by id: reached again, they are
           printed as their expansion. *)
    ; crosses_access : ty -> bool
    ; curried_moded : bool
    ; signature : bool
    ; frame_ability : ty -> Frame_ability.t
        (* With [signature], what a literal's frame (a [TFrame]) allows, which
           its [_] says. *)
    ; exact : bool
    ; mutable relation : Mode_relation.t
    ; mutable side_polarities : Variance.t Int.Table.t
    ; mutable self_prefixes : (Module_path.t * string option) list
    (* Of the type being rendered, as [side_variances] gives them read back. *)
    }

  let create
    ?(type_name = fun name -> Canonical_name.to_string_hum name)
    ?(modes = false)
    ?(signature = false)
    ?(unsized = false)
    ?(name_mode_args = false)
    ?(declaration = false)
    ?(abbreviations = fun _ -> false)
    ?(crosses = fun _ -> false)
    ?(name_modes = false)
    ?(crosses_access = fun _ -> false)
    ?(curried_moded = false)
    ?(polar = false)
    ?(exact = false)
    ?(frame_ability = fun _ -> Frame_ability.Opaque)
    ()
    =
    { type_name
    ; abbreviations
    ; crosses
    ; abbreviating = Int.Hash_set.create ()
    ; weak = false
    ; names = Int.Table.create ()
    ; next_index = 0
    ; cycle_names = Int.Table.create ()
    ; printing = Int.Table.create ()
    ; introduced = Int.Table.create ()
    ; recursive = None
    ; bounded = Queue.create ()
    ; kept = Int.Hash_set.create ()
    ; elided = Int.Hash_set.create ()
    ; counting = None
    ; modes =
        Option.some_if
          modes
          (Mode_printing.create
             ~name_all:name_modes
             ~inline:signature
             ~polar
             ())
    ; pointer_free = Queue.create ()
    ; unsized
    ; unsized_vars = Queue.create ()
    ; row_implicits = Queue.create ()
    ; decl_param_ids = Int.Hash_set.create ()
    ; layout_names = Int.Table.create ()
    ; mode_names = Int.Table.create ()
    ; name_mode_args
    ; declaration
    ; crosses_access
    ; curried_moded
    ; signature
    ; frame_ability
    ; exact
    ; relation = Submode
    ; side_polarities = Int.Table.create ()
    ; self_prefixes = []
    }
  ;;

  let print_type_name t (cn : Canonical_name.t) =
    match
      List.find_map t.self_prefixes ~f:(fun (prefix, param_opt) ->
        Option.map
          (Module_path.chop_prefix cn.module_ ~prefix)
          ~f:(fun segments -> param_opt, segments))
    with
    | Some (None, []) -> cn.name
    | Some (None, segments) ->
      String.concat
        ~sep:"."
        (List.map segments ~f:Module_path.Segment.to_string @ [ cn.name ])
    | Some (Some param, segments) ->
      String.concat
        ~sep:"."
        ((param :: List.map segments ~f:Module_path.Segment.to_string)
         @ [ cn.name ])
    | None -> t.type_name cn
  ;;

  let print_module_path t (mp : Module_path.t) =
    match
      List.find_map t.self_prefixes ~f:(fun (prefix, param_opt) ->
        Option.map (Module_path.chop_prefix mp ~prefix) ~f:(fun segments ->
          param_opt, segments))
    with
    | Some (None, (_ :: _ as segments)) ->
      String.concat
        ~sep:"."
        (List.map segments ~f:Module_path.Segment.to_string)
    | Some (Some param, segments) ->
      String.concat
        ~sep:"."
        (param :: List.map segments ~f:Module_path.Segment.to_string)
    | Some (None, []) | None -> Module_path.to_string_hum ~kind:`Module mp
  ;;

  let name t index ~weak =
    if weak then t.weak <- true;
    let letter = Char.of_int_exn (Char.to_int 'a' + (index % 26)) in
    let suffix = if index >= 26 then Int.to_string (index / 26) else "" in
    sprintf "'%s%c%s" (if weak then "_" else "") letter suffix
  ;;

  let next_index t =
    let index = t.next_index in
    t.next_index <- index + 1;
    index
  ;;

  let var_name t (var : _ Var.t) =
    let index =
      Hashtbl.find_or_add t.names var.id ~default:(fun () -> next_index t)
    in
    let weak =
      match var.state with
      | Unbound _ -> true
      | Generic -> false
      | Link _ -> assert false
    in
    name t index ~weak
  ;;

  (* Weak if it has a weak variable. *)
  let cycle_name t id node =
    Hashtbl.find_or_add t.cycle_names id ~default:(fun () ->
      name t (next_index t) ~weak:(has_unbound_var node))
  ;;

  let bounded_var_name t (var : _ Var.t) ~is_sized ~prefix ~bounds =
    let first_appearance = not (Hashtbl.mem t.names var.id) in
    let name = prefix ^ var_name t var in
    if first_appearance
    then (
      let is_pf = ref false in
      List.iter (Var.layouts var) ~f:(fun (_, layout) ->
        Hashtbl.set
          t.layout_names
          ~key:(Mode.Layout.id layout)
          ~data:(var_name t var);
        if Option.is_some (Mode.Layout.bound layout)
        then (
          is_pf := true;
          if not (Queue.mem t.pointer_free name ~equal:String.equal)
          then Queue.enqueue t.pointer_free name));
      if t.unsized
         && (not t.declaration)
         && (not !is_pf)
         && (not is_sized)
         && (match var.state with
             | Generic -> true
             | Unbound _ | Link _ -> false)
         && (not (Hash_set.mem t.decl_param_ids var.id))
         && not (Queue.mem t.unsized_vars name ~equal:String.equal)
      then Queue.enqueue t.unsized_vars name;
      if not (List.is_empty var.bounds)
      then Queue.enqueue t.bounded (Bounds (fun () -> bounds name));
      List.iter var.kept ~f:(fun kept ->
        if Hash_set.strict_add t.kept (kept_id kept)
           |> Hash_set.Ok_or_duplicate.is_ok
        then Queue.enqueue t.bounded (Kept kept)));
    name
  ;;

  let rec row_entries row =
    match canonical_row row with
    | REmpty -> [], None
    | RExtend (name, presence, assigned, mode, ty, rest) ->
      let entries, tail = row_entries rest in
      (name, presence, assigned, mode, ty) :: entries, tail
    | RVar var -> [], Some var
  ;;

  (* An absent entry of a closed row is implied, unless it shadows another. *)
  let rec drop_implied_absent entries =
    match entries with
    | [] -> []
    | ((name, presence, _, _, _) as entry) :: rest ->
      let rest' = drop_implied_absent rest in
      (match canonical_presence presence with
       | Absent
         when not
                (List.exists rest ~f:(fun (name', _, _, _, _) ->
                   String.equal name name')) -> rest'
       | Present | Absent | PVar _ -> entry :: rest')
  ;;

  let is_absent : presence -> bool = function
    | Absent -> true
    | Present | PVar _ -> false
  ;;

  let assigned_marker t assigned ~presence_var_name =
    match canonical_presence assigned with
    | Present -> "mut "
    | Absent -> "immut "
    | PVar var ->
      if Hash_set.mem t.elided var.id
      then ""
      else sprintf "mut?%s " (presence_var_name t var)
  ;;

  let sorted_row_entries
    ?(argument = false)
    t
    row
    ~context
    ~label
    ~entry
    ~row_var_name
    ~presence_var_name
    =
    let entries, tail = row_entries row in
    let entries =
      (match tail with
       | None -> drop_implied_absent entries
       | Some _ -> entries)
      |> List.stable_sort ~compare:(fun (a, _, _, _, _) (b, _, _, _, _) ->
        String.compare a b)
      |> List.map ~f:(fun (name, presence, assigned, mode, ty) ->
        let name = label name in
        let entry name ty =
          let assigned_presence = canonical_presence assigned in
          entry
            name
            ty
            ~mode
            ~assigned_presence
            ~assigned:
              (* A type's row argument may be a code context's or a variant's,
                 whose entries have no modes and are never assigned. *)
              (match
                 ( context
                   && not
                        (argument
                         && Option.is_none mode
                         && is_absent assigned_presence)
                 , assigned_presence )
               with
               | true, _ -> assigned_marker t assigned ~presence_var_name
               | false, Present -> "mut "
               | false, (Absent | PVar _) -> "")
        in
        match canonical_presence presence with
        | Present -> entry name ty
        | Absent -> "-" ^ name
        | PVar var -> entry (sprintf "%s?%s" name (presence_var_name t var)) ty)
    in
    entries, Option.map tail ~f:(row_var_name t)
  ;;

  let render_cycle t id ~name ~render =
    match Hashtbl.find t.introduced id, Hashtbl.find t.printing id with
    | Some name, _ -> name
    | None, Some reached ->
      reached := true;
      name ()
    | None, None ->
      let reached = ref false in
      Hashtbl.set t.printing ~key:id ~data:reached;
      let body = render () in
      Hashtbl.remove t.printing id;
      if !reached
      then (
        let name = name () in
        Hashtbl.set t.introduced ~key:id ~data:name;
        sprintf "(%s as %s)" body name)
      else body
  ;;

  let axis_atom
    (type a)
    (axis : a Mode.Axis.t)
    (point : a)
    ~(default : a option)
    =
    let module C = (val Mode.Axis.chain axis) in
    if Option.exists default ~f:(C.equal point)
    then []
    else [ Sexp.to_string (C.sexp_of_t point) |> String.lowercase ]
  ;;

  (* The atoms of the axes other than [default]'s, or of every axis, locality
     first: [@ local portable gc]. *)
  let const_atoms (const : Mode.Const.t) ~(default : Mode.Const.t option) =
    axis_atom
      Locality
      const.locality
      ~default:(Option.map default ~f:(fun (d : Mode.Const.t) -> d.locality))
    @ axis_atom
        Stage
        const.stage
        ~default:(Option.map default ~f:(fun (d : Mode.Const.t) -> d.stage))
    @ axis_atom
        Provenance
        const.provenance
        ~default:
          (Option.map default ~f:(fun (d : Mode.Const.t) -> d.provenance))
    @ axis_atom
        Access
        const.access
        ~default:
          (Some
             (Option.value_map
                default
                ~default:Mode.Access.Writable
                ~f:(fun (d : Mode.Const.t) -> d.access)))
    @ axis_atom
        Ownership
        const.ownership
        ~default:
          (Some
             (Option.value_map
                default
                ~default:Mode.Ownership.Owned
                ~f:(fun (d : Mode.Const.t) -> d.ownership)))
  ;;

  (* Of a curried arrow's result written with a mode, whose unwritten axes read
     back as [curried]'s: an axis is written unless it is the default and so is
     [curried]'s. Access is left out of one of a type crossing it. *)
  let side_atoms
    ?(access = true)
    (const : Mode.Const.t)
    ~(curried : Mode.Const.t)
    =
    let atom (type a) (axis : a Mode.Axis.t) =
      let module C = (val Mode.Axis.chain axis) in
      let default = Mode.Const.get Arrow_modes.default_const axis in
      axis_atom
        axis
        (Mode.Const.get const axis)
        ~default:
          (Option.some_if
             (C.equal default (Mode.Const.get curried axis))
             default)
    in
    atom Locality
    @ atom Stage
    @ atom Provenance
    @ if access then atom Access @ atom Ownership else []
  ;;

  let locality_atom locality =
    Sexp.to_string (Mode.Locality.sexp_of_t locality) |> String.lowercase
  ;;

  (* Without a modes printer, what a variable reads back as on each axis, within
     its bounds. *)
  let shown var : Mode.Const.t =
    let lower = Mode.Var.lower var in
    let upper = Mode.Var.upper var in
    let pick (type a) (axis : a Mode.Axis.t) ~default =
      let module C = (val Mode.Axis.chain axis) in
      let lower = Mode.Const.get lower axis in
      let upper = Mode.Const.get upper axis in
      C.meet (C.join (default lower) lower) upper
    in
    { locality = pick Locality ~default:Fn.id
    ; stage = pick Stage ~default:(fun _ -> Arrow_modes.default_const.stage)
    ; provenance =
        pick Provenance ~default:(function
          | External -> External
          | Static | Gc -> Arrow_modes.default_const.provenance)
    ; access = pick Access ~default:Fn.id
    ; ownership = pick Ownership ~default:Fn.id
    }
  ;;

  (* A side's variable printed as the constant it is fixed to, as [Fixed]. *)
  let effective t (side : Arrow_modes.Side.t) : Arrow_modes.Side.t =
    match Arrow_modes.Side.var side, t.modes, t.counting with
    | Some var, Some modes, None ->
      (match Mode_printing.atoms modes var with
       | None -> side
       | Some atoms ->
         let point axis =
           List.Assoc.find atoms axis ~equal:Mode.Axis.Any.equal
           |> Option.value ~default:0
         in
         Fixed
           { stage = Mode.Stage.of_index_exn (point (T Stage))
           ; provenance = Mode.Provenance.of_index_exn (point (T Provenance))
           ; locality =
               (match side with
                | Var_at { locality; _ } -> locality
                | Fixed _ | Var _ ->
                  Mode.Locality.of_index_exn (point (T Locality)))
           ; access = Mode.Access.of_index_exn (point (T Access))
           ; ownership = Mode.Ownership.of_index_exn (point (T Ownership))
           })
    | Some var, None, _ when not t.declaration ->
      (match side with
       | Var _ -> Fixed (shown var)
       | Var_at { var; locality } -> Fixed { (shown var) with locality }
       | Fixed _ -> side)
    | (Some _ | None), _, _ -> side
  ;;

  module Crossing_position = struct
    (* How checking relates modes at this occurrence, matching
       [Sig_match.sub_value] and [Unify.sub_ty]:
       - [Spine]: top-level result spine of a value checked by submoding, where
         both [TArrow] sides and [TCode] modes cross.
       - [Subty]: inside [Unify.sub_ty] off the spine (arrow arguments, tuples,
         code interiors), where only [TCode] modes cross.
       - [Exact]: inside [Unify.unify_ty] ([val mut], module types, records,
         variants, context rows), where nothing crosses; [TCon] arguments are
         also treated conservatively as [Exact] because the printer has no
         constructor-variance map (covariant/contravariant [TCon] arguments stay
         in [Unify.sub_ty], where [TCode] modes still cross). *)
    type t =
      | Spine
      | Subty
      | Exact

    let off_spine = function
      | Spine | Subty -> Subty
      | Exact -> Exact
    ;;

    let crosses_arrow = function
      | Spine -> true
      | Subty | Exact -> false
    ;;

    let crosses_code = function
      | Spine | Subty -> true
      | Exact -> false
    ;;
  end

  let crossing_applies t ~(crossing : Crossing_position.t) ~position =
    Mode_relation.crosses t.relation
    &&
    match position with
    | `Arg | `Res -> Crossing_position.crosses_arrow crossing
    | `Code -> Crossing_position.crosses_code crossing
  ;;

  let crosses_access_checked t ~crossing ~position ty =
    crossing_applies t ~crossing ~position && t.crosses_access ty
  ;;

  (* Functions cross access where the arrow crosses, whatever [crosses_access]
     knows. *)
  let crosses_access t ~crossing ~position ty =
    crossing_applies t ~crossing ~position
    && (t.crosses_access ty
        ||
        match canonical_ty ty with
        | TArrow _ -> true
        | _ -> false)
  ;;

  let is_default_side
    ?(curried = Arrow_modes.default_const)
    ~crossing
    ~position
    t
    side
    ~ty
    =
    match effective t side with
    | Fixed const ->
      List.is_empty
        (side_atoms
           ~access:(not (crosses_access t ~crossing ~position ty))
           const
           ~curried)
    | Var _ | Var_at _ -> false
  ;;

  let mode_var_name t var =
    Hashtbl.find_or_add t.mode_names (Mode.Var.id var) ~default:(fun () ->
      sprintf "'m%d" (Hashtbl.length t.mode_names))
  ;;

  module Mode_text = struct
    type t =
      | Unwritten
      | Var_name of string (** A mode variable alone, like ['m]. *)
      | Written of string
      | Inline of string Mode_inline.t

    (* [bracketed]: inside a curried arrow's [-> @(...)]. *)
    let to_string ?bracketed = function
      | Unwritten -> None
      | Var_name text | Written text -> Some text
      | Inline form -> Some (Mode_inline.to_string ?bracketed form ~name:Fn.id)
    ;;
  end

  (* How a side is written after its [@]. [polarity] is this occurrence's
     variance as threaded through the printer (e.g. [Invariant] inside
     [TCode.inner], row/presence bounds, or [TImplicit] parameters); it is
     joined with [t.side_polarities] so occurrences outside [side_variances]'s
     traversal can never weaken a variable's polarity. *)
  let mode_text
    ?(curried = Arrow_modes.default_const)
    ~(polarity : Variance.t)
    ~crossing
    t
    side
    ~ty
    ~position
    : Mode_text.t
    =
    match effective t side with
    | Fixed const ->
      (match
         side_atoms
           ~access:(not (crosses_access t ~crossing ~position ty))
           const
           ~curried
       with
       | [] -> Unwritten
       | atoms -> Written (String.concat ~sep:" " atoms))
    | Var var ->
      (match t.modes, t.counting with
       | None, _ -> Var_name (mode_var_name t var)
       | Some modes, Some _ ->
         Mode_printing.count
           modes
           var
           ~side:
             (match position with
              | `Arg | `Code -> `Arg
              | `Res -> `Res)
           ~reads_access:(not (crosses_access_checked t ~crossing ~position ty))
           ~polarity:
             (match position with
              | `Arg | `Res ->
                Variance.join
                  polarity
                  (Hashtbl.find t.side_polarities (Mode.Var.id var)
                   |> Option.value ~default:Variance.Invariant)
              | `Code -> Invariant)
           ~bindable:true;
         Written "_"
       | Some modes, None ->
         (match Mode_printing.side modes var ~bindable:true with
          | `Anonymous
            when (not t.signature)
                 && crossing_applies t ~crossing ~position
                 && t.crosses ty -> Unwritten
          | `Anonymous -> Written "_"
          | `Name name -> Var_name name
          | `Inline form -> Inline form
          | `Atoms _ -> assert false))
    | Var_at { var; locality } ->
      (* In a declaration, a mode parameter alone is [global]. *)
      let at (name : Mode_text.t) : Mode_text.t =
        match name with
        | Var_name _ when t.declaration && Mode.Locality.equal locality Global
          -> name
        | Unwritten -> Unwritten
        | Inline _ -> assert false
        | Var_name name | Written name ->
          if t.declaration && Mode.Locality.equal locality Global
          then Written name
          else Written (locality_atom locality ^ " " ^ name)
      in
      (match t.modes, t.counting with
       | None, _ -> at (Var_name (mode_var_name t var))
       | Some modes, Some _ ->
         Mode_printing.count
           modes
           var
           ~side:
             (match position with
              | `Arg | `Code -> `Mode_arg
              | `Res -> `Res_at)
           ~reads_access:(not (crosses_access_checked t ~crossing ~position ty))
           ~polarity:Invariant
           ~bindable:false;
         at (Written "_")
       | Some modes, None ->
         (match Mode_printing.side modes var ~bindable:false with
          | `Anonymous -> at (Written "_")
          | `Name name -> at (Var_name name)
          | `Atoms _ | `Inline _ -> assert false))
  ;;

  let mode_side_present
    ?(curried = Arrow_modes.default_const)
    ~crossing
    t
    side
    ~ty
    ~position
    =
    match effective t side with
    | Fixed const ->
      not
        (List.is_empty
           (side_atoms
              ~access:(not (crosses_access t ~crossing ~position ty))
              const
              ~curried))
    | Var var ->
      (match t.modes, t.counting with
       | Some modes, None ->
         not
           (Mode_printing.is_anonymous modes var
            && (not t.signature)
            && crossing_applies t ~crossing ~position
            && t.crosses ty)
       | None, _ | Some _, Some _ -> true)
    | Var_at _ -> true
  ;;

  let mode_side ?curried ~(polarity : Variance.t) ~crossing t side ~ty ~position
    =
    match
      Mode_text.to_string
        (mode_text ?curried ~polarity ~crossing t side ~ty ~position)
    with
    | None -> ""
    | Some text -> " @ " ^ text
  ;;

  (* Whether two sides read back as one: an entry's write mode written as its
     read mode is left out. *)
  let reads_back_as_one t side1 side2 =
    match t.counting, effective t side1, effective t side2 with
    | Some _, _, _ -> false
    | None, Fixed const1, Fixed const2 -> Mode.Const.equal const1 const2
    | None, Var var1, Var var2 ->
      (match t.modes with
       | Some modes -> Mode_printing.same_class modes var1 var2
       | None -> Int.equal (Mode.Var.id var1) (Mode.Var.id var2))
    | ( None
      , Var_at { var = var1; locality = locality1 }
      , Var_at { var = var2; locality = locality2 } ) ->
      Mode.Locality.equal locality1 locality2
      &&
        (match t.modes with
        | Some modes -> Mode_printing.same_class modes var1 var2
        | None -> Int.equal (Mode.Var.id var1) (Mode.Var.id var2))
    | None, (Fixed _ | Var _ | Var_at _), _ -> false
  ;;

  let held_mode_const_atoms
    ~(default : Mode_arg.Const.t)
    ({ stage; provenance } : Mode_arg.Const.t)
    =
    match
      axis_atom Stage stage ~default:(Some default.stage)
      @ axis_atom Provenance provenance ~default:(Some default.provenance)
    with
    | [] -> None
    | atoms -> Some (String.concat ~sep:" " atoms)
  ;;

  let mode_arg_of_atoms atoms : Mode_arg.Const.t =
    let point axis =
      List.Assoc.find atoms axis ~equal:Mode.Axis.Any.equal
      |> Option.value ~default:0
    in
    { stage = Mode.Stage.of_index_exn (point (T Stage))
    ; provenance = Mode.Provenance.of_index_exn (point (T Provenance))
    }
  ;;

  (* Pure check of whether [held_mode ~default t held] will emit a mode, without
     counting or naming variables. *)
  let held_mode_present
    ?(default = Mode_arg.Const.default)
    t
    (held : Mode_arg.t)
    =
    match held, Mode_arg.known held, t.modes with
    | Fixed const, _, _ | Var _, Some const, None ->
      Option.is_some (held_mode_const_atoms ~default const)
    | Var var, _, Some modes ->
      (match t.counting with
       | Some _ -> true
       | None ->
         (match Mode_printing.atoms modes var with
          | None -> true
          | Some atoms ->
            Option.is_some
              (held_mode_const_atoms ~default (mode_arg_of_atoms atoms))))
    | Var var, None, None ->
      (Mode.Provenance.equal (Mode.Var.lower var).provenance External
       && not (Mode.Provenance.equal default.provenance External))
      || Mode.Provenance.equal (Mode.Var.upper var).provenance Static
      || t.name_mode_args
      || t.declaration
  ;;

  (* A mode argument, unless [default] ([ptr[t]]'s [nonportable gc]). *)
  let held_mode
    ?(default = Mode_arg.Const.default)
    ~bindable
    t
    (held : Mode_arg.t)
    =
    let atom provenance =
      Some
        (Sexp.to_string (Mode.Provenance.sexp_of_t provenance)
         |> String.lowercase)
    in
    match held, Mode_arg.known held, t.modes with
    | Fixed const, _, _ | Var _, Some const, None ->
      held_mode_const_atoms ~default const
    | Var var, _, Some modes ->
      (match t.counting with
       | Some _ ->
         Mode_printing.count
           modes
           var
           ~side:`Mode_arg
           ~reads_access:false
           ~polarity:Invariant
           ~bindable;
         Some "_"
       | None ->
         (match Mode_printing.side modes var ~bindable with
          | `Anonymous -> Some "_"
          | `Name name -> Some name
          | `Inline _ -> assert false
          | `Atoms atoms ->
            held_mode_const_atoms ~default (mode_arg_of_atoms atoms)))
    | Var var, None, None ->
      if Mode.Provenance.equal (Mode.Var.lower var).provenance External
         && not (Mode.Provenance.equal default.provenance External)
      then atom External
      else if Mode.Provenance.equal (Mode.Var.upper var).provenance Static
      then atom Static
      else if t.name_mode_args || t.declaration
      then Some (mode_var_name t var)
      else None
  ;;

  (* A mode argument other than [ptr]'s, which is always written. *)
  let mode_arg_to_string ~bindable t (mode : Mode_arg.t) =
    match held_mode ~bindable t mode, mode with
    | Some printed, _ -> printed
    | None, Fixed _ -> "gc"
    | None, Var var ->
      if Option.is_some t.modes then "gc" else mode_var_name t var
  ;;

  let side_locality t side : Mode.Locality.t =
    match effective t side with
    | Fixed const -> const.locality
    | Var var -> (Mode.Var.lower var).locality
    | Var_at { locality; _ } -> locality
  ;;

  (* A declared curried arrow's result defaults to as local as the arguments
     before it, so a less local result says so. *)
  let curried_global t ~(curried : Mode.Const.t) (side : Arrow_modes.Side.t) =
    (not (Mode.Locality.equal curried.locality Global))
    && Mode.Locality.equal (side_locality t side) Global
    &&
    match effective t side, t.modes with
    | Var _, Some _ -> false
    | Var _, None -> true
    (* Its locality is written ([side_atoms]), or, a mode parameter's, is
       [global] anyway. *)
    | Fixed _, _ -> false
    | Var_at _, Some _ -> false
    | Var_at _, None -> not t.declaration
  ;;

  (* What the arguments [captured] are known to be on [axis] as read back: a
     variable printed by name or [_] is not known. *)
  let held t captured (T axis : Mode.Axis.Any.t) =
    let module C = (val Mode.Axis.chain axis) in
    List.map captured ~f:(fun side ->
      match Arrow_modes.Side.on_axis (effective t side) axis with
      | Point (point, _) -> Some (C.index point)
      | Var var ->
        (match t.modes with
         | Some _ -> None
         | None -> Some (C.index (Mode.Const.get (Mode.Var.lower var) axis))))
  ;;

  (* Whether a curried arrow's result, after the arguments [captured], is what
     it reads back as written without a mode: in a declaration [curried], their
     join, with the default [curry]; else the partial application holding them
     ([Curried_capture]), so exactly its upper bound, each of them known, with
     [Curried_capture.unwritten_curry]. Then it is printed so, as writing its
     mode would bound the curry. *)
  let curried_default
    t
    ~(curried : Mode.Const.t)
    ~captured
    ~crossing
    ({ res; curry; _ } : Arrow_modes.t)
    ~res_ty
    =
    let fixed (side : Arrow_modes.Side.t) =
      match effective t side, t.modes with
      | Fixed const, _ -> Some const
      | Var var, None ->
        let lower = Mode.Var.lower var in
        Option.some_if (Mode.Const.equal lower (Mode.Var.upper var)) lower
      | (Var _ | Var_at _), _ -> None
    in
    let curry_within expected =
      Curried_capture.curry_reads_back curry ~expected
    in
    match fixed res with
    | None -> false
    | Some res when t.declaration ->
      let res =
        if crosses_access t ~crossing ~position:`Res res_ty
        then { res with access = curried.access }
        else res
      in
      Mode.Const.equal res curried
      && curry_within Arrow_modes.default_curry_const.locality
    | Some res ->
      List.for_all Mode.Axis.Any.all ~f:(fun (T axis as any) ->
        let module C = (val Mode.Axis.chain axis) in
        (match axis with
         | Access | Ownership ->
           crosses_access t ~crossing ~position:`Res res_ty
         | Stage | Provenance | Locality -> false)
        || [%equal: int option]
             (Curried_capture.known_upper any ~held:(held t captured any))
             (Some (C.index (Mode.Const.get res axis))))
      && curry_within
           (Curried_capture.unwritten_curry
              ~held:(held t captured (T Locality)))
  ;;

  (* The first [Link] with an abbreviation printed by name, on the way to the
     canonical type. *)
  let rec abbreviation t ty =
    match ty with
    | TVar ({ state = Link _; abbreviation = Some abbreviation; _ } as var)
      when t.abbreviations abbreviation.name
           && not (Hash_set.mem t.abbreviating var.id) ->
      Some (var, abbreviation)
    | TVar { state = Link target; _ } -> abbreviation t target
    | _ -> None
  ;;

  let rec ty_to_string
    ?curried
    ?captured
    ~(polarity : Variance.t)
    ?(on_spine = false)
    ?(crossing = Crossing_position.Exact)
    t
    ~prec
    ty
    =
    let canonical = canonical_ty ty in
    match canonical, t.recursive, abbreviation t ty with
    | ty, Some (body, name), _ when phys_equal ty body -> name
    | _, _, Some (var, abbreviation) ->
      abbreviated ~polarity ~crossing t ~prec var abbreviation
    | (TRecord { id; _ } | TVariant { id; _ }), _, None ->
      render_cycle
        t
        id
        ~name:(fun () -> cycle_name t id canonical)
        ~render:(fun () -> structure ~polarity ~crossing t ~prec canonical)
    | _ ->
      (match ty with
       | TVar { id; state = Link _; _ } ->
         render_cycle
           t
           id
           ~name:(fun () -> cycle_name t id canonical)
           ~render:(fun () ->
             structure
               ?curried
               ?captured
               ~polarity
               ~on_spine
               ~crossing
               t
               ~prec
               canonical)
       | _ ->
         structure
           ?curried
           ?captured
           ~polarity
           ~on_spine
           ~crossing
           t
           ~prec
           canonical)

  and abbreviated
    ~(polarity : Variance.t)
    ?(crossing = Crossing_position.Exact)
    t
    ~prec
    (var : _ Var.t)
    { name; args }
    =
    Hash_set.add t.abbreviating var.id;
    let printed = structure ~polarity ~crossing t ~prec (TCon (name, args)) in
    Hash_set.remove t.abbreviating var.id;
    printed

  and structure
    ?(curried = Arrow_modes.default_const)
    ?(captured = [])
    ~(polarity : Variance.t)
    ?(on_spine = false)
    ?(crossing = Crossing_position.Exact)
    t
    ~prec
    ty
    =
    let parens_if cond s = if cond then "(" ^ s ^ ")" else s in
    match canonical_ty ty with
    | TCon (name, []) -> print_type_name t name
    | TCon (name, args) ->
      let print_arg = function
        | ATy ty -> ty_to_string ~polarity:Invariant t ~prec:0 ty
        (* A row argument may be a code context's, so its entries are written
           with their modes and whether they are assigned. *)
        | ARow row ->
          row_to_string
            ~argument:true
            t
            row
            ~label:(fun name -> "`" ^ name)
            ~context:true
        | AMode mode -> mode_arg_to_string ~bindable:true t mode
      in
      let formatted_args =
        match
          Option.bind (Builtin_type.find name) ~f:(fun b -> b.mode_sugar)
        with
        | Some { arity; default } when List.length args = arity ->
          (match List.rev args with
           | AMode mode :: ATy last :: rev_prefix ->
             let prefix = List.map (List.rev rev_prefix) ~f:print_arg in
             let prec = if held_mode_present ~default t mode then 1 else 0 in
             let last_ty = ty_to_string ~polarity:Invariant t ~prec last in
             let last =
               match held_mode ~default ~bindable:true t mode with
               | None -> last_ty
               | Some mode -> sprintf "%s @@ %s" last_ty mode
             in
             prefix @ [ last ]
           | _ -> List.map args ~f:print_arg)
        | _ -> List.map args ~f:print_arg
      in
      sprintf
        "%s[%s]"
        (print_type_name t name)
        (String.concat ~sep:", " formatted_args)
    | TArrow (arg, res, modes) ->
      let arg_polarity = Variance.compose ~outer:polarity Contravariant in
      let arg_str =
        ty_to_string
          ~polarity:arg_polarity
          ~crossing:(Crossing_position.off_spine crossing)
          t
          ~prec:1
          arg
      in
      let arg_mode =
        mode_side
          ~polarity:arg_polarity
          t
          modes.arg
          ~crossing
          ~ty:arg
          ~position:`Arg
      in
      let ty1 = arg_str ^ arg_mode in
      let res_is_arrow =
        match canonical_ty res with
        | TArrow _ -> true
        | _ -> false
      in
      let curried =
        if res_is_arrow
        then
          (* As read back: a named argument adds nothing to the default. *)
          Arrow_modes.join_known
            curried
            (effective t modes.arg)
            ~var:(fun var ->
              match t.modes with
              | Some _ -> Mode.Const.min, Mode.Const.max
              | None ->
                let lower = Mode.Var.lower var in
                lower, lower)
        else Arrow_modes.default_const
      in
      let res_captured =
        if res_is_arrow then captured @ [ modes.arg ] else []
      in
      (* A curried result read back written without a mode as it is
         ([Curried_capture]), decided once the rendering is counted. *)
      let partial =
        res_is_arrow
        && (not t.curried_moded)
        && (not t.declaration)
        &&
        match t.modes, modes.res with
        | Some mode_printer, Var var ->
          (match t.counting with
           | Some _ ->
             Mode_printing.partial
               mode_printer
               var
               ~captured:res_captured
               ~curry:
                 (Option.some_if
                    (t.signature
                     && not (Mode_relation.unwritten_curry_is_any t.relation))
                    modes.curry);
             false
           | None -> Mode_printing.elided mode_printer var)
        | _ -> false
      in
      let global = curried_global t ~curried modes.res in
      (* A curried arrow's result written without a mode reads back as its
         partial application ([Curried_capture]). Where the printing is read
         back, one not [bare] is written with a mode, even the default's. *)
      let bare =
        partial
        || ((not t.curried_moded)
            && curried_default
                 t
                 ~curried
                 ~captured:res_captured
                 ~crossing
                 modes
                 ~res_ty:res)
      in
      let moded_function_value =
        res_is_arrow && (Option.is_some t.modes || t.curried_moded) && not bare
      in
      let unwritten =
        (not moded_function_value)
        && ((is_default_side
               ~curried
               ~crossing
               ~position:`Res
               t
               modes.res
               ~ty:res
             && not global)
            || bare)
      in
      let curry_requires_local =
        match modes.curry with
        | Fixed const -> Mode.Locality.equal const.locality Local
        | Var_at { locality; _ } -> Mode.Locality.equal locality Local
        | Var var -> Mode.Locality.equal (Mode.Var.lower var).locality Local
      in
      let is_unbounded_curry =
        match modes.curry with
        | Fixed const -> Mode.Locality.equal const.locality Local
        | Var_at { locality; _ } -> Mode.Locality.equal locality Local
        | Var var -> Mode.Locality.equal (Mode.Var.upper var).locality Local
      in
      let res_on_spine = on_spine && is_unbounded_curry in
      (match t.counting, t.modes, polarity, modes.curry with
       | Some _, Some mode_printer, (Contravariant | Invariant), Var curry
         when t.signature
              && (not curry_requires_local)
              && not (Mode_relation.unwritten_curry_is_any t.relation) ->
         (match modes.res with
          | Var res_var
            when res_is_arrow && (not t.curried_moded) && is_unbounded_curry ->
            Mode_printing.callback_curry mode_printer ~res:res_var ~curry
          | _ -> Mode_printing.bound_curry mode_printer curry)
       | _ -> ());
      let curried_callback =
        match t.modes, modes.res, modes.curry with
        | Some mode_printer, Var res_var, Var curry ->
          Mode_printing.is_curried_callback mode_printer ~res:res_var ~curry
        | _ -> false
      in
      let curried_mode_candidate =
        t.signature
        && (not t.curried_moded)
        && (not bare)
        && (not (Mode_relation.unwritten_curry_is_any t.relation))
        && res_is_arrow
        && (curry_requires_local
            || curried_callback
            || (on_spine
                && Variance.equal polarity Covariant
                &&
                match modes.curry, effective t modes.res with
                | Fixed const, _ -> Mode.Locality.equal const.locality Local
                | Var_at { locality; _ }, _ ->
                  Mode.Locality.equal locality Local
                | Var var, (Var _ | Var_at _) ->
                  Mode.Locality.equal (Mode.Var.upper var).locality Local
                | Var _, Fixed _ -> false))
      in
      let compute_res_mode ~bracketed =
        let res_polarity =
          if curried_mode_candidate
             && curry_requires_local
             && not (Variance.equal polarity Covariant)
          then Variance.Invariant
          else polarity
        in
        match
          ( mode_text
              ~curried
              ~polarity:res_polarity
              ~crossing
              t
              modes.res
              ~ty:res
              ~position:`Res
          , global )
        with
        | _ when bare -> None
        | Unwritten, _ when moded_function_value ->
          Some (locality_atom (side_locality t modes.res))
        | text, false -> Mode_text.to_string ~bracketed text
        | Unwritten, true -> Some "global"
        | Var_name name, true -> Some name
        | Written text, true -> Some (text ^ " global")
        | Inline _, true -> assert false
      in
      let res_curried =
        if not res_is_arrow
        then Arrow_modes.default_const
        else if unwritten
        then curried
        else
          Arrow_modes.override_known
            curried
            (effective t modes.res)
            ~var:(fun var ->
              match t.modes with
              | Some _ -> Mode.Const.min, Mode.Const.max
              | None ->
                let lower = Mode.Var.lower var in
                lower, lower)
      in
      if curried_mode_candidate
      then (
        let res_mode = compute_res_mode ~bracketed:true in
        let ty2 =
          ty_to_string
            t
            ~curried:res_curried
            ~captured:res_captured
            ~polarity
            ~on_spine:res_on_spine
            ~crossing
            ~prec:0
            res
        in
        match res_mode with
        | Some mode ->
          parens_if (prec > 0) (sprintf "%s -> @(%s) %s" ty1 mode ty2)
        | None -> parens_if (prec > 0) (sprintf "%s -> %s" ty1 ty2))
      else (
        let ty2 =
          ty_to_string
            t
            ~curried:res_curried
            ~captured:res_captured
            ~polarity
            ~on_spine:res_on_spine
            ~crossing
            ~prec:(if unwritten then 0 else 1)
            res
        in
        let res =
          Option.value_map
            (compute_res_mode ~bracketed:false)
            ~default:""
            ~f:(( ^ ) " @ ")
        in
        parens_if (prec > 0) (sprintf "%s -> %s%s" ty1 ty2 res))
    | TTuple [] -> "()"
    | TTuple tys ->
      parens_if
        (prec > 1)
        (List.map
           tys
           ~f:
             (ty_to_string
                ~polarity
                ~crossing:(Crossing_position.off_spine crossing)
                t
                ~prec:2)
         |> String.concat ~sep:" * ")
    | TCoroutine { arg; yield; ret; frame; modes } ->
      (* Coroutines' modes never cross: [Unify] relates them exactly. *)
      let crossing = Crossing_position.Exact in
      let moded ~polarity ~position ty side =
        let mode = mode_side ~polarity ~crossing t side ~ty ~position in
        let prec = if String.is_empty mode then 0 else 1 in
        ty_to_string ~polarity ~crossing t ~prec ty ^ mode
      in
      let arg_polarity = Variance.compose ~outer:polarity Contravariant in
      let arg_str =
        ty_to_string ~polarity:arg_polarity ~crossing t ~prec:1 arg
        ^ mode_side
            ~polarity:arg_polarity
            ~crossing
            t
            modes.arg
            ~ty:arg
            ~position:`Arg
      in
      let yield_str = moded ~polarity ~position:`Res yield modes.yield in
      let frame_str =
        match canonical_ty frame, polarity with
        | TFrame _, (Contravariant | Invariant | Bivariant) when t.signature ->
          (* Only a frame a value gives is sealed, with what it allows. *)
          "_"
        | _ -> ty_to_string ~polarity:Invariant ~crossing t ~prec:0 frame
      in
      let unboxed_closure =
        is_never ret
        && Arrow_modes.same_side modes.ret Coroutine_modes.unboxed_closure_ret
      in
      if unboxed_closure
      then sprintf "(%s => %s)[%s]" arg_str yield_str frame_str
      else
        sprintf
          "(%s =[%s]=> %s)[%s]"
          arg_str
          yield_str
          (moded ~polarity ~position:`Res ret modes.ret)
          frame_str
    (* A literal's frame has no name: written [_] in an interface, which seals
       it ([Type_env]'s frame wildcards), with what it allows. *)
    | TFrame { id; args = _ } as frame when t.signature ->
      let ability =
        match id with
        | Sealed { ability; _ } -> ability
        | Literal _ -> t.frame_ability frame
      in
      (match Frame_ability.to_string ability with
       | None -> "_"
       | Some ability -> "_ : " ^ ability)
    | TFrame { id = Literal { loc; id = _ }; args = _ } ->
      sprintf "<coroutine at %s>" (Loc.to_string loc)
    | TFrame { id = Sealed { value; index; ability }; args = _ } ->
      sprintf
        "<frame %d of %s%s>"
        index
        (Canonical_name.to_string value)
        (match Frame_ability.to_string ability with
         | None -> ""
         | Some ability -> " : " ^ ability)
    | TCode { inner; context; mode } ->
      let prec =
        if mode_side_present ~crossing t mode ~ty:inner ~position:`Code
        then 1
        else 0
      in
      let inner_str =
        ty_to_string
          ~polarity:Invariant
          ~crossing:(Crossing_position.off_spine crossing)
          t
          ~prec
          inner
      in
      let mode_str =
        mode_side ~polarity:Invariant t mode ~crossing ~ty:inner ~position:`Code
      in
      let context_str = row_to_string t context ~label:Fn.id ~context:true in
      sprintf "<%s%s>%s" inner_str mode_str context_str
    | TRecord { row; _ } -> record_to_string t row
    | TVariant { row; _ } -> variant_to_string t row
    | TPackage pkg -> package_to_string ~polarity t pkg
    | TImplicit { param; body } ->
      let sig_str = implicit_sig_to_string t param in
      let prev = t.self_prefixes in
      t.self_prefixes
      <- (Module_path.self param.self [], Some param.param) :: prev;
      let body_str =
        Exn.protect
          ~finally:(fun () -> t.self_prefixes <- prev)
          ~f:(fun () ->
            ty_to_string ~on_spine ~polarity ~crossing t ~prec:0 body)
      in
      let s = sprintf "{%s : %s} -> %s" param.param sig_str body_str in
      if prec > 0 then "(" ^ s ^ ")" else s
    | TVar var ->
      bounded_var_name
        t
        var
        ~is_sized:(Var.is_sized_ty var)
        ~prefix:""
        ~bounds:(fun _ -> [])

  and with_types_to_string t (with_types : implicit_with_type list) =
    List.map with_types ~f:(fun { module_path; name; params; rhs } ->
      let added_param_ids =
        List.filter_map params ~f:(function
          | ATy ty ->
            (match canonical_ty ty with
             | TVar v ->
               Hash_set.add t.decl_param_ids v.id;
               Some v.id
             | _ -> None)
          | ARow row ->
            (match canonical_row row with
             | RVar v ->
               Hash_set.add t.decl_param_ids v.id;
               Some v.id
             | _ -> None)
          | AMode _ -> None)
      in
      Exn.protect
        ~finally:(fun () ->
          List.iter added_param_ids ~f:(Hash_set.remove t.decl_param_ids))
        ~f:(fun () ->
          let qualified = String.concat ~sep:"." (module_path @ [ name ]) in
          let head =
            match params with
            | [] -> qualified
            | params ->
              List.map params ~f:(function
                | ATy ty -> ty_to_string ~polarity:Invariant t ~prec:0 ty
                | ARow row -> record_to_string t row
                | AMode mode ->
                  mode_arg_to_string ~bindable:false t mode ^ " : mode")
              |> String.concat ~sep:", "
              |> sprintf "%s[%s]" qualified
          in
          sprintf
            " with type %s = %s"
            head
            (ty_to_string ~polarity:Invariant t ~prec:0 rhs)))
    |> String.concat ~sep:""

  and implicit_sig_to_string t (param : implicit_sig) =
    let base =
      match param.sig_name, param.inline_sig with
      | Some cn, _ -> print_type_name t cn
      | None, Some psig ->
        package_sig_to_string ~polarity:Variance.Invariant t psig
      | None, None ->
        if Set.is_empty param.named_sigs
        then "sig end"
        else
          Set.to_list param.named_sigs
          |> List.map ~f:(fun cn -> "include " ^ print_type_name t cn)
          |> String.concat ~sep:" "
          |> sprintf "sig %s end"
    in
    base ^ with_types_to_string t param.with_types

  and package_to_string ~polarity t (pkg : package_sig) =
    match pkg.name with
    | Some cn -> sprintf "(module %s)" (print_type_name t cn)
    | None -> sprintf "(module %s)" (package_sig_to_string ~polarity t pkg)

  and package_sig_to_string ~polarity t (pkg : package_sig) =
    let prev = t.self_prefixes in
    t.self_prefixes <- (pkg.self, None) :: prev;
    let items =
      Exn.protect
        ~finally:(fun () -> t.self_prefixes <- prev)
        ~f:(fun () ->
          List.map pkg.items ~f:(package_item_to_string ~polarity t))
    in
    match items with
    | [] -> "sig end"
    | _ -> sprintf "sig %s end" (String.concat ~sep:" " items)

  and package_modality t params modality printed =
    match
      Member_modality.to_string modality ~param:(fun index ->
        match List.nth params index with
        | Some (AMode mode) -> mode_arg_to_string ~bindable:false t mode
        | Some (ATy _ | ARow _) | None -> "?")
    with
    | None -> printed
    | Some mode -> printed ^ " @@ " ^ mode

  and package_item_to_string ~polarity t = function
    | PType { name; params; kind } ->
      let added_param_ids =
        List.filter_map params ~f:(function
          | ATy ty ->
            (match canonical_ty ty with
             | TVar v ->
               Hash_set.add t.decl_param_ids v.id;
               Some v.id
             | _ -> None)
          | ARow row ->
            (match canonical_row row with
             | RVar v ->
               Hash_set.add t.decl_param_ids v.id;
               Some v.id
             | _ -> None)
          | AMode _ -> None)
      in
      Exn.protect
        ~finally:(fun () ->
          List.iter added_param_ids ~f:(Hash_set.remove t.decl_param_ids))
        ~f:(fun () ->
          let head =
            match params with
            | [] -> name
            | params ->
              List.map params ~f:(function
                | ATy ty -> ty_to_string ~polarity:Invariant t ~prec:0 ty
                | ARow row -> record_to_string t row
                | AMode mode ->
                  mode_arg_to_string ~bindable:false t mode ^ " : mode")
              |> String.concat ~sep:", "
              |> sprintf "%s[%s]" name
          in
          match kind with
          | PAbstract -> sprintf "type %s" head
          | PAlias ty ->
            sprintf
              "type %s = %s"
              head
              (ty_to_string ~polarity:Invariant t ~prec:0 ty)
          | PVariant [] -> sprintf "type %s = |" head
          | PVariant ctors ->
            let ctors =
              List.map ctors ~f:(fun (cname, args, modalities) ->
                match args with
                | [] -> cname
                | args ->
                  List.map2_exn args modalities ~f:(fun arg modality ->
                    let printed =
                      ty_to_string ~polarity:Invariant t ~prec:0 arg
                    in
                    let printed =
                      match canonical_ty arg with
                      | TTuple _ | TArrow _ -> "(" ^ printed ^ ")"
                      | _ -> printed
                    in
                    package_modality t params modality printed)
                  |> String.concat ~sep:" * "
                  |> sprintf "%s of %s" cname)
              |> String.concat ~sep:" | "
            in
            sprintf "type %s = %s" head ctors
          | PRecord fields ->
            let fields =
              List.map fields ~f:(fun (fname, fty, modality) ->
                let printed =
                  match modality, canonical_ty fty with
                  | (Meet _ | Param _), TArrow _ ->
                    "(" ^ ty_to_string ~polarity:Invariant t ~prec:0 fty ^ ")"
                  | _ -> ty_to_string ~polarity:Invariant t ~prec:0 fty
                in
                sprintf
                  "%s : %s"
                  fname
                  (package_modality t params modality printed))
              |> String.concat ~sep:"; "
            in
            sprintf "type %s = { %s }" head fields)
    | PVal { name; mut_; unsized = _; ty; stage; provenance; access } ->
      let kw = if mut_ then "val mut" else "val" in
      let val_pol = if mut_ then Variance.Invariant else polarity in
      let printed_ty = ty_to_string ~polarity:val_pol t ~prec:0 ty in
      let modality_suffix =
        match Value_modality.atoms { stage; provenance; access } with
        | [] -> ""
        | atoms -> " @@ " ^ String.concat ~sep:" " atoms
      in
      sprintf "%s %s : %s%s" kw name printed_ty modality_suffix
    | PException { name; args; modalities } ->
      (match args with
       | [] -> sprintf "exception %s" name
       | args ->
         let args =
           List.map2_exn args modalities ~f:(fun arg modality ->
             let printed = ty_to_string ~polarity:Invariant t ~prec:0 arg in
             let printed =
               match canonical_ty arg with
               | TTuple _ | TArrow _ -> "(" ^ printed ^ ")"
               | _ -> printed
             in
             package_modality t [] modality printed)
           |> String.concat ~sep:" * "
         in
         sprintf "exception %s of %s" name args)
    | PModule { name; sig_ } ->
      sprintf "module %s : %s" name (package_sig_to_string ~polarity t sig_)
    | PModule_alias { name; target } ->
      sprintf "module %s = %s" name (print_module_path t target)
    | PModule_type { name; sig_ } ->
      sprintf
        "module type %s = %s"
        name
        (package_sig_to_string ~polarity:Invariant t sig_)

  and variant_to_string t row =
    let entries, tail =
      sorted_row_entries
        t
        row
        ~context:false
        ~label:(fun tag -> "`" ^ tag)
        ~row_var_name
        ~presence_var_name
        ~entry:(fun tag ty ~mode:_ ~assigned_presence:_ ~assigned:_ ->
          match canonical_ty ty with
          | TCon (name, [])
            when Option.equal
                   Builtin_type.Kind.equal
                   (Builtin_type.find_kind name)
                   (Some Unit) -> tag
          | _ ->
            sprintf
              "%s of %s"
              tag
              (ty_to_string ~polarity:Invariant t ~prec:0 ty))
    in
    let entries = String.concat entries ~sep:" | " in
    match entries, tail with
    | entries, None -> "[" ^ entries ^ "]"
    | "", Some tail -> "[" ^ tail ^ "]"
    | entries, Some tail -> "[" ^ entries ^ "; " ^ tail ^ "]"

  and mode_atom_string t side =
    match effective t side with
    | Fixed const ->
      (match
         side_atoms ~access:true ~curried:Arrow_modes.default_const const
       with
       | [] -> "global"
       | atoms -> String.concat ~sep:" " atoms)
    | Var var ->
      (match t.modes, t.counting with
       | None, _ -> mode_var_name t var
       | Some modes, Some _ ->
         Mode_printing.count
           modes
           var
           ~side:`Arg
           ~reads_access:true
           ~polarity:Invariant
           ~bindable:false;
         "_"
       | Some modes, None ->
         (match Mode_printing.side modes var ~bindable:false with
          | `Anonymous -> "_"
          | `Name name -> name
          | `Atoms _ | `Inline _ -> assert false))
    | Var_at { var; locality } ->
      let at name = locality_atom locality ^ " " ^ name in
      (match t.modes, t.counting with
       | None, _ -> at (mode_var_name t var)
       | Some modes, Some _ ->
         Mode_printing.count
           modes
           var
           ~side:`Mode_arg
           ~reads_access:true
           ~polarity:Invariant
           ~bindable:false;
         at "_"
       | Some modes, None ->
         (match Mode_printing.side modes var ~bindable:false with
          | `Anonymous -> at "_"
          | `Name name -> at name
          | `Atoms _ | `Inline _ -> assert false))

  and locks_suffix t locks =
    match locks with
    | [] -> ""
    | locks ->
      let printed =
        List.map locks ~f:(function
          | Mode.Lock_chain.Lock.Closure var ->
            (match t.modes with
             | None -> "closure"
             | Some _ ->
               "closure " ^ mode_atom_string t (Arrow_modes.Side.Var var))
          | Region -> "region"
          | Exclave -> "exclave")
      in
      sprintf " under [%s]" (String.concat ~sep:"; " printed)

  (* [guard] is [None] for an assignment made whatever the presences. *)
  and assign_to_string t guard (assign : assign_constraint) =
    let ty = ty_to_string ~polarity:Invariant t ~prec:1 assign.ty in
    let inner = mode_atom_string t assign.inner in
    let outer = mode_atom_string t assign.outer in
    let locks = locks_suffix t assign.locks in
    sprintf
      "%sassign(%s : %s @ %s <= %s%s)"
      (match guard with
       | None -> ""
       | Some guard -> guard ^ " => ")
      assign.name
      ty
      inner
      outer
      locks

  and row_bound_to_string t lower (bound : bound) =
    let row_str = row_to_string t bound.row ~label:Fn.id ~context:true in
    let except =
      if Set.is_empty bound.shadowed
      then ""
      else
        sprintf
          " except [%s]"
          (String.concat ~sep:"; " (Set.to_list bound.shadowed))
    in
    let locks = locks_suffix t bound.locks in
    sprintf "%s <= %s%s%s" lower row_str except locks

  and row_var_name t var =
    let first_appearance = not (Hashtbl.mem t.names var.id) in
    let name =
      bounded_var_name
        t
        var
        ~is_sized:(Var.is_sized_row var)
        ~prefix:".."
        ~bounds:(fun name ->
          List.map var.bounds ~f:(row_bound_to_string t name))
    in
    if first_appearance
    then
      List.iter (Var.row_implicits var) ~f:(fun cn ->
        if not
             (Queue.mem
                t.row_implicits
                (name, cn)
                ~equal:(fun (n1, c1) (n2, c2) ->
                  String.equal n1 n2 && Canonical_name.equal c1 c2))
        then Queue.enqueue t.row_implicits (name, cn));
    name

  (* A bound is printed with its lower variable, unless only the upper one keeps
     it, as a generic variable does for a variable it is not generalized with. A
     lower variable not printed otherwise is named here, so prints its bounds
     later. *)
  and presence_var_name t (var : (presence, presence_bound) Var.t) =
    Option.iter t.counting ~f:(fun counts ->
      Hashtbl.incr counts var.id;
      if Option.is_some t.modes
         && List.exists var.bounds ~f:(function
           | If_assigned _ -> true
           | At_most _ | At_least _ | If_present _ -> false)
      then Hashtbl.incr counts var.id);
    let others side =
      List.filter_map var.bounds ~f:(fun bound ->
        match side, bound with
        | `Upper, At_most other | `Lower, At_least other ->
          (match canonical_presence other with
           | PVar other when not (phys_equal other var) -> Some other
           | PVar _ | Present | Absent -> None)
        | `Upper, (At_least _ | If_present _ | If_assigned _)
        | `Lower, (At_most _ | If_present _ | If_assigned _) -> None)
      |> List.dedup_and_sort ~compare:(fun (a : _ Var.t) b ->
        Int.compare a.id b.id)
    in
    let keeps_bound_to_var (lower : (presence, presence_bound) Var.t) =
      List.exists lower.bounds ~f:(function
        | At_most bound ->
          (match canonical_presence bound with
           | PVar bound -> phys_equal bound var
           | Present | Absent -> false)
        | At_least _ | If_present _ | If_assigned _ -> false)
    in
    bounded_var_name t var ~is_sized:true ~prefix:"" ~bounds:(fun name ->
      let uppers =
        List.map (others `Upper) ~f:(fun upper ->
          sprintf "%s <= %s" name (presence_var_name t upper))
      in
      let lowers =
        List.filter (others `Lower) ~f:(fun lower ->
          if keeps_bound_to_var lower
          then (
            if not (Hashtbl.mem t.names lower.id)
            then ignore (presence_var_name t lower : string);
            false)
          else true)
        |> List.map ~f:(fun lower ->
          sprintf "%s <= %s" (presence_var_name t lower) name)
      in
      let equalities =
        List.filter_map var.bounds ~f:(function
          | If_present (ty1, ty2) when not (same_ty ty1 ty2) ->
            Some (equality t name ty1 ty2)
          | If_assigned assign when Option.is_some t.modes ->
            Some (assign_to_string t (Some name) assign)
          | If_present _ | If_assigned _ | At_most _ | At_least _ -> None)
      in
      uppers @ lowers @ equalities)

  and equality t presence ty1 ty2 =
    let s1 = ty_to_string ~polarity:Invariant t ~prec:0 ty1 in
    let s2 = ty_to_string ~polarity:Invariant t ~prec:0 ty2 in
    sprintf "%s => %s = %s" presence s1 s2

  and record_to_string t row =
    row_to_string t row ~label:(fun name -> "`" ^ name) ~context:false

  and row_to_string ?argument t row ~label ~context =
    match row with
    | RVar { id; state = Link _; _ } ->
      render_cycle
        t
        id
        ~name:(fun () ->
          Hashtbl.find_or_add t.cycle_names id ~default:(fun () ->
            ".." ^ name t (next_index t) ~weak:false))
        ~render:(fun () -> row_structure ?argument t row ~label ~context)
    | _ -> row_structure ?argument t row ~label ~context

  and row_structure ?argument t row ~label ~context =
    let entries, tail =
      sorted_row_entries
        ?argument
        t
        row
        ~context
        ~label
        ~row_var_name
        ~presence_var_name
        ~entry:(fun name ty ~mode ~assigned_presence ~assigned ->
          let relation = t.relation in
          t.relation <- Mode_relation.of_row relation ~context;
          let unconstrained_write_summary (entry_modes : Entry_modes.t) =
            Option.is_none t.modes
            &&
            match assigned_presence, entry_modes.write with
            | PVar _, Var var ->
              Mode.Const.equal (Mode.Var.lower var) Mode.Const.min
              && Mode.Const.equal (Mode.Var.upper var) Mode.Const.max
            | _ -> false
          in
          let has_read =
            match context, mode with
            | true, Some (entry_modes : Entry_modes.t) ->
              mode_side_present
                ~crossing:Exact
                t
                entry_modes.read
                ~ty
                ~position:`Code
            | false, _ | true, None -> false
          in
          let has_write =
            match context, mode, assigned_presence with
            | true, Some (entry_modes : Entry_modes.t), (Present | PVar _) ->
              (not (unconstrained_write_summary entry_modes))
              && not (reads_back_as_one t entry_modes.read entry_modes.write)
            | _ -> false
          in
          let ty_str =
            ty_to_string
              ~polarity:Invariant
              t
              ~prec:(if has_read || has_write then 1 else 0)
              ty
          in
          let read_mode, write_mode =
            match context, mode with
            | true, Some (entry_modes : Entry_modes.t) ->
              let read =
                mode_side
                  ~polarity:Invariant
                  t
                  entry_modes.read
                  ~crossing:Exact
                  ~ty
                  ~position:`Code
              in
              let write =
                match assigned_presence with
                | Absent -> ""
                | Present | PVar _ ->
                  if unconstrained_write_summary entry_modes
                  then ""
                  else (
                    let write =
                      mode_text
                        ~polarity:Invariant
                        t
                        entry_modes.write
                        ~crossing:Exact
                        ~ty
                        ~position:`Code
                    in
                    if reads_back_as_one t entry_modes.read entry_modes.write
                    then ""
                    else
                      " <- "
                      ^ Option.value
                          (Mode_text.to_string write)
                          ~default:"global")
              in
              read, write
            | false, _ | true, None -> "", ""
          in
          t.relation <- relation;
          sprintf "%s : %s%s%s%s" name assigned ty_str read_mode write_mode)
    in
    "{" ^ String.concat ~sep:"; " (entries @ Option.to_list tail) ^ "}"
  ;;

  let rec bounds t =
    match Queue.dequeue t.bounded with
    | None -> []
    | Some (Bounds bounds_of_var) ->
      let these = bounds_of_var () in
      these @ bounds t
    | Some (Kept (Row_bound { lower; bound; _ })) ->
      let lower =
        match canonical_row (RVar lower) with
        | RVar var -> row_var_name t var
        | row -> row_to_string t row ~label:Fn.id ~context:true
      in
      row_bound_to_string t lower bound :: bounds t
    | Some (Kept (If_present_kept { ty1; ty2; _ })) when same_ty ty1 ty2 ->
      bounds t
    | Some (Kept (If_present_kept { presence; ty1; ty2; _ })) ->
      (match canonical_presence (PVar presence) with
       | PVar var ->
         let this = equality t (presence_var_name t var) ty1 ty2 in
         this :: bounds t
       | Present ->
         let this =
           sprintf
             "%s = %s"
             (ty_to_string ~polarity:Invariant t ~prec:0 ty1)
             (ty_to_string ~polarity:Invariant t ~prec:0 ty2)
         in
         this :: bounds t
       | Absent -> bounds t)
    | Some (Kept (If_assigned_kept { presence; assign; _ })) ->
      if Option.is_some t.modes
      then (
        match canonical_presence (PVar presence) with
        | PVar var ->
          let this =
            assign_to_string t (Some (presence_var_name t var)) assign
          in
          this :: bounds t
        | Present ->
          let this = assign_to_string t None assign in
          this :: bounds t
        | Absent -> bounds t)
      else bounds t
  ;;

  (* Renders with [render] once, on a copy, to find the assignment variables
     named once, so in no bound either, to elide, then for real. The copy prints
     the bounds it reaches, not those queued before, which print with [t]. *)
  let eliding ?(side_polarities = Int.Table.create ()) t ~render =
    t.side_polarities <- side_polarities;
    let counts = Int.Table.create () in
    let copy =
      { t with
        names = Hashtbl.copy t.names
      ; cycle_names = Hashtbl.copy t.cycle_names
      ; printing = Hashtbl.copy t.printing
      ; introduced = Hashtbl.copy t.introduced
      ; bounded = Queue.create ()
      ; pointer_free = Queue.create ()
      ; unsized_vars = Queue.create ()
      ; row_implicits = Queue.create ()
      ; decl_param_ids = Hash_set.copy t.decl_param_ids
      ; kept = Hash_set.copy t.kept
      ; elided = Hash_set.copy t.elided
      ; counting = Some counts
      }
    in
    ignore (render copy : string);
    ignore (bounds copy : string list);
    (* A declaration's mode variables are its parameters, related to nothing, so
       print by name, and there is no [with] to settle. *)
    if not t.declaration
    then Option.iter t.modes ~f:(fun modes -> Mode_printing.settle modes);
    Hashtbl.iteri counts ~f:(fun ~key:id ~data:count ->
      if count = 1 && not (Hashtbl.mem t.names id) then Hash_set.add t.elided id);
    render t
  ;;

  let ty ?(atomic = false) t ty =
    let side_polarities =
      side_variances
        ty
        ~con:(fun _ -> None)
        ~opaque:(fun ty ->
          Option.map (abbreviation t ty) ~f:(fun (_, { args; _ }) -> args))
    in
    eliding ~side_polarities t ~render:(fun t ->
      Hashtbl.clear t.introduced;
      ty_to_string
        ~polarity:Covariant
        ~on_spine:true
        ~crossing:(if t.exact then Exact else Spine)
        t
        ~prec:(if atomic then 2 else 0)
        ty)
  ;;

  let package_sig t (pkg : package_sig) =
    let side_polarities =
      side_variances
        (TPackage pkg)
        ~con:(fun _ -> None)
        ~opaque:(fun ty ->
          Option.map (abbreviation t ty) ~f:(fun (_, { args; _ }) -> args))
    in
    eliding ~side_polarities t ~render:(fun t ->
      Hashtbl.clear t.introduced;
      match pkg.name with
      | Some cn -> print_type_name t cn
      | None -> package_sig_to_string ~polarity:Covariant t pkg)
  ;;

  let mode_arg t mode =
    eliding t ~render:(fun t -> mode_arg_to_string ~bindable:false t mode)
  ;;

  let declaration t name params =
    eliding t ~render:(fun t ->
      Hashtbl.clear t.introduced;
      match params with
      | [] -> t.type_name name
      | params ->
        List.map params ~f:(function
          | ATy ty -> ty_to_string ~polarity:Invariant t ~prec:0 ty
          | ARow row -> record_to_string t row
          | AMode mode -> mode_arg_to_string ~bindable:false t mode ^ " : mode")
        |> String.concat ~sep:", "
        |> sprintf "%s[%s]" (t.type_name name))
  ;;

  let context t row =
    eliding t ~render:(fun t ->
      Hashtbl.clear t.introduced;
      row_to_string t row ~label:Fn.id ~context:true)
  ;;

  let recursive t ty ~name =
    eliding t ~render:(fun t ->
      Hashtbl.clear t.introduced;
      let body = canonical_ty ty in
      t.recursive <- Some (body, name);
      let printed =
        match abbreviation t ty with
        | Some (var, abbreviation) ->
          abbreviated ~polarity:Invariant t ~prec:0 var abbreviation
        | None -> structure ~polarity:Invariant t ~prec:0 body
      in
      t.recursive <- None;
      printed)
  ;;

  let with_types t wt = eliding t ~render:(fun t -> with_types_to_string t wt)

  let with_self_prefix t ~prefix ~param ~f =
    let prev = t.self_prefixes in
    t.self_prefixes <- (prefix, param) :: prev;
    Exn.protect ~finally:(fun () -> t.self_prefixes <- prev) ~f
  ;;

  let register_param t (arg : arg) =
    match arg with
    | ATy ty ->
      (match canonical_ty ty with
       | TVar v ->
         Hash_set.add t.decl_param_ids v.id;
         var_name t v
       | _ -> ty_to_string ~polarity:Invariant t ~prec:0 ty)
    | ARow row ->
      (match canonical_row row with
       | RVar v ->
         Hash_set.add t.decl_param_ids v.id;
         ".." ^ var_name t v
       | _ -> record_to_string t row)
    | AMode mode -> mode_arg_to_string ~bindable:false t mode ^ " : mode"
  ;;

  let weak t = t.weak || Option.exists t.modes ~f:Mode_printing.weak

  let where t =
    let layout_constraints =
      List.map (Queue.to_list t.pointer_free) ~f:(fun name ->
        name ^ " : pointer_free")
      @ List.map (Queue.to_list t.unsized_vars) ~f:(fun name ->
        name ^ " : unsized")
      @ List.map (Queue.to_list t.row_implicits) ~f:(fun (name, cn) ->
        sprintf "%s : %s" name (print_type_name t cn))
    in
    let modes =
      match t.modes with
      | None -> layout_constraints
      | Some modes ->
        (* A guard not of a variable printed is of one not in the type. *)
        let layout_name layout =
          Hashtbl.find_or_add
            t.layout_names
            (Mode.Layout.id layout)
            ~default:(fun () -> name t (next_index t) ~weak:true)
        in
        layout_constraints @ Mode_printing.constraints modes ~layout_name
    in
    (match bounds t with
     | [] -> ""
     | bounds -> " where " ^ String.concat ~sep:", " bounds)
    ^
    match modes with
    | [] -> ""
    | modes -> " with " ^ String.concat ~sep:" and " modes
  ;;
end

let to_string_hum ty =
  let printer = Printer.create () in
  let ty = Printer.ty printer ty in
  ty ^ Printer.where printer
;;

module Snapshot = struct
  type t =
    { tys : (ty, Nothing.t) var Int.Table.t
    ; rows : (row, bound) var Int.Table.t
    ; presences : (presence, presence_bound) var Int.Table.t
    }

  let create () =
    { tys = Int.Table.create ()
    ; rows = Int.Table.create ()
    ; presences = Int.Table.create ()
    }
  ;;

  (* Shares the copy of each variable, so cycles through links end. *)
  let var table (var : (_, _) var) ~copy =
    match Hashtbl.find table var.id with
    | Some copied -> copied
    | None ->
      let copied = { var with state = Generic } in
      Hashtbl.set table ~key:var.id ~data:copied;
      copied.state
      <- (match var.state with
          | Link linked -> Link (copy linked)
          | (Unbound _ | Generic) as state -> state);
      copied
  ;;

  let rec ty t = function
    | TCon (name, args) -> TCon (name, List.map args ~f:(arg t))
    | TArrow (a, b, modes) -> TArrow (ty t a, ty t b, modes)
    | TTuple tys -> TTuple (List.map tys ~f:(ty t))
    | TCoroutine { arg; yield; ret; frame; modes } ->
      TCoroutine
        { arg = ty t arg
        ; yield = ty t yield
        ; ret = ty t ret
        ; frame = ty t frame
        ; modes
        }
    | TFrame { id; args } -> TFrame { id; args = List.map args ~f:(ty t) }
    | TCode { inner; context; mode } ->
      TCode { inner = ty t inner; context = row t context; mode }
    | TRecord { id; row = r } -> TRecord { id; row = row t r }
    | TVariant { id; row = r } -> TVariant { id; row = row t r }
    | TPackage pkg -> TPackage (package_sig t pkg)
    | TImplicit { param; body } ->
      TImplicit
        { param =
            { param with
              with_types =
                List.map param.with_types ~f:(fun w ->
                  { w with
                    params = List.map w.params ~f:(arg t)
                  ; rhs = ty t w.rhs
                  })
            ; sig_types =
                List.map param.sig_types ~f:(fun (n, st) ->
                  n, Option.map st ~f:(ty t))
            ; inline_sig = Option.map param.inline_sig ~f:(package_sig t)
            }
        ; body = ty t body
        }
    | TVar v -> TVar (var t.tys v ~copy:(ty t))

  and package_sig t (pkg : package_sig) : package_sig =
    { pkg with items = List.map pkg.items ~f:(package_item t) }

  and package_item t : package_item -> package_item = function
    | PType { name; params; kind } ->
      let params = List.map params ~f:(arg t) in
      let kind =
        match kind with
        | PAbstract -> PAbstract
        | PAlias ty' -> PAlias (ty t ty')
        | PVariant ctors ->
          PVariant
            (List.map ctors ~f:(fun (cname, args, mods) ->
               cname, List.map args ~f:(ty t), mods))
        | PRecord fields ->
          PRecord
            (List.map fields ~f:(fun (fname, fty, fmod) ->
               fname, ty t fty, fmod))
      in
      PType { name; params; kind }
    | PVal v -> PVal { v with ty = ty t v.ty }
    | PException e -> PException { e with args = List.map e.args ~f:(ty t) }
    | PModule { name; sig_ } -> PModule { name; sig_ = package_sig t sig_ }
    | PModule_type { name; sig_ } ->
      PModule_type { name; sig_ = package_sig t sig_ }
    | PModule_alias _ as item -> item

  and row t = function
    | REmpty -> REmpty
    | RExtend (label, p, assigned, mode, entry, rest) ->
      RExtend
        (label, presence t p, presence t assigned, mode, ty t entry, row t rest)
    | RVar v -> RVar (var t.rows v ~copy:(row t))

  and presence t = function
    | (Present | Absent) as p -> p
    | PVar v -> PVar (var t.presences v ~copy:(presence t))

  and arg t = function
    | ATy a -> ATy (ty t a)
    | ARow r -> ARow (row t r)
    | AMode _ as mode -> mode
  ;;
end

let has_generic_variable ty =
  let generic ~guarded:_ (var : (_, _) Var.t) =
    match var.state with
    | Generic -> Error ()
    | Unbound _ | Link _ -> Ok ()
  in
  Result.is_error
    (iter_ty
       { ty = generic
       ; row = generic
       ; presence = generic
       ; mode = (fun _ -> Ok ())
       }
       ty)
;;
