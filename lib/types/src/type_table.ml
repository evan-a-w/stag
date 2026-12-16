open! Import
module Type_mode_arg = Mode_arg

module Mode_side = struct
  type t =
    | Fixed of Mode.Const.t
    | Var of int
    | Var_at of int * Mode.Locality.t
  [@@deriving compare, equal, sexp_of]
end

module Mode_arg = struct
  type t =
    | Fixed of Mode.Stage.t * Mode.Provenance.t
    | Var of int
  [@@deriving compare, equal, sexp_of]
end

module Arg = struct
  type t =
    | Ty of int
    | Row of int
    | Mode of Mode_arg.t
  [@@deriving compare, equal, sexp_of]
end

module Package_type_kind = struct
  type t =
    | Abstract
    | Alias of int
    | Variant of (string * int list * Member_modality.t list) list
    | Record of (string * int * Member_modality.t) list
  [@@deriving compare, equal, sexp_of]
end

module Package_sig = struct
  type item =
    | Type of
        { name : string
        ; params : Arg.t list
        ; kind : Package_type_kind.t
        }
    | Val of
        { name : string
        ; mut_ : bool
        ; unsized : bool
        ; ty : int
        ; stage : Mode.Stage.t
        ; provenance : Mode.Provenance.t
        ; access : Mode.Access.t
        }
    | Exception of
        { name : string
        ; args : int list
        ; modalities : Member_modality.t list
        }
    | Module of
        { name : string
        ; sig_ : t
        }
    | Module_alias of
        { name : string
        ; target : Module_path.t
        }
    | Module_type of
        { name : string
        ; sig_ : t
        }

  and t =
    { self : Module_path.t
    ; items : item list
    ; name : Canonical_name.t option
    }
  [@@deriving compare, equal, sexp_of]
end

module Entry = struct
  module T = struct
    type t =
      | Con of Canonical_name.t * Arg.t list
      | Arrow of
          { arg : int
          ; res : int
          ; arg_mode : Mode_side.t
          ; res_mode : Mode_side.t
          ; curry : Mode_side.t
          }
      | Tuple of int list
      | Coroutine of
          { arg : int
          ; yield : int
          ; ret : int
          ; frame : int
          ; arg_mode : Mode_side.t
          ; yield_mode : Mode_side.t
          ; ret_mode : Mode_side.t
          }
      | Frame of Frame_id.t * int list
      | Code of
          { inner : int
          ; context : int
          ; mode : Mode_side.t
          }
      | Record of int
      | Variant of int
      | Package of Package_sig.t
      | Ty_var of int
      | Row_empty
      | Row_extend of
          { label : string
          ; presence : int
          ; assigned : int
          ; modes : (Mode_side.t * Mode_side.t) option
          ; ty : int
          ; rest : int
          }
      | Row_var of int
      | Present
      | Absent
      | Presence_var of int
    [@@deriving compare, equal, sexp_of]
  end

  include T
  include Comparator.Make (T)
end

type t = { entries : Entry.t array } [@@deriving equal, sexp_of]

let entries t = t.entries

module Builder = struct
  (* Variables are keyed by identity: their ids are only unique among those of
     one [Fresh] (or mode id source), and a type may mix several. *)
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

    let remove t key =
      Hashtbl.change t.table (t.id key) ~f:(fun bucket ->
        match
          List.Assoc.remove
            (Option.value bucket ~default:[])
            key
            ~equal:phys_equal
        with
        | [] -> None
        | bucket -> Some bucket)
    ;;
  end

  module Numbering = struct
    type 'k t =
      { numbers : ('k, int) By_identity.t
      ; mutable next : int
      }

    let create ~id = { numbers = By_identity.create ~id; next = 0 }

    let number t key =
      match By_identity.find t.numbers key with
      | Some n -> n
      | None ->
        let n = t.next in
        t.next <- n + 1;
        By_identity.set t.numbers key n;
        n
    ;;
  end

  let var_id (var : (_, _) Type.Var.t) = var.id

  (* The index of a structure reached through linked variables, taken only if a
     cycle reaches one of them while its children are written. *)
  module Pending = struct
    type t = { mutable index : int option }
  end

  (* A record or variant (by id, unique among them) has its index taken before
     its children are written, so that they may refer to it; a linked variable
     has that of its target, or its pending one while that is written. *)
  type t =
    { entries : Entry.t option Queue.t
    ; mutable consed : (Entry.t, int, Entry.comparator_witness) Map.t
    ; records : int Int.Table.t
    ; linked_tys : ((Type.ty, Nothing.t) Type.Var.t, int) By_identity.t
    ; linked_rows : ((Type.row, Type.bound) Type.Var.t, int) By_identity.t
    ; linked_presences :
        ((Type.presence, Type.presence_bound) Type.Var.t, int) By_identity.t
    ; following_tys : ((Type.ty, Nothing.t) Type.Var.t, Pending.t) By_identity.t
    ; following_rows :
        ((Type.row, Type.bound) Type.Var.t, Pending.t) By_identity.t
    ; ty_vars : (Type.ty, Nothing.t) Type.Var.t Numbering.t
    ; row_vars : (Type.row, Type.bound) Type.Var.t Numbering.t
    ; presence_vars :
        (Type.presence, Type.presence_bound) Type.Var.t Numbering.t
    ; mode_vars : Mode.Var.t Numbering.t
    ; modes : Mode.Var.t Queue.t (** By number. *)
    }

  let create () =
    { entries = Queue.create ()
    ; consed = Map.empty (module Entry)
    ; records = Int.Table.create ()
    ; linked_tys = By_identity.create ~id:var_id
    ; linked_rows = By_identity.create ~id:var_id
    ; linked_presences = By_identity.create ~id:var_id
    ; following_tys = By_identity.create ~id:var_id
    ; following_rows = By_identity.create ~id:var_id
    ; ty_vars = Numbering.create ~id:var_id
    ; row_vars = Numbering.create ~id:var_id
    ; presence_vars = Numbering.create ~id:var_id
    ; mode_vars = Numbering.create ~id:Mode.Var.id
    ; modes = Queue.create ()
    }
  ;;

  let add t entry =
    match Map.find t.consed entry with
    | Some index -> index
    | None ->
      let index = Queue.length t.entries in
      Queue.enqueue t.entries (Some entry);
      t.consed <- Map.set t.consed ~key:entry ~data:index;
      index
  ;;

  let reserve t =
    let index = Queue.length t.entries in
    Queue.enqueue t.entries None;
    index
  ;;

  let fill t index entry = Queue.set t.entries index (Some entry)

  (* [index], which the linked variables [chain] lead to, is theirs. *)
  let memo table chain index =
    List.iter chain ~f:(fun var -> By_identity.set table var index);
    index
  ;;

  let pending_index t (pending : Pending.t) =
    match pending.index with
    | Some index -> index
    | None ->
      let index = reserve t in
      pending.index <- Some index;
      index
  ;;

  (* The entry [make] makes, reached through the linked variables [chain]. *)
  let through t ~linked ~following ~chain ~make =
    match chain with
    | [] -> add t (make ())
    | _ :: _ ->
      let pending = { Pending.index = None } in
      List.iter chain ~f:(fun var -> By_identity.set following var pending);
      let entry = make () in
      List.iter chain ~f:(By_identity.remove following);
      let index =
        match pending.index with
        | None -> add t entry
        | Some index ->
          fill t index entry;
          index
      in
      memo linked chain index
  ;;

  (* The index of the linked variable [var] if known or being written, else
     [follow ()]. *)
  let link t ~linked ~following ~chain var ~follow =
    match By_identity.find linked var with
    | Some index -> memo linked chain index
    | None ->
      (match By_identity.find following var with
       | Some pending -> memo linked chain (pending_index t pending)
       | None ->
         if List.mem chain var ~equal:phys_equal
         then raise_s [%message "Type_table.Builder: a cycle of links"];
         follow ())
  ;;

  let mode_var t var =
    let before = t.mode_vars.next in
    let n = Numbering.number t.mode_vars var in
    if n = before then Queue.enqueue t.modes var;
    n
  ;;

  let side t : Arrow_modes.Side.t -> Mode_side.t = function
    | Fixed const -> Fixed const
    | Var var -> Var (mode_var t var)
    | Var_at { var; locality; why = _ } -> Var_at (mode_var t var, locality)
  ;;

  let mode_arg t : Type_mode_arg.t -> Mode_arg.t = function
    | Fixed { stage; provenance } -> Fixed (stage, provenance)
    | Var var -> Var (mode_var t var)
  ;;

  let rec ty t (ty' : Type.ty) = linked_ty t ty' ~chain:[]

  (* [ty'], reached through the linked variables [chain] (none: directly). *)
  and linked_ty t (ty' : Type.ty) ~chain =
    match ty' with
    | TVar ({ state = Link target; _ } as var) ->
      link
        t
        ~linked:t.linked_tys
        ~following:t.following_tys
        ~chain
        var
        ~follow:(fun () -> linked_ty t target ~chain:(var :: chain))
    | TVar ({ state = Unbound _ | Generic; _ } as var) ->
      memo t.linked_tys chain (add t (Ty_var (Numbering.number t.ty_vars var)))
    | TRecord { id; row = r } ->
      record t id r ~chain ~make:(fun row -> Entry.Record row)
    | TVariant { id; row = r } ->
      record t id r ~chain ~make:(fun row -> Entry.Variant row)
    | TCon _
    | TArrow _
    | TTuple _
    | TCode _
    | TPackage _
    | TImplicit _
    | TCoroutine _
    | TFrame _ ->
      through
        t
        ~linked:t.linked_tys
        ~following:t.following_tys
        ~chain
        ~make:(fun () -> structure t ty')

  and structure t (ty' : Type.ty) : Entry.t =
    match ty' with
    | TCon (name, args) -> Con (name, List.map args ~f:(arg t))
    | TArrow (a, r, modes) ->
      let arg = ty t a in
      let res = ty t r in
      Arrow
        { arg
        ; res
        ; arg_mode = side t modes.arg
        ; res_mode = side t modes.res
        ; curry = side t modes.curry
        }
    | TTuple tys -> Tuple (List.map tys ~f:(ty t))
    | TCoroutine { arg; yield; ret; frame; modes } ->
      let arg = ty t arg in
      let yield = ty t yield in
      let ret = ty t ret in
      let frame = ty t frame in
      Coroutine
        { arg
        ; yield
        ; ret
        ; frame
        ; arg_mode = side t modes.arg
        ; yield_mode = side t modes.yield
        ; ret_mode = side t modes.ret
        }
    | TFrame { id; args } -> Frame (id, List.map args ~f:(ty t))
    | TCode { inner; context; mode } ->
      let inner = ty t inner in
      let context = row t context in
      Code { inner; context; mode = side t mode }
    | TPackage pkg -> Package (package_sig t pkg)
    | TImplicit _ ->
      raise_s
        [%message "Type_table.Builder: unresolved TImplicit in code value"]
    | TVar _ | TRecord _ | TVariant _ ->
      raise_s [%message "Type_table.Builder: not a structure"]

  and package_sig t (pkg : Type.package_sig) : Package_sig.t =
    { self = pkg.self
    ; items = List.map pkg.items ~f:(package_item t)
    ; name = pkg.name
    }

  and package_item t : Type.package_item -> Package_sig.item = function
    | PType { name; params; kind } ->
      let params = List.map params ~f:(arg t) in
      let kind : Package_type_kind.t =
        match kind with
        | PAbstract -> Abstract
        | PAlias ty' -> Alias (ty t ty')
        | PVariant ctors ->
          Variant
            (List.map ctors ~f:(fun (cname, args, mods) ->
               cname, List.map args ~f:(ty t), mods))
        | PRecord fields ->
          Record
            (List.map fields ~f:(fun (fname, fty, fmod) ->
               fname, ty t fty, fmod))
      in
      Type { name; params; kind }
    | PVal { name; mut_; unsized; ty = ty'; stage; provenance; access } ->
      Val { name; mut_; unsized; ty = ty t ty'; stage; provenance; access }
    | PException { name; args; modalities } ->
      Exception { name; args = List.map args ~f:(ty t); modalities }
    | PModule { name; sig_ } -> Module { name; sig_ = package_sig t sig_ }
    | PModule_alias { name; target } -> Module_alias { name; target }
    | PModule_type { name; sig_ } ->
      Module_type { name; sig_ = package_sig t sig_ }

  and record t id r ~chain ~make =
    match Hashtbl.find t.records id with
    | Some index -> memo t.linked_tys chain index
    | None ->
      let index = memo t.linked_tys chain (reserve t) in
      Hashtbl.set t.records ~key:id ~data:index;
      fill t index (make (row t r));
      index

  and row t row' = linked_row t row' ~chain:[]

  and linked_row t (row' : Type.row) ~chain =
    match row' with
    | REmpty -> memo t.linked_rows chain (add t Row_empty)
    | RVar ({ state = Link target; _ } as var) ->
      link
        t
        ~linked:t.linked_rows
        ~following:t.following_rows
        ~chain
        var
        ~follow:(fun () -> linked_row t target ~chain:(var :: chain))
    | RVar ({ state = Unbound _ | Generic; _ } as var) ->
      memo
        t.linked_rows
        chain
        (add t (Row_var (Numbering.number t.row_vars var)))
    | RExtend (label, presence', assigned', modes, ty', rest) ->
      let extend () : Entry.t =
        let assigned = presence t assigned' in
        let presence = presence t presence' in
        let ty = ty t ty' in
        let rest = row t rest in
        let modes =
          Option.map modes ~f:(fun ({ read; write } : Entry_modes.t) ->
            side t read, side t write)
        in
        Row_extend { label; presence; assigned; modes; ty; rest }
      in
      through
        t
        ~linked:t.linked_rows
        ~following:t.following_rows
        ~chain
        ~make:extend

  (* A presence has no children, so reaches no cycle. *)
  and presence t (presence' : Type.presence) =
    match presence' with
    | Present -> add t Present
    | Absent -> add t Absent
    | PVar ({ state = Link target; _ } as var) ->
      (match By_identity.find t.linked_presences var with
       | Some index -> index
       | None ->
         let index = presence t target in
         By_identity.set t.linked_presences var index;
         index)
    | PVar ({ state = Unbound _ | Generic; _ } as var) ->
      add t (Presence_var (Numbering.number t.presence_vars var))

  and arg t : Type.arg -> Arg.t = function
    | ATy ty' -> Ty (ty t ty')
    | ARow row' -> Row (row t row')
    | AMode mode -> Mode (mode_arg t mode)
  ;;

  let finish t ~fix =
    let modes = Queue.to_array t.modes in
    let fixed = fix (Array.to_list modes) in
    let point n = Map.find fixed (Mode.Var.id modes.(n)) in
    let side : Mode_side.t -> Mode_side.t = function
      | Fixed _ as side -> side
      | Var n as side ->
        (match point n with
         | Some const -> Fixed const
         | None -> side)
      | Var_at (n, locality) as side ->
        (match point n with
         | Some const -> Fixed { const with locality }
         | None -> side)
    in
    let mode_arg : Mode_arg.t -> Mode_arg.t = function
      | Fixed _ as arg -> arg
      | Var n as arg ->
        (match point n with
         | Some { stage; provenance; _ } -> Fixed (stage, provenance)
         | None -> arg)
    in
    let rec finish_package_sig (pkg : Package_sig.t) : Package_sig.t =
      { pkg with items = List.map pkg.items ~f:finish_package_item }
    and finish_package_item : Package_sig.item -> Package_sig.item = function
      | Type { name; params; kind } ->
        Type
          { name
          ; params =
              List.map params ~f:(function
                | Mode arg -> Arg.Mode (mode_arg arg)
                | (Ty _ | Row _) as arg -> arg)
          ; kind
          }
      | Module { name; sig_ } -> Module { name; sig_ = finish_package_sig sig_ }
      | Module_type { name; sig_ } ->
        Module_type { name; sig_ = finish_package_sig sig_ }
      | (Val _ | Exception _ | Module_alias _) as item -> item
    in
    let entry : Entry.t -> Entry.t = function
      | Con (name, args) ->
        Con
          ( name
          , List.map args ~f:(function
              | Mode arg -> Arg.Mode (mode_arg arg)
              | (Ty _ | Row _) as arg -> arg) )
      | Arrow { arg; res; arg_mode; res_mode; curry } ->
        Arrow
          { arg
          ; res
          ; arg_mode = side arg_mode
          ; res_mode = side res_mode
          ; curry = side curry
          }
      | Code { inner; context; mode } ->
        Code { inner; context; mode = side mode }
      | Coroutine c ->
        Coroutine
          { c with
            arg_mode = side c.arg_mode
          ; yield_mode = side c.yield_mode
          ; ret_mode = side c.ret_mode
          }
      | Package pkg -> Package (finish_package_sig pkg)
      | Row_extend { label; presence; assigned; modes; ty; rest } ->
        Row_extend
          { label
          ; presence
          ; assigned
          ; modes =
              Option.map modes ~f:(fun (read, write) -> side read, side write)
          ; ty
          ; rest
          }
      | ( Tuple _
        | Frame _
        | Record _
        | Variant _
        | Ty_var _
        | Row_empty
        | Row_var _
        | Present
        | Absent
        | Presence_var _ ) as entry -> entry
    in
    { entries =
        Queue.to_array t.entries
        |> Array.map ~f:(fun e -> entry (Option.value_exn e))
    }
  ;;
end

(* The kind of what an entry makes, and those of its children: what [of_entries]
   checks. *)
module Kind = struct
  type t =
    | Ty
    | Row
    | Presence
  [@@deriving equal, sexp_of]

  let of_entry : Entry.t -> t = function
    | Con _
    | Arrow _
    | Tuple _
    | Coroutine _
    | Frame _
    | Code _
    | Record _
    | Variant _
    | Package _
    | Ty_var _ -> Ty
    | Row_empty | Row_extend _ | Row_var _ -> Row
    | Present | Absent | Presence_var _ -> Presence
  ;;

  let rec package_sig_children (pkg : Package_sig.t) =
    List.concat_map pkg.items ~f:(function
      | Type { params; kind; name = _ } ->
        let param_children =
          List.filter_map params ~f:(function
            | Ty i -> Some (Ty, i)
            | Row i -> Some (Row, i)
            | Mode _ -> None)
        in
        let kind_children =
          match kind with
          | Abstract -> []
          | Alias i -> [ Ty, i ]
          | Variant ctors ->
            List.concat_map ctors ~f:(fun (_, args, _) ->
              List.map args ~f:(fun i -> Ty, i))
          | Record fields -> List.map fields ~f:(fun (_, i, _) -> Ty, i)
        in
        param_children @ kind_children
      | Val { ty; _ } -> [ Ty, ty ]
      | Exception { args; _ } -> List.map args ~f:(fun i -> Ty, i)
      | Module { sig_; _ } | Module_type { sig_; _ } ->
        package_sig_children sig_
      | Module_alias _ -> [])
  ;;

  let children : Entry.t -> (t * int) list = function
    | Con (_, args) ->
      List.filter_map args ~f:(function
        | Ty i -> Some (Ty, i)
        | Row i -> Some (Row, i)
        | Mode _ -> None)
    | Arrow { arg; res; _ } -> [ Ty, arg; Ty, res ]
    | Tuple tys -> List.map tys ~f:(fun i -> Ty, i)
    | Coroutine { arg; yield; ret; frame; _ } ->
      [ Ty, arg; Ty, yield; Ty, ret; Ty, frame ]
    | Frame (_, args) -> List.map args ~f:(fun i -> Ty, i)
    | Code { inner; context; _ } -> [ Ty, inner; Row, context ]
    | Record row | Variant row -> [ Row, row ]
    | Package pkg -> package_sig_children pkg
    | Row_extend { presence; assigned; ty; rest; _ } ->
      [ Presence, presence; Presence, assigned; Ty, ty; Row, rest ]
    | Ty_var _ | Row_empty | Row_var _ | Present | Absent | Presence_var _ -> []
  ;;
end

(* Whether a cycle through [entry] is a type: one through a type constructor (an
   application, an arrow, a code type, a record, a variant or a package), not
   only through tuples, row extensions and presences. *)
let guards : Entry.t -> bool = function
  | Con _
  | Arrow _
  | Coroutine _
  | Frame _
  | Code _
  | Record _
  | Variant _
  | Package _ -> true
  | Tuple _
  | Ty_var _
  | Row_empty
  | Row_extend _
  | Row_var _
  | Present
  | Absent
  | Presence_var _ -> false
;;

(* An error if a cycle of [entries] (whose references are in range) has no entry
   that [guards] it. *)
let check_guarded entries =
  let module State = struct
    type t =
      | Unvisited
      | Visiting
      | Visited
  end
  in
  let states = Array.create ~len:(Array.length entries) State.Unvisited in
  let rec visit index =
    match states.(index) with
    | State.Visited -> Ok ()
    | Visiting ->
      Or_error.error_s
        [%message
          "Type_table: a cycle through no type constructor" (index : int)]
    | Unvisited when guards entries.(index) ->
      states.(index) <- Visited;
      Ok ()
    | Unvisited ->
      states.(index) <- Visiting;
      let%map.Or_error () =
        List.fold_result
          (Kind.children entries.(index))
          ~init:()
          ~f:(fun () (_, child) -> visit child)
      in
      states.(index) <- Visited
  in
  List.fold_result
    (List.init (Array.length entries) ~f:Fn.id)
    ~init:()
    ~f:(fun () index -> visit index)
;;

let of_entries entries =
  let kind_of index =
    if index >= 0 && index < Array.length entries
    then Some (Kind.of_entry entries.(index))
    else None
  in
  let%bind.Or_error () =
    Array.to_list entries
    |> List.mapi ~f:(fun index entry ->
      Kind.children entry
      |> List.map ~f:(fun (expected, child) ->
        match kind_of child with
        | None ->
          Or_error.error_s
            [%message "Type_table: no such entry" (index : int) (child : int)]
        | Some kind when Kind.equal kind expected -> Ok ()
        | Some (kind : Kind.t) ->
          Or_error.error_s
            [%message
              "Type_table: an entry of another kind"
                (index : int)
                (child : int)
                (kind : Kind.t)
                (expected : Kind.t)])
      |> Or_error.all_unit)
    |> Or_error.all_unit
  in
  let%map.Or_error () = check_guarded entries in
  { entries }
;;

let is_ty t index =
  index >= 0
  && index < Array.length t.entries
  && Kind.equal (Kind.of_entry t.entries.(index)) Ty
;;

module Materialiser = struct
  type table = t

  (* An entry being made, and the variable standing for it where it is reached
     again (a cycle), linked to what it makes once made. *)
  type 'a making = { mutable placeholder : 'a option }

  type t =
    { table : table
    ; fresh : Fresh.t
    ; tys : Type.ty Int.Table.t
    ; rows : Type.row Int.Table.t
    ; presences : Type.presence Int.Table.t
    ; making_tys : (Type.ty, Nothing.t) Type.Var.t making Int.Table.t
    ; making_rows : (Type.row, Type.bound) Type.Var.t making Int.Table.t
    ; ty_vars : Type.ty Int.Table.t
    ; row_vars : Type.row Int.Table.t
    ; presence_vars : Type.presence Int.Table.t
    ; mode_vars : Mode.Var.t Int.Table.t
    ; param_tys : Type.ty Int.Map.t
    ; param_rows : Type.row Int.Map.t
    ; param_modes : Mode.Var.t Int.Map.t
    ; self_ids : int Int.Table.t
    }

  let create table fresh =
    { table
    ; fresh
    ; tys = Int.Table.create ()
    ; rows = Int.Table.create ()
    ; presences = Int.Table.create ()
    ; making_tys = Int.Table.create ()
    ; making_rows = Int.Table.create ()
    ; ty_vars = Int.Table.create ()
    ; row_vars = Int.Table.create ()
    ; presence_vars = Int.Table.create ()
    ; mode_vars = Int.Table.create ()
    ; param_tys = Int.Map.empty
    ; param_rows = Int.Map.empty
    ; param_modes = Int.Map.empty
    ; self_ids = Int.Table.create ()
    }
  ;;

  let freshen_self_id t old_id =
    Hashtbl.find_or_add t.self_ids old_id ~default:(fun () -> Fresh.id t.fresh)
  ;;

  let remap_path t path =
    if Module_path.mentions_self path
    then Module_path.remap_self path ~f:(freshen_self_id t)
    else path
  ;;

  let remap_cn t (cn : Canonical_name.t) =
    if Module_path.mentions_self cn.module_
    then Canonical_name.create (remap_path t cn.module_) cn.name
    else cn
  ;;

  let why = Mode.Reason.create "the code's recorded type"

  let mode_var t n ~rank =
    match Map.find t.param_modes n with
    | Some var -> var
    | None ->
      Hashtbl.find_or_add t.mode_vars n ~default:(fun () ->
        Mode.Var.create (Fresh.modes t.fresh) ~rank)
  ;;

  let side t ~rank : Mode_side.t -> Arrow_modes.Side.t = function
    | Fixed const -> Fixed const
    | Var n -> Var (mode_var t n ~rank)
    | Var_at (n, locality) -> Var_at { var = mode_var t n ~rank; locality; why }
  ;;

  let invalid index =
    raise_s
      [%message
        "Type_table.Materialiser: an entry [of_entries] rejects" (index : int)]
  ;;

  (* Entry [index] made once by [make]. Reached again while made, it is the
     variable [var] makes, linked to what [make] makes: the entry, as a linked
     variable is written. *)
  let made made_table making_table index ~make ~var ~of_var =
    match Hashtbl.find made_table index with
    | Some made -> made
    | None ->
      (match Hashtbl.find making_table index with
       | Some making ->
         let placeholder =
           match making.placeholder with
           | Some placeholder -> placeholder
           | None ->
             let placeholder = var () in
             making.placeholder <- Some placeholder;
             placeholder
         in
         of_var placeholder
       | None ->
         let making = { placeholder = None } in
         Hashtbl.set making_table ~key:index ~data:making;
         let made = make () in
         Hashtbl.remove making_table index;
         let made =
           match making.placeholder with
           | None -> made
           | Some placeholder ->
             Type.Var.set_state placeholder (Link made);
             of_var placeholder
         in
         Hashtbl.set made_table ~key:index ~data:made;
         made)
  ;;

  let rec ty t index ~rank : Type.ty =
    made
      t.tys
      t.making_tys
      index
      ~var:(fun () -> Fresh.var t.fresh ~rank)
      ~of_var:(fun var -> Type.TVar var)
      ~make:(fun () ->
        let ty index = ty t index ~rank in
        let row index = row t index ~rank in
        let side = side t ~rank in
        match t.table.entries.(index) with
        | Con (name, args) ->
          TCon
            ( remap_cn t name
            , List.map args ~f:(function
                | Ty i -> Type.ATy (ty i)
                | Row i -> Type.ARow (row i)
                | Mode (Fixed (stage, provenance)) ->
                  Type.AMode (Fixed { stage; provenance })
                | Mode (Var n) -> Type.AMode (Var (mode_var t n ~rank))) )
        | Arrow { arg; res; arg_mode; res_mode; curry } ->
          let arg = ty arg in
          let res = ty res in
          TArrow
            ( arg
            , res
            , { arg = side arg_mode; res = side res_mode; curry = side curry }
            )
        | Tuple tys -> TTuple (List.map tys ~f:ty)
        | Coroutine { arg; yield; ret; frame; arg_mode; yield_mode; ret_mode }
          ->
          let arg = ty arg in
          let yield = ty yield in
          let ret = ty ret in
          let frame = ty frame in
          TCoroutine
            { arg
            ; yield
            ; ret
            ; frame
            ; modes =
                { arg = side arg_mode
                ; yield = side yield_mode
                ; ret = side ret_mode
                }
            }
        | Frame (id, args) -> TFrame { id; args = List.map args ~f:ty }
        | Code { inner; context; mode } ->
          let inner = ty inner in
          TCode { inner; context = row context; mode = side mode }
        | Record r -> Fresh.record t.fresh (row r)
        | Variant r -> Fresh.variant t.fresh (row r)
        | Package pkg -> Type.TPackage (package_sig t ~rank pkg)
        | Ty_var n ->
          (match Map.find t.param_tys n with
           | Some var -> var
           | None ->
             Hashtbl.find_or_add t.ty_vars n ~default:(fun () ->
               Type.TVar (Fresh.var t.fresh ~rank)))
        | Row_empty
        | Row_extend _
        | Row_var _
        | Present
        | Absent
        | Presence_var _ -> invalid index)

  and package_sig t ~rank (pkg : Package_sig.t) : Type.package_sig =
    { self = remap_path t pkg.self
    ; items = List.map pkg.items ~f:(package_item t ~rank)
    ; name = Option.map pkg.name ~f:(remap_cn t)
    }

  and package_item t ~rank (item : Package_sig.item) : Type.package_item =
    match item with
    | Type { name; params; kind } ->
      let param_tys = ref t.param_tys in
      let param_rows = ref t.param_rows in
      let param_modes = ref t.param_modes in
      let params =
        List.map params ~f:(fun (arg : Arg.t) ->
          match arg with
          | Ty i ->
            (match t.table.entries.(i) with
             | Ty_var n ->
               let v = Type.TVar (Type.Var.create (Fresh.id t.fresh) Generic) in
               param_tys := Map.set !param_tys ~key:n ~data:v;
               Type.ATy v
             | _ -> Type.ATy (ty t i ~rank))
          | Row i ->
            (match t.table.entries.(i) with
             | Row_var n ->
               let v = Type.RVar (Type.Var.create (Fresh.id t.fresh) Generic) in
               param_rows := Map.set !param_rows ~key:n ~data:v;
               Type.ARow v
             | _ -> Type.ARow (row t i ~rank))
          | Mode (Var n) ->
            let v = Mode.Var.create_generic (Fresh.modes t.fresh) in
            param_modes := Map.set !param_modes ~key:n ~data:v;
            Type.AMode (Var v)
          | Mode (Fixed (stage, provenance)) ->
            Type.AMode (Fixed { stage; provenance }))
      in
      let sub =
        if List.is_empty params
        then t
        else
          { t with
            tys = Int.Table.create ()
          ; rows = Int.Table.create ()
          ; making_tys = Int.Table.create ()
          ; making_rows = Int.Table.create ()
          ; param_tys = !param_tys
          ; param_rows = !param_rows
          ; param_modes = !param_modes
          }
      in
      let kind : Type.package_type_kind =
        match kind with
        | Abstract -> PAbstract
        | Alias i -> PAlias (ty sub i ~rank)
        | Variant ctors ->
          PVariant
            (List.map ctors ~f:(fun (cname, args, mods) ->
               cname, List.map args ~f:(fun i -> ty sub i ~rank), mods))
        | Record fields ->
          PRecord
            (List.map fields ~f:(fun (fname, i, fmod) ->
               fname, ty sub i ~rank, fmod))
      in
      PType { name; params; kind }
    | Val { name; mut_; unsized; ty = i; stage; provenance; access } ->
      PVal { name; mut_; unsized; ty = ty t i ~rank; stage; provenance; access }
    | Exception { name; args; modalities } ->
      PException
        { name; args = List.map args ~f:(fun i -> ty t i ~rank); modalities }
    | Module { name; sig_ } -> PModule { name; sig_ = package_sig t ~rank sig_ }
    | Module_alias { name; target } ->
      PModule_alias { name; target = remap_path t target }
    | Module_type { name; sig_ } ->
      PModule_type { name; sig_ = package_sig t ~rank sig_ }

  and row t index ~rank : Type.row =
    made
      t.rows
      t.making_rows
      index
      ~var:(fun () -> Fresh.var t.fresh ~rank)
      ~of_var:(fun var -> Type.RVar var)
      ~make:(fun () ->
        match t.table.entries.(index) with
        | Row_empty -> REmpty
        | Row_var n ->
          (match Map.find t.param_rows n with
           | Some var -> var
           | None ->
             Hashtbl.find_or_add t.row_vars n ~default:(fun () ->
               Type.RVar (Fresh.var t.fresh ~rank)))
        | Row_extend { label; presence = p; assigned; modes; ty = ty'; rest } ->
          let p = presence t p ~rank in
          let assigned = presence t assigned ~rank in
          let ty' = ty t ty' ~rank in
          let rest = row t rest ~rank in
          let modes =
            Option.map modes ~f:(fun (read, write) ->
              Entry_modes.create
                ~read:(side t ~rank read)
                ~write:(side t ~rank write))
          in
          RExtend (label, p, assigned, modes, ty', rest)
        | Con _
        | Arrow _
        | Tuple _
        | Coroutine _
        | Frame _
        | Code _
        | Record _
        | Variant _
        | Package _
        | Ty_var _
        | Present
        | Absent
        | Presence_var _ -> invalid index)

  and presence t index ~rank : Type.presence =
    Hashtbl.find_or_add t.presences index ~default:(fun () ->
      match t.table.entries.(index) with
      | Present -> Present
      | Absent -> Absent
      | Presence_var n ->
        Hashtbl.find_or_add t.presence_vars n ~default:(fun () ->
          Type.PVar (Fresh.var t.fresh ~rank))
      | Con _
      | Arrow _
      | Tuple _
      | Coroutine _
      | Frame _
      | Code _
      | Record _
      | Variant _
      | Package _
      | Ty_var _
      | Row_empty
      | Row_extend _
      | Row_var _ -> invalid index)
  ;;
end
