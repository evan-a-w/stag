open! Import
module Addr = Memory.Addr

let concat_live_ptrs (arrays : Addr.t array list) : Addr.t array =
  let total =
    List.fold arrays ~init:0 ~f:(fun acc a ->
      let mutable n = acc in
      for i = 0 to Array.length a - 1 do
        if not (Addr.is_non_pointer a.(i)) then n <- n + 1
      done;
      n)
  in
  if total = 0
  then [||]
  else (
    let out = Array.create ~len:total (Addr.null ()) in
    let pos = ref 0 in
    List.iter arrays ~f:(fun a ->
      for i = 0 to Array.length a - 1 do
        let addr = a.(i) in
        if not (Addr.is_non_pointer addr)
        then (
          out.(!pos) <- addr;
          incr pos)
      done);
    out)
;;

module Value_snapshot = struct
  type t =
    { ty : Mono_type.Mono_ty.t
    ; layout : Layout.t
    ; scalars : bytes
    ; ptrs : Addr.t array
    }

  let sexp_of_t { ty; layout; scalars; ptrs } =
    [%sexp
      { ty : Mono_type.Mono_ty.t
      ; layout : Layout.t
      ; scalar_bytes = (Bytes.length scalars : int)
      ; ptr_words = (Array.length ptrs : int)
      }]
  ;;

  let of_memory ~ty ~layout ~src_s ~src_p =
    let scalars =
      Layout_mem.read_bytes src_s ~len:(Layout.scalar_bytes layout)
    in
    let ptrs = Layout_mem.read_ptrs src_p ~count:(Layout.ptr_words layout) in
    { ty; layout; scalars; ptrs }
  ;;

  let write_to_memory t ~dst_s ~dst_p =
    if Bytes.length t.scalars > 0
    then Layout_mem.write_bytes t.scalars ~dst:dst_s;
    if Array.length t.ptrs > 0 then Layout_mem.write_ptrs t.ptrs ~dst:dst_p
  ;;
end

module Partial_desc = struct
  type t =
    { id : int
    ; fn_id : Compiled.Fn_id.t
    ; applied_count : int
    ; env_layout : Layout.t
    ; arg_layouts : Layout.t array
    ; env_slot : Slot.t
    ; arg_slots : Slot.t array
    ; payload_layout : Frame_layout.t
    }
  [@@deriving sexp_of]

  let[@inline] [@zero_alloc] tag_word t = -(t.id + 1)
  let[@inline] [@zero_alloc] payload_scalars block = Addr.add block 8

  let[@inline] [@zero_alloc] payload_ptrs t block =
    Addr.add block (8 + t.payload_layout.scalar_bytes)
  ;;
end

module Partial_key = struct
  module T = struct
    type t =
      { fn_id : Compiled.Fn_id.t
      ; applied_count : int
      }
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

module Intrinsic_partial_desc = struct
  type t =
    { id : int
    ; intrinsic : Intrinsic.t
    ; intrinsic_info : Compiled.Intrinsic_info.t option
    ; arg_layouts : Layout.t array
    ; arg_slots : Slot.t array
    ; payload_layout : Frame_layout.t
    }
  [@@deriving sexp_of]

  let[@inline] [@zero_alloc] tag_word t = -(t.id + 1)
  let[@inline] [@zero_alloc] payload_scalars block = Addr.add block 8

  let[@inline] [@zero_alloc] payload_ptrs t block =
    Addr.add block (8 + t.payload_layout.scalar_bytes)
  ;;
end

module Partial_table = struct
  module Intrinsic_partial_key = struct
    module T = struct
      type t =
        { intrinsic : Intrinsic.t
        ; intrinsic_info : Compiled.Intrinsic_info.t option
        ; arg_layouts : Layout.t list
        }
      [@@deriving compare, equal, hash, sexp_of]
    end

    include T
    include Hashable.Make_plain (T)
  end

  module Entry = struct
    type t =
      | Fn of Partial_desc.t
      | Intrinsic of Intrinsic_partial_desc.t
    [@@deriving sexp_of]
  end

  type t =
    { by_key : Partial_desc.t Partial_key.Table.t
    ; by_intrinsic : Intrinsic_partial_desc.t Intrinsic_partial_key.Table.t
    ; by_id : Entry.t Int.Table.t
    ; mutable next_id : int
    }

  let create () =
    { by_key = Partial_key.Table.create ()
    ; by_intrinsic = Intrinsic_partial_key.Table.create ()
    ; by_id = Int.Table.create ()
    ; next_id = 0
    }
  ;;

  let intern t ~fn_id ~applied_count ~env_layout ~arg_layouts =
    let key = { Partial_key.fn_id; applied_count } in
    match Hashtbl.find t.by_key key with
    | Some desc ->
      if not
           (Layout.equal desc.env_layout env_layout
            && Array.equal Layout.equal desc.arg_layouts arg_layouts)
      then
        raise_s
          [%message
            "Partial_table.intern: conflicting layouts for existing descriptor"
              (fn_id : Compiled.Fn_id.t)
              (applied_count : int)
              ~existing_env:(desc.env_layout : Layout.t)
              ~new_env:(env_layout : Layout.t)
              ~existing_args:(desc.arg_layouts : Layout.t array)
              ~new_args:(arg_layouts : Layout.t array)];
      desc
    | None ->
      let id = t.next_id in
      t.next_id <- id + 1;
      let builder = Frame_layout.Builder.create () in
      let env_slot = Frame_layout.Builder.alloc builder env_layout in
      let arg_slots =
        Array.map arg_layouts ~f:(Frame_layout.Builder.alloc builder)
      in
      let payload_layout = Frame_layout.Builder.finalize builder in
      let desc =
        { Partial_desc.id
        ; fn_id
        ; applied_count
        ; env_layout
        ; arg_layouts
        ; env_slot
        ; arg_slots
        ; payload_layout
        }
      in
      Hashtbl.add_exn t.by_key ~key ~data:desc;
      Hashtbl.add_exn t.by_id ~key:id ~data:(Fn desc);
      desc
  ;;

  let intern_intrinsic t ~intrinsic ~intrinsic_info ~arg_layouts =
    let key =
      { Intrinsic_partial_key.intrinsic
      ; intrinsic_info
      ; arg_layouts = Array.to_list arg_layouts
      }
    in
    match Hashtbl.find t.by_intrinsic key with
    | Some desc -> desc
    | None ->
      let id = t.next_id in
      t.next_id <- id + 1;
      let builder = Frame_layout.Builder.create () in
      let arg_slots =
        Array.map arg_layouts ~f:(Frame_layout.Builder.alloc builder)
      in
      let payload_layout = Frame_layout.Builder.finalize builder in
      let desc =
        { Intrinsic_partial_desc.id
        ; intrinsic
        ; intrinsic_info
        ; arg_layouts
        ; arg_slots
        ; payload_layout
        }
      in
      Hashtbl.add_exn t.by_intrinsic ~key ~data:desc;
      Hashtbl.add_exn t.by_id ~key:id ~data:(Intrinsic desc);
      desc
  ;;

  let find_entry t id = Hashtbl.find_exn t.by_id id

  let remove_fn t ~fn_id ~arity =
    for applied_count = 1 to arity do
      match
        Hashtbl.find_and_remove t.by_key { Partial_key.fn_id; applied_count }
      with
      | None -> ()
      | Some desc -> Hashtbl.remove t.by_id desc.id
    done
  ;;

  let find t id =
    match find_entry t id with
    | Fn desc -> desc
    | Intrinsic desc ->
      raise_s
        [%message
          "Partial_table.find: expected function partial descriptor"
            (id : int)
            (desc : Intrinsic_partial_desc.t)]
  ;;
end

let generative_exn_id_base = 1 lsl 60
let is_generative_exn_id id = id >= generative_exn_id_base

module Exn_desc = struct
  type t =
    { id : int
    ; name : Canonical_name.t
    ; mutable arg_tys : Mono_type.Mono_ty.t array
    ; mutable payload_layout : Layout.t
    }
  [@@deriving sexp_of]
end

module Exn_key = struct
  module T = struct
    type t =
      { name : Canonical_name.t
      ; arg_keys : Mono_type.Key.t list
      }
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

module Exn_table = struct
  type t =
    { by_key : Exn_desc.t Exn_key.Table.t
    ; by_id : Exn_desc.t Int.Table.t
    ; mutable next_id : int
    ; mutable next_generative_id : int
    }

  let create () =
    { by_key = Exn_key.Table.create ()
    ; by_id = Int.Table.create ()
    ; next_id = 0
    ; next_generative_id = generative_exn_id_base
    }
  ;;

  let intern t ~name ~arg_tys ~payload_layout =
    let arg_keys =
      Array.to_list arg_tys |> List.map ~f:Mono_type.Subst.key_of_concrete_ty
    in
    let key = { Exn_key.name; arg_keys } in
    match Hashtbl.find t.by_key key with
    | Some desc -> desc
    | None ->
      let id = t.next_id in
      t.next_id <- id + 1;
      let desc = { Exn_desc.id; name; arg_tys; payload_layout } in
      Hashtbl.add_exn t.by_key ~key ~data:desc;
      Hashtbl.add_exn t.by_id ~key:id ~data:desc;
      desc
  ;;

  let fresh_generative t ~name =
    let id = t.next_generative_id in
    t.next_generative_id <- id + 1;
    let desc =
      { Exn_desc.id; name; arg_tys = [||]; payload_layout = Slot.unit_layout }
    in
    Hashtbl.add_exn t.by_id ~key:id ~data:desc;
    id
  ;;

  let find t id = Hashtbl.find_exn t.by_id id
  let find_opt t id = Hashtbl.find t.by_id id

  let intern_for_tag t ~tag_id ~arg_tys ~payload_layout =
    let desc = find t tag_id in
    if is_generative_exn_id tag_id
    then (
      desc.arg_tys <- arg_tys;
      desc.payload_layout <- payload_layout;
      desc)
    else intern t ~name:desc.name ~arg_tys ~payload_layout
  ;;
end

let[@inline] [@zero_alloc] closure_tag block =
  Int64_u.to_int (Memory.load_64 block)
;;

let[@inline] [@zero_alloc] closure_env_scalars block = Addr.add block 8

let[@inline] closure_env_ptrs env_layout block =
  Addr.add block (8 + Layout_mem.round_up_word (Layout.scalar_bytes env_layout))
;;

let[@inline] [@zero_alloc] exn_id block = Int64_u.to_int (Memory.load_64 block)
let[@inline] [@zero_alloc] exn_payload_scalars block = Addr.add block 8

let[@inline] exn_payload_ptrs payload_layout block =
  Addr.add
    block
    (8 + Layout_mem.round_up_word (Layout.scalar_bytes payload_layout))
;;

module Callable = struct
  type t =
    | Prim of
        { prim : Prim.t
        ; applied : Value_snapshot.t list
        }
    | Intrinsic of
        { intrinsic : Intrinsic.t
        ; intrinsic_info : Compiled.Intrinsic_info.t option
        }
    | External of
        { symbol : string
        ; signature : C_signature.t
        ; at_compile_time : Compile_time_c_calls.Policy.t
        ; applied : Value_snapshot.t list
        }
  [@@deriving sexp_of]

  let refs = function
    | Prim { applied; _ } | External { applied; _ } ->
      concat_live_ptrs
        (List.map applied ~f:(fun (s : Value_snapshot.t) -> s.ptrs))
    | Intrinsic _ -> [||]
  ;;

  let handle_kind = Handle_kind.create ~name:"callable" sexp_of_t ~refs
end

module Persistent_entry = struct
  type t =
    | Value of
        { snap : Value_snapshot.t
        ; capture_ty : Mono_type.Mono_ty.t
        ; capture_modes : Captures.Modes.t
        }
    | Poly_fn of
        { ident : Typed.Ident.t
        ; params : Typed.Ident.t list
        ; body : Typed.Expr.t
        ; partials : Typed.Allocation.Id.t list
        ; made : Typed.Allocation.Id.t option
        ; scheme : Mono_type.Mono_ty.t
        ; mode : Mode.Const.t
        ; owner : Typed.Allocation.Owner.t option
        ; viewpoint : Module_path.t option
        ; captures : (Typed.Ident.t * t) list
        ; parent_subst : Mono_type.Subst.t
        ; level : int
        }
    | Poly_value of
        { body : Typed.Expr.t
        ; scheme : Mono_type.Mono_ty.t
        ; mode : Mode.Const.t
        ; owner : Typed.Allocation.Owner.t option
        ; viewpoint : Module_path.t option
        ; captures : (Typed.Ident.t * t) list
        ; parent_subst : Mono_type.Subst.t
        ; level : int
        }
  [@@deriving sexp_of]

  let rec collect_arrays acc = function
    | Value { snap; capture_ty = _ } ->
      if Array.length snap.ptrs > 0 then snap.ptrs :: acc else acc
    | Poly_fn { captures; _ } | Poly_value { captures; _ } ->
      List.fold captures ~init:acc ~f:(fun acc (_, entry) ->
        collect_arrays acc entry)
  ;;

  let rec entry ~fresh_id : t -> Captures.Entry.t = function
    | Value { snap = _; capture_ty; capture_modes } ->
      Plain { ty = capture_ty; modes = capture_modes }
    | Poly_fn { scheme; mode; captures; parent_subst; _ }
    | Poly_value { scheme; mode; captures; parent_subst; _ } ->
      let ty = Mono_type.Subst.instantiate parent_subst ~fresh_id scheme in
      Polymorphic
        { ty
        ; modes =
            { binding = mode
            ; fixed =
                Mode_instance.fixed
                  (Mono_type.Subst.modes parent_subst)
                  ty
                  ~polymorphic:true
            ; bounds =
                Mode_instance.bounds_fixed
                  (Mono_type.Subst.modes parent_subst)
                  ty
            }
        ; reaches =
            List.map captures ~f:(fun (ident, captured) ->
              ident, entry ~fresh_id captured)
        }
  ;;

  let captures ~fresh_id persistent =
    Captures.of_entries
      (Map.to_alist persistent
       |> List.map ~f:(fun (ident, captured) -> ident, entry ~fresh_id captured)
      )
  ;;
end

module Code = struct
  type t =
    { expr : Typed.Expr.t
    ; persistent : Persistent_entry.t Typed.Ident.Map.t
    ; level : int
    ; viewpoint : Module_path.t
    }
  [@@deriving sexp_of]

  let refs { expr = _; persistent; level = _; viewpoint = _ } =
    let arrays =
      Map.fold persistent ~init:[] ~f:(fun ~key:_ ~data:entry acc ->
        Persistent_entry.collect_arrays acc entry)
    in
    concat_live_ptrs arrays
  ;;

  let handle_kind = Handle_kind.create ~name:"code" sexp_of_t ~refs
end

module Type_val = struct
  type t = Syntax.Type_expr.t [@@deriving sexp_of]

  let handle_kind =
    Handle_kind.create ~name:"type" sexp_of_t ~refs:(fun _ -> [||])
  ;;
end

module Decl_ref_val = struct
  type t = Decl_ref.t [@@deriving sexp_of]

  let handle_kind =
    Handle_kind.create ~name:"decl_ref" sexp_of_t ~refs:(fun _ -> [||])
  ;;
end

module Sealed_expr_val = struct
  type t = Syntax.Sealed_expr.t [@@deriving sexp_of]

  let handle_kind =
    Handle_kind.create ~name:"sealed_expr" sexp_of_t ~refs:(fun _ -> [||])
  ;;
end
