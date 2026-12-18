open! Import
open Or_error.Let_syntax

(* What an instance's modes depend on, of its substitution. *)
module Instance_modes = struct
  type t =
    { local_sides : Mono_type.Local_sides.t
    ; mode_pins : Mode_instance.Key.t
    ; mode_atoms : Mode_instance.Atoms.t
    }
  [@@deriving compare, equal, hash, sexp_of]

  let of_subst subst =
    { local_sides = Mono_type.Subst.local_sides subst
    ; mode_pins = Mono_type.Subst.mode_pins subst
    ; mode_atoms = Mono_type.Subst.mode_atoms subst
    }
  ;;

  let empty =
    { local_sides = Mono_type.Local_sides.empty
    ; mode_pins = Mode_instance.Key.empty
    ; mode_atoms = Mode_instance.Atoms.empty
    }
  ;;
end

module Mono_key = struct
  module T = struct
    type t =
      { run_owner : Run_owner.Id.t option
      ; scope_id : int
      ; ident : Typed.Ident.t
      ; key : Mono_type.Key.t
      ; weak_key : Mono_type.Key.t option
      ; default_poly : bool
      ; modes : Instance_modes.t
      }
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

(* A coroutine literal's resume function, which every frame of its type can be
   resumed by ([Frames.resumes_by_type]): by the literal, the frame's type and
   what the modes it is instantiated at depend on. *)
module Resume_key = struct
  module T = struct
    type t =
      { run_owner : Run_owner.Id.t option
      ; literal : Coroutine_id.t
      ; key : Mono_type.Key.t
      ; modes : Instance_modes.t
      }
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

(* The instance of the definitions a piece of code is lowered in, by their types
   alone: instances of one definition that differ only in their modes are the
   same one. *)
module Type_instance = struct
  module T = struct
    type t =
      | Root (** A toplevel's parent, or code compiled on its own. *)
      | Of of
          { parent : t
          ; ident : Typed.Ident.t
          ; key : Mono_type.Key.t
          ; weak_key : Mono_type.Key.t option
          }
      | Resume of
          { literal : Coroutine_id.t
          ; key : Mono_type.Key.t
          } (** A literal's resume function by its type ([Resume_key]). *)
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)

  let of_mono_key ~parent ({ ident; key; weak_key; _ } : Mono_key.t) =
    Of { parent; ident; key; weak_key }
  ;;
end

(* A call of [Unsafe.Raw_ptr.static_buf] in an instance of the code around it:
   what names its buffer. *)
module Static_buf_key = struct
  module T = struct
    type t =
      { run_owner : Run_owner.Id.t option
      (** Whose site it is: the program's, or a run's. Call ids are unique in
          the program, and this keeps a run's sites apart from the program's and
          other runs' without relying on that. *)
      ; call : Typed.Allocation.Id.t
      ; instance : Type_instance.t
      }
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

module Poly_binding = struct
  module Kind = struct
    type t =
      | Fn of
          { self : Typed.Ident.t
          ; params : Typed.Ident.t list
          ; body : Typed.Expr.t
          ; partials : Typed.Allocation.Id.t list
          ; made : Typed.Allocation.Id.t option
          }
      | Value of { body : Typed.Expr.t }
    [@@deriving sexp_of]
  end

  type t =
    { ident : Typed.Ident.t
    ; kind : Kind.t
    ; scheme : Mono_type.Mono_ty.t
    ; mode : Mode.Const.t
    ; owner : Typed.Allocation.Owner.t option
    ; viewpoint : Module_path.t option
    ; parent_subst : Mono_type.Subst.t
    ; parent_default_poly : bool
    ; sub_captures : (Typed.Ident.t * Typed.Ident.t) list
    }
  [@@deriving sexp_of]
end

module Local_cell = struct
  type t =
    | Value
    | Mut_cell
    | Imm_cell of Slot.t
end

module Capture_cell = struct
  type t =
    | Value
    | Mut_cell
    | Imm_cell of Slot.t option
end

module Binding = struct
  type t =
    | Local of
        { slot : Slot.t
        ; cell : Local_cell.t
        ; ty : Type.ty
        }
    | Capture of
        { place : Layout.Place.t
        ; cell : Capture_cell.t
        ; ty : Type.ty
        }
    | Known_fn of
        { fn_id : Compiled.Fn_id.t
        ; arity : int
        ; ty : Type.ty
        ; cell_slot : Slot.t option
        }
    | Self_fn of
        { fn_id : Compiled.Fn_id.t
        ; arity : int
        ; has_captures : bool
        ; ty : Type.ty
        }
    | Generic_value of
        { body : Typed.Expr.t
        ; scheme : Type.ty
        ; owner : Typed.Allocation.Owner.t option
        ; def_region_id : int
        ; mutable evaluating : bool
        }
    | Generic_fn of
        { ident : Typed.Ident.t
        ; params : Typed.Ident.t list
        ; body : Typed.Expr.t
        ; partials : Typed.Allocation.Id.t list
        ; made : Typed.Allocation.Id.t option
        ; scheme : Type.ty
        ; owner : Typed.Allocation.Owner.t option
        ; scope_id : int
        ; def_region_id : int
        }
    | Persistent_value of
        { persistent_ident : Typed.Ident.t
        ; ty : Type.ty
        }
    | Persistent_poly_fn of
        { memo_ident : Typed.Ident.t
        ; self : Typed.Ident.t
        ; params : Typed.Ident.t list
        ; body : Typed.Expr.t
        ; partials : Typed.Allocation.Id.t list
        ; made : Typed.Allocation.Id.t option
        ; scheme : Type.ty
        ; mode : Mode.Const.t
        ; owner : Typed.Allocation.Owner.t option
        ; viewpoint : Module_path.t option
        ; captures : (Typed.Ident.t * Runtime_objects.Persistent_entry.t) list
        ; parent_subst : Mono_type.Subst.t
        ; parent_default_poly : bool
        ; level : int
        ; scope_id : int
        }
    | Persistent_poly_value of
        { memo_ident : Typed.Ident.t
        ; body : Typed.Expr.t
        ; scheme : Type.ty
        ; mode : Mode.Const.t
        ; owner : Typed.Allocation.Owner.t option
        ; viewpoint : Module_path.t option
        ; captures : (Typed.Ident.t * Runtime_objects.Persistent_entry.t) list
        ; parent_subst : Mono_type.Subst.t
        ; parent_default_poly : bool
        ; level : int
        ; scope_id : int
        }
    | Captured_poly_fn of
        { memo_ident : Typed.Ident.t
        ; self : Typed.Ident.t
        ; params : Typed.Ident.t list
        ; body : Typed.Expr.t
        ; partials : Typed.Allocation.Id.t list
        ; made : Typed.Allocation.Id.t option
        ; scheme : Type.ty
        ; mode : Mode.Const.t
        ; owner : Typed.Allocation.Owner.t option
        ; viewpoint : Module_path.t option
        ; parent_subst : Mono_type.Subst.t
        ; parent_default_poly : bool
        ; sub_captures : (Typed.Ident.t * Typed.Ident.t) list
        ; scope_id : int
        }
    | Captured_poly_value of
        { memo_ident : Typed.Ident.t
        ; body : Typed.Expr.t
        ; scheme : Type.ty
        ; mode : Mode.Const.t
        ; owner : Typed.Allocation.Owner.t option
        ; viewpoint : Module_path.t option
        ; parent_subst : Mono_type.Subst.t
        ; parent_default_poly : bool
        ; sub_captures : (Typed.Ident.t * Typed.Ident.t) list
        ; mutable evaluating : bool
        }
end

let rec addr_root_local (e : Typed.Expr.t) =
  let e = Typed.Expr.unwrap e in
  match e.desc with
  | Field (inner, _) | Poly_field (inner, _) -> addr_root_local inner
  | Var ((Bound (Local id) | Persistent (Local id)), _) -> Some id
  | _ -> None
;;

let bind_sub_captures
  ~(env : Binding.t Typed.Ident.Map.t)
  (sub_captures : (Typed.Ident.t * Typed.Ident.t) list)
  =
  List.fold sub_captures ~init:env ~f:(fun acc (orig_ident, target_ident) ->
    match Map.find env target_ident with
    | Some binding -> Map.set acc ~key:orig_ident ~data:binding
    | None -> acc)
;;

module Local_uses = struct
  module Flags = struct
    type t =
      { mutable addressed : bool
      ; mutable packed_mut : bool
      ; mutable non_addr : bool
      ; mutable captured_in_closure : bool
      }

    let create () =
      { addressed = false
      ; packed_mut = false
      ; non_addr = false
      ; captured_in_closure = false
      }
    ;;
  end

  module Use_kind = struct
    type t =
      | Addr
      | Pack_mut
      | Value
  end

  type t =
    { flags : Flags.t Typed.Ident.Table.t
    ; captured_order : Typed.Ident.t list
    ; addressed_captures : Typed.Ident.Hash_set.t
    }

  let is_addressed t ident =
    match Hashtbl.find t.flags ident with
    | Some f -> f.addressed
    | None -> false
  ;;

  let is_packed_mut t ident =
    match Hashtbl.find t.flags ident with
    | Some f -> f.packed_mut
    | None -> false
  ;;

  let has_non_addr_use t ident =
    match Hashtbl.find t.flags ident with
    | Some f -> f.non_addr
    | None -> false
  ;;

  let is_captured_in_closure t ident =
    match Hashtbl.find t.flags ident with
    | Some f -> f.captured_in_closure
    | None -> false
  ;;

  let captured_idents t = t.captured_order
  let addressed_captures t = t.addressed_captures

  let analyze
    ~(env : Binding.t Typed.Ident.Map.t)
    ?(sub_captures = [])
    ?(bindings : Suspension_plan.Stmt.Binding.t list = [])
    ~params
    ~self
    (bodies : Typed.Expr.t list)
    : t
    =
    let flags = Typed.Ident.Table.create () in
    let bind_depth = Typed.Ident.Table.create () in
    let captured_order = Queue.create () in
    let captured_set = Typed.Ident.Hash_set.create () in
    let addressed_captures = Typed.Ident.Hash_set.create () in
    let visited_generics = Typed.Ident.Hash_set.create () in
    let visited_sub_polys = Typed.Ident.Hash_set.create () in
    let get_flags ident =
      Hashtbl.find_or_add flags ident ~default:Flags.create
    in
    let record_capture ident =
      if not (Hash_set.mem captured_set ident)
      then (
        Hash_set.add captured_set ident;
        Queue.enqueue captured_order ident)
    in
    let resolve_subst subst_ident id =
      Map.find subst_ident id |> Option.value ~default:id
    in
    let compose_sub_captures subst_ident sub_captures =
      List.fold
        sub_captures
        ~init:Typed.Ident.Map.empty
        ~f:(fun acc (orig, target) ->
          Map.set acc ~key:orig ~data:(resolve_subst subst_ident target))
    in
    let collect_sub_leaves ~subst_ident sub_captures =
      let rec visit target_ident =
        match Map.find env target_ident with
        | None
        | Some (Known_fn _)
        | Some (Self_fn { has_captures = false; _ })
        | Some (Persistent_value _)
        | Some (Persistent_poly_fn _)
        | Some (Persistent_poly_value _)
        | Some (Generic_value _)
        | Some (Generic_fn _) -> ()
        | Some (Local _ | Capture _ | Self_fn { has_captures = true; _ }) ->
          (get_flags target_ident).non_addr <- true;
          record_capture target_ident
        | Some (Captured_poly_fn { sub_captures; _ })
        | Some (Captured_poly_value { sub_captures; _ }) ->
          if not (Hash_set.mem visited_sub_polys target_ident)
          then (
            Hash_set.add visited_sub_polys target_ident;
            List.iter sub_captures ~f:(fun (_, sub_target) -> visit sub_target))
      in
      List.iter sub_captures ~f:(fun (_, target_ident) ->
        visit (resolve_subst subst_ident target_ident))
    in
    let record_local_flag ident ~closure_depth ~(use : Use_kind.t) =
      let f = get_flags ident in
      (match use with
       | Addr -> f.addressed <- true
       | Pack_mut -> f.packed_mut <- true
       | Value -> f.non_addr <- true);
      match Hashtbl.find bind_depth ident with
      | Some d when closure_depth > d -> f.captured_in_closure <- true
      | Some _ | None -> ()
    in
    let rec visit_ident ~bound ~subst_ident ~closure_depth ~use raw_ident =
      if Set.mem bound raw_ident
      then record_local_flag raw_ident ~closure_depth ~use
      else (
        let ident = resolve_subst subst_ident raw_ident in
        if Hashtbl.mem bind_depth ident
        then record_local_flag ident ~closure_depth ~use
        else (
          match Map.find env ident with
          | None
          | Some (Known_fn { cell_slot = None; _ })
          | Some (Self_fn { has_captures = false; _ })
          | Some (Persistent_value _)
          | Some (Persistent_poly_fn _)
          | Some (Persistent_poly_value _) -> ()
          | Some (Known_fn { cell_slot = Some _; _ }) ->
            let f = get_flags ident in
            (match use with
             | Addr ->
               f.addressed <- true;
               Hash_set.add addressed_captures ident;
               record_capture ident
             | Pack_mut | Value -> f.non_addr <- true)
          | Some (Local _ | Capture _ | Self_fn { has_captures = true; _ }) ->
            let f = get_flags ident in
            (match use with
             | Addr ->
               f.addressed <- true;
               Hash_set.add addressed_captures ident
             | Pack_mut ->
               f.packed_mut <- true;
               Hash_set.add addressed_captures ident
             | Value -> f.non_addr <- true);
            record_capture ident
          | Some (Generic_value gv) ->
            if not (Hash_set.mem visited_generics ident)
            then (
              Hash_set.add visited_generics ident;
              scan
                ~bound:(Typed.Ident.Set.singleton ident)
                ~subst_ident:Typed.Ident.Map.empty
                ~closure_depth
                gv.body)
          | Some (Generic_fn gf) ->
            if not (Hash_set.mem visited_generics ident)
            then (
              Hash_set.add visited_generics ident;
              let gf_bound = Typed.Ident.Set.of_list (gf.ident :: gf.params) in
              scan
                ~bound:gf_bound
                ~subst_ident:Typed.Ident.Map.empty
                ~closure_depth:(closure_depth + 1)
                gf.body)
          | Some (Captured_poly_fn pf) ->
            if not (Hash_set.mem visited_generics ident)
            then (
              Hash_set.add visited_generics ident;
              let child_subst =
                compose_sub_captures subst_ident pf.sub_captures
              in
              let pf_bound = Typed.Ident.Set.of_list (pf.self :: pf.params) in
              scan
                ~bound:pf_bound
                ~subst_ident:child_subst
                ~closure_depth:(closure_depth + 1)
                pf.body;
              collect_sub_leaves ~subst_ident pf.sub_captures)
          | Some (Captured_poly_value pv) ->
            if not (Hash_set.mem visited_generics ident)
            then (
              Hash_set.add visited_generics ident;
              let child_subst =
                compose_sub_captures subst_ident pv.sub_captures
              in
              scan
                ~bound:(Typed.Ident.Set.singleton pv.memo_ident)
                ~subst_ident:child_subst
                ~closure_depth
                pv.body;
              collect_sub_leaves ~subst_ident pv.sub_captures)))
    and scan ~bound ~subst_ident ~closure_depth (expr : Typed.Expr.t) =
      let expr =
        Option.value (Typed.Expr.bind_held_instances expr) ~default:expr
      in
      match expr.desc with
      | Addr place ->
        (match addr_root_local place with
         | Some id ->
           visit_ident ~bound ~subst_ident ~closure_depth ~use:Addr id
         | None -> scan ~bound ~subst_ident ~closure_depth place)
      | Pack { slots; _ } ->
        List.iter slots ~f:(function
          | Typed.Expr.Pack_slot.Mut (Local id) ->
            visit_ident ~bound ~subst_ident ~closure_depth ~use:Pack_mut id
          | Exn (Local (Bound (Local id) | Persistent (Local id))) ->
            visit_ident ~bound ~subst_ident ~closure_depth ~use:Value id
          | Val sub
          | Mut (Package_slot { pkg = sub; _ })
          | Exn (Package_slot { pkg = sub; _ }) ->
            scan ~bound ~subst_ident ~closure_depth sub
          | Mut (Toplevel _) | Exn (Static _ | Local _) -> ())
      | Fun { args; body; _ } ->
        let child_depth = closure_depth + 1 in
        let args = Nonempty_list.to_list args in
        List.iter args ~f:(fun arg ->
          Hashtbl.set bind_depth ~key:arg ~data:child_depth);
        let bound = List.fold args ~init:bound ~f:Set.add in
        scan ~bound ~subst_ident ~closure_depth:child_depth body
      | Coroutine { arg; body; _ } ->
        let child_depth = closure_depth + 1 in
        let args = Typed.Pattern.idents arg in
        List.iter args ~f:(fun arg ->
          Hashtbl.set bind_depth ~key:arg ~data:child_depth);
        let bound = List.fold args ~init:bound ~f:Set.add in
        Typed.Expr.iter_own_refs expr ~f:(function
          | Free _ | Binder (Toplevel _) -> ()
          | Binder (Local ident) ->
            visit_ident
              ~bound
              ~subst_ident
              ~closure_depth:child_depth
              ~use:Value
              ident);
        scan ~bound ~subst_ident ~closure_depth:child_depth body
      | Let { ident; args = _ :: _ as args; body; in_; _ } ->
        Hashtbl.set bind_depth ~key:ident ~data:closure_depth;
        let bound_with_ident = Set.add bound ident in
        let child_depth = closure_depth + 1 in
        List.iter args ~f:(fun arg ->
          Hashtbl.set bind_depth ~key:arg ~data:child_depth);
        let body_bound = List.fold args ~init:bound_with_ident ~f:Set.add in
        scan ~bound:body_bound ~subst_ident ~closure_depth:child_depth body;
        scan ~bound:bound_with_ident ~subst_ident ~closure_depth in_
      | _ ->
        Typed.Expr.iter_own_refs expr ~f:(function
          | Free _ | Binder (Toplevel _) -> ()
          | Binder (Local ident) ->
            visit_ident ~bound ~subst_ident ~closure_depth ~use:Value ident);
        Typed.Expr.iter_children expr ~f:(fun child sub ->
          List.iter child.binds ~f:(fun id ->
            Hashtbl.set bind_depth ~key:id ~data:closure_depth);
          let bound = List.fold child.binds ~init:bound ~f:Set.add in
          scan ~bound ~subst_ident ~closure_depth sub)
    in
    let init_list = Option.to_list self @ params in
    List.iter init_list ~f:(fun id -> Hashtbl.set bind_depth ~key:id ~data:0);
    let init_bound = Typed.Ident.Set.of_list init_list in
    let init_subst = compose_sub_captures Typed.Ident.Map.empty sub_captures in
    List.iter
      bodies
      ~f:(scan ~bound:init_bound ~subst_ident:init_subst ~closure_depth:0);
    List.iter bindings ~f:(fun { ident; args; body; _ } ->
      let bound = Set.add init_bound ident in
      match args with
      | [] -> scan ~bound ~subst_ident:init_subst ~closure_depth:0 body
      | _ :: _ ->
        List.iter args ~f:(fun arg -> Hashtbl.set bind_depth ~key:arg ~data:1);
        scan
          ~bound:(List.fold args ~init:bound ~f:Set.add)
          ~subst_ident:init_subst
          ~closure_depth:1
          body);
    if not (List.is_empty sub_captures)
    then collect_sub_leaves ~subst_ident:Typed.Ident.Map.empty sub_captures;
    { flags; captured_order = Queue.to_list captured_order; addressed_captures }
  ;;
end

module Frame_ctx = struct
  type t =
    { builder : Frame_layout.Builder.t
    ; subst : Mono_type.Subst.t
    ; owner : Typed.Allocation.Owner.t option
    ; scope_id : int
    ; region_id : int
    ; cross_region_inline : bool
    ; instance : Type_instance.t
    ; level : int
    ; viewpoint : Module_path.t option
    ; local_uses : Local_uses.t
    ; default_poly : bool
    }
end

(* A coroutine literal where code is lowered (not quoted), as lowering reaches
   it from there: what its resume by type is lowered from. *)
module Coroutine_literal = struct
  type t =
    { expr : Typed.Expr.t
    ; level : int
    ; viewpoint : Module_path.t option
    }
end

(* The instance a coroutine's resume is lowered in: where its frame was built,
   or by its type alone ([Resume_key]); either way, as what built the frame
   agrees on what it holds. *)
module Frame_instance = struct
  type t =
    { plan : Suspension_plan.t
    ; decl : Frame_decl.t
    ; subst : Mono_type.Subst.t
    ; owner : Typed.Allocation.Owner.t option
    ; instance : Type_instance.t
    ; level : int
    ; viewpoint : Module_path.t option
    ; default_poly : bool
    ; statics : Binding.t Typed.Ident.Map.t
    (** The literal's polymorphic captures, which the frame does not hold
        ([static_binding]). *)
    ; coroutine_ty : Type.ty
    ; frame_layout : Layout.t
    ; loc : Loc.t
    }
end

(** What lowering added to the tables, so it can be removed: by a failed
    transaction, or once the run that owns it is freed. An entry is removed only
    while it is still the one added. *)
module Added = struct
  type t =
    { mutable fn_memos : (Mono_key.t * (Compiled.Fn_id.t * int)) list
    ; mutable global_memos : (Mono_key.t * Compiled.Global_id.t) list
    ; mutable fns : Compiled.Fn.t list
    ; mutable globals : Compiled.Global.t list
    ; mutable persistent :
        (Typed.Ident.t * Runtime_objects.Persistent_entry.t) list
    ; mutable static_buf_memos :
        (Static_buf_key.t * Compiled.Static_buf_site.t) list
    ; mutable static_buf_sites : int
    (** Of a run: how many [Compiled.Static_buf_site.Run] it has numbered. *)
    ; mutable coroutine_plans : (Coroutine_id.t * Typed.Expr.t) list
    ; mutable literals : (Coroutine_id.t * Typed.Expr.t) list
    ; mutable resume_memos : (Resume_key.t * Compiled.Fn_id.t) list
    }

  let create () =
    { fn_memos = []
    ; global_memos = []
    ; fns = []
    ; globals = []
    ; persistent = []
    ; static_buf_memos = []
    ; static_buf_sites = 0
    ; coroutine_plans = []
    ; literals = []
    ; resume_memos = []
    }
  ;;
end

module Tx = struct
  type t =
    { prev_next_scope_id : int
    ; prev_next_region_id : int
    ; prev_next_synthetic_stamp : int
    ; added : Added.t
    }
end

module Freed = struct
  type t =
    { fns : Compiled.Fn.t list
    ; globals : Compiled.Global_id.t list
    }
end

type t =
  { runtime_types : Runtime_types.t
  ; toplevels : Typed.Toplevel.t Typed.Toplevel_ident.Table.t
  ; observes_memo : Observes_modes.Memo.t
  ; exported_toplevels : Typed.Toplevel_ident.t Queue.t
  ; sites : Typed.Allocation.t Typed.Allocation.Id.Table.t
  ; owner_sides : Typed.Allocation.Side.t list Mono_type.Owner_key.Table.t
  ; persistent : Runtime_objects.Persistent_entry.t Typed.Ident.Table.t
  ; fn_memo : (Compiled.Fn_id.t * int) Mono_key.Table.t
  ; global_memo : Compiled.Global_id.t Mono_key.Table.t
  ; static_buf_memo : Compiled.Static_buf_site.t Static_buf_key.Table.t
  ; fns : Compiled.Fn.t Compiled.Fn_id.Table.t
  ; globals : Compiled.Global.t Compiled.Global_id.Table.t
  ; layout_cache : Layout.t Mono_type.Key.Table.t
  ; shape_cache : Shape.t Mono_type.Key.Table.t
  ; mutable next_fn_id : int
  ; mutable next_global_id : int
  ; mutable next_scope_id : int
  ; mutable next_region_id : int
  ; mutable next_synthetic_stamp : int
  ; mutable next_program_static_buf : int
  ; mutable active_tx : Tx.t option
  ; mutable run_owner : (Run_owner.t * Added.t) option
  (** The run whose code is being lowered, which owns what it adds. *)
  ; owned : Added.t Run_owner.Id.Table.t
  ; fn_owners : Run_owner.t Compiled.Fn_id.Table.t
  ; global_owners : Run_owner.t Compiled.Global_id.Table.t
  ; mutable viewpoint_seal : Viewpoint_seal.t option
  ; mutable fresh_type_id : unit -> int
  ; stamps : Stamp_counter.t
  ; coroutine_plans :
      (Typed.Expr.t * Suspension_plan.t) list Coroutine_id.Table.t
  (** By literal, each copy of it with binders of its own by its tree. *)
  ; literals : Coroutine_literal.t Coroutine_id.Table.t
  (** The first of each literal lowering may reach. *)
  ; resume_memo : Compiled.Fn_id.t Resume_key.Table.t
  }

let create ~stamps () =
  { runtime_types = Runtime_types.create Runtime_types.Resolver.empty
  ; toplevels = Typed.Toplevel_ident.Table.create ()
  ; observes_memo = Observes_modes.Memo.create ()
  ; exported_toplevels = Queue.create ()
  ; sites = Typed.Allocation.Id.Table.create ()
  ; owner_sides = Mono_type.Owner_key.Table.create ()
  ; persistent = Typed.Ident.Table.create ()
  ; fn_memo = Mono_key.Table.create ()
  ; global_memo = Mono_key.Table.create ()
  ; static_buf_memo = Static_buf_key.Table.create ()
  ; fns = Compiled.Fn_id.Table.create ()
  ; globals = Compiled.Global_id.Table.create ()
  ; layout_cache = Mono_type.Key.Table.create ()
  ; shape_cache = Mono_type.Key.Table.create ()
  ; next_fn_id = 0
  ; next_global_id = 0
  ; next_scope_id = 1
  ; next_region_id = 1
  ; next_synthetic_stamp = -1
  ; next_program_static_buf = 0
  ; active_tx = None
  ; run_owner = None
  ; owned = Run_owner.Id.Table.create ()
  ; fn_owners = Compiled.Fn_id.Table.create ()
  ; global_owners = Compiled.Global_id.Table.create ()
  ; viewpoint_seal = None
  ; fresh_type_id = Type_layout_util.fresh_id
  ; stamps
  ; coroutine_plans = Coroutine_id.Table.create ()
  ; literals = Coroutine_id.Table.create ()
  ; resume_memo = Resume_key.Table.create ()
  }
;;

let runtime_types t = t.runtime_types
let set_viewpoint_seal t seal = t.viewpoint_seal <- Some seal
let viewpoint_seal t = t.viewpoint_seal
let set_fresh_type_id t f = t.fresh_type_id <- f
let set_frames t frames = Runtime_types.set_frames t.runtime_types frames
let fresh_type_id t = t.fresh_type_id

let add_type_decl t ~name ~decl =
  Runtime_types.add_decl t.runtime_types ~name ~decl
;;

let add_persistent t ~ident ~entry =
  Hashtbl.set t.persistent ~key:ident ~data:entry
;;

let persistent_entry t ident = Hashtbl.find t.persistent ident
let remove_persistent t ident = Hashtbl.remove t.persistent ident
let fresh_id t = t.fresh_type_id

let record t ~f =
  Option.iter t.active_tx ~f:(fun (tx : Tx.t) -> f tx.added);
  Option.iter t.run_owner ~f:(fun (_, added) -> f added)
;;

let add_fn_memo t key data =
  Hashtbl.set t.fn_memo ~key ~data;
  record t ~f:(fun added -> added.fn_memos <- (key, data) :: added.fn_memos)
;;

let add_global_memo t key data =
  Hashtbl.set t.global_memo ~key ~data;
  record t ~f:(fun added ->
    added.global_memos <- (key, data) :: added.global_memos)
;;

let set_fn t id (fn : Compiled.Fn.t) =
  Hashtbl.set t.fns ~key:id ~data:fn;
  Option.iter t.run_owner ~f:(fun (owner, _) ->
    Hashtbl.set t.fn_owners ~key:id ~data:owner);
  record t ~f:(fun added -> added.fns <- fn :: added.fns)
;;

let set_global t id (g : Compiled.Global.t) =
  Hashtbl.set t.globals ~key:id ~data:g;
  Option.iter t.run_owner ~f:(fun (owner, _) ->
    Hashtbl.set t.global_owners ~key:id ~data:owner);
  record t ~f:(fun added -> added.globals <- g :: added.globals)
;;

(* The literals of [expr], lowered at [level] in [viewpoint], where lowering
   reaches them: not those of its quotes, nor of the code of its splices. *)
let add_literals t ~level ~viewpoint (expr : Typed.Expr.t) =
  let rec walk ~viewpoint (expr : Typed.Expr.t) =
    (match expr.desc with
     | Coroutine { id; _ } when not (Hashtbl.mem t.literals id) ->
       Hashtbl.set t.literals ~key:id ~data:{ expr; level; viewpoint };
       record t ~f:(fun added -> added.literals <- (id, expr) :: added.literals)
     | _ -> ());
    let viewpoint =
      match expr.desc with
      | In_viewpoint { viewpoint; _ } -> Some viewpoint
      | _ -> viewpoint
    in
    Typed.Expr.fold_children expr ~init:() ~f:(fun () child sub ->
      if child.depth = 0 then walk ~viewpoint sub)
  in
  walk ~viewpoint expr
;;

let add_resume_memo t key fn_id =
  Hashtbl.set t.resume_memo ~key ~data:fn_id;
  record t ~f:(fun added ->
    added.resume_memos <- (key, fn_id) :: added.resume_memos)
;;

let add_scc t (scc : Typed.Scc.t) ~allocations =
  List.iter allocations ~f:(fun (allocation : Typed.Allocation.t) ->
    Hashtbl.set t.sites ~key:allocation.id ~data:allocation;
    Option.iter allocation.follows ~f:(fun { owner; side; _ } ->
      let key = Mono_type.Owner_key.of_owner owner in
      let sides = Hashtbl.find t.owner_sides key |> Option.value ~default:[] in
      if not (List.mem sides side ~equal:Typed.Allocation.Side.equal)
      then Hashtbl.set t.owner_sides ~key ~data:(sides @ [ side ])));
  List.iter scc.members ~f:(fun (top : Typed.Toplevel.t) ->
    Hashtbl.set t.toplevels ~key:top.ident ~data:top;
    add_literals t ~level:0 ~viewpoint:(Some top.viewpoint) top.body;
    if Option.is_some top.export
    then Queue.enqueue t.exported_toplevels top.ident)
;;

let add_coroutine_plan t id expr plan =
  Hashtbl.add_multi t.coroutine_plans ~key:id ~data:(expr, plan);
  record t ~f:(fun added ->
    added.coroutine_plans <- (id, expr) :: added.coroutine_plans)
;;

let synthetic_ident t ~name =
  let stamp = t.next_synthetic_stamp in
  t.next_synthetic_stamp <- stamp - 1;
  Typed.Ident.create ~name ~stamp ()
;;

let register_synthetic_persistent t ~name entry =
  let ident = synthetic_ident t ~name in
  Hashtbl.set t.persistent ~key:ident ~data:entry;
  record t ~f:(fun added ->
    added.persistent <- (ident, entry) :: added.persistent);
  ident
;;

let remove_if_same table key ~data ~equal =
  match Hashtbl.find table key with
  | Some current when equal current data ->
    Hashtbl.remove table key;
    true
  | Some _ | None -> false
;;

let remove_added t (added : Added.t) : Freed.t =
  List.iter added.fn_memos ~f:(fun (key, data) ->
    ignore
      (remove_if_same
         t.fn_memo
         key
         ~data
         ~equal:[%equal: Compiled.Fn_id.t * int]
       : bool));
  List.iter added.global_memos ~f:(fun (key, data) ->
    ignore
      (remove_if_same t.global_memo key ~data ~equal:Compiled.Global_id.equal
       : bool));
  List.iter added.static_buf_memos ~f:(fun (key, data) ->
    ignore
      (remove_if_same
         t.static_buf_memo
         key
         ~data
         ~equal:Compiled.Static_buf_site.equal
       : bool));
  List.iter added.persistent ~f:(fun (ident, data) ->
    ignore (remove_if_same t.persistent ident ~data ~equal:phys_equal : bool));
  List.iter added.coroutine_plans ~f:(fun (id, expr) ->
    Hashtbl.change t.coroutine_plans id ~f:(fun plans ->
      match
        List.filter (Option.value plans ~default:[]) ~f:(fun (e, _) ->
          not (phys_equal e expr))
      with
      | [] -> None
      | plans -> Some plans));
  List.iter added.literals ~f:(fun (id, expr) ->
    match Hashtbl.find t.literals id with
    | Some literal when phys_equal literal.expr expr ->
      Hashtbl.remove t.literals id
    | Some _ | None -> ());
  List.iter added.resume_memos ~f:(fun (key, data) ->
    ignore
      (remove_if_same t.resume_memo key ~data ~equal:Compiled.Fn_id.equal
       : bool));
  let fns =
    List.filter added.fns ~f:(fun (fn : Compiled.Fn.t) ->
      let removed = remove_if_same t.fns fn.id ~data:fn ~equal:phys_equal in
      if removed then Hashtbl.remove t.fn_owners fn.id;
      removed)
  in
  let globals =
    List.filter_map added.globals ~f:(fun (g : Compiled.Global.t) ->
      let removed = remove_if_same t.globals g.id ~data:g ~equal:phys_equal in
      if removed then Hashtbl.remove t.global_owners g.id;
      Option.some_if removed g.id)
  in
  added.fn_memos <- [];
  added.global_memos <- [];
  added.static_buf_memos <- [];
  added.fns <- [];
  added.globals <- [];
  added.persistent <- [];
  added.coroutine_plans <- [];
  added.literals <- [];
  added.resume_memos <- [];
  { fns; globals }
;;

let rollback t (tx : Tx.t) =
  let (_ : Freed.t) = remove_added t tx.added in
  t.next_scope_id <- tx.prev_next_scope_id;
  t.next_region_id <- tx.prev_next_region_id;
  t.next_synthetic_stamp <- tx.prev_next_synthetic_stamp;
  t.active_tx <- None
;;

let with_transaction t ~f =
  match t.active_tx with
  | Some _ -> f ()
  | None ->
    let tx : Tx.t =
      { prev_next_scope_id = t.next_scope_id
      ; prev_next_region_id = t.next_region_id
      ; prev_next_synthetic_stamp = t.next_synthetic_stamp
      ; added = Added.create ()
      }
    in
    t.active_tx <- Some tx;
    (match Type_desc.catch f with
     | Ok _ as ok ->
       t.active_tx <- None;
       ok
     | Error _ as err ->
       rollback t tx;
       err
     | exception exn ->
       rollback t tx;
       raise exn)
;;

let run_owner_id t =
  Option.map t.run_owner ~f:(fun (owner, _) -> Run_owner.id owner)
;;

(* The key of the instance at [subst] of a definition of type [scheme]: what
   tells its instances apart, as [Type_instance.of_mono_key] does by their types
   alone. *)
let instance_mono_key ?(default_poly = false) t subst ~scope_id ~ident ~scheme =
  { Mono_key.run_owner = run_owner_id t
  ; scope_id
  ; ident
  ; key = Mono_type.Subst.key_of_ty subst ~fresh_id:(fresh_id t) scheme
  ; weak_key =
      Mono_type.Subst.weak_key
        ~preserve_generic:(not default_poly)
        subst
        ~fresh_id:(fresh_id t)
        scheme
  ; default_poly
  ; modes = Instance_modes.of_subst subst
  }
;;

let static_buf_site t key : Compiled.Static_buf_site.t =
  match Hashtbl.find t.static_buf_memo key with
  | Some site -> site
  | None ->
    let site : Compiled.Static_buf_site.t =
      match t.run_owner with
      | Some (_, (added : Added.t)) ->
        let n = added.static_buf_sites in
        added.static_buf_sites <- n + 1;
        Run n
      | None ->
        let n = t.next_program_static_buf in
        t.next_program_static_buf <- n + 1;
        Program n
    in
    Hashtbl.set t.static_buf_memo ~key ~data:site;
    record t ~f:(fun added ->
      added.static_buf_memos <- (key, site) :: added.static_buf_memos);
    site
;;

let without_run_owner t ~f =
  let saved = t.run_owner in
  t.run_owner <- None;
  Exn.protect ~f ~finally:(fun () -> t.run_owner <- saved)
;;

let fn_owner t id =
  if Hashtbl.is_empty t.fn_owners then None else Hashtbl.find t.fn_owners id
;;

let global_owner t id =
  if Hashtbl.is_empty t.global_owners
  then None
  else Hashtbl.find t.global_owners id
;;

let free_run_owner t owner =
  match Hashtbl.find_and_remove t.owned (Run_owner.id owner) with
  | None -> { Freed.fns = []; globals = [] }
  | Some added -> remove_added t added
;;

let alloc_fn_id t =
  let id = Compiled.Fn_id.of_int t.next_fn_id in
  t.next_fn_id <- t.next_fn_id + 1;
  id
;;

let alloc_global_id t =
  let id = Compiled.Global_id.of_int t.next_global_id in
  t.next_global_id <- t.next_global_id + 1;
  id
;;

let alloc_scope_id t =
  let id = t.next_scope_id in
  t.next_scope_id <- id + 1;
  id
;;

let alloc_region_id t =
  let id = t.next_region_id in
  t.next_region_id <- id + 1;
  id
;;

let owner_sides t owner_key =
  Hashtbl.find t.owner_sides owner_key |> Option.value ~default:[]
;;

let resolver t = Runtime_types.resolver t.runtime_types

let rec shapes_equal (a : Shape.t) (b : Shape.t) =
  match a, b with
  | Scalar a, Scalar b ->
    Shape.Scalar.equal a.scalar b.scalar
    && [%equal: (int * int) option] a.valid b.valid
  | Ptr, Ptr -> true
  | Struct a, Struct b ->
    Shape.Repr.equal a.repr b.repr && List.equal shapes_equal a.fields b.fields
  | Union a, Union b ->
    Shape.Repr.equal a.repr b.repr && List.equal shapes_equal a.cases b.cases
  | Array a, Array b -> Int.equal a.length b.length && shapes_equal a.elt b.elt
  | (Scalar _ | Ptr | Struct _ | Union _ | Array _), _ -> false
;;

let unit_shape = Shape.Struct { repr = Default; fields = [] }

let is_error_builtin name =
  match Builtin_type.find_kind name with
  | Some Error -> true
  | Some
      ( Int
      | Bool
      | Char
      | Unit
      | String
      | Exn
      | Exn_tag
      | Ptr
      | Array
      | Box
      | Offset
      | Raw_ptr )
  | None -> false
;;

let replace_error_with_unit ~fresh_id ty =
  Type.rename_cons
    ty
    ~rename:(fun name ->
      Option.some_if (is_error_builtin name) (Builtin_type.name Unit))
    ~con:(fun _ _ -> Type.unit)
    ~id:fresh_id
;;

let shape_of_concrete_ty t ty =
  let key = Mono_type.Subst.key_of_concrete_ty ty in
  match Hashtbl.find t.shape_cache key with
  | Some shape -> Ok shape
  | None ->
    (match
       Mono_type.Subst.expand_aliases (resolver t) ~fresh_id:(fresh_id t) ty
     with
     | TCon (name, _) when is_error_builtin name -> Ok unit_shape
     | _ ->
       let compute ty =
         let err error =
           Error
             (Type_layout_util.error_of_runtime_type_error
                ~where:"Lower: cannot compute shape"
                ~ty
                error)
         in
         match Runtime_types.shape t.runtime_types ty with
         | Ok shape ->
           Hashtbl.set t.shape_cache ~key ~data:shape;
           Ok shape
         | Error Error_type ->
           let sanitized = replace_error_with_unit ~fresh_id:(fresh_id t) ty in
           (match Runtime_types.shape t.runtime_types sanitized with
            | Ok shape ->
              Hashtbl.set t.shape_cache ~key ~data:shape;
              Ok shape
            | Error error -> err error)
         | Error error -> err error
       in
       compute ty)
;;

let layout_of_concrete_ty t ty =
  let key = Mono_type.Subst.key_of_concrete_ty ty in
  match Hashtbl.find t.layout_cache key with
  | Some layout -> Ok layout
  | None ->
    (match
       Mono_type.Subst.expand_aliases (resolver t) ~fresh_id:(fresh_id t) ty
     with
     | TCon (name, _) when is_error_builtin name -> Ok Slot.unit_layout
     | _ ->
       let compute ty =
         let err error =
           Error
             (Type_layout_util.error_of_runtime_type_error
                ~where:"Lower: cannot compute layout"
                ~ty
                error)
         in
         match Runtime_types.layout t.runtime_types ty with
         | Ok layout ->
           Hashtbl.set t.layout_cache ~key ~data:layout;
           Ok layout
         | Error Error_type ->
           let sanitized = replace_error_with_unit ~fresh_id:(fresh_id t) ty in
           (match Runtime_types.layout t.runtime_types sanitized with
            | Ok layout ->
              Hashtbl.set t.layout_cache ~key ~data:layout;
              Ok layout
            | Error error -> err error)
         | Error error -> err error
       in
       compute ty)
;;

let check_compatible_shapes t ~what ~label ~src_ty ~dst_ty =
  let%bind src_shape = shape_of_concrete_ty t src_ty in
  let%bind dst_shape = shape_of_concrete_ty t dst_ty in
  if shapes_equal src_shape dst_shape
  then Ok ()
  else
    Or_error.error_s
      [%message
        "Lower: shadowed row label layout mismatch"
          (what : string)
          (label : string)
          ~src_ty:(Type.to_string_hum src_ty : string)
          ~dst_ty:(Type.to_string_hum dst_ty : string)]
;;

let layout_of_ty t subst ty =
  let concrete = Mono_type.Subst.concretize subst ~fresh_id:(fresh_id t) ty in
  let%map layout = layout_of_concrete_ty t concrete in
  concrete, layout
;;

let placement_of_site t subst id : Compiled.Placement.t =
  match Hashtbl.find t.sites id with
  | None -> Heap
  | Some allocation ->
    let p =
      match allocation.follows with
      | Some { owner; side; if_local }
        when Mono_type.Local_sides.is_local
               (Mono_type.Subst.local_sides subst)
               ~owner:(Mono_type.Owner_key.of_owner owner)
               ~side -> if_local
      | Some _ | None -> allocation.placement
    in
    Compiled.Placement.of_allocation p
;;

let placement_of_made t subst (made : Typed.Allocation.Id.t option)
  : Compiled.Placement.t
  =
  match made with
  | None -> Heap
  | Some id -> placement_of_site t subst id
;;

(* A placement analysed at a definition site is only valid while lowering inside
   that same lexical region. When a polymorphic value is inlined into a
   different function or inner [region_], its [Region] / [Caller_region]
   placements must not target the use-site region. *)
let placement_of_made_in_ctx
  t
  (ctx : Frame_ctx.t)
  (made : Typed.Allocation.Id.t option)
  : Compiled.Placement.t
  =
  if ctx.cross_region_inline
  then Compiled.Placement.Heap
  else placement_of_made t ctx.subst made
;;

let partials_placements t subst ~arity (partials : Typed.Allocation.Id.t list) =
  let expected = Int.max 0 (arity - 1) in
  if List.length partials = expected
  then Array.of_list_map partials ~f:(placement_of_site t subst)
  else Array.create ~len:expected Compiled.Placement.Heap
;;

let rec merged_params params (body : Typed.Expr.t) =
  match body.desc with
  | Fun { args; body; _ } ->
    merged_params (params @ Nonempty_list.to_list args) body
  | _ -> params, body
;;

let block_kind t (expr : Typed.Expr.t) =
  match expr.made.made with
  | Some id ->
    (match Hashtbl.find t.sites id with
     | Some { kind = Box; _ } -> Some `Box
     | Some { kind = Pointer; _ } -> Some `Pointer
     | Some
         { kind = Closure | Partial_application | Code | Array | Cell | Package
         ; _
         }
     | None -> None)
  | None -> None
;;

let resolve_intrinsic t (expr : Typed.Expr.t) : Intrinsic.t option =
  let rec go seen (expr : Typed.Expr.t) =
    match expr.desc with
    | Var (Intrinsic intrinsic, _) -> Some intrinsic
    | Var
        ( ( Bound (Toplevel ident)
          | Persistent (Toplevel ident)
          | By_symbol ident )
        , _ )
      when not (List.mem seen ident ~equal:Typed.Toplevel_ident.equal) ->
      (match Hashtbl.find t.toplevels ident with
       | Some { kind = Value; body; viewpoint; _ } ->
         (match go (ident :: seen) body with
          | Some Intrinsic.Erase ->
            (match viewpoint.root with
             | Prelude -> Some Intrinsic.Erase
             | Program | Self _ | Local _ -> None)
          | other -> other)
       | Some _ | None -> None)
    | _ -> None
  in
  go [] expr
;;

let resolve_external t (expr : Typed.Expr.t) =
  let rec go seen (expr : Typed.Expr.t) =
    match expr.desc with
    | External { symbol; kind } -> Some (symbol, kind)
    | Var
        ( ( Bound (Toplevel ident)
          | Persistent (Toplevel ident)
          | By_symbol ident )
        , _ )
      when not (List.mem seen ident ~equal:Typed.Toplevel_ident.equal) ->
      (match Hashtbl.find t.toplevels ident with
       | Some { kind = Value; body; _ } -> go (ident :: seen) body
       | Some _ | None -> None)
    | _ -> None
  in
  go [] expr
;;

let expand_ty t subst ty =
  let concrete = Mono_type.Subst.concretize subst ~fresh_id:(fresh_id t) ty in
  Mono_type.Subst.expand_aliases (resolver t) ~fresh_id:(fresh_id t) concrete
;;

let array_elem_ty t subst ty =
  let expanded = expand_ty t subst ty in
  match Type.of_array expanded with
  | Some elem -> Ok elem
  | None ->
    Or_error.error_s
      [%message
        "Lower: expected array type" ~ty:(Type.to_string_hum expanded : string)]
;;

let layout_size_of_bytes t ~(default_poly : bool) subst fn_ty : int Or_error.t =
  let instantiate =
    if default_poly
    then Mono_type.Subst.instantiate_concrete
    else Mono_type.Subst.instantiate
  in
  let expand ty =
    instantiate subst ~fresh_id:(fresh_id t) ty
    |> Mono_type.Subst.expand_aliases (resolver t) ~fresh_id:(fresh_id t)
    |> instantiate subst ~fresh_id:(fresh_id t)
  in
  let%bind target_ty =
    match expand fn_ty with
    | Type.TArrow (arg_ty, _, _) ->
      (match expand arg_ty with
       | Type.TCon (name, [ ATy target_ty ])
         when Canonical_name.equal name Prelude_name.Stag.Type.t ->
         Ok (expand target_ty)
       | other ->
         Or_error.error_s
           [%message
             "Lower: expected Stag.Type.t argument for Stag.Layout.size_of"
               ~ty:(Type.to_string_hum other : string)])
    | other ->
      Or_error.error_s
        [%message
          "Lower: expected function type for Stag.Layout.size_of"
            ~ty:(Type.to_string_hum other : string)]
  in
  match Runtime_types.layout t.runtime_types target_ty with
  | Ok layout -> Ok (Layout.bytes layout)
  | Error (Unresolved_ty _ | Unresolved_row _ | Unresolved_presence _) ->
    Or_error.error_s
      [%message
        "Stag.Layout.size_of's type is unconstrained: annotate it"
          ~ty:(Type.to_string_hum target_ty : string)]
  | Error err ->
    Error
      (Type_layout_util.error_of_runtime_type_error
         ~where:"Lower: cannot compute Stag.Layout.size_of"
         ~ty:target_ty
         err)
;;

let info_of_intrinsic
  t
  (ctx : Frame_ctx.t)
  (intrinsic : Intrinsic.t)
  fn_ty
  ~(made : Typed.Expr.Made.t)
  =
  let subst = ctx.subst in
  let unwrap_arrow ty =
    match expand_ty t subst ty with
    | Type.TArrow (arg, res, _) -> Ok (arg, res)
    | other ->
      Or_error.error_s
        [%message
          "Lower: expected function type for intrinsic"
            (intrinsic : Intrinsic.t)
            ~ty:(Type.to_string_hum other : string)]
  in
  let elem_info elem_ty =
    let%map _, elem_layout = layout_of_ty t subst elem_ty in
    Some
      (Compiled.Intrinsic_info.Array
         { Compiled.Array_info.elem_layout; pop_plan = None })
  in
  match intrinsic with
  | Array_get | Array_set | Array_push | Array_clear | Array_copy ->
    let%bind arr_ty, _ = unwrap_arrow fn_ty in
    let%bind elem_ty = array_elem_ty t subst arr_ty in
    elem_info elem_ty
  | Array_make ->
    let%bind _, rest = unwrap_arrow fn_ty in
    let%bind elem_ty, _ = unwrap_arrow rest in
    elem_info elem_ty
  | Array_pop ->
    let%bind arr_ty, opt_ty = unwrap_arrow fn_ty in
    let%bind elem_ty = array_elem_ty t subst arr_ty in
    let%bind _, elem_layout = layout_of_ty t subst elem_ty in
    let%map _, option_layout = layout_of_ty t subst opt_ty in
    let none_plan = Layout.write_plan option_layout [] ~case:0 in
    let some_plan =
      if Layout.inhabited elem_layout
      then
        Some
          ( Layout.write_plan option_layout [] ~case:1
          , Layout.place option_layout [ Case 1; Field 0 ] )
      else None
    in
    Some
      (Compiled.Intrinsic_info.Array
         { Compiled.Array_info.elem_layout
         ; pop_plan = Some { none_plan; some_plan }
         })
  | Run ->
    (* With its weak variables, so code embedding a value at an unknown type is
       caught: defaulting them would make the type known. *)
    let instance =
      Mono_type.Subst.instantiate_concrete subst ~fresh_id:(fresh_id t) fn_ty
      |> Mono_type.Subst.expand_aliases (resolver t) ~fresh_id:(fresh_id t)
    in
    (match instance with
     | TArrow (_, result_ty, _) ->
       let result_ty =
         Mode_instance.close
           (Mono_type.Subst.modes subst)
           result_ty
           ~id:(fresh_id t)
       in
       Ok (Some (Compiled.Intrinsic_info.Run { result_ty }))
     | other ->
       Or_error.error_s
         [%message
           "Lower: expected function type for Stag.Code.run"
             ~ty:(Type.to_string_hum other : string)])
  | Erase ->
    let concrete =
      Mono_type.Subst.concretize subst ~fresh_id:(fresh_id t) fn_ty
    in
    let expand_head ty =
      Mono_type.Subst.expand_aliases (resolver t) ~fresh_id:(fresh_id t) ty
    in
    let inner_ty =
      match expand_head concrete with
      | Type.TArrow (arg, _, _) ->
        (match expand_head arg with
         | Type.TCode { inner; _ } -> Some inner
         | _ -> None)
      | _ -> None
    in
    Ok
      (Some
         (Compiled.Intrinsic_info.Erase
            { inner_ty; caller_viewpoint = ctx.viewpoint }))
  | Ptr_make | Box_make ->
    let concrete =
      Mono_type.Subst.concretize subst ~fresh_id:(fresh_id t) fn_ty
      |> Mono_type.Subst.expand_aliases (resolver t) ~fresh_id:(fresh_id t)
    in
    (match concrete with
     | Type.TArrow (arg, _, _) -> Ok (Some (Compiled.Intrinsic_info.Cell arg))
     | _ -> Ok None)
  | Layout_size_of ->
    let%map bytes =
      layout_size_of_bytes t ~default_poly:ctx.default_poly subst fn_ty
    in
    Some (Compiled.Intrinsic_info.Size_of bytes)
  | Type_expr
  | Type_ref_name
  | Type_ref_path
  | Constructor_ref_name
  | Field_ref_name
  | Type_decl
  | Value_ref_name
  | Raise
  | Exit
  | Assume_global
  | Transmute
  | Opaque_identity
  | Array_length
  | Array_capacity
  | Int_lsl
  | Int_lsr
  | Int_asr
  | Int_udiv
  | Int_urem
  | Int_sdiv
  | Int_srem
  | Raw_ptr_of_int
  | Raw_ptr_to_int
  | Raw_ptr_is_null
  | Raw_ptr_equal
  | Raw_ptr_lt
  | Raw_ptr_le
  | Offset_compose
  | Raw_ptr_add
  | Raw_ptr_sub
  | Raw_ptr_load_u8
  | Raw_ptr_store_u8
  | Raw_ptr_load_u16
  | Raw_ptr_store_u16
  | Raw_ptr_load_u32
  | Raw_ptr_store_u32
  | Raw_ptr_load_i64
  | Raw_ptr_store_i64
  | Raw_ptr_load_ptr
  | Raw_ptr_store_ptr
  | Raw_ptr_memcpy
  | Raw_ptr_memzero -> Ok None
  | Raw_ptr_static_buf ->
    (* Only a call has a buffer: a partial application of it is rejected. *)
    Ok
      (Option.map made.static_buf ~f:(fun call ->
         Compiled.Intrinsic_info.Static_buf
           (static_buf_site
              t
              { run_owner = run_owner_id t; call; instance = ctx.instance })))
  | Coroutine_resume -> Ok None
;;

let intrinsic_sig_layouts t subst (intrinsic : Intrinsic.t) fn_ty =
  let rec go remaining ty acc =
    if remaining = 0
    then (
      let%map _, result_layout = layout_of_ty t subst ty in
      Array.of_list (List.rev acc), result_layout)
    else (
      match expand_ty t subst ty with
      | Type.TArrow (arg_ty, res_ty, _) ->
        let%bind _, arg_layout = layout_of_ty t subst arg_ty in
        go (remaining - 1) res_ty (arg_layout :: acc)
      | other ->
        Or_error.error_s
          [%message
            "Lower: expected function type for intrinsic"
              (intrinsic : Intrinsic.t)
              ~ty:(Type.to_string_hum other : string)])
  in
  go (Intrinsic.arity intrinsic) fn_ty []
;;

let check_intrinsic_instance t subst (intrinsic : Intrinsic.t) fn_ty ~loc =
  match intrinsic with
  | Transmute ->
    let%bind src_ty, dst_ty =
      match Type.canonical_ty fn_ty with
      | TArrow (src_ty, dst_ty, _) -> Ok (src_ty, dst_ty)
      | _ ->
        (match expand_ty t subst fn_ty with
         | TArrow (src_ty, dst_ty, _) -> Ok (src_ty, dst_ty)
         | other ->
           Or_error.error_s
             [%message
               "Lower: expected function type for intrinsic"
                 (intrinsic : Intrinsic.t)
                 ~ty:(Type.to_string_hum other : string)])
    in
    let unconstrained ~what ty =
      if Mono_type.Subst.unconstrained subst ty
      then
        Or_error.error_s
          [%message
            (sprintf
               "Unsafe.transmute's %s type is unconstrained: annotate it"
               what)
              (loc : Loc.t)]
      else Ok ()
    in
    let%bind () = unconstrained ~what:"argument" src_ty in
    let%bind () = unconstrained ~what:"result" dst_ty in
    let%bind src_ty, src = layout_of_ty t subst src_ty in
    let%bind dst_ty, dst = layout_of_ty t subst dst_ty in
    let summary layout =
      [%message
        ""
          ~bytes:(Layout.bytes layout : int)
          ~align:(Layout.align layout : int)
          ~ptrdata:(Layout.ptrdata layout : int)]
    in
    if not (Layout.transmutable src dst)
    then
      Or_error.error_s
        [%message
          "Unsafe.transmute between types of different layouts"
            ~from:(Type.to_string_hum src_ty : string)
            ~from_layout:(summary src : Sexp.t)
            ~to_:(Type.to_string_hum dst_ty : string)
            ~to_layout:(summary dst : Sexp.t)
            (loc : Loc.t)]
    else if Layout.inhabited src && not (Layout.inhabited dst)
    then
      Or_error.error_s
        [%message
          "Unsafe.transmute into an uninhabited type"
            ~from:(Type.to_string_hum src_ty : string)
            ~to_:(Type.to_string_hum dst_ty : string)
            (loc : Loc.t)]
    else Ok ()
  | Type_expr
  | Layout_size_of
  | Type_ref_name
  | Type_ref_path
  | Constructor_ref_name
  | Field_ref_name
  | Type_decl
  | Value_ref_name
  | Erase
  | Raise
  | Exit
  | Ptr_make
  | Box_make
  | Assume_global
  | Opaque_identity
  | Array_make
  | Array_get
  | Array_set
  | Array_push
  | Array_pop
  | Array_clear
  | Array_copy
  | Array_length
  | Array_capacity
  | Int_lsl
  | Int_lsr
  | Int_asr
  | Int_udiv
  | Int_urem
  | Int_sdiv
  | Int_srem
  | Raw_ptr_of_int
  | Raw_ptr_to_int
  | Raw_ptr_is_null
  | Raw_ptr_equal
  | Raw_ptr_lt
  | Raw_ptr_le
  | Raw_ptr_add
  | Raw_ptr_sub
  | Offset_compose
  | Raw_ptr_load_u8
  | Raw_ptr_store_u8
  | Raw_ptr_load_u16
  | Raw_ptr_store_u16
  | Raw_ptr_load_u32
  | Raw_ptr_store_u32
  | Raw_ptr_load_i64
  | Raw_ptr_store_i64
  | Raw_ptr_load_ptr
  | Raw_ptr_store_ptr
  | Raw_ptr_memcpy
  | Raw_ptr_memzero
  | Raw_ptr_static_buf
  | Coroutine_resume
  | Run -> Ok ()
;;

let is_block_app t (expr : Typed.Expr.t) =
  match expr.desc with
  | App _ -> Option.is_some (block_kind t expr)
  | _ -> false
;;

let rec collect_spine t (expr : Typed.Expr.t) args =
  match expr.desc with
  | App (f, arg) when not (is_block_app t expr) ->
    collect_spine t f (arg :: args)
  | _ -> expr, args
;;

let toplevel_owner (top : Typed.Toplevel.t) : Typed.Allocation.Owner.t =
  { toplevel = top.ident; lets = [] }
;;

let extend_owner
  (ctx : Frame_ctx.t)
  ~(ident : Typed.Ident.t)
  ~(loc : Loc.t)
  ~(owns : Typed.Allocation.Id.t option)
  : Typed.Allocation.Owner.t option
  =
  match ctx.owner, owns with
  | Some owner, Some id ->
    Some
      { owner with
        lets = owner.lets @ [ { id; name = Typed.Ident.to_string ident; loc } ]
      }
  | Some _, None | None, _ -> None
;;

let rec is_packed_or_quoted ident (expr : Typed.Expr.t) =
  match expr.desc with
  | Quote { body; _ } ->
    Typed.Expr.refers_to body ~f:(function
      | Local id -> Typed.Ident.equal id ident
      | Toplevel _ -> false)
  | Pack { slots; _ } ->
    List.exists slots ~f:(function
      | Typed.Expr.Pack_slot.Mut (Local id) -> Typed.Ident.equal id ident
      | Val _ | Mut (Toplevel _ | Package_slot _) | Exn _ -> false)
    || List.exists (Typed.Expr.sub_exprs expr) ~f:(is_packed_or_quoted ident)
  | _ -> List.exists (Typed.Expr.sub_exprs expr) ~f:(is_packed_or_quoted ident)
;;

(* True iff [ident] is ONLY ever packed once as an [Unsized_mut]
   [Mut (Local ident)] in the unique tail [Pack] of a [Let]/[Let_mut] chain
   [expr], and is never packed elsewhere or referenced in a quote. Callers also
   check that [ident] is neither captured in a closure nor addressed via [&]. *)
let is_single_tail_unsized_pack_mut ident (expr : Typed.Expr.t) =
  let rec go (e : Typed.Expr.t) =
    let e = Typed.Expr.unwrap e in
    match e.desc with
    | Let { body; in_; _ } | Let_mut { body; in_; _ } ->
      (not (is_packed_or_quoted ident body)) && go in_
    | Pack { slots; slot_kinds } ->
      let mut_uses = ref 0 in
      let ok = ref true in
      (match List.zip slots slot_kinds with
       | Unequal_lengths -> false
       | Ok pairs ->
         List.iter pairs ~f:(fun (slot, (sk : Type.Package_slot.t)) ->
           match slot with
           | Typed.Expr.Pack_slot.Mut (Local id) when Typed.Ident.equal id ident
             ->
             incr mut_uses;
             (match sk.kind with
              | Unsized_mut _ -> ()
              | Val _ | Unsized_val _ | Mut _ | Exn -> ok := false)
           | Val sub -> if is_packed_or_quoted ident sub then ok := false
           | Mut (Package_slot { pkg; _ }) | Exn (Package_slot { pkg; _ }) ->
             if is_packed_or_quoted ident pkg then ok := false
           | Mut (Local _ | Toplevel _) | Exn (Static _ | Local _) -> ());
         !ok && !mut_uses = 1)
    | _ -> false
  in
  go expr
;;

let build_capture_env
  t
  ~(env : Binding.t Typed.Ident.Map.t)
  ~addressed_set
  cap_idents
  =
  let%bind capture_info =
    List.fold_result cap_idents ~init:[] ~f:(fun acc ident ->
      let wants_addr = Hash_set.mem addressed_set ident in
      match Map.find env ident with
      | Some (Local { slot; cell; ty }) ->
        (match cell with
         | Value ->
           let%map shape = shape_of_concrete_ty t ty in
           ( ident
           , Compiled.Capture_src.Local slot
           , Capture_cell.Value
           , ty
           , shape )
           :: acc
         | Mut_cell ->
           Ok
             (( ident
              , Compiled.Capture_src.Local slot
              , Capture_cell.Mut_cell
              , ty
              , Shape.Ptr )
              :: acc)
         | Imm_cell cell_slot ->
           if wants_addr
           then
             Ok
               (( ident
                , Compiled.Capture_src.Local cell_slot
                , Capture_cell.Imm_cell None
                , ty
                , Shape.Ptr )
                :: acc)
           else (
             let%map shape = shape_of_concrete_ty t ty in
             ( ident
             , Compiled.Capture_src.Local slot
             , Capture_cell.Value
             , ty
             , shape )
             :: acc))
      | Some (Known_fn { cell_slot = Some cell_slot; ty; _ }) when wants_addr ->
        Ok
          (( ident
           , Compiled.Capture_src.Local cell_slot
           , Capture_cell.Imm_cell None
           , ty
           , Shape.Ptr )
           :: acc)
      | Some (Capture { place; cell; ty }) ->
        (match cell with
         | Value ->
           let%map shape = shape_of_concrete_ty t ty in
           ( ident
           , Compiled.Capture_src.Outer_capture place
           , Capture_cell.Value
           , ty
           , shape )
           :: acc
         | Mut_cell ->
           Ok
             (( ident
              , Compiled.Capture_src.Outer_capture place
              , Capture_cell.Mut_cell
              , ty
              , Shape.Ptr )
              :: acc)
         | Imm_cell val_slot_opt ->
           if wants_addr
           then
             Ok
               (( ident
                , Compiled.Capture_src.Outer_capture place
                , Capture_cell.Imm_cell None
                , ty
                , Shape.Ptr )
                :: acc)
           else (
             match val_slot_opt with
             | Some val_slot ->
               let%map shape = shape_of_concrete_ty t ty in
               ( ident
               , Compiled.Capture_src.Local val_slot
               , Capture_cell.Value
               , ty
               , shape )
               :: acc
             | None ->
               Or_error.error_s
                 [%message
                   "Lower: immutable cell capture missing value slot"
                     (ident : Typed.Ident.t)]))
      | Some (Self_fn { has_captures = true; ty; _ }) ->
        Ok
          (( ident
           , Compiled.Capture_src.Self_closure
           , Capture_cell.Value
           , ty
           , Shape.Ptr )
           :: acc)
      | Some
          ( Known_fn _
          | Self_fn { has_captures = false; _ }
          | Generic_value _
          | Generic_fn _
          | Persistent_value _
          | Persistent_poly_fn _
          | Persistent_poly_value _
          | Captured_poly_fn _
          | Captured_poly_value _ )
      | None ->
        Or_error.error_s
          [%message "Lower: unexpected capture binding" (ident : Typed.Ident.t)])
    >>| List.rev
  in
  let env_shape =
    Shape.Struct
      { repr = Default
      ; fields = List.map capture_info ~f:(fun (_, _, _, _, shape) -> shape)
      }
  in
  let%map env_layout = Layout.of_shape env_shape in
  let captures =
    Array.of_list_mapi capture_info ~f:(fun i (_, src, _, _, _) ->
      let dst = Layout.place env_layout [ Field i ] in
      { Compiled.Capture.src; dst })
  in
  let env_fields =
    Array.of_list_map capture_info ~f:(fun (_, _, cell, ty, _) ->
      let is_cell =
        match cell with
        | Capture_cell.Value -> false
        | Mut_cell | Imm_cell _ -> true
      in
      ty, is_cell)
  in
  (* Carry forward non-frame-dependent bindings ([Known_fn], captureless
     [Self_fn] as [Known_fn], [Generic_value], [Generic_fn], persistent and
     captured polymorphic bindings) into the child function, and bind captured
     idents to their [Capture] places. *)
  let child_env =
    Map.filter_map env ~f:(function
      | Known_fn kf -> Some (Binding.Known_fn { kf with cell_slot = None })
      | ( Generic_value _
        | Generic_fn _
        | Persistent_value _
        | Persistent_poly_fn _
        | Persistent_poly_value _
        | Captured_poly_fn _
        | Captured_poly_value _ ) as binding -> Some binding
      | Self_fn { fn_id; arity; has_captures = false; ty } ->
        Some (Binding.Known_fn { fn_id; arity; ty; cell_slot = None })
      | Local _ | Capture _ | Self_fn { has_captures = true; _ } -> None)
  in
  let child_env =
    List.foldi
      capture_info
      ~init:child_env
      ~f:(fun i acc (ident, _, cell, ty, _) ->
        let place = Layout.place env_layout [ Field i ] in
        Map.set acc ~key:ident ~data:(Binding.Capture { place; cell; ty }))
  in
  env_layout, env_fields, captures, child_env
;;

let poly_record_entries_concrete t concrete =
  match
    Mono_type.Subst.expand_aliases (resolver t) ~fresh_id:(fresh_id t) concrete
  with
  | TRecord { row; _ } -> Ok (Mono_type.Subst.sorted_concrete_row_entries row)
  | expanded ->
    Or_error.error_s
      [%message
        "Lower: expected polymorphic record type"
          ~ty:(Type.to_string_hum expanded : string)]
;;

let poly_record_entries t subst ty =
  let concrete = Mono_type.Subst.concretize subst ~fresh_id:(fresh_id t) ty in
  poly_record_entries_concrete t concrete
;;

let poly_variant_entries_concrete t concrete =
  match
    Mono_type.Subst.expand_aliases (resolver t) ~fresh_id:(fresh_id t) concrete
  with
  | TVariant { row; _ } -> Ok (Mono_type.Subst.sorted_concrete_row_entries row)
  | expanded ->
    Or_error.error_s
      [%message
        "Lower: expected polymorphic variant type"
          ~ty:(Type.to_string_hum expanded : string)]
;;

let find_entry_index entries label =
  List.findi entries ~f:(fun _ (name, _) -> String.equal name label)
  |> Option.map ~f:fst
;;

let find_entry_with_ty entries label =
  List.find_mapi entries ~f:(fun idx (name, ty) ->
    Option.some_if (String.equal name label) (idx, ty))
;;

(* A place's root (a variable, [p.*] or [a.[i]]) and the fields to the part. *)
let place_path t (ctx : Frame_ctx.t) (place : Typed.Expr.t) =
  let rec go (e : Typed.Expr.t) steps =
    let e = Typed.Expr.unwrap e in
    match e.desc with
    | Field (inner, field) ->
      go inner (Layout.Path.Step.Field field.index :: steps)
    | Poly_field (inner, label) ->
      let%bind entries = poly_record_entries t ctx.subst inner.ty in
      (match find_entry_index entries label with
       | Some idx -> go inner (Layout.Path.Step.Field idx :: steps)
       | None ->
         Or_error.error_s
           [%message "Lower: place poly field not in row" (label : string)])
    | _ -> Ok (e, steps)
  in
  go place []
;;

let case_is_stored (union_layout : Layout.t) ~case =
  let case_place = Layout.place union_layout [ Case case ] in
  let has_rep =
    Layout.inhabited case_place.layout || Layout.bytes case_place.layout > 0
  in
  has_rep
  &&
  match Layout.discriminant union_layout with
  | None | Some Uninhabited -> false
  | Some (Single { case = only }) -> Int.equal case only
  | Some (Tag _) -> true
  | Some (Niche { untagged; first; last; _ }) ->
    Int.equal case untagged || (case >= first && case <= last)
;;

let write_plan_opt union_layout ~case =
  if case_is_stored union_layout ~case
  then Some (Layout.write_plan union_layout [] ~case)
  else None
;;

let param_ty t subst param =
  let%map info = Typed.Ident.info param in
  Mono_type.Subst.concretize subst ~fresh_id:(fresh_id t) info.ty
;;

let has_generic_type_var scheme =
  let generic (var : _ Type.var) =
    match var.state with
    | Generic -> Error ()
    | Unbound _ | Link _ -> Ok ()
  in
  Type.iter_ty
    { ty = (fun ~guarded:_ var -> generic var)
    ; row = (fun ~guarded:_ var -> generic var)
    ; presence = (fun ~guarded:_ var -> generic var)
    ; mode = (fun _ -> Ok ())
    }
    scheme
  |> Result.is_error
;;

(* Only propagate [default_poly] into a callee when the caller itself is
   compiling an unspecialized polymorphic toplevel template AND the callee's
   instantiated signature still carries a generic type/row/presence variable
   from that template. Concrete callees keep [default_poly = false], avoiding
   duplicate specializations and preventing template lowering from polluting
   real call-site caches. *)
let callee_default_poly t (ctx : Frame_ctx.t) ~instance_ty =
  ctx.default_poly
  &&
  match instance_ty with
  | None -> true
  | Some inst ->
    has_generic_type_var
      (Mono_type.Subst.instantiate ctx.subst ~fresh_id:(fresh_id t) inst)
;;

(* A local's body is in its definer's scope, so it reads the definer's type
   variables whatever its instance: they are defaulted where the definer's are
   ([parent_default_poly], kept with the definer's substitution), or where the
   instance carries the caller's. *)
let local_callee_default_poly t ctx ~parent_default_poly ~instance_ty =
  parent_default_poly
  || callee_default_poly t ctx ~instance_ty:(Some instance_ty)
;;

(* A value is evaluated once unless it is generalized, and so [const]: then it
   is specialized per instance, as its closures' code depends on their modes. *)
let is_generalized scheme =
  let generic (var : _ Type.var) =
    match var.state with
    | Generic -> Error ()
    | Unbound _ | Link _ -> Ok ()
  in
  Type.iter_ty
    { ty = (fun ~guarded:_ var -> generic var)
    ; row = (fun ~guarded:_ var -> generic var)
    ; presence = (fun ~guarded:_ var -> generic var)
    ; mode = (fun var -> if Mode.Var.is_generic var then Error () else Ok ())
    }
    scheme
  |> Result.is_error
;;

(* Whether the definition [ident], of [body] (in [env], with the compile-time
   [captures] it refers to), builds code or runs it, itself or through the
   toplevels and polymorphic locals it refers to, transitively: whether anything
   of its instances reads their modes on other axes than locality. *)
let observes_modes t ident ~body ~env ~captures =
  Observes_modes.observes
    ident
    ~memo:t.observes_memo
    ~body
    ~context:(env, captures)
    ~toplevel:(fun ident ->
      Hashtbl.find t.toplevels ident
      |> Option.map ~f:(fun (top : Typed.Toplevel.t) -> top.body))
    ~local:(fun ident (env, captures) ->
      match (Map.find env ident : Binding.t option) with
      | Some (Generic_fn { body; _ } | Generic_value { body; _ }) ->
        Some (body, (env, captures))
      | Some
          ( Captured_poly_fn { body; sub_captures; _ }
          | Captured_poly_value { body; sub_captures; _ } ) ->
        Some (body, (bind_sub_captures ~env sub_captures, captures))
      | _ ->
        (match
           List.Assoc.find captures ident ~equal:Typed.Ident.equal
           |> Option.first_some (Hashtbl.find t.persistent ident)
         with
         | Some
             ( Runtime_objects.Persistent_entry.Poly_fn { body; captures; _ }
             | Poly_value { body; captures; _ } ) -> Some (body, (env, captures))
         | Some (Value _) | None -> None))
;;

let frames t = Runtime_types.frames t.runtime_types

(* A concrete coroutine type's literal frame, sealed frames seen through: the
   frame, by which a resume finds where its frame was built, and its literal. *)
(* A frame type as what it names: a literal's frame where it is known, through
   aliases (an inferred type a signature seals) and sealed frames. *)
let resolve_frame t frame =
  let rec go ~fuel frame =
    let expanded =
      Mono_type.Subst.expand_aliases (resolver t) ~fresh_id:(fresh_id t) frame
      |> Frames.resolve (frames t) ~id:(fresh_id t)
      |> Type.canonical_ty
    in
    if fuel <= 0 || phys_equal expanded (Type.canonical_ty frame)
    then expanded
    else go ~fuel:(fuel - 1) expanded
  in
  go ~fuel:128 frame
;;

let resolve_coroutine t (coroutine_ty : Type.ty) =
  match
    Frames.resolve_deep
      (frames t)
      ~id:(fresh_id t)
      (Mono_type.Subst.expand_aliases
         (resolver t)
         ~fresh_id:(fresh_id t)
         coroutine_ty)
    |> Type.canonical_ty
  with
  | TCoroutine coroutine ->
    Type.TCoroutine { coroutine with frame = resolve_frame t coroutine.frame }
  | ty -> ty
;;

(* The literal frame of a coroutine, or of a frame (what a sealed frame's
   [Frame_template] copies or frees). *)
let literal_frame t (coroutine_ty : Type.ty) =
  match resolve_coroutine t coroutine_ty with
  | TCoroutine { frame; _ } | (TFrame _ as frame) ->
    (match Type.canonical_ty frame with
     | TFrame { id = Literal id; _ } as frame -> Ok (id, frame)
     | frame ->
       Or_error.error_s
         [%message
           "Lower: a coroutine whose frame is not known"
             ~frame:(Type.to_string_hum frame : string)])
  | ty ->
    Or_error.error_s
      [%message
        "Lower: expected a coroutine" ~ty:(Type.to_string_hum ty : string)]
;;

let frame_decl t id =
  match Frames.find_literal (frames t) id with
  | Some decl -> Ok decl
  | None ->
    Or_error.error_s
      [%message
        "Lower: a coroutine literal's frame is not known" (id : Coroutine_id.t)]
;;

(* The case of the frame's union and the place in it of each held value [case]
   stores, by its index into [decl.held]. *)
(* A frame is [{ resume; state }] (see [Runtime_types.shape]): its resume's
   closure first, so that a pointer to a frame of any type resumes it, then the
   union of its states. *)
let frame_resume_place frame_layout = Layout.place frame_layout [ Field 0 ]
let frame_state_place frame_layout = Layout.place frame_layout [ Field 1 ]
let frame_state_layout frame_layout = (frame_state_place frame_layout).layout

let frame_discriminant state_layout =
  match Layout.discriminant state_layout with
  | Some discriminant -> Ok discriminant
  | None ->
    Or_error.error_s
      [%message
        "Lower: a frame's state is not a union" (state_layout : Layout.t)]
;;

(* The index of [case] in the frame's state union, and where in a state each
   value it holds is, by its index in [decl.held]. *)
let frame_case (decl : Frame_decl.t) frame_layout case =
  let index =
    Frame_decl.Case.index case ~suspensions:(List.length decl.layout.live)
  in
  let held =
    List.Assoc.find_exn
      (Frame_decl.cases decl)
      case
      ~equal:Frame_decl.Case.equal
  in
  ( index
  , List.mapi held ~f:(fun j held ->
      ( held
      , Layout.place (frame_state_layout frame_layout) [ Case index; Field j ] ))
  )
;;

let raise_exn (ctx : Frame_ctx.t) exn ~loc =
  Compiled.Expr.Intrinsic_call
    { intrinsic = Raise
    ; args = [| exn |]
    ; arg_slots = [| Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout |]
    ; intrinsic_info = None
    ; placement = Heap
    ; loc
    }
;;

let raise_prelude_exn ctx name ~loc =
  let%map payload_layout =
    Layout.of_shape (Shape.Struct { repr = Default; fields = [] })
  in
  raise_exn
    ctx
    (Compiled.Expr.Construct_exn
       { name = Canonical_name.prelude [] name
       ; payload_layout
       ; args = [||]
       ; arg_tys = [||]
       })
    ~loc
;;

let construct_case (ctx : Frame_ctx.t) union_layout ~case args =
  Compiled.Expr.Construct
    { case
    ; write_plan = write_plan_opt union_layout ~case
    ; args =
        Array.of_list_map args ~f:(fun ((place : Layout.Place.t), value) ->
          place, Frame_layout.Builder.alloc ctx.builder place.layout, value)
    }
;;

let seq (ctx : Frame_ctx.t) first second =
  Compiled.Expr.Seq
    { first
    ; first_slot = Frame_layout.Builder.alloc ctx.builder Slot.unit_layout
    ; second
    }
;;

let declare_cell t (ctx : Frame_ctx.t) env ~ident ~ty ~k =
  let%bind content_ty, content_layout = layout_of_ty t ctx.subst ty in
  let slot = Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout in
  let env =
    Map.set
      env
      ~key:ident
      ~data:(Binding.Local { slot; cell = Mut_cell; ty = content_ty })
  in
  let%map in_ = k env in
  Compiled.Expr.Let
    { slot; body = Empty_cell { content_ty; content_layout }; in_ }
;;

(* Every binder of [plan]'s blocks, and its captures. *)
let plan_binders plan =
  let pattern_idents cases =
    List.concat_map cases ~f:(fun (pattern, _) -> Typed.Pattern.idents pattern)
  in
  Suspension_plan.captures plan
  @ List.concat_map
      (Suspension_plan.blocks plan)
      ~f:(fun (block : Suspension_plan.Block.t) ->
        block.params
        @ List.filter_map block.stmts ~f:Suspension_plan.Stmt.binds
        @ (match block.terminator with
           | Match { cases; _ } -> pattern_idents cases
           | Return _ | Jump _ | Suspend _ -> [])
        @ List.concat_map block.handlers ~f:(fun handler ->
          pattern_idents handler.cases))
;;

(* The blocks of [plan] in depth-first preorder from its start, following
   suspensions to where they resume: a block comes after every block that
   dominates it, so after where what it uses is bound. *)
let plan_block_order plan =
  let seen = Int.Hash_set.create () in
  let order = Queue.create () in
  let rec visit id =
    let index = Suspension_plan.Block_id.to_int id in
    if not (Hash_set.mem seen index)
    then (
      Hash_set.add seen index;
      let block = Suspension_plan.block plan id in
      Queue.enqueue order block;
      (match block.terminator with
       | Return _ -> ()
       | Jump { target; _ } -> visit target
       | Suspend { resume; _ } -> visit resume
       | Match { cases; _ } ->
         List.iter cases ~f:(fun (_, target) -> visit target));
      List.iter block.handlers ~f:(fun handler ->
        List.iter handler.cases ~f:(fun (_, target) -> visit target)))
  in
  visit (Suspension_plan.start plan);
  Queue.to_list order
;;

let rec specialize_toplevel_fn
  ?(default_poly = false)
  t
  ~parent_subst
  top
  ~instance_ty
  =
  without_run_owner t ~f:(fun () ->
    specialize_toplevel_fn_unowned
      ~default_poly
      t
      ~parent_subst
      top
      ~instance_ty)

and specialize_toplevel_fn_unowned
  ?(default_poly = false)
  t
  ~parent_subst
  (top : Typed.Toplevel.t)
  ~instance_ty
  =
  let owner = toplevel_owner top in
  let default_poly =
    default_poly
    || (Option.is_none instance_ty && has_generic_type_var top.scheme)
  in
  let observed =
    observes_modes
      t
      (Typed.Toplevel_ident.to_ident top.ident)
      ~body:top.body
      ~env:Typed.Ident.Map.empty
      ~captures:[]
  in
  let child_subst =
    match instance_ty with
    | Some instance ->
      Mono_type.Subst.match_scheme
        ~resolver:(resolver t)
        ~fresh_id:(fresh_id t)
        ~is_toplevel:true
        ~inherit_pins:false
        ~owner:(Some owner)
        ~owner_sides:(owner_sides t)
        ~caller:parent_subst
        ~observed
        ~parent:parent_subst
        ~scheme:top.scheme
        ~instance
    | None ->
      Mono_type.Subst.least_instance
        ~owner
        ~owner_sides:(owner_sides t)
        ~observed
        ~scheme:top.scheme
  in
  let mono_key =
    instance_mono_key
      ~default_poly
      t
      child_subst
      ~scope_id:0
      ~ident:(Typed.Toplevel_ident.to_ident top.ident)
      ~scheme:top.scheme
  in
  match Hashtbl.find t.fn_memo mono_key with
  | Some (fn_id, arity) -> Ok (fn_id, arity)
  | None ->
    let args =
      match top.kind with
      | Function args -> Nonempty_list.to_list args
      | Value | Mut -> assert false
    in
    let params, body = merged_params args top.body in
    let arity = List.length params in
    let fn_id = alloc_fn_id t in
    add_fn_memo t mono_key (fn_id, arity);
    let%map () =
      compile_fn_body
        ~default_poly
        t
        ~instance:(Type_instance.of_mono_key ~parent:Root mono_key)
        ~fn_id
        ~name:(Typed.Toplevel_ident.to_string top.ident)
        ~params
        ~body
        ~partials:top.partials
        ~subst:child_subst
        ~owner:(Some owner)
        ~level:0
        ~viewpoint:(Some top.viewpoint)
        ~env:Typed.Ident.Map.empty
        ~env_layout:Slot.unit_layout
        ~env_fields:[||]
        ~export:top.export
    in
    fn_id, arity

and specialize_toplevel_global
  ?(default_poly = false)
  t
  ~parent_subst
  top
  ~instance_ty
  =
  without_run_owner t ~f:(fun () ->
    specialize_toplevel_global_unowned
      ~default_poly
      t
      ~parent_subst
      top
      ~instance_ty)

and specialize_toplevel_global_unowned
  ?(default_poly = false)
  t
  ~parent_subst
  (top : Typed.Toplevel.t)
  ~instance_ty
  =
  let owner = toplevel_owner top in
  let is_canonical_single =
    match top.kind with
    | Mut -> true
    | Value ->
      Mono_type.Subst.is_monomorphic
        Mono_type.Subst.empty
        ~scheme:top.scheme
        ~owner:(Some owner)
        ~owner_sides:(owner_sides t)
      || not (is_generalized top.scheme)
    | Function _ -> false
  in
  let instance_ty = if is_canonical_single then None else instance_ty in
  let default_poly =
    if is_canonical_single
    then false
    else
      default_poly
      || (Option.is_none instance_ty && has_generic_type_var top.scheme)
  in
  let observed =
    observes_modes
      t
      (Typed.Toplevel_ident.to_ident top.ident)
      ~body:top.body
      ~env:Typed.Ident.Map.empty
      ~captures:[]
  in
  let child_subst =
    match instance_ty with
    | Some instance ->
      Mono_type.Subst.match_scheme
        ~resolver:(resolver t)
        ~fresh_id:(fresh_id t)
        ~is_toplevel:true
        ~inherit_pins:false
        ~owner:(Some owner)
        ~owner_sides:(owner_sides t)
        ~caller:parent_subst
        ~observed
        ~parent:parent_subst
        ~scheme:top.scheme
        ~instance
    | None ->
      Mono_type.Subst.least_instance
        ~owner
        ~owner_sides:(owner_sides t)
        ~observed
        ~scheme:top.scheme
  in
  let mono_key =
    instance_mono_key
      ~default_poly
      t
      child_subst
      ~scope_id:0
      ~ident:(Typed.Toplevel_ident.to_ident top.ident)
      ~scheme:top.scheme
  in
  match Hashtbl.find t.global_memo mono_key with
  | Some gid -> Ok gid
  | None ->
    let gid = alloc_global_id t in
    add_global_memo t mono_key gid;
    let%map () =
      match top.kind with
      | Function _ ->
        let%map fn_id, _arity =
          specialize_toplevel_fn ~default_poly t ~parent_subst top ~instance_ty
        in
        let concrete_ty =
          Mono_type.Subst.concretize
            child_subst
            ~fresh_id:(fresh_id t)
            top.scheme
        in
        let global : Compiled.Global.t =
          { id = gid
          ; name = Typed.Toplevel_ident.to_string top.ident
          ; ident = Typed.Toplevel_ident.to_ident top.ident
          ; layout = Slot.ptr_layout
          ; ty = concrete_ty
          ; kind = Function fn_id
          }
        in
        set_global t gid global
      | (Value | Mut) as kind ->
        let concrete_ty =
          Mono_type.Subst.concretize
            child_subst
            ~fresh_id:(fresh_id t)
            top.scheme
        in
        let%bind layout = layout_of_concrete_ty t concrete_ty in
        let builder = Frame_layout.Builder.create ~with_owner:false () in
        let local_uses =
          Local_uses.analyze
            ~env:Typed.Ident.Map.empty
            ~params:[]
            ~self:None
            [ top.body ]
        in
        let ctx : Frame_ctx.t =
          { builder
          ; subst = child_subst
          ; owner = Some owner
          ; scope_id = alloc_scope_id t
          ; region_id = alloc_region_id t
          ; cross_region_inline = false
          ; instance = Type_instance.of_mono_key ~parent:Root mono_key
          ; level = 0
          ; viewpoint = Some top.viewpoint
          ; local_uses
          ; default_poly
          }
        in
        let%map init =
          lower_expr t ctx Typed.Ident.Map.empty top.body ~tail:false
        in
        let frame = Frame_layout.Builder.finalize builder in
        let mutable_ =
          match kind with
          | Mut -> true
          | Value -> false
          | Function _ -> assert false
        in
        let global : Compiled.Global.t =
          { id = gid
          ; name = Typed.Toplevel_ident.to_string top.ident
          ; ident = Typed.Toplevel_ident.to_ident top.ident
          ; layout
          ; ty = concrete_ty
          ; kind = Value { init; frame; mutable_; loc = top.body.loc }
          }
        in
        set_global t gid global
    in
    gid

and compile_fn_body
  ?(default_poly = false)
  t
  ~instance
  ~export
  ~fn_id
  ~name
  ~params
  ~body
  ~partials
  ~subst
  ~owner
  ~level
  ~viewpoint
  ~env
  ~env_layout
  ~env_fields
  =
  let builder = Frame_layout.Builder.create ~with_owner:true () in
  let owner_slot =
    Option.map t.run_owner ~f:(fun _ ->
      Frame_layout.Builder.alloc builder Slot.ptr_layout)
  in
  let%bind param_bindings =
    List.fold_result params ~init:[] ~f:(fun acc param ->
      let%bind ty = param_ty t subst param in
      let%map layout = layout_of_concrete_ty t ty in
      let slot = Frame_layout.Builder.alloc builder layout in
      (param, slot, ty, layout) :: acc)
    >>| List.rev
  in
  let local_uses = Local_uses.analyze ~env ~params ~self:None [ body ] in
  let%bind env, capture_vals =
    Map.to_alist env
    |> List.fold_result ~init:(env, []) ~f:(fun (env, acc) (ident, binding) ->
      match (binding : Binding.t) with
      | Capture { place; cell = Imm_cell None; ty }
        when Local_uses.has_non_addr_use local_uses ident ->
        let%map content_layout = layout_of_concrete_ty t ty in
        let val_slot = Frame_layout.Builder.alloc builder content_layout in
        let ptr_slot = Frame_layout.Builder.alloc builder Slot.ptr_layout in
        let env =
          Map.set
            env
            ~key:ident
            ~data:
              (Binding.Capture { place; cell = Imm_cell (Some val_slot); ty })
        in
        env, (val_slot, place, ptr_slot, content_layout) :: acc
      | _ -> Ok (env, acc))
  in
  let env, param_cells =
    List.fold
      param_bindings
      ~init:(env, [])
      ~f:(fun (env, cells) (param, slot, ty, layout) ->
        if Local_uses.is_addressed local_uses param
        then (
          let cell_slot = Frame_layout.Builder.alloc builder Slot.ptr_layout in
          let value_slot = Frame_layout.Builder.alloc builder layout in
          let env =
            Map.set
              env
              ~key:param
              ~data:(Binding.Local { slot; cell = Imm_cell cell_slot; ty })
          in
          env, (cell_slot, value_slot, layout, ty, slot) :: cells)
        else (
          let env =
            Map.set
              env
              ~key:param
              ~data:(Binding.Local { slot; cell = Value; ty })
          in
          env, cells))
  in
  let ctx : Frame_ctx.t =
    { builder
    ; subst
    ; owner
    ; scope_id = alloc_scope_id t
    ; region_id = alloc_region_id t
    ; cross_region_inline = false
    ; instance
    ; level
    ; viewpoint
    ; local_uses
    ; default_poly
    }
  in
  let%bind compiled_body = lower_expr t ctx env body ~tail:true in
  let compiled_body =
    List.fold
      param_cells
      ~init:compiled_body
      ~f:(fun in_ (cell_slot, value_slot, content_layout, content_ty, slot) ->
        Compiled.Expr.Let_mut_cell
          { slot = cell_slot
          ; value_slot
          ; content_layout
          ; content_ty
          ; placement = Compiled.Placement.Region
          ; body = Compiled.Expr.Local slot
          ; in_
          })
  in
  let compiled_body =
    List.fold
      capture_vals
      ~init:compiled_body
      ~f:(fun in_ (val_slot, place, ptr_slot, content_layout) ->
        Compiled.Expr.Let
          { slot = val_slot
          ; body =
              Compiled.Expr.Deref
                { ptr = Capture place; ptr_slot; content_layout }
          ; in_
          })
  in
  let%map result_ty, result_layout = layout_of_ty t subst body.ty in
  let frame = Frame_layout.Builder.finalize builder in
  let arity = List.length params in
  let fn : Compiled.Fn.t =
    { id = fn_id
    ; name
    ; params = Array.of_list_map param_bindings ~f:(fun (_, slot, _, _) -> slot)
    ; param_tys = Array.of_list_map param_bindings ~f:(fun (_, _, ty, _) -> ty)
    ; frame
    ; env_layout
    ; env_fields
    ; partials = partials_placements t subst ~arity partials
    ; body = compiled_body
    ; result_layout
    ; result_ty
    ; export
    ; owner_slot
    }
  in
  set_fn t fn_id fn

and bind_self ~memo_ident ~self binding env =
  let env = Map.set env ~key:self ~data:binding in
  if Typed.Ident.equal memo_ident self
  then env
  else Map.set env ~key:memo_ident ~data:binding

and specialize_poly_fn
  t
  (ctx : Frame_ctx.t)
  ~memo_ident
  ~params
  ~body
  ~partials
  ~made
  ~scheme
  ~owner
  ~viewpoint
  ~level
  ~scope_id
  ~same_region
  ~parent_subst
  ~parent_default_poly
  ~instance_ty
  ~observed
  ~parent_instance
  ~env_layout
  ~env_fields
  ~captures
  ~make_child_env
  =
  let child_subst =
    Mono_type.Subst.match_scheme
      ~resolver:(resolver t)
      ~fresh_id:(fresh_id t)
      ~is_toplevel:false
      ~inherit_pins:true
      ~owner
      ~owner_sides:(owner_sides t)
      ~caller:ctx.subst
      ~observed
      ~parent:parent_subst
      ~scheme
      ~instance:instance_ty
  in
  let default_poly =
    local_callee_default_poly t ctx ~parent_default_poly ~instance_ty
  in
  let mono_key =
    instance_mono_key
      ~default_poly
      t
      child_subst
      ~scope_id
      ~ident:memo_ident
      ~scheme
  in
  let placement =
    if Array.is_empty captures || not same_region
    then Compiled.Placement.Heap
    else placement_of_made t child_subst made
  in
  let arity = List.length params in
  match Hashtbl.find t.fn_memo mono_key with
  | Some (fn_id, _) -> Ok (fn_id, arity, env_layout, captures, placement)
  | None ->
    let fn_id = alloc_fn_id t in
    add_fn_memo t mono_key (fn_id, arity);
    let has_captures = not (Array.is_empty captures) in
    let fn_ty =
      Mono_type.Subst.concretize child_subst ~fresh_id:(fresh_id t) scheme
    in
    let child_env = make_child_env ~fn_id ~arity ~has_captures ~fn_ty in
    let%map () =
      compile_fn_body
        ~default_poly
        t
        ~instance:(Type_instance.of_mono_key ~parent:parent_instance mono_key)
        ~export:None
        ~fn_id
        ~name:(Typed.Ident.to_string memo_ident)
        ~params
        ~body
        ~partials
        ~subst:child_subst
        ~owner
        ~level
        ~viewpoint
        ~env:child_env
        ~env_layout
        ~env_fields
    in
    fn_id, arity, env_layout, captures, placement

and specialize_generic_fn
  t
  (ctx : Frame_ctx.t)
  ~(env : Binding.t Typed.Ident.Map.t)
  ~ident
  ~params
  ~body
  ~partials
  ~made
  ~scheme
  ~owner
  ~scope_id
  ~def_region_id
  ~instance_ty
  =
  let uses = Local_uses.analyze ~env ~params ~self:(Some ident) [ body ] in
  let%bind env_layout, env_fields, captures, base_env =
    build_capture_env
      t
      ~env
      ~addressed_set:(Local_uses.addressed_captures uses)
      (Local_uses.captured_idents uses)
  in
  specialize_poly_fn
    t
    ctx
    ~memo_ident:ident
    ~params
    ~body
    ~partials
    ~made
    ~scheme
    ~owner
    ~viewpoint:ctx.viewpoint
    ~level:ctx.level
    ~scope_id
    ~same_region:
      ((not ctx.cross_region_inline) && Int.equal ctx.region_id def_region_id)
    ~parent_subst:ctx.subst
    ~parent_default_poly:ctx.default_poly
    ~instance_ty
    ~observed:(observes_modes t ident ~body ~env ~captures:[])
    ~parent_instance:ctx.instance
    ~env_layout
    ~env_fields
    ~captures
    ~make_child_env:(fun ~fn_id ~arity ~has_captures ~fn_ty ->
      Map.set
        base_env
        ~key:ident
        ~data:(Binding.Self_fn { fn_id; arity; has_captures; ty = fn_ty }))

and specialize_captured_poly_fn
  t
  (ctx : Frame_ctx.t)
  ~(env : Binding.t Typed.Ident.Map.t)
  ~memo_ident
  ~self
  ~params
  ~body
  ~partials
  ~made
  ~scheme
  ~owner
  ~viewpoint
  ~parent_subst
  ~parent_default_poly
  ~sub_captures
  ~scope_id
  ~instance_ty
  =
  let parent_subst = Mono_type.Subst.clear_unpinned_to_lower parent_subst in
  let exact_instance =
    Mono_type.Subst.instantiate ctx.subst ~fresh_id:(fresh_id t) instance_ty
  in
  let sub_env = bind_sub_captures ~env sub_captures in
  let uses =
    Local_uses.analyze ~env ~sub_captures ~params ~self:(Some self) [ body ]
  in
  let%bind env_layout, env_fields, captures, base_env =
    build_capture_env
      t
      ~env
      ~addressed_set:(Local_uses.addressed_captures uses)
      (Local_uses.captured_idents uses)
  in
  specialize_poly_fn
    t
    ctx
    ~memo_ident
    ~params
    ~body
    ~partials
    ~made
    ~scheme
    ~owner
    ~viewpoint:(Option.first_some viewpoint ctx.viewpoint)
    ~level:ctx.level
    ~scope_id
    ~same_region:false
    ~parent_subst
    ~parent_default_poly
    ~instance_ty:exact_instance
    ~observed:(observes_modes t memo_ident ~body ~env:sub_env ~captures:[])
    ~parent_instance:ctx.instance
    ~env_layout
    ~env_fields
    ~captures
    ~make_child_env:(fun ~fn_id ~arity ~has_captures ~fn_ty ->
      let child_env = bind_sub_captures ~env:base_env sub_captures in
      let self_binding =
        Binding.Self_fn { fn_id; arity; has_captures; ty = fn_ty }
      in
      bind_self ~memo_ident ~self self_binding child_env)

(* A binding in [env], else a value or function made at compile time, which
   [t.persistent] holds for the whole program. *)
and find_binding t (env : Binding.t Typed.Ident.Map.t) ident : Binding.t option =
  match Map.find env ident with
  | Some _ as binding -> binding
  | None ->
    Option.map (Hashtbl.find t.persistent ident) ~f:(function
      | Runtime_objects.Persistent_entry.Value { snap; capture_ty = _ } ->
        Binding.Persistent_value { persistent_ident = ident; ty = snap.ty }
      | Poly_fn
          { ident = self
          ; params
          ; body
          ; partials
          ; made
          ; scheme
          ; mode
          ; owner
          ; viewpoint
          ; captures
          ; parent_subst
          ; parent_default_poly
          ; level
          } ->
        Persistent_poly_fn
          { memo_ident = ident
          ; self
          ; params
          ; body
          ; partials
          ; made
          ; scheme
          ; mode
          ; owner
          ; viewpoint
          ; captures
          ; parent_subst
          ; parent_default_poly
          ; level
          ; scope_id = 0
          }
      | Poly_value
          { body
          ; scheme
          ; mode
          ; owner
          ; viewpoint
          ; captures
          ; parent_subst
          ; parent_default_poly
          ; level
          } ->
        Persistent_poly_value
          { memo_ident = ident
          ; body
          ; scheme
          ; mode
          ; owner
          ; viewpoint
          ; captures
          ; parent_subst
          ; parent_default_poly
          ; level
          ; scope_id = 0
          })

and bind_persistent_captures
  t
  ~(captures : (Typed.Ident.t * Runtime_objects.Persistent_entry.t) list)
  ~env
  =
  List.fold captures ~init:env ~f:(fun env (cap_ident, entry) ->
    match entry with
    | Runtime_objects.Persistent_entry.Value { snap; capture_ty = _ } ->
      let persistent_ident =
        register_synthetic_persistent
          t
          ~name:(Typed.Ident.to_string cap_ident)
          entry
      in
      Map.set
        env
        ~key:cap_ident
        ~data:(Binding.Persistent_value { persistent_ident; ty = snap.ty })
    | Poly_fn
        { ident = self
        ; params
        ; body
        ; partials
        ; made
        ; scheme
        ; mode
        ; owner
        ; viewpoint
        ; captures
        ; parent_subst
        ; parent_default_poly
        ; level
        } ->
      let parent_subst = Mono_type.Subst.clear_unpinned_to_lower parent_subst in
      Map.set
        env
        ~key:cap_ident
        ~data:
          (Binding.Persistent_poly_fn
             { memo_ident = cap_ident
             ; self
             ; params
             ; body
             ; partials
             ; made
             ; scheme
             ; mode
             ; owner
             ; viewpoint
             ; captures
             ; parent_subst
             ; parent_default_poly
             ; level
             ; scope_id = alloc_scope_id t
             })
    | Poly_value
        { body
        ; scheme
        ; mode
        ; owner
        ; viewpoint
        ; captures
        ; parent_subst
        ; parent_default_poly
        ; level
        } ->
      let parent_subst = Mono_type.Subst.clear_unpinned_to_lower parent_subst in
      Map.set
        env
        ~key:cap_ident
        ~data:
          (Binding.Persistent_poly_value
             { memo_ident = cap_ident
             ; body
             ; scheme
             ; mode
             ; owner
             ; viewpoint
             ; captures
             ; parent_subst
             ; parent_default_poly
             ; level
             ; scope_id = alloc_scope_id t
             }))

and specialize_persistent_value
  t
  (ctx : Frame_ctx.t)
  ~persistent_ident
  ~expr_ty
  ~loc
  =
  let%map id =
    persistent_value_global t ~subst:ctx.subst ~persistent_ident ~ty:expr_ty
  in
  Compiled.Expr.Global { id; loc }

and persistent_value_global t ~subst ~persistent_ident ~ty =
  let%bind concrete_ty, layout = layout_of_ty t subst ty in
  let key = Mono_type.Subst.key_of_concrete_ty concrete_ty in
  let mono_key =
    { Mono_key.run_owner = run_owner_id t
    ; scope_id = 0
    ; ident = persistent_ident
    ; key
    ; weak_key = None
    ; default_poly = false
    ; modes = Instance_modes.empty
    }
  in
  let gid =
    match Hashtbl.find t.global_memo mono_key with
    | Some gid -> gid
    | None ->
      let gid = alloc_global_id t in
      add_global_memo t mono_key gid;
      let global : Compiled.Global.t =
        { id = gid
        ; name = Typed.Ident.to_string persistent_ident
        ; ident = persistent_ident
        ; layout
        ; ty = concrete_ty
        ; kind = Persistent persistent_ident
        }
      in
      set_global t gid global;
      gid
  in
  Ok gid

and quote_capture_kind_of_persistent_entry
  t
  ~subst
  ~name
  ~persistent_ident
  (entry : Runtime_objects.Persistent_entry.t)
  : Compiled.Quote_capture.Kind.t Or_error.t
  =
  match entry with
  | Value { snap; capture_ty; capture_modes } ->
    let persistent_ident =
      match persistent_ident with
      | Some id -> id
      | None -> register_synthetic_persistent t ~name entry
    in
    let%map global =
      persistent_value_global t ~subst ~persistent_ident ~ty:snap.ty
    in
    Compiled.Quote_capture.Kind.Persistent_value
      { persistent_ident; global; capture_ty; capture_modes }
  | Poly_fn
      { ident = self
      ; params
      ; body
      ; partials
      ; made
      ; scheme
      ; mode
      ; owner
      ; viewpoint
      ; captures
      ; parent_subst
      ; parent_default_poly
      ; level = _
      } ->
    let%map captures =
      List.map captures ~f:(fun (sub_ident, sub_entry) ->
        let%map kind =
          quote_capture_kind_of_persistent_entry
            t
            ~subst
            ~name:(Typed.Ident.to_string sub_ident)
            ~persistent_ident:None
            sub_entry
        in
        { Compiled.Quote_capture.ident = sub_ident; kind })
      |> Or_error.all
    in
    Compiled.Quote_capture.Kind.Generic_fn
      { self
      ; params
      ; body
      ; partials
      ; made
      ; scheme
      ; mode
      ; owner
      ; viewpoint
      ; captures = Array.of_list captures
      ; parent_subst = Mono_type.Subst.clear_unpinned_to_lower parent_subst
      ; parent_default_poly
      }
  | Poly_value
      { body
      ; scheme
      ; mode
      ; owner
      ; viewpoint
      ; captures
      ; parent_subst
      ; parent_default_poly
      ; level = _
      } ->
    let%map captures =
      List.map captures ~f:(fun (sub_ident, sub_entry) ->
        let%map kind =
          quote_capture_kind_of_persistent_entry
            t
            ~subst
            ~name:(Typed.Ident.to_string sub_ident)
            ~persistent_ident:None
            sub_entry
        in
        { Compiled.Quote_capture.ident = sub_ident; kind })
      |> Or_error.all
    in
    Compiled.Quote_capture.Kind.Generic_value
      { body
      ; scheme
      ; mode
      ; owner
      ; viewpoint
      ; captures = Array.of_list captures
      ; parent_subst = Mono_type.Subst.clear_unpinned_to_lower parent_subst
      ; parent_default_poly
      }

and persistent_capture t ~subst ~persistent_ident =
  match Hashtbl.find t.persistent persistent_ident with
  | Some entry ->
    let%map kind =
      quote_capture_kind_of_persistent_entry
        t
        ~subst
        ~name:(Typed.Ident.to_string persistent_ident)
        ~persistent_ident:(Some persistent_ident)
        entry
    in
    Some kind
  | None ->
    Or_error.error_s
      [%message
        "Lower: unbound persistent local" (persistent_ident : Typed.Ident.t)]

and specialize_persistent_poly_fn
  t
  (ctx : Frame_ctx.t)
  ~memo_ident
  ~self
  ~params
  ~body
  ~partials
  ~made
  ~scheme
  ~mode
  ~owner
  ~viewpoint
  ~captures
  ~parent_subst
  ~parent_default_poly
  ~level
  ~scope_id
  ~instance_ty
  =
  let parent_subst = Mono_type.Subst.clear_unpinned_to_lower parent_subst in
  let exact_instance =
    Mono_type.Subst.instantiate ctx.subst ~fresh_id:(fresh_id t) instance_ty
  in
  specialize_poly_fn
    t
    ctx
    ~memo_ident
    ~params
    ~body
    ~partials
    ~made
    ~scheme
    ~owner
    ~viewpoint:(Option.first_some viewpoint ctx.viewpoint)
    ~level
    ~scope_id
    ~same_region:false
    ~parent_subst
    ~parent_default_poly
    ~instance_ty:exact_instance
    ~observed:
      (observes_modes t memo_ident ~body ~env:Typed.Ident.Map.empty ~captures)
    ~parent_instance:Root
    ~env_layout:Slot.unit_layout
    ~env_fields:[||]
    ~captures:[||]
    ~make_child_env:(fun ~fn_id:_ ~arity:_ ~has_captures:_ ~fn_ty:_ ->
      let child_env =
        bind_persistent_captures t ~captures ~env:Typed.Ident.Map.empty
      in
      let self_binding =
        Binding.Persistent_poly_fn
          { memo_ident
          ; self
          ; params
          ; body
          ; partials
          ; made
          ; scheme
          ; mode
          ; owner
          ; viewpoint
          ; captures
          ; parent_subst
          ; parent_default_poly
          ; level
          ; scope_id
          }
      in
      bind_self ~memo_ident ~self self_binding child_env)

and specialize_persistent_poly_value
  t
  (ctx : Frame_ctx.t)
  ~memo_ident
  ~body
  ~scheme
  ~owner
  ~viewpoint
  ~captures
  ~parent_subst
  ~parent_default_poly
  ~level
  ~scope_id
  ~instance_ty
  ~loc
  =
  let parent_subst = Mono_type.Subst.clear_unpinned_to_lower parent_subst in
  let exact_instance =
    Mono_type.Subst.instantiate ctx.subst ~fresh_id:(fresh_id t) instance_ty
  in
  let child_subst =
    Mono_type.Subst.match_scheme
      ~resolver:(resolver t)
      ~fresh_id:(fresh_id t)
      ~is_toplevel:false
      ~inherit_pins:true
      ~owner
      ~owner_sides:(owner_sides t)
      ~caller:ctx.subst
      ~observed:
        (observes_modes t memo_ident ~body ~env:Typed.Ident.Map.empty ~captures)
      ~parent:parent_subst
      ~scheme
      ~instance:exact_instance
  in
  let concrete_ty =
    Mono_type.Subst.concretize child_subst ~fresh_id:(fresh_id t) scheme
  in
  let default_poly =
    local_callee_default_poly t ctx ~parent_default_poly ~instance_ty
  in
  let mono_key =
    instance_mono_key
      ~default_poly
      t
      child_subst
      ~scope_id
      ~ident:memo_ident
      ~scheme
  in
  match Hashtbl.find t.global_memo mono_key with
  | Some gid -> Ok (Compiled.Expr.Global { id = gid; loc })
  | None ->
    let%bind layout = layout_of_concrete_ty t concrete_ty in
    let gid = alloc_global_id t in
    add_global_memo t mono_key gid;
    let builder = Frame_layout.Builder.create ~with_owner:false () in
    let child_env =
      bind_persistent_captures t ~captures ~env:Typed.Ident.Map.empty
    in
    let local_uses =
      Local_uses.analyze ~env:child_env ~params:[] ~self:None [ body ]
    in
    let pv_ctx : Frame_ctx.t =
      { builder
      ; subst = child_subst
      ; owner
      ; scope_id = alloc_scope_id t
      ; region_id = alloc_region_id t
      ; cross_region_inline = true
      ; instance = Type_instance.of_mono_key ~parent:Root mono_key
      ; level
      ; viewpoint = Option.first_some viewpoint ctx.viewpoint
      ; local_uses
      ; default_poly
      }
    in
    let%map init = lower_expr t pv_ctx child_env body ~tail:false in
    let frame = Frame_layout.Builder.finalize builder in
    let global : Compiled.Global.t =
      { id = gid
      ; name = Typed.Ident.to_string memo_ident
      ; ident = memo_ident
      ; layout
      ; ty = concrete_ty
      ; kind = Value { init; frame; mutable_ = false; loc = body.loc }
      }
    in
    set_global t gid global;
    Compiled.Expr.Global { id = gid; loc }

and lower_args t (ctx : Frame_ctx.t) env args =
  let%map pairs =
    List.fold_result args ~init:[] ~f:(fun acc (arg : Typed.Expr.t) ->
      let%bind _, layout = layout_of_ty t ctx.subst arg.ty in
      let slot = Frame_layout.Builder.alloc ctx.builder layout in
      let%map compiled = lower_expr t ctx env arg ~tail:false in
      (compiled, slot) :: acc)
    >>| List.rev
  in
  Array.of_list_map pairs ~f:fst, Array.of_list_map pairs ~f:snd

and lower_single_indirect
  t
  (ctx : Frame_ctx.t)
  env
  ~fn_expr
  ~(arg_expr : Typed.Expr.t)
  ~tail
  ~loc
  =
  let%bind fn = lower_expr t ctx env fn_expr ~tail:false in
  let fn_slot = Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout in
  let%bind _, arg_layout = layout_of_ty t ctx.subst arg_expr.ty in
  let arg_slot = Frame_layout.Builder.alloc ctx.builder arg_layout in
  let%map arg = lower_expr t ctx env arg_expr ~tail:false in
  Compiled.Expr.Call_indirect { fn; fn_slot; arg; arg_slot; tail; loc }

and lower_chain_indirect t (ctx : Frame_ctx.t) env ~init ~rest_args ~tail ~loc =
  let rec loop fn = function
    | [] -> Ok fn
    | (arg_expr : Typed.Expr.t) :: more ->
      let fn_slot = Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout in
      let%bind _, arg_layout = layout_of_ty t ctx.subst arg_expr.ty in
      let arg_slot = Frame_layout.Builder.alloc ctx.builder arg_layout in
      let%bind arg = lower_expr t ctx env arg_expr ~tail:false in
      let is_last = List.is_empty more in
      let call =
        Compiled.Expr.Call_indirect
          { fn; fn_slot; arg; arg_slot; tail = tail && is_last; loc }
      in
      loop call more
  in
  loop init rest_args

and lower_call_known_fn
  t
  (ctx : Frame_ctx.t)
  env
  ~fn_id
  ~arity
  ~make_fn_val
  ~args
  ~tail
  ~loc
  =
  let given = List.length args in
  if given = arity
  then (
    let%map args, arg_slots = lower_args t ctx env args in
    Compiled.Expr.Call_direct { fn = fn_id; args; arg_slots; tail; loc })
  else if given > arity
  then (
    let first_args = List.take args arity in
    let rest_args = List.drop args arity in
    let%bind first_compiled, first_slots = lower_args t ctx env first_args in
    let inner =
      Compiled.Expr.Call_direct
        { fn = fn_id
        ; args = first_compiled
        ; arg_slots = first_slots
        ; tail = false
        ; loc
        }
    in
    lower_chain_indirect t ctx env ~init:inner ~rest_args ~tail ~loc)
  else (
    let%bind fn = make_fn_val () in
    lower_chain_indirect t ctx env ~init:fn ~rest_args:args ~tail ~loc)

and lower_call_poly_fn
  t
  (ctx : Frame_ctx.t)
  env
  ~fn_id
  ~arity
  ~env_layout
  ~captures
  ~placement
  ~args
  ~tail
  ~loc
  =
  if Array.is_empty captures
  then
    lower_call_known_fn
      t
      ctx
      env
      ~fn_id
      ~arity
      ~make_fn_val:(fun () ->
        Ok
          (Compiled.Expr.Make_closure
             { fn = fn_id; placement; env_layout; captures }))
      ~args
      ~tail
      ~loc
  else (
    let fn_val =
      Compiled.Expr.Make_closure { fn = fn_id; placement; env_layout; captures }
    in
    lower_chain_indirect t ctx env ~init:fn_val ~rest_args:args ~tail ~loc)

and inline_poly_value
  t
  (ctx : Frame_ctx.t)
  ~memo_ident
  ~body
  ~scheme
  ~owner
  ~viewpoint
  ~parent_subst
  ~parent_default_poly
  ~instance_ty
  ~value_env
  ~cross_region
  ~is_evaluating
  ~set_evaluating
  =
  if is_evaluating ()
  then
    Or_error.error_s
      [%message
        "Lower: recursive generalized value" (memo_ident : Typed.Ident.t)]
  else (
    let child_subst =
      Mono_type.Subst.match_scheme
        ~resolver:(resolver t)
        ~fresh_id:(fresh_id t)
        ~is_toplevel:false
        ~inherit_pins:true
        ~owner
        ~owner_sides:(owner_sides t)
        ~caller:ctx.subst
        ~observed:
          (observes_modes t memo_ident ~body ~env:value_env ~captures:[])
        ~parent:parent_subst
        ~scheme
        ~instance:instance_ty
    in
    let default_poly =
      local_callee_default_poly t ctx ~parent_default_poly ~instance_ty
    in
    let inline_scope_id = alloc_scope_id t in
    let instance =
      Type_instance.of_mono_key
        ~parent:ctx.instance
        (instance_mono_key
           ~default_poly
           t
           child_subst
           ~scope_id:inline_scope_id
           ~ident:memo_ident
           ~scheme)
    in
    set_evaluating true;
    Exn.protect
      ~finally:(fun () -> set_evaluating false)
      ~f:(fun () ->
        let local_uses =
          Local_uses.analyze ~env:value_env ~params:[] ~self:None [ body ]
        in
        lower_expr
          t
          { ctx with
            subst = child_subst
          ; owner
          ; viewpoint
          ; scope_id = inline_scope_id
          ; cross_region_inline = cross_region
          ; instance
          ; local_uses
          ; default_poly
          }
          value_env
          body
          ~tail:false))

and lower_app t (ctx : Frame_ctx.t) env (expr : Typed.Expr.t) ~tail =
  (* Handle [Ptr.make] / [Box.make] single-argument block allocations first,
     whether written via the prelude wrapper (marked by [expr.made.made]) or
     directly via the intrinsic. *)
  match expr.desc, block_kind t expr with
  | App (_, arg), Some `Pointer
  | App ({ desc = Var (Intrinsic Ptr_make, _); _ }, arg), _ ->
    let%bind content_ty, content_layout = layout_of_ty t ctx.subst arg.ty in
    let value_slot = Frame_layout.Builder.alloc ctx.builder content_layout in
    let%map value = lower_expr t ctx env arg ~tail:false in
    let placement = placement_of_made_in_ctx t ctx expr.made.made in
    Compiled.Expr.Ptr_make
      { value; value_slot; content_layout; content_ty; placement }
  | App (_, arg), Some `Box
  | App ({ desc = Var (Intrinsic Box_make, _); _ }, arg), _ ->
    let%bind content_ty, content_layout = layout_of_ty t ctx.subst arg.ty in
    let value_slot = Frame_layout.Builder.alloc ctx.builder content_layout in
    let%map value = lower_expr t ctx env arg ~tail:false in
    let placement = placement_of_made_in_ctx t ctx expr.made.made in
    Compiled.Expr.Box_make
      { value; value_slot; content_layout; content_ty; placement }
  | App ({ desc = Var (Intrinsic Assume_global, _); _ }, arg), _ ->
    lower_expr t ctx env arg ~tail
  | App (fn_expr, arg_expr), _ ->
    let head, args = collect_spine t expr [] in
    let loc = expr.loc in
    let fallback_indirect () =
      lower_single_indirect t ctx env ~fn_expr ~arg_expr ~tail ~loc
    in
    (match head.desc with
     | Var (Prim prim, _) ->
       let arity = Prim.arity prim in
       let given = List.length args in
       if given = arity
       then (
         let%map args, arg_slots = lower_args t ctx env args in
         match Compiled.Prim_op.of_prim prim with
         | Some op -> Compiled.Expr.Prim_op { op; args; arg_slots; loc }
         | None -> Compiled.Expr.Prim_call { prim; args; arg_slots; loc })
       else if given < arity
       then (
         let%map args, arg_slots = lower_args t ctx env args in
         let placement = placement_of_made_in_ctx t ctx expr.made.made in
         Compiled.Expr.Prim_partial { prim; args; arg_slots; placement; loc })
       else (
         let first = List.take args arity in
         let rest = List.drop args arity in
         let%bind first_args, first_slots = lower_args t ctx env first in
         let inner =
           match Compiled.Prim_op.of_prim prim with
           | Some op ->
             Compiled.Expr.Prim_op
               { op; args = first_args; arg_slots = first_slots; loc }
           | None ->
             Compiled.Expr.Prim_call
               { prim; args = first_args; arg_slots = first_slots; loc }
         in
         lower_chain_indirect t ctx env ~init:inner ~rest_args:rest ~tail ~loc)
     | _ when Option.is_some (resolve_external t head) ->
       let symbol, kind = Option.value_exn (resolve_external t head) in
       let arity = External_kind.arity kind in
       let given = List.length args in
       if arity > 0 && given = arity
       then (
         let%map args, arg_slots = lower_args t ctx env args in
         Compiled.Expr.External_call { symbol; kind; args; arg_slots; loc })
       else if arity > 0 && given > arity
       then (
         let first = List.take args arity in
         let rest = List.drop args arity in
         let%bind first_args, first_slots = lower_args t ctx env first in
         let inner =
           Compiled.Expr.External_call
             { symbol; kind; args = first_args; arg_slots = first_slots; loc }
         in
         lower_chain_indirect t ctx env ~init:inner ~rest_args:rest ~tail ~loc)
       else fallback_indirect ()
     | _ when Option.is_some (resolve_intrinsic t head) ->
       let intrinsic = Option.value_exn (resolve_intrinsic t head) in
       (match intrinsic, args with
        | Assume_global, arg :: rest ->
          if List.is_empty rest
          then lower_expr t ctx env arg ~tail
          else (
            let%bind init = lower_expr t ctx env arg ~tail:false in
            lower_chain_indirect t ctx env ~init ~rest_args:rest ~tail ~loc)
        | Layout_size_of, [ arg ]
          when let rec is_pure_type_val (e : Typed.Expr.t) =
                 match e.desc with
                 | Type _ -> true
                 | Annotated (inner, _) | In_viewpoint { expr = inner; _ } ->
                   is_pure_type_val inner
                 | _ -> false
               in
               is_pure_type_val arg ->
          let%map bytes =
            layout_size_of_bytes
              t
              ~default_poly:ctx.default_poly
              ctx.subst
              head.ty
          in
          Compiled.Expr.Lit (Syntax.Lit.Int (Int64.of_int bytes))
        | Coroutine_resume, [ c; a ] -> lower_resume t ctx env ~c ~a ~tail ~loc
        | _, _ :: _ ->
          let arity = Intrinsic.arity intrinsic in
          let given = List.length args in
          let%bind () =
            check_intrinsic_instance t ctx.subst intrinsic head.ty ~loc
          in
          let%bind intrinsic_info =
            info_of_intrinsic t ctx intrinsic head.ty ~made:expr.made
          in
          let placement = placement_of_made_in_ctx t ctx expr.made.made in
          if given = arity
          then (
            let%map args, arg_slots = lower_args t ctx env args in
            Compiled.Expr.Intrinsic_call
              { intrinsic; args; arg_slots; intrinsic_info; placement; loc })
          else if given < arity
          then (
            let%bind param_layouts, result_layout =
              intrinsic_sig_layouts t ctx.subst intrinsic head.ty
            in
            let%map args, arg_slots = lower_args t ctx env args in
            Compiled.Expr.Intrinsic_partial
              { intrinsic
              ; args
              ; arg_slots
              ; intrinsic_info
              ; param_layouts
              ; result_layout
              ; placement
              ; loc
              })
          else (
            let first = List.take args arity in
            let rest = List.drop args arity in
            let%bind first_args, first_slots = lower_args t ctx env first in
            let call =
              Compiled.Expr.Intrinsic_call
                { intrinsic
                ; args = first_args
                ; arg_slots = first_slots
                ; intrinsic_info
                ; placement
                ; loc
                }
            in
            lower_chain_indirect t ctx env ~init:call ~rest_args:rest ~tail ~loc)
        | _, [] -> lower_expr t ctx env head ~tail)
     | Var
         ( ( Bound (Toplevel ident)
           | Persistent (Toplevel ident)
           | By_symbol ident )
         , _ ) ->
       (match Hashtbl.find t.toplevels ident with
        | Some ({ kind = Function _; _ } as top) ->
          let instance_ty =
            if Type.is_error head.ty then None else Some head.ty
          in
          let default_poly = callee_default_poly t ctx ~instance_ty in
          let%bind fn_id, arity =
            specialize_toplevel_fn
              ~default_poly
              t
              ~parent_subst:ctx.subst
              top
              ~instance_ty
          in
          lower_call_known_fn
            t
            ctx
            env
            ~fn_id
            ~arity
            ~make_fn_val:(fun () ->
              let%map gid =
                specialize_toplevel_global
                  ~default_poly
                  t
                  ~parent_subst:ctx.subst
                  top
                  ~instance_ty
              in
              Compiled.Expr.Global { id = gid; loc = head.loc })
            ~args
            ~tail
            ~loc
        | Some { kind = Value | Mut; _ } | None -> fallback_indirect ())
     | Var ((Bound (Local ident) | Persistent (Local ident)), _) ->
       (match find_binding t env ident with
        | Some (Known_fn { fn_id; arity; _ }) ->
          lower_call_known_fn
            t
            ctx
            env
            ~fn_id
            ~arity
            ~make_fn_val:(fun () ->
              Ok
                (Compiled.Expr.Make_closure
                   { fn = fn_id
                   ; placement = Compiled.Placement.Heap
                   ; env_layout = Slot.unit_layout
                   ; captures = [||]
                   }))
            ~args
            ~tail
            ~loc
        | Some (Self_fn { fn_id; arity; has_captures = false; _ }) ->
          lower_call_known_fn
            t
            ctx
            env
            ~fn_id
            ~arity
            ~make_fn_val:(fun () ->
              Ok
                (Compiled.Expr.Make_closure
                   { fn = fn_id
                   ; placement = Compiled.Placement.Heap
                   ; env_layout = Slot.unit_layout
                   ; captures = [||]
                   }))
            ~args
            ~tail
            ~loc
        | Some
            (Generic_fn
              { ident = gf_ident
              ; params
              ; body
              ; partials
              ; made
              ; scheme
              ; owner
              ; scope_id
              ; def_region_id
              }) ->
          let%bind fn_id, arity, env_layout, captures, placement =
            specialize_generic_fn
              t
              ctx
              ~env
              ~ident:gf_ident
              ~params
              ~body
              ~partials
              ~made
              ~scheme
              ~owner
              ~scope_id
              ~def_region_id
              ~instance_ty:head.ty
          in
          lower_call_poly_fn
            t
            ctx
            env
            ~fn_id
            ~arity
            ~env_layout
            ~captures
            ~placement
            ~args
            ~tail
            ~loc
        | Some
            (Persistent_poly_fn
              { memo_ident
              ; self
              ; params
              ; body
              ; partials
              ; made
              ; scheme
              ; mode
              ; owner
              ; viewpoint
              ; captures
              ; parent_subst
              ; parent_default_poly
              ; level
              ; scope_id
              }) ->
          let%bind fn_id, arity, env_layout, captures, placement =
            specialize_persistent_poly_fn
              t
              ctx
              ~memo_ident
              ~self
              ~params
              ~body
              ~partials
              ~made
              ~scheme
              ~mode
              ~owner
              ~viewpoint
              ~captures
              ~parent_subst
              ~parent_default_poly
              ~level
              ~scope_id
              ~instance_ty:head.ty
          in
          lower_call_poly_fn
            t
            ctx
            env
            ~fn_id
            ~arity
            ~env_layout
            ~captures
            ~placement
            ~args
            ~tail
            ~loc
        | Some
            (Captured_poly_fn
              { memo_ident
              ; self
              ; params
              ; body
              ; partials
              ; made
              ; scheme
              ; mode = _
              ; owner
              ; viewpoint
              ; parent_subst
              ; parent_default_poly
              ; sub_captures
              ; scope_id
              }) ->
          let%bind fn_id, arity, env_layout, captures, placement =
            specialize_captured_poly_fn
              t
              ctx
              ~env
              ~memo_ident
              ~self
              ~params
              ~body
              ~partials
              ~made
              ~scheme
              ~owner
              ~viewpoint
              ~parent_subst
              ~parent_default_poly
              ~sub_captures
              ~scope_id
              ~instance_ty:head.ty
          in
          lower_call_poly_fn
            t
            ctx
            env
            ~fn_id
            ~arity
            ~env_layout
            ~captures
            ~placement
            ~args
            ~tail
            ~loc
        | Some
            ( Local _ | Capture _
            | Self_fn { has_captures = true; _ }
            | Generic_value _
            | Persistent_value _
            | Persistent_poly_value _
            | Captured_poly_value _ ) -> fallback_indirect ()
        | None -> fallback_indirect ())
     | _ -> fallback_indirect ())
  | _ ->
    Or_error.error_s
      [%message "Lower: lower_app called on non-App" (expr : Typed.Expr.t)]

and lower_var
  t
  (ctx : Frame_ctx.t)
  (env : Binding.t Typed.Ident.Map.t)
  (expr : Typed.Expr.t)
  ~tail:_
  : Typed.Var_ref.t -> Compiled.Expr.t Or_error.t
  = function
  | Bound (Local ident) | Persistent (Local ident) ->
    (match find_binding t env ident with
     | Some (Local { slot; cell = Value | Imm_cell _; _ }) ->
       Ok (Compiled.Expr.Local slot)
     | Some (Local { slot; cell = Mut_cell; ty }) ->
       let%map content_layout = layout_of_concrete_ty t ty in
       let ptr_slot = Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout in
       Compiled.Expr.Deref { ptr = Local slot; ptr_slot; content_layout }
     | Some (Capture { place; cell = Value; _ }) ->
       Ok (Compiled.Expr.Capture place)
     | Some (Capture { cell = Imm_cell (Some val_slot); _ }) ->
       Ok (Compiled.Expr.Local val_slot)
     | Some (Capture { place; cell = Mut_cell | Imm_cell None; ty }) ->
       let%map content_layout = layout_of_concrete_ty t ty in
       let ptr_slot = Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout in
       Compiled.Expr.Deref { ptr = Capture place; ptr_slot; content_layout }
     | Some (Known_fn { fn_id; _ })
     | Some (Self_fn { fn_id; has_captures = false; _ }) ->
       Ok
         (Compiled.Expr.Make_closure
            { fn = fn_id
            ; placement = Compiled.Placement.Heap
            ; env_layout = Slot.unit_layout
            ; captures = [||]
            })
     | Some (Self_fn { has_captures = true; _ }) ->
       Ok Compiled.Expr.Self_closure
     | Some (Generic_value gv) ->
       inline_poly_value
         t
         ctx
         ~memo_ident:ident
         ~body:gv.body
         ~scheme:gv.scheme
         ~owner:gv.owner
         ~viewpoint:ctx.viewpoint
         ~parent_subst:ctx.subst
         ~parent_default_poly:ctx.default_poly
         ~instance_ty:expr.ty
         ~value_env:env
         ~cross_region:
           (ctx.cross_region_inline
            || not (Int.equal ctx.region_id gv.def_region_id))
         ~is_evaluating:(fun () -> gv.evaluating)
         ~set_evaluating:(fun v -> gv.evaluating <- v)
     | Some
         (Generic_fn
           { ident = gf_ident
           ; params
           ; body
           ; partials
           ; made
           ; scheme
           ; owner
           ; scope_id
           ; def_region_id
           }) ->
       let%map fn_id, _arity, env_layout, captures, placement =
         specialize_generic_fn
           t
           ctx
           ~env
           ~ident:gf_ident
           ~params
           ~body
           ~partials
           ~made
           ~scheme
           ~owner
           ~scope_id
           ~def_region_id
           ~instance_ty:expr.ty
       in
       Compiled.Expr.Make_closure
         { fn = fn_id; placement; env_layout; captures }
     | Some (Persistent_value { persistent_ident; _ }) ->
       specialize_persistent_value
         t
         ctx
         ~persistent_ident
         ~expr_ty:expr.ty
         ~loc:expr.loc
     | Some
         (Persistent_poly_fn
           { memo_ident
           ; self
           ; params
           ; body
           ; partials
           ; made
           ; scheme
           ; mode
           ; owner
           ; viewpoint
           ; captures
           ; parent_subst
           ; parent_default_poly
           ; level
           ; scope_id
           }) ->
       let%map fn_id, _arity, env_layout, captures, placement =
         specialize_persistent_poly_fn
           t
           ctx
           ~memo_ident
           ~self
           ~params
           ~body
           ~partials
           ~made
           ~scheme
           ~mode
           ~owner
           ~viewpoint
           ~captures
           ~parent_subst
           ~parent_default_poly
           ~level
           ~scope_id
           ~instance_ty:expr.ty
       in
       Compiled.Expr.Make_closure
         { fn = fn_id; placement; env_layout; captures }
     | Some
         (Persistent_poly_value
           { memo_ident
           ; body
           ; scheme
           ; mode = _
           ; owner
           ; viewpoint
           ; captures
           ; parent_subst
           ; parent_default_poly
           ; level
           ; scope_id
           }) ->
       specialize_persistent_poly_value
         t
         ctx
         ~memo_ident
         ~body
         ~scheme
         ~owner
         ~viewpoint
         ~captures
         ~parent_subst
         ~parent_default_poly
         ~level
         ~scope_id
         ~instance_ty:expr.ty
         ~loc:expr.loc
     | Some
         (Captured_poly_fn
           { memo_ident
           ; self
           ; params
           ; body
           ; partials
           ; made
           ; scheme
           ; mode = _
           ; owner
           ; viewpoint
           ; parent_subst
           ; parent_default_poly
           ; sub_captures
           ; scope_id
           }) ->
       let%map fn_id, _arity, env_layout, captures, placement =
         specialize_captured_poly_fn
           t
           ctx
           ~env
           ~memo_ident
           ~self
           ~params
           ~body
           ~partials
           ~made
           ~scheme
           ~owner
           ~viewpoint
           ~parent_subst
           ~parent_default_poly
           ~sub_captures
           ~scope_id
           ~instance_ty:expr.ty
       in
       Compiled.Expr.Make_closure
         { fn = fn_id; placement; env_layout; captures }
     | Some (Captured_poly_value pv) ->
       let parent_subst =
         Mono_type.Subst.clear_unpinned_to_lower pv.parent_subst
       in
       let exact_instance =
         Mono_type.Subst.instantiate ctx.subst ~fresh_id:(fresh_id t) expr.ty
       in
       let pv_env = bind_sub_captures ~env pv.sub_captures in
       inline_poly_value
         t
         ctx
         ~memo_ident:pv.memo_ident
         ~body:pv.body
         ~scheme:pv.scheme
         ~owner:pv.owner
         ~viewpoint:(Option.first_some pv.viewpoint ctx.viewpoint)
         ~parent_subst
         ~parent_default_poly:pv.parent_default_poly
         ~instance_ty:exact_instance
         ~value_env:pv_env
         ~cross_region:true
         ~is_evaluating:(fun () -> pv.evaluating)
         ~set_evaluating:(fun v -> pv.evaluating <- v)
     | None ->
       Or_error.error_s
         [%message "Lower: unbound local ident" (ident : Typed.Ident.t)])
  | Bound (Toplevel ident) | Persistent (Toplevel ident) | By_symbol ident ->
    (match block_kind t expr with
     | Some `Pointer ->
       let placement = placement_of_made_in_ctx t ctx expr.made.made in
       let%bind intrinsic_info =
         info_of_intrinsic t ctx Ptr_make expr.ty ~made:expr.made
       in
       let%map param_layouts, result_layout =
         intrinsic_sig_layouts t ctx.subst Ptr_make expr.ty
       in
       Compiled.Expr.Intrinsic_val
         { intrinsic = Ptr_make
         ; intrinsic_info
         ; param_layouts
         ; result_layout
         ; placement
         ; loc = expr.loc
         }
     | Some `Box ->
       let placement = placement_of_made_in_ctx t ctx expr.made.made in
       let%bind intrinsic_info =
         info_of_intrinsic t ctx Box_make expr.ty ~made:expr.made
       in
       let%map param_layouts, result_layout =
         intrinsic_sig_layouts t ctx.subst Box_make expr.ty
       in
       Compiled.Expr.Intrinsic_val
         { intrinsic = Box_make
         ; intrinsic_info
         ; param_layouts
         ; result_layout
         ; placement
         ; loc = expr.loc
         }
     | None ->
       (match resolve_intrinsic t expr with
        | Some intrinsic ->
          let%bind () =
            check_intrinsic_instance t ctx.subst intrinsic expr.ty ~loc:expr.loc
          in
          let%bind intrinsic_info =
            info_of_intrinsic t ctx intrinsic expr.ty ~made:expr.made
          in
          let%map param_layouts, result_layout =
            intrinsic_sig_layouts t ctx.subst intrinsic expr.ty
          in
          let placement = placement_of_made_in_ctx t ctx expr.made.made in
          Compiled.Expr.Intrinsic_val
            { intrinsic
            ; intrinsic_info
            ; param_layouts
            ; result_layout
            ; placement
            ; loc = expr.loc
            }
        | None ->
          (match Hashtbl.find t.toplevels ident with
           | Some top ->
             let instance_ty =
               if Type.is_error expr.ty then None else Some expr.ty
             in
             let%map gid =
               specialize_toplevel_global
                 ~default_poly:(callee_default_poly t ctx ~instance_ty)
                 t
                 ~parent_subst:ctx.subst
                 top
                 ~instance_ty
             in
             Compiled.Expr.Global { id = gid; loc = expr.loc }
           | None ->
             Or_error.error_s
               [%message
                 "Lower: unknown toplevel ident"
                   (ident : Typed.Toplevel_ident.t)])))
  | Free name -> Ok (Compiled.Expr.Free_var { name; loc = expr.loc })
  | Prim prim ->
    let placement = placement_of_made_in_ctx t ctx expr.made.made in
    Ok (Compiled.Expr.Prim_val { prim; placement })
  | Intrinsic intrinsic ->
    let%bind () =
      check_intrinsic_instance t ctx.subst intrinsic expr.ty ~loc:expr.loc
    in
    let%bind intrinsic_info =
      info_of_intrinsic t ctx intrinsic expr.ty ~made:expr.made
    in
    let%map param_layouts, result_layout =
      intrinsic_sig_layouts t ctx.subst intrinsic expr.ty
    in
    let placement = placement_of_made_in_ctx t ctx expr.made.made in
    Compiled.Expr.Intrinsic_val
      { intrinsic
      ; intrinsic_info
      ; param_layouts
      ; result_layout
      ; placement
      ; loc = expr.loc
      }

and concretize_slot_kinds
  t
  (ctx : Frame_ctx.t)
  (slot_kinds : Type.Package_slot.t list)
  =
  List.map slot_kinds ~f:(fun ({ path; kind } : Type.Package_slot.t) ->
    let kind : Type.Package_slot.kind =
      match kind with
      | Val ty ->
        Val (Mono_type.Subst.concretize ctx.subst ~fresh_id:(fresh_id t) ty)
      | Unsized_val ty ->
        Unsized_val
          (Mono_type.Subst.concretize ctx.subst ~fresh_id:(fresh_id t) ty)
      | Mut ty ->
        Mut (Mono_type.Subst.concretize ctx.subst ~fresh_id:(fresh_id t) ty)
      | Unsized_mut ty ->
        Unsized_mut
          (Mono_type.Subst.concretize ctx.subst ~fresh_id:(fresh_id t) ty)
      | Exn -> Exn
    in
    { Type.Package_slot.path; kind })

and package_fixed_shape_of_slot_kinds
  t
  (ctx : Frame_ctx.t)
  (slot_kinds : Type.Package_slot.t list)
  =
  Type_layout_util.package_fixed_shape
    t.runtime_types
    (concretize_slot_kinds t ctx slot_kinds)

and package_fixed_layout_of_slot_kinds
  t
  (ctx : Frame_ctx.t)
  (slot_kinds : Type.Package_slot.t list)
  =
  Type_layout_util.package_fixed_layout
    t.runtime_types
    (concretize_slot_kinds t ctx slot_kinds)

and lower_pattern
  t
  (ctx : Frame_ctx.t)
  ~env
  ~(bind_slots : (Slot.t * Type.ty) Typed.Ident.Map.t)
  ~(scrutinee_ty : Type.ty)
  ~(scrutinee_layout : Layout.t)
  (pattern : Typed.Pattern.t)
  : Compiled.Pattern.t Or_error.t
  =
  match pattern.desc with
  | Any -> Ok Compiled.Pattern.Any
  | Error _ -> Ok (Compiled.Pattern.Error pattern.loc)
  | Var ident ->
    let slot, var_ty = Map.find_exn bind_slots ident in
    (match
       ( Mono_type.Subst.expand_aliases
           (resolver t)
           ~fresh_id:(fresh_id t)
           scrutinee_ty
       , Mono_type.Subst.expand_aliases
           (resolver t)
           ~fresh_id:(fresh_id t)
           var_ty )
     with
     | TVariant { row = src_row; _ }, TVariant { row = dst_row; _ } ->
       let src_entries = Mono_type.Subst.sorted_concrete_row_entries src_row in
       let dst_entries = Mono_type.Subst.sorted_concrete_row_entries dst_row in
       let same_tags =
         List.equal
           (fun (a, _) (b, _) -> String.equal a b)
           src_entries
           dst_entries
       in
       if same_tags
       then (
         let%map () =
           List.fold2_exn
             src_entries
             dst_entries
             ~init:(Ok ())
             ~f:(fun acc (label, src_ty) (_, dst_ty) ->
               let%bind () = acc in
               check_compatible_shapes
                 t
                 ~what:"variant pattern binding"
                 ~label
                 ~src_ty
                 ~dst_ty)
         in
         Compiled.Pattern.Bind slot)
       else (
         let%map cases =
           List.foldi
             dst_entries
             ~init:(Ok [])
             ~f:(fun dst_case acc (label, dst_ty) ->
               let%bind acc in
               match find_entry_with_ty src_entries label with
               | None -> Ok acc
               | Some (src_case, src_ty) ->
                 let%map () =
                   check_compatible_shapes
                     t
                     ~what:"narrowed variant case"
                     ~label
                     ~src_ty
                     ~dst_ty
                 in
                 if not (case_is_stored scrutinee_layout ~case:src_case)
                 then acc
                 else (
                   let src_payload =
                     Layout.place scrutinee_layout [ Case src_case; Field 0 ]
                   in
                   let dst_payload =
                     Layout.place slot.layout [ Case dst_case; Field 0 ]
                   in
                   let dst_write_plan =
                     write_plan_opt slot.layout ~case:dst_case
                   in
                   { Compiled.Pattern.Variant_remap.src_case
                   ; src_payload
                   ; dst_write_plan
                   ; dst_payload
                   }
                   :: acc))
           >>| List.rev
         in
         if List.is_empty cases
         then Compiled.Pattern.Never
         else (
           let src_discriminant =
             Layout.discriminant scrutinee_layout |> Option.value_exn
           in
           Compiled.Pattern.Bind_variant_narrow
             { slot; src_discriminant; cases = Array.of_list cases }))
     | _ -> Ok (Compiled.Pattern.Bind slot))
  | Lit lit -> Ok (Compiled.Pattern.Lit lit)
  | Or (left, right) ->
    let%bind left =
      lower_pattern t ctx ~env ~bind_slots ~scrutinee_ty ~scrutinee_layout left
    in
    let%map right =
      lower_pattern t ctx ~env ~bind_slots ~scrutinee_ty ~scrutinee_layout right
    in
    Compiled.Pattern.Or (left, right)
  | Tuple pats ->
    let%map items =
      List.foldi pats ~init:(Ok []) ~f:(fun i acc pat ->
        let%bind acc in
        let place = Layout.place scrutinee_layout [ Field i ] in
        let pat_ty =
          Mono_type.Subst.concretize ctx.subst ~fresh_id:(fresh_id t) pat.ty
        in
        let%map compiled =
          lower_pattern
            t
            ctx
            ~env
            ~bind_slots
            ~scrutinee_ty:pat_ty
            ~scrutinee_layout:place.layout
            pat
        in
        (place, compiled) :: acc)
      >>| List.rev
    in
    Compiled.Pattern.Tuple (Array.of_list items)
  | Array { items; open_ } ->
    let%bind elem_ty = array_elem_ty t ctx.subst scrutinee_ty in
    let%bind elem_ty, elem_layout = layout_of_ty t ctx.subst elem_ty in
    let%map items =
      List.fold_result items ~init:[] ~f:(fun acc pat ->
        let%map compiled =
          lower_pattern
            t
            ctx
            ~env
            ~bind_slots
            ~scrutinee_ty:elem_ty
            ~scrutinee_layout:elem_layout
            pat
        in
        compiled :: acc)
      >>| List.rev
    in
    Compiled.Pattern.Array { elem_layout; items = Array.of_list items; open_ }
  | Deref inner ->
    let%bind content_ty, content_layout = layout_of_ty t ctx.subst inner.ty in
    let%map inner =
      lower_pattern
        t
        ctx
        ~env
        ~bind_slots
        ~scrutinee_ty:content_ty
        ~scrutinee_layout:content_layout
        inner
    in
    Compiled.Pattern.Deref { content_layout; inner }
  | Construct (ctor, pats) when Typed.Constructor_ref.is_exception ctor ->
    let%bind arg_info =
      List.fold_result pats ~init:[] ~f:(fun acc (pat : Typed.Pattern.t) ->
        let pat_ty =
          Mono_type.Subst.concretize ctx.subst ~fresh_id:(fresh_id t) pat.ty
        in
        let%map shape = shape_of_concrete_ty t pat_ty in
        (pat, pat_ty, shape) :: acc)
      >>| List.rev
    in
    let payload_shape =
      Shape.Struct
        { repr = Default; fields = List.map arg_info ~f:(fun (_, _, s) -> s) }
    in
    let%bind payload_layout = Layout.of_shape payload_shape in
    let%map args =
      List.foldi arg_info ~init:(Ok []) ~f:(fun i acc (pat, pat_ty, _) ->
        let%bind acc in
        let place = Layout.place payload_layout [ Field i ] in
        let%map compiled =
          lower_pattern
            t
            ctx
            ~env
            ~bind_slots
            ~scrutinee_ty:pat_ty
            ~scrutinee_layout:place.layout
            pat
        in
        (place, compiled) :: acc)
      >>| List.rev
    in
    Compiled.Pattern.Construct_exn
      { name = ctor.name; payload_layout; args = Array.of_list args }
  | Dynamic_exception { tag; arg_tys = _; modalities = _; args = pats } ->
    let lower_pkg_ref (vr : Typed.Var_ref.t) =
      match vr with
      | Bound (Local ident) | Persistent (Local ident) ->
        (match find_binding t env ident with
         | Some (Local { slot; cell = Value | Imm_cell _; _ }) ->
           Ok (Compiled.Pkg_ref.Local slot)
         | Some (Capture { place; cell = Value; _ }) ->
           Ok (Compiled.Pkg_ref.Outer_capture place)
         | Some (Capture { cell = Imm_cell (Some val_slot); _ }) ->
           Ok (Compiled.Pkg_ref.Local val_slot)
         | Some (Persistent_value { persistent_ident; ty; _ }) ->
           (match%bind
              specialize_persistent_value
                t
                ctx
                ~persistent_ident
                ~expr_ty:ty
                ~loc:pattern.loc
            with
            | Compiled.Expr.Global { id; loc } ->
              Ok (Compiled.Pkg_ref.Global { id; loc })
            | _ ->
              Or_error.error_s
                [%message
                  "Lower: Dynamic_exception persistent did not lower to global"
                    (ident : Typed.Ident.t)])
         | _ ->
           Or_error.error_s
             [%message
               "Lower: Dynamic_exception unbound or unsupported local"
                 (ident : Typed.Ident.t)])
      | Bound (Toplevel tid) | Persistent (Toplevel tid) | By_symbol tid ->
        (match Hashtbl.find t.toplevels tid with
         | Some top ->
           let%map id =
             specialize_toplevel_global
               t
               ~parent_subst:ctx.subst
               top
               ~instance_ty:None
           in
           Compiled.Pkg_ref.Global { id; loc = pattern.loc }
         | None ->
           Or_error.error_s
             [%message
               "Lower: Dynamic_exception unknown toplevel"
                 (tid : Typed.Toplevel_ident.t)])
      | Free _ | Prim _ | Intrinsic _ ->
        Or_error.error_s
          [%message
            "Lower: Dynamic_exception non-variable ref" (vr : Typed.Var_ref.t)]
    in
    let%bind compiled_tag =
      match tag with
      | Local vr ->
        let%map r = lower_pkg_ref vr in
        Compiled.Pattern.Local r
      | Package_slot { pkg; index; slot_kinds } ->
        let%bind pkg_ref = lower_pkg_ref pkg in
        let%map pkg_layout =
          package_fixed_layout_of_slot_kinds t ctx slot_kinds
        in
        let place = Layout.place pkg_layout [ Field index ] in
        Compiled.Pattern.Package_slot { pkg = pkg_ref; place }
    in
    let%bind arg_info =
      List.fold_result pats ~init:[] ~f:(fun acc (pat : Typed.Pattern.t) ->
        let pat_ty =
          Mono_type.Subst.concretize ctx.subst ~fresh_id:(fresh_id t) pat.ty
        in
        let%map shape = shape_of_concrete_ty t pat_ty in
        (pat, pat_ty, shape) :: acc)
      >>| List.rev
    in
    let payload_shape =
      Shape.Struct
        { repr = Default; fields = List.map arg_info ~f:(fun (_, _, s) -> s) }
    in
    let%bind payload_layout = Layout.of_shape payload_shape in
    let%map args =
      List.foldi arg_info ~init:(Ok []) ~f:(fun i acc (pat, pat_ty, _) ->
        let%bind acc in
        let arg_place = Layout.place payload_layout [ Field i ] in
        let%map compiled =
          lower_pattern
            t
            ctx
            ~env
            ~bind_slots
            ~scrutinee_ty:pat_ty
            ~scrutinee_layout:arg_place.layout
            pat
        in
        (arg_place, compiled) :: acc)
      >>| List.rev
    in
    Compiled.Pattern.Dynamic_exception
      { tag = compiled_tag; payload_layout; args = Array.of_list args }
  | Construct (ctor, pats) ->
    let case = ctor.index in
    if not (case_is_stored scrutinee_layout ~case)
    then Ok Compiled.Pattern.Never
    else (
      let discriminant =
        Layout.discriminant scrutinee_layout |> Option.value_exn
      in
      let%map args =
        List.foldi pats ~init:(Ok []) ~f:(fun j acc pat ->
          let%bind acc in
          let place = Layout.place scrutinee_layout [ Case case; Field j ] in
          let pat_ty =
            Mono_type.Subst.concretize ctx.subst ~fresh_id:(fresh_id t) pat.ty
          in
          let%map compiled =
            lower_pattern
              t
              ctx
              ~env
              ~bind_slots
              ~scrutinee_ty:pat_ty
              ~scrutinee_layout:place.layout
              pat
          in
          (place, compiled) :: acc)
        >>| List.rev
      in
      Compiled.Pattern.Construct
        { discriminant; case; args = Array.of_list args })
  | Poly_variant (tag, arg_opt) ->
    let%bind entries = poly_variant_entries_concrete t scrutinee_ty in
    (match find_entry_index entries tag with
     | None -> Ok Compiled.Pattern.Never
     | Some case ->
       if not (case_is_stored scrutinee_layout ~case)
       then Ok Compiled.Pattern.Never
       else (
         let discriminant =
           Layout.discriminant scrutinee_layout |> Option.value_exn
         in
         let%map args =
           match arg_opt with
           | None -> Ok [||]
           | Some pat ->
             let place = Layout.place scrutinee_layout [ Case case; Field 0 ] in
             let pat_ty =
               Mono_type.Subst.concretize
                 ctx.subst
                 ~fresh_id:(fresh_id t)
                 pat.ty
             in
             let%map compiled =
               lower_pattern
                 t
                 ctx
                 ~env
                 ~bind_slots
                 ~scrutinee_ty:pat_ty
                 ~scrutinee_layout:place.layout
                 pat
             in
             [| place, compiled |]
         in
         Compiled.Pattern.Construct { discriminant; case; args }))
  | Record fields ->
    let%map fields =
      List.fold_result
        fields
        ~init:[]
        ~f:(fun acc ((field : Typed.Field_ref.t), pat) ->
          let place = Layout.place scrutinee_layout [ Field field.index ] in
          let pat_ty =
            Mono_type.Subst.concretize ctx.subst ~fresh_id:(fresh_id t) pat.ty
          in
          let%map compiled =
            lower_pattern
              t
              ctx
              ~env
              ~bind_slots
              ~scrutinee_ty:pat_ty
              ~scrutinee_layout:place.layout
              pat
          in
          (place, compiled) :: acc)
      >>| List.rev
    in
    Compiled.Pattern.Record (Array.of_list fields)
  | Poly_record { fields; rest } ->
    let%bind entries = poly_record_entries_concrete t scrutinee_ty in
    let%bind field_pats =
      List.fold_result fields ~init:[] ~f:(fun acc (label, pat) ->
        match find_entry_index entries label with
        | None ->
          Or_error.error_s
            [%message
              "Lower: polymorphic record pattern field not in concrete record"
                (label : string)
                ~scrutinee_ty:(Type.to_string_hum scrutinee_ty : string)]
        | Some idx ->
          let place = Layout.place scrutinee_layout [ Field idx ] in
          let pat_ty =
            Mono_type.Subst.concretize ctx.subst ~fresh_id:(fresh_id t) pat.ty
          in
          let%map compiled =
            lower_pattern
              t
              ctx
              ~env
              ~bind_slots
              ~scrutinee_ty:pat_ty
              ~scrutinee_layout:place.layout
              pat
          in
          (place, compiled) :: acc)
      >>| List.rev
    in
    (match rest with
     | Closed | Open -> Ok (Compiled.Pattern.Record (Array.of_list field_pats))
     | Bind ident ->
       let rest_slot, rest_ty = Map.find_exn bind_slots ident in
       let%bind rest_entries = poly_record_entries_concrete t rest_ty in
       let%map rest_copy =
         List.foldi
           rest_entries
           ~init:(Ok [])
           ~f:(fun dst_idx acc (label, dst_ty) ->
             let%bind acc in
             match find_entry_with_ty entries label with
             | None ->
               Or_error.error_s
                 [%message
                   "Lower: rest field missing from scrutinee" (label : string)]
             | Some (src_idx, src_ty) ->
               let%map () =
                 check_compatible_shapes
                   t
                   ~what:"poly record rest field"
                   ~label
                   ~src_ty
                   ~dst_ty
               in
               let src_place =
                 Layout.place scrutinee_layout [ Field src_idx ]
               in
               let dst_place =
                 Layout.place rest_slot.layout [ Field dst_idx ]
               in
               (src_place, dst_place) :: acc)
         >>| List.rev
       in
       Compiled.Pattern.Poly_record_rest
         { fields = Array.of_list field_pats
         ; rest_slot
         ; rest_copy = Array.of_list rest_copy
         })

and lower_match_cases
  : 'body.
  ?bound:(Typed.Ident.t -> Binding.t option)
  -> t
  -> Frame_ctx.t
  -> Binding.t Typed.Ident.Map.t
  -> scrutinee_ty:Type.ty
  -> scrutinee_layout:Layout.t
  -> lower_body:
       (Binding.t Typed.Ident.Map.t -> 'body -> Compiled.Expr.t Or_error.t)
  -> (Typed.Pattern.t * 'body) list
  -> Compiled.Match_case.t array Or_error.t
  =
  fun ?(bound = fun _ -> None)
    t
    ctx
    env
    ~scrutinee_ty
    ~scrutinee_layout
    ~lower_body
    cases ->
  List.fold_result cases ~init:[] ~f:(fun acc (pattern, body) ->
    (* Allocate one frame slot per distinct ident bound by [pattern] so both
       branches of an [Or] pattern share the same slots. *)
    let%bind bind_slots =
      List.fold_result
        (Typed.Pattern.idents pattern)
        ~init:Typed.Ident.Map.empty
        ~f:(fun acc ident ->
          let%bind info = Typed.Ident.info ident in
          let%map concrete_ty, layout = layout_of_ty t ctx.subst info.ty in
          let slot =
            match bound ident with
            | Some (Local { slot; _ }) -> slot
            | Some _ | None -> Frame_layout.Builder.alloc ctx.builder layout
          in
          Map.set acc ~key:ident ~data:(slot, concrete_ty))
    in
    let%bind compiled_pat =
      lower_pattern
        t
        ctx
        ~env
        ~bind_slots
        ~scrutinee_ty
        ~scrutinee_layout
        pattern
    in
    let arm_env, pat_cells =
      Map.fold
        bind_slots
        ~init:(env, [])
        ~f:(fun ~key:ident ~data:(slot, ty) (arm_env, cells) ->
          if Local_uses.is_addressed ctx.local_uses ident
          then (
            let cell_slot =
              match bound ident with
              | Some (Local { cell = Imm_cell cell_slot; _ }) -> cell_slot
              | Some _ | None ->
                Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout
            in
            let value_slot =
              Frame_layout.Builder.alloc ctx.builder slot.layout
            in
            let arm_env =
              Map.set
                arm_env
                ~key:ident
                ~data:(Binding.Local { slot; cell = Imm_cell cell_slot; ty })
            in
            arm_env, (cell_slot, value_slot, slot.layout, ty, slot) :: cells)
          else (
            let arm_env =
              Map.set
                arm_env
                ~key:ident
                ~data:(Binding.Local { slot; cell = Value; ty })
            in
            arm_env, cells))
    in
    let%map compiled_body = lower_body arm_env body in
    let compiled_body =
      List.fold
        pat_cells
        ~init:compiled_body
        ~f:(fun in_ (cell_slot, value_slot, content_layout, content_ty, slot) ->
          Compiled.Expr.Let_mut_cell
            { slot = cell_slot
            ; value_slot
            ; content_layout
            ; content_ty
            ; placement = Compiled.Placement.Region
            ; body = Compiled.Expr.Local slot
            ; in_
            })
    in
    { Compiled.Match_case.pattern = compiled_pat; body = compiled_body } :: acc)
  >>| List.rev
  >>| Array.of_list

and binding_mode subst ident =
  Typed.Ident.mode ident |> Or_error.map ~f:(Mono_type.Subst.binding_mode subst)

and capture_quote_ident
  t
  ~(env : Binding.t Typed.Ident.Map.t)
  ~(subst : Mono_type.Subst.t)
  ~default_poly
  ~viewpoint
  ~memo
  ~visiting
  (ident : Typed.Ident.t)
  : (Compiled.Quote_capture.t option * bool) Or_error.t
  =
  if Set.mem visiting ident
  then Ok (None, true)
  else (
    match Hashtbl.find memo ident with
    | Some kind ->
      Ok
        ( Option.map kind ~f:(fun kind -> { Compiled.Quote_capture.ident; kind })
        , false )
    | None ->
      let capture () =
        let%bind info = Typed.Ident.info ident in
        let%map binding = Typed.Ident.mode ident in
        Mono_type.Subst.capture
          subst
          ~fresh_id:(fresh_id t)
          info.ty
          ~polymorphic:false
          ~binding
      in
      let value src ~is_cell ~ty =
        let%map capture_ty, capture_modes = capture () in
        ( Some
            (Compiled.Quote_capture.Kind.Value
               { src; is_cell; ty; capture_ty; capture_modes })
        , false )
      in
      let capture_free_locals ~bound body =
        let ref_idents =
          Captures.free_locals
            ~bound
            ~in_scope:(fun id -> Option.is_some (find_binding t env id))
            body
        in
        let visiting = Set.add visiting ident in
        let%map results =
          List.map
            ref_idents
            ~f:
              (capture_quote_ident
                 t
                 ~env
                 ~subst
                 ~default_poly
                 ~viewpoint
                 ~memo
                 ~visiting)
          |> Or_error.all
        in
        let caps = List.filter_map results ~f:fst |> Array.of_list in
        let hit_cycle = List.exists results ~f:snd in
        caps, hit_cycle
      in
      let recapture_sub_captures sub_captures =
        let visiting = Set.add visiting ident in
        let%map results =
          List.map sub_captures ~f:(fun (orig_ident, target_ident) ->
            let%map sub, hit_cycle =
              capture_quote_ident
                t
                ~env
                ~subst
                ~default_poly
                ~viewpoint
                ~memo
                ~visiting
                target_ident
            in
            ( Option.map sub ~f:(fun cap ->
                { cap with Compiled.Quote_capture.ident = orig_ident })
            , hit_cycle ))
          |> Or_error.all
        in
        let caps = List.filter_map results ~f:fst |> Array.of_list in
        let hit_cycle = List.exists results ~f:snd in
        caps, hit_cycle
      in
      let%map kind, hit_cycle =
        ((match find_binding t env ident with
          | Some (Local { slot; cell = Value | Imm_cell _; ty }) ->
            value (Local slot) ~is_cell:false ~ty
          | Some (Local { slot; cell = Mut_cell; ty }) ->
            value (Local slot) ~is_cell:true ~ty
          | Some (Capture { place; cell = Value; ty }) ->
            value (Outer_capture place) ~is_cell:false ~ty
          | Some (Capture { cell = Imm_cell (Some val_slot); ty; _ }) ->
            value (Local val_slot) ~is_cell:false ~ty
          | Some (Capture { place; cell = Mut_cell | Imm_cell None; ty }) ->
            value (Outer_capture place) ~is_cell:true ~ty
          | Some (Self_fn { has_captures = true; ty; _ }) ->
            value Self_closure ~is_cell:false ~ty
          | Some (Known_fn { fn_id; ty; _ })
          | Some (Self_fn { fn_id; has_captures = false; ty; _ }) ->
            let%map capture_ty, capture_modes = capture () in
            ( Some
                (Compiled.Quote_capture.Kind.Fn
                   { fn_id; ty; capture_ty; capture_modes })
            , false )
          | Some (Persistent_value { persistent_ident; _ }) ->
            let%map kind = persistent_capture t ~subst ~persistent_ident in
            kind, false
          | Some
              (Persistent_poly_fn
                { memo_ident
                ; self
                ; params
                ; body
                ; partials
                ; made
                ; scheme
                ; mode
                ; owner
                ; viewpoint = poly_vp
                ; captures
                ; parent_subst
                ; parent_default_poly
                ; level
                ; scope_id = _
                }) ->
            let%map kind =
              quote_capture_kind_of_persistent_entry
                t
                ~subst
                ~name:(Typed.Ident.to_string memo_ident)
                ~persistent_ident:None
                (Poly_fn
                   { ident = self
                   ; params
                   ; body
                   ; partials
                   ; made
                   ; scheme
                   ; mode
                   ; owner
                   ; viewpoint = Option.first_some poly_vp viewpoint
                   ; captures
                   ; parent_subst
                   ; parent_default_poly
                   ; level
                   })
            in
            Some kind, false
          | Some
              (Persistent_poly_value
                { memo_ident
                ; body
                ; scheme
                ; mode
                ; owner
                ; viewpoint = poly_vp
                ; captures
                ; parent_subst
                ; parent_default_poly
                ; level
                ; scope_id = _
                }) ->
            let%map kind =
              quote_capture_kind_of_persistent_entry
                t
                ~subst
                ~name:(Typed.Ident.to_string memo_ident)
                ~persistent_ident:None
                (Poly_value
                   { body
                   ; scheme
                   ; mode
                   ; owner
                   ; viewpoint = Option.first_some poly_vp viewpoint
                   ; captures
                   ; parent_subst
                   ; parent_default_poly
                   ; level
                   })
            in
            Some kind, false
          | Some (Generic_fn gf) ->
            let%bind captures, hit_cycle =
              capture_free_locals
                ~bound:(Typed.Ident.Set.of_list (gf.ident :: gf.params))
                gf.body
            in
            let%map mode = binding_mode subst ident in
            ( Some
                (Compiled.Quote_capture.Kind.Generic_fn
                   { self = gf.ident
                   ; params = gf.params
                   ; body = gf.body
                   ; partials = gf.partials
                   ; made = gf.made
                   ; scheme = gf.scheme
                   ; mode
                   ; owner = gf.owner
                   ; viewpoint
                   ; captures
                   ; parent_subst =
                       Mono_type.Subst.clear_unpinned_to_lower subst
                   ; parent_default_poly = default_poly
                   })
            , hit_cycle )
          | Some (Generic_value gv) ->
            let%bind captures, hit_cycle =
              capture_free_locals
                ~bound:(Typed.Ident.Set.singleton ident)
                gv.body
            in
            let%map mode = binding_mode subst ident in
            ( Some
                (Compiled.Quote_capture.Kind.Generic_value
                   { body = gv.body
                   ; scheme = gv.scheme
                   ; mode
                   ; owner = gv.owner
                   ; viewpoint
                   ; captures
                   ; parent_subst =
                       Mono_type.Subst.clear_unpinned_to_lower subst
                   ; parent_default_poly = default_poly
                   })
            , hit_cycle )
          | Some (Captured_poly_fn pf) ->
            let%map captures, hit_cycle =
              recapture_sub_captures pf.sub_captures
            in
            ( Some
                (Compiled.Quote_capture.Kind.Generic_fn
                   { self = pf.self
                   ; params = pf.params
                   ; body = pf.body
                   ; partials = pf.partials
                   ; made = pf.made
                   ; scheme = pf.scheme
                   ; mode = pf.mode
                   ; owner = pf.owner
                   ; viewpoint = Option.first_some pf.viewpoint viewpoint
                   ; captures
                   ; parent_subst =
                       Mono_type.Subst.clear_unpinned_to_lower pf.parent_subst
                   ; parent_default_poly = pf.parent_default_poly
                   })
            , hit_cycle )
          | Some (Captured_poly_value pv) ->
            let%map captures, hit_cycle =
              recapture_sub_captures pv.sub_captures
            in
            ( Some
                (Compiled.Quote_capture.Kind.Generic_value
                   { body = pv.body
                   ; scheme = pv.scheme
                   ; mode = pv.mode
                   ; owner = pv.owner
                   ; viewpoint = Option.first_some pv.viewpoint viewpoint
                   ; captures
                   ; parent_subst =
                       Mono_type.Subst.clear_unpinned_to_lower pv.parent_subst
                   ; parent_default_poly = pv.parent_default_poly
                   })
            , hit_cycle )
          | None -> Ok (None, false))
         : (Compiled.Quote_capture.Kind.t option * bool) Or_error.t)
      in
      if not hit_cycle then Hashtbl.set memo ~key:ident ~data:kind;
      ( Option.map kind ~f:(fun kind -> { Compiled.Quote_capture.ident; kind })
      , hit_cycle ))

and lower_quote t (ctx : Frame_ctx.t) env (expr : Typed.Expr.t) ~viewpoint body =
  let splices = Queue.create () in
  let captures = Queue.create () in
  let seen_captures = Typed.Ident.Hash_set.create () in
  let capture_memo = Typed.Ident.Table.create () in
  let record_capture ident =
    if Hash_set.mem seen_captures ident
    then Ok ()
    else (
      let%map cap, _hit_cycle =
        capture_quote_ident
          t
          ~env
          ~subst:ctx.subst
          ~default_poly:ctx.default_poly
          ~viewpoint:ctx.viewpoint
          ~memo:capture_memo
          ~visiting:Typed.Ident.Set.empty
          ident
      in
      Option.iter cap ~f:(fun cap ->
        Hash_set.add seen_captures ident;
        Queue.enqueue captures cap))
  in
  let record_implicit_providers (providers : Typed.Provider.t String.Map.t) =
    Map.data providers
    |> List.fold_result ~init:() ~f:(fun () -> function
      | Typed.Provider.Local (Local ident) -> record_capture ident
      | Local (Toplevel _) | Outside_quote | Sealed -> Ok ())
  in
  let record_var_ref = function
    | Typed.Var_ref.Persistent (Local ident) -> record_capture ident
    | _ -> Ok ()
  in
  let rec walk_pat (p : Typed.Pattern.t) =
    match p.desc with
    | Dynamic_exception { tag; arg_tys = _; modalities = _; args } ->
      let%bind () =
        match tag with
        | Local vr -> record_var_ref vr
        | Package_slot { pkg; _ } -> record_var_ref pkg
      in
      List.fold_result args ~init:() ~f:(fun () arg -> walk_pat arg)
    | Tuple args | Array { items = args; _ } | Construct (_, args) | Error args
      -> List.fold_result args ~init:() ~f:(fun () arg -> walk_pat arg)
    | Deref inner | Poly_variant (_, Some inner) -> walk_pat inner
    | Record fields ->
      List.fold_result fields ~init:() ~f:(fun () (_, p) -> walk_pat p)
    | Poly_record { fields; _ } ->
      List.fold_result fields ~init:() ~f:(fun () (_, p) -> walk_pat p)
    | Or (l, r) ->
      let%bind () = walk_pat l in
      walk_pat r
    | Any | Var _ | Lit _ | Poly_variant (_, None) -> Ok ()
  in
  let rec walk ~depth (e : Typed.Expr.t) =
    match e.desc with
    | Splice { code; subs } when depth = 1 ->
      let%bind compiled_code = lower_expr t ctx env code ~tail:false in
      let slot = Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout in
      let sealed_ty =
        Mono_type.Subst.concretize ctx.subst ~fresh_id:(fresh_id t) e.ty
      in
      Queue.enqueue splices (compiled_code, slot, sealed_ty);
      (match subs with
       | Explicit subs ->
         List.fold_result subs ~init:() ~f:(fun () (_, sub) -> walk ~depth sub)
       | Implicit providers -> record_implicit_providers providers)
    | Splice { code; subs = Implicit providers } ->
      let%bind () = record_implicit_providers providers in
      walk ~depth:(depth - 1) code
    | Var (Persistent (Local ident), _) -> record_capture ident
    | Assign (Persistent (Local ident), _, _) ->
      Or_error.error_s
        [%message
          "Lower: code assigns a value made at compile time"
            (ident : Typed.Ident.t)]
    | Pack { slots; _ } ->
      List.fold_result slots ~init:() ~f:(fun () -> function
        | Val sub -> walk ~depth sub
        | Mut (Package_slot { pkg; _ }) | Exn (Package_slot { pkg; _ }) ->
          walk ~depth pkg
        | Exn (Local vr) -> record_var_ref vr
        | Mut (Local _ | Toplevel _) | Exn (Static _) -> Ok ())
    | Dynamic_exn_construct { source; modalities = _; args } ->
      let%bind () =
        match source with
        | Static _ -> Ok ()
        | Local vr -> record_var_ref vr
        | Package_slot { pkg; _ } -> walk ~depth pkg
      in
      List.fold_result args ~init:() ~f:(fun () arg -> walk ~depth arg)
    | Match { scrutinee; cases; exception_cases } ->
      let%bind () = walk ~depth scrutinee in
      let walk_cases cs =
        List.fold_result cs ~init:() ~f:(fun () (p, body) ->
          let%bind () = walk_pat p in
          walk ~depth body)
      in
      let%bind () = walk_cases cases in
      walk_cases exception_cases
    | _ ->
      let children =
        Typed.Expr.fold_children e ~init:[] ~f:(fun acc child sub ->
          (child.depth, sub) :: acc)
        |> List.rev
      in
      List.fold_result children ~init:() ~f:(fun () (delta, sub) ->
        walk ~depth:(depth + delta) sub)
  in
  let%map () = walk ~depth:1 body in
  let placement = placement_of_made_in_ctx t ctx expr.made.made in
  let types : Instance_types.t =
    { instantiate = Mono_type.Subst.instantiate ctx.subst ~fresh_id:(fresh_id t)
    }
  in
  Compiled.Expr.Quote
    { body
    ; viewpoint
    ; types
    ; splices = Queue.to_array splices
    ; captures = Queue.to_array captures
    ; placement
    ; level = ctx.level
    }

and coroutine_plan
  t
  (expr : Typed.Expr.t)
  ~id
  ~arg
  ~body
  ~reached
  ~instances
  ~unboxed_closure
  ~level
  =
  let plans = Hashtbl.find t.coroutine_plans id |> Option.value ~default:[] in
  match List.find plans ~f:(fun (e, _) -> phys_equal e expr) with
  | Some (_, plan) -> plan
  | None ->
    let plan =
      Suspension_plan.create
        ~id
        ~arg
        ~body
        ~reached
        ~instances
        ~unboxed_closure
        ~stamps:t.stamps
        ~level
    in
    add_coroutine_plan t id expr plan;
    plan

(* A polymorphic capture of a literal, as its resume binds it: what its
   instances refer to is in the frame ([Typed.Expr.Desc.Coroutine]'s [reached]),
   bound there by its own ident, not in what made the frame. Its instances are
   the resume's own (a fresh [scope_id]): those of what made the frame are
   compiled against where it held what they refer to. *)
and static_binding t env ident ~loc : Binding.t Or_error.t =
  match (Map.find env ident : Binding.t option) with
  | Some (Generic_fn fn) ->
    Ok (Binding.Generic_fn { fn with scope_id = alloc_scope_id t })
  | Some (Captured_poly_fn fn) ->
    Ok
      (Captured_poly_fn
         { fn with sub_captures = []; scope_id = alloc_scope_id t })
  | Some (Captured_poly_value value) ->
    Ok (Captured_poly_value { value with sub_captures = [] })
  | Some
      (( Generic_value _
       | Persistent_value _
       | Persistent_poly_fn _
       | Persistent_poly_value _ ) as binding) -> Ok binding
  | Some (Local _ | Capture _ | Known_fn _ | Self_fn _) ->
    Or_error.error_s
      [%message
        "Lower: a coroutine's polymorphic capture is bound in what made its \
         frame"
          (ident : Typed.Ident.t)
          (loc : Loc.t)]
  | None ->
    Or_error.error_s
      [%message
        "Lower: a coroutine captures a polymorphic local it cannot find"
          (ident : Typed.Ident.t)
          (loc : Loc.t)]

(* The cell of the [let mut] [ident], as a pointer. *)
and cell_ptr env ident ~loc =
  match Map.find env ident with
  | Some (Binding.Local { slot; cell = Mut_cell; _ }) ->
    Ok (Compiled.Expr.Local slot)
  | Some (Capture { place; cell = Mut_cell; _ }) ->
    Ok (Compiled.Expr.Capture place)
  | Some _ | None ->
    Or_error.error_s
      [%message
        "Lower: a coroutine shares a cell it cannot find"
          (ident : Typed.Ident.t)
          (loc : Loc.t)]

(* [fun p => e]: its frame at [Start], holding what it captures. *)
and lower_coroutine
  t
  (ctx : Frame_ctx.t)
  env
  (expr : Typed.Expr.t)
  ~id
  ~arg
  ~body
  ~reached
  ~instances
  ~unboxed_closure
  =
  let plan =
    coroutine_plan
      t
      expr
      ~id
      ~arg
      ~body
      ~reached
      ~instances
      ~unboxed_closure
      ~level:ctx.level
  in
  let%bind coroutine_ty, frame_layout = layout_of_ty t ctx.subst expr.ty in
  let%bind _, frame_ty = literal_frame t coroutine_ty in
  let%bind decl = frame_decl t id in
  let held = Array.of_list decl.held in
  let%bind captures =
    match List.zip (Suspension_plan.captures plan) decl.layout.captures with
    | Ok captures -> Ok captures
    | Unequal_lengths ->
      Or_error.error_s
        [%message
          "Lower: a coroutine's captures do not fit its frame"
            (id : Coroutine_id.t)]
  in
  let%bind statics =
    List.filter_map captures ~f:(fun (ident, index) ->
      match held.(index).storage with
      | Static -> Some (ident, static_binding t env ident ~loc:expr.loc)
      | Value | Cell | Pending | Instance -> None)
    |> List.map ~f:(fun (ident, binding) ->
      Or_error.map binding ~f:(fun binding -> ident, binding))
    |> Or_error.all
  in
  let statics =
    Typed.Ident.Map.of_alist_reduce statics ~f:(fun first _ -> first)
  in
  let case, fields = frame_case decl frame_layout Start in
  let by_held =
    Int.Table.of_alist_exn (List.map captures ~f:(fun (i, h) -> h, i))
  in
  let%bind args =
    List.map fields ~f:(fun (index, place) ->
      let ident = Hashtbl.find_exn by_held index in
      let%map value =
        match held.(index).storage with
        | Cell | Pending -> cell_ptr env ident ~loc:expr.loc
        | Value | Static | Instance ->
          lower_expr
            t
            ctx
            env
            (Suspension_plan.var ident ~loc:expr.loc)
            ~tail:false
      in
      place, value)
    |> Or_error.all
  in
  let%bind fn_id =
    match%bind resume_by_type t ctx expr.ty with
    | Some fn_id -> Ok fn_id
    | None ->
      let fn_id = alloc_fn_id t in
      let%map () =
        compile_resume_fn
          t
          { Frame_instance.plan
          ; decl
          ; subst = ctx.subst
          ; owner = ctx.owner
          ; instance = ctx.instance
          ; level = ctx.level
          ; viewpoint = ctx.viewpoint
          ; default_poly = ctx.default_poly
          ; statics
          ; coroutine_ty
          ; frame_layout
          ; loc = expr.loc
          }
          ~fn_id
      in
      fn_id
  in
  (* The resume captures nothing, so one static closure serves every frame; but
     a function of a run holds the run's owner, so its closures are made. *)
  let%map resume =
    match t.run_owner with
    | Some _ ->
      Ok
        (Compiled.Expr.Make_closure
           { fn = fn_id
           ; placement = Heap
           ; env_layout = Slot.unit_layout
           ; captures = [||]
           })
    | None ->
      let%map resume_ty =
        match Frame_decl.Resume.closure coroutine_ty with
        | Some ty -> Ok ty
        | None ->
          Or_error.error_s
            [%message
              "Lower: a coroutine literal not of a coroutine type"
                ~ty:(Type.to_string_hum coroutine_ty : string)]
      in
      let resume = alloc_global_id t in
      set_global
        t
        resume
        { id = resume
        ; name = "resume"
        ; ident = synthetic_ident t ~name:"resume"
        ; layout = Slot.ptr_layout
        ; ty = resume_ty
        ; kind = Function fn_id
        };
      Compiled.Expr.Global { id = resume; loc = expr.loc }
  in
  Compiled.Expr.Tuple
    [| frame_resume_place frame_layout, resume
     ; ( frame_state_place frame_layout
       , construct_case ctx (frame_state_layout frame_layout) ~case args )
    |]

(* [Copy.copy] or [Free.free] of a frame: of each value it holds, in the order
   it holds them, by [captures] and [live]'s instances. *)
and lower_coroutine_frame
  t
  (ctx : Frame_ctx.t)
  env
  (expr : Typed.Expr.t)
  ~(op : Typed.Frame_op.t)
  ~(frame : Typed.Expr.t)
  ~captures
  ~live
  =
  let loc = expr.loc in
  let%bind coroutine_ty, frame_layout = layout_of_ty t ctx.subst frame.ty in
  let%bind id, _ = literal_frame t coroutine_ty in
  let%bind decl = frame_decl t id in
  let held = Array.of_list decl.held in
  let instances = Int.Table.create () in
  let state_layout = frame_state_layout frame_layout in
  let resume_slot = Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout in
  let%bind () =
    match
      let stored = Frame_decl.stored_layout decl in
      List.zip (stored.captures :: stored.live) (captures :: live)
    with
    | Unequal_lengths ->
      Or_error.error_s
        [%message
          "Lower: a frame's instances do not fit it" (id : Coroutine_id.t)]
    | Ok groups ->
      List.fold_result groups ~init:() ~f:(fun () (indices, instances_of) ->
        match List.zip indices instances_of with
        | Unequal_lengths ->
          Or_error.error_s
            [%message
              "Lower: a frame's instances do not fit it" (id : Coroutine_id.t)]
        | Ok pairs ->
          List.iter pairs ~f:(fun (index, instance) ->
            Hashtbl.set instances ~key:index ~data:instance);
          Ok ())
  in
  let%bind scrutinee = lower_expr t ctx env frame ~tail:false in
  let scrutinee_slot = Frame_layout.Builder.alloc ctx.builder frame_layout in
  let%bind discriminant = frame_discriminant state_layout in
  let copied state =
    Compiled.Expr.Tuple
      [| frame_resume_place frame_layout, Local resume_slot
       ; frame_state_place frame_layout, state
      |]
  in
  let%bind cases =
    List.map (Frame_decl.cases decl) ~f:(fun (case, _) ->
      let index, fields = frame_case decl frame_layout case in
      let fields =
        List.map fields ~f:(fun (held_index, place) ->
          held_index, place, Frame_layout.Builder.alloc ctx.builder place.layout)
      in
      let pattern =
        Compiled.Pattern.Tuple
          [| frame_resume_place frame_layout, Compiled.Pattern.Bind resume_slot
           ; ( frame_state_place frame_layout
             , Construct
                 { discriminant
                 ; case = index
                 ; args =
                     Array.of_list_map fields ~f:(fun (_, place, slot) ->
                       place, Compiled.Pattern.Bind slot)
                 } )
          |]
      in
      let%map body =
        match case with
        | Running -> raise_prelude_exn ctx "Coroutine_running" ~loc
        | Start | Suspended _ | Done ->
          let%map ops =
            List.map fields ~f:(fun (held_index, place, slot) ->
              let (held : Frame_decl.Held.t) = held.(held_index) in
              let%bind content_ty, content_layout =
                match held.storage with
                | Value | Static | Instance | Pending ->
                  Ok (Type.unit, place.layout)
                | Cell -> layout_of_ty t ctx.subst held.ty
              in
              let content =
                match held.storage with
                | Value | Static | Instance | Pending ->
                  Compiled.Expr.Local slot
                | Cell ->
                  Deref
                    { ptr = Local slot
                    ; ptr_slot =
                        Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout
                    ; content_layout
                    }
              in
              let%map applied =
                match Hashtbl.find instances held_index |> Option.join with
                | None -> Ok None
                | Some instance ->
                  let%map fn = lower_expr t ctx env instance ~tail:false in
                  Some
                    (Compiled.Expr.Call_indirect
                       { fn
                       ; fn_slot =
                           Frame_layout.Builder.alloc
                             ctx.builder
                             Slot.ptr_layout
                       ; arg = content
                       ; arg_slot =
                           Frame_layout.Builder.alloc ctx.builder content_layout
                       ; tail = false
                       ; loc
                       })
              in
              match op, held.storage with
              | Free, _ ->
                Option.to_list applied, (place, Compiled.Expr.Local slot)
              | Copy, (Value | Static | Instance | Pending) ->
                ( []
                , ( place
                  , Option.value applied ~default:(Compiled.Expr.Local slot) ) )
              | Copy, Cell ->
                ( []
                , ( place
                  , Compiled.Expr.Ptr_make
                      { value = Option.value applied ~default:content
                      ; value_slot =
                          Frame_layout.Builder.alloc ctx.builder content_layout
                      ; content_layout
                      ; content_ty
                      ; placement = Heap
                      } ) ))
            |> Or_error.all
          in
          (match op with
           | Free ->
             List.fold_right
               (List.concat_map ops ~f:fst)
               ~init:(Compiled.Expr.Lit Unit)
               ~f:(seq ctx)
           | Copy ->
             copied
               (construct_case
                  ctx
                  state_layout
                  ~case:index
                  (List.map ops ~f:snd)))
      in
      { Compiled.Match_case.pattern; body })
    |> Or_error.all
  in
  Ok
    (Compiled.Expr.Match
       { scrutinee
       ; scrutinee_slot
       ; scrutinee_ty = coroutine_ty
       ; cases = Array.of_list cases
       ; exception_cases = [||]
       ; loc
       })

(* [Intrinsic.coroutine_resume c a]: a call of the resume of [c]'s frame. Where
   the frame's type says which it is ([resume_by_type]), it is called directly;
   otherwise (a frame whose type is erased, or a literal's whose code depends on
   where it was made) it is the one the frame holds. *)
and lower_resume t (ctx : Frame_ctx.t) env ~(c : Typed.Expr.t) ~a ~tail ~loc =
  let%bind _, ptr_layout = layout_of_ty t ctx.subst c.ty in
  let%bind _, input_layout = layout_of_ty t ctx.subst (TTuple [ c.ty; a.ty ]) in
  let%bind by_type =
    match Type.canonical_ty c.ty with
    | TCon (name, ATy coroutine_ty :: _)
      when Canonical_name.equal name Type.ptr_name ->
      resume_by_type t ctx coroutine_ty
    | _ -> Ok None
  in
  let%bind frame = lower_expr t ctx env c ~tail:false in
  let%map arg = lower_expr t ctx env a ~tail:false in
  let alloc layout = Frame_layout.Builder.alloc ctx.builder layout in
  let ptr_slot = alloc ptr_layout in
  let input =
    Compiled.Expr.Tuple
      [| Layout.place input_layout [ Field 0 ], Local ptr_slot
       ; Layout.place input_layout [ Field 1 ], arg
      |]
  in
  Compiled.Expr.Let
    { slot = ptr_slot
    ; body = frame
    ; in_ =
        (match by_type with
         | Some fn_id ->
           Call_direct
             { fn = fn_id
             ; args = [| input |]
             ; arg_slots = [| alloc input_layout |]
             ; tail
             ; loc
             }
         | None ->
           Call_indirect
             { fn =
                 Deref
                   { ptr = Local ptr_slot
                   ; ptr_slot = alloc Slot.ptr_layout
                   ; content_layout = Slot.ptr_layout
                   }
             ; fn_slot = alloc Slot.ptr_layout
             ; arg = input
             ; arg_slot = alloc input_layout
             ; tail
             ; loc
             })
    }

(* The resume function of the literal of [coroutine_ty] (a type of [ctx]) that
   any frame of that type can be resumed by, made at most once: if the type is
   known, and the literal's code depends on nothing else
   ([Frames.resumes_by_type]; and its polymorphic captures, which are
   instantiated where the frame is made, are none). Its memo entry is made
   before it is lowered, so that a resume in its own body finds it. *)
and resume_by_type t (ctx : Frame_ctx.t) coroutine_ty =
  let instance =
    Mono_type.Subst.instantiate ctx.subst ~fresh_id:(fresh_id t) coroutine_ty
  in
  if ctx.default_poly
     || Type.has_generic_variable instance
     || Type.has_weak_variable instance
  then Ok None
  else (
    let instance = resolve_coroutine t instance in
    let literal =
      match instance with
      | TCoroutine { frame; _ } ->
        (match Type.canonical_ty frame with
         | TFrame { id = Literal id; _ } ->
           let%bind.Option decl = Frames.find_literal (frames t) id in
           let%bind.Option literal = Hashtbl.find t.literals id in
           let held = Array.of_list decl.held in
           Option.some_if
             (Frames.resumes_by_type (frames t) id
              && not
                   (List.exists decl.layout.captures ~f:(fun index ->
                      Frame_decl.Held.Storage.equal held.(index).storage Static))
             )
             (id, decl, literal)
         | _ -> None)
      | _ -> None
    in
    match literal with
    | None -> Ok None
    | Some (id, decl, (literal : Coroutine_literal.t)) ->
      let subst =
        Mono_type.Subst.match_scheme
          ~resolver:(resolver t)
          ~fresh_id:(fresh_id t)
          ~is_toplevel:true
          ~inherit_pins:false
          ~owner:None
          ~owner_sides:(owner_sides t)
          ~caller:ctx.subst
          ~observed:true
          ~parent:Mono_type.Subst.empty_global
          ~scheme:literal.expr.ty
          ~instance
      in
      let%bind coroutine_ty, frame_layout =
        layout_of_ty t subst literal.expr.ty
      in
      let key = Mono_type.Subst.key_of_concrete_ty coroutine_ty in
      let resume_key : Resume_key.t =
        { run_owner = run_owner_id t
        ; literal = id
        ; key
        ; modes = Instance_modes.of_subst subst
        }
      in
      (match Hashtbl.find t.resume_memo resume_key with
       | Some fn_id -> Ok (Some fn_id)
       | None ->
         let%bind plan =
           match literal.expr.desc with
           | Coroutine
               { id; arg; body; reached; instances; held; unboxed_closure; _ }
             ->
             Ok
               (coroutine_plan
                  t
                  literal.expr
                  ~id
                  ~arg
                  ~body
                  ~reached
                  ~instances:
                    (Typed.Expr.Instance_slot.held_idents_exn instances held)
                  ~unboxed_closure
                  ~level:literal.level)
           | _ ->
             Or_error.error_s
               [%message
                 "Lower: a coroutine literal is not one" (id : Coroutine_id.t)]
         in
         let fn_id = alloc_fn_id t in
         add_resume_memo t resume_key fn_id;
         let%map () =
           Result.map_error ~f:(fun error ->
             Hashtbl.remove t.resume_memo resume_key;
             error)
           @@ compile_resume_fn
                t
                { Frame_instance.plan
                ; decl
                ; subst
                ; owner = None
                ; instance = Resume { literal = id; key }
                ; level = literal.level
                ; viewpoint = literal.viewpoint
                ; default_poly = false
                ; statics = Typed.Ident.Map.empty
                ; coroutine_ty
                ; frame_layout
                ; loc = literal.expr.loc
                }
                ~fn_id
         in
         Some fn_id))

(* The resume of a frame: [(ptr[frame], arg) -> step[yield, ret]], running the
   blocks of its plan from where the frame is to its next suspension or end.
   Each binder of the plan has one binding, made where the block that binds it
   is lowered: blocks are lowered after those that dominate them, and the
   dispatch on the frame's state last, to restore the bindings it resumes. *)
and compile_resume_fn t (instance : Frame_instance.t) ~fn_id =
  let { Frame_instance.plan
      ; decl
      ; subst
      ; owner
      ; instance
      ; level
      ; viewpoint
      ; default_poly
      ; statics
      ; coroutine_ty
      ; frame_layout
      ; loc
      }
    =
    instance
  in
  let%bind arg_ty, yield_ty, ret_ty =
    match Type.canonical_ty coroutine_ty with
    | TCoroutine { arg; yield; ret; _ } -> Ok (arg, yield, ret)
    | ty ->
      Or_error.error_s
        [%message
          "Lower: expected a coroutine" ~ty:(Type.to_string_hum ty : string)]
  in
  let builder = Frame_layout.Builder.create ~with_owner:true () in
  let owner_slot =
    Option.map t.run_owner ~f:(fun _ ->
      Frame_layout.Builder.alloc builder Slot.ptr_layout)
  in
  let input_ty = Frame_decl.Resume.input ~coroutine:coroutine_ty ~arg:arg_ty in
  let%bind input_layout = layout_of_concrete_ty t input_ty in
  let input_slot = Frame_layout.Builder.alloc builder input_layout in
  let input_ptr = Layout.place input_layout [ Field 0 ] in
  let input_arg = Layout.place input_layout [ Field 1 ] in
  let frame_ptr = Frame_layout.Builder.alloc builder input_ptr.layout in
  let arg_slot = Frame_layout.Builder.alloc builder input_arg.layout in
  let step_ty = Frame_decl.Resume.step ~yield:yield_ty ~ret:ret_ty in
  let%bind step_layout = layout_of_concrete_ty t step_ty in
  let local_uses =
    Local_uses.analyze
      ~env:statics
      ~bindings:(Suspension_plan.bindings plan)
      ~params:(plan_binders plan)
      ~self:None
      (Suspension_plan.exprs plan)
  in
  let ctx : Frame_ctx.t =
    { builder
    ; subst
    ; owner
    ; scope_id = alloc_scope_id t
    ; region_id = alloc_region_id t
    ; cross_region_inline = false
    ; instance
    ; level
    ; viewpoint
    ; local_uses
    ; default_poly
    }
  in
  let alloc layout = Frame_layout.Builder.alloc builder layout in
  let held = Array.of_list decl.held in
  let bindings = Typed.Ident.Table.create () in
  let env () =
    Hashtbl.fold bindings ~init:statics ~f:(fun ~key ~data env ->
      Map.set env ~key ~data)
  in
  let record env =
    Map.iteri env ~f:(fun ~key ~data ->
      if not (Map.mem statics key)
      then ignore (Hashtbl.add bindings ~key ~data : [ `Ok | `Duplicate ]))
  in
  (* A value bound outside any statement: a capture or a block's parameter. *)
  let bind_value ident ~(storage : Frame_decl.Held.Storage.t) =
    let%bind info = Typed.Ident.info ident in
    let%map ty, layout = layout_of_ty t ctx.subst info.ty in
    let binding : Binding.t =
      match storage with
      | Cell | Pending ->
        Local { slot = alloc Slot.ptr_layout; cell = Mut_cell; ty }
      | Value | Static | Instance ->
        let slot = alloc layout in
        if Local_uses.is_addressed local_uses ident
        then Local { slot; cell = Imm_cell (alloc Slot.ptr_layout); ty }
        else Local { slot; cell = Value; ty }
    in
    Hashtbl.set bindings ~key:ident ~data:binding
  in
  let%bind captures =
    match List.zip (Suspension_plan.captures plan) decl.layout.captures with
    | Ok captures -> Ok captures
    | Unequal_lengths ->
      Or_error.error_s
        [%message "Lower: a coroutine's captures do not fit its frame"]
  in
  let%bind () =
    List.fold_result captures ~init:() ~f:(fun () (ident, index) ->
      match held.(index).storage with
      | Static -> Ok ()
      | (Value | Cell | Pending | Instance) as storage ->
        bind_value ident ~storage)
  in
  let blocks = Suspension_plan.blocks plan in
  let%bind () =
    List.fold_result
      blocks
      ~init:()
      ~f:(fun () (block : Suspension_plan.Block.t) ->
        List.fold_result block.params ~init:() ~f:(fun () param ->
          bind_value param ~storage:Value))
  in
  let held_ident = Int.Table.create () in
  List.iter captures ~f:(fun (ident, index) ->
    Hashtbl.set held_ident ~key:index ~data:ident);
  let%bind () =
    match List.zip (Suspension_plan.suspensions plan) decl.layout.live with
    | Unequal_lengths ->
      Or_error.error_s
        [%message "Lower: a coroutine's suspensions do not fit its frame"]
    | Ok pairs ->
      List.fold_result
        pairs
        ~init:()
        ~f:(fun () ((suspension : Suspension_plan.Suspension.t), indices) ->
          match List.zip suspension.live indices with
          | Unequal_lengths ->
            Or_error.error_s
              [%message
                "Lower: a suspension's live values do not fit its frame"]
          | Ok pairs ->
            List.iter pairs ~f:(fun (ident, index) ->
              Hashtbl.set held_ident ~key:index ~data:ident);
            Ok ())
  in
  let held_storage =
    Hashtbl.fold
      held_ident
      ~init:(Typed.Ident.Table.create ())
      ~f:(fun ~key:index ~data:ident storage ->
        Hashtbl.set storage ~key:ident ~data:held.(index).storage;
        storage)
  in
  let state_layout = frame_state_layout frame_layout in
  let store_frame value =
    Compiled.Expr.Store
      { ptr = Local frame_ptr
      ; ptr_slot = alloc Slot.ptr_layout
      ; place = frame_state_place frame_layout
      ; value
      ; value_slot = alloc state_layout
      }
  in
  let store_empty case =
    let index, _ = frame_case decl frame_layout case in
    store_frame (construct_case ctx state_layout ~case:index [])
  in
  let step ~case value =
    if case_is_stored step_layout ~case
    then
      construct_case
        ctx
        step_layout
        ~case
        [ Layout.place step_layout [ Case case; Field 0 ], value ]
    else Compiled.Expr.Error loc
  in
  let binding_of env ident : Binding.t Or_error.t =
    match Map.find env ident with
    | Some binding -> Ok binding
    | None ->
      Or_error.error_s
        [%message
          "Lower: a coroutine's local is not bound where it is used"
            (ident : Typed.Ident.t)]
  in
  (* What the frame holds of [held_index], read from where it is bound. *)
  let save env held_index =
    let ident = Hashtbl.find_exn held_ident held_index in
    let%bind binding = binding_of env ident in
    match binding, held.(held_index).storage with
    | Local { slot; cell = Value | Imm_cell _; _ }, _
    | Local { slot; cell = Mut_cell; _ }, (Cell | Pending) ->
      Ok (Compiled.Expr.Local slot)
    | Local { slot; cell = Mut_cell; ty }, (Value | Static) ->
      let%map content_layout = layout_of_concrete_ty t ty in
      Compiled.Expr.Deref
        { ptr = Local slot; ptr_slot = alloc Slot.ptr_layout; content_layout }
    | (Known_fn _ | Self_fn _), _ ->
      lower_expr t ctx env (Suspension_plan.var ident ~loc) ~tail:false
    | _ ->
      Or_error.error_s
        [%message
          "Lower: a coroutine's frame cannot hold a local"
            (ident : Typed.Ident.t)]
  in
  (* The pattern binding what the frame holds of [held_index] back where it is
     bound, and what remakes its cell, around what follows. *)
  let restore env held_index (place : Layout.Place.t) =
    let ident = Hashtbl.find_exn held_ident held_index in
    let%bind binding = binding_of env ident in
    let remake_cell ~slot ~value ~ty ~content_layout in_ =
      Compiled.Expr.Let_mut_cell
        { slot
        ; value_slot = alloc content_layout
        ; content_layout
        ; content_ty = ty
        ; placement = Region
        ; body = value
        ; in_
        }
    in
    match binding, held.(held_index).storage with
    | Local { slot; cell = Value; _ }, _
    | Local { slot; cell = Mut_cell; _ }, (Cell | Pending) ->
      Ok (Compiled.Pattern.Bind slot, Fn.id)
    | Local { slot; cell = Imm_cell cell_slot; ty }, _ ->
      Ok
        ( Compiled.Pattern.Bind slot
        , remake_cell
            ~slot:cell_slot
            ~value:(Local slot)
            ~ty
            ~content_layout:slot.layout )
    | Local { slot; cell = Mut_cell; ty }, (Value | Static) ->
      let value_slot = alloc place.layout in
      Ok
        ( Compiled.Pattern.Bind value_slot
        , remake_cell
            ~slot
            ~value:(Local value_slot)
            ~ty
            ~content_layout:place.layout )
    | (Known_fn { cell_slot = None; _ } | Self_fn _), _ ->
      Ok (Compiled.Pattern.Any, Fn.id)
    | _ ->
      Or_error.error_s
        [%message
          "Lower: a coroutine's frame cannot hold a local"
            (ident : Typed.Ident.t)]
  in
  let param_slots target =
    let block = Suspension_plan.block plan target in
    List.map block.params ~f:(fun param ->
      match Hashtbl.find bindings param with
      | Some (Local { slot; _ }) -> slot
      | _ ->
        raise_s
          [%message
            "Lower: a block parameter without a slot" (param : Typed.Ident.t)])
  in
  let goto target =
    Compiled.Expr.Goto (Suspension_plan.Block_id.to_int target)
  in
  let jump_with target values =
    List.fold_right
      (List.zip_exn (param_slots target) values)
      ~init:(goto target)
      ~f:(fun (slot, value) in_ ->
        seq
          ctx
          (Compiled.Expr.Assign_local
             { slot; value; value_slot = alloc slot.layout })
          in_)
  in
  (* [Done], holding the captures. *)
  let store_done env =
    let case, fields = frame_case decl frame_layout Done in
    let%map saved =
      List.map fields ~f:(fun (held_index, place) ->
        let%map value = save env held_index in
        place, value)
      |> Or_error.all
    in
    store_frame (construct_case ctx state_layout ~case saved)
  in
  let escape env =
    let exn_slot = alloc Slot.ptr_layout in
    let%map store_done = store_done env in
    { Compiled.Match_case.pattern = Bind exn_slot
    ; body = seq ctx store_done (raise_exn ctx (Local exn_slot) ~loc)
    }
  in
  (* A handler's cases are lowered in each block it protects, binding the same
     slots: those its target blocks read. *)
  let goto_cases env cases =
    lower_match_cases
      ~bound:(Hashtbl.find bindings)
      t
      ctx
      env
      ~lower_body:(fun env target ->
        record env;
        Ok (goto target))
      cases
  in
  (* Runs [stmts], then [value] in [k]'s scope (its bindings recorded), under
     [handlers]; then [after]. An exception no handler takes leaves the frame
     [Done]. *)
  let lower_block (block : Suspension_plan.Block.t) =
    let env = env () in
    let end_env = ref env in
    let rec stmts env (rest : Suspension_plan.Stmt.t list) ~value =
      match rest with
      | [] ->
        record env;
        end_env := env;
        value env
      | Drop e :: rest ->
        let%bind _, layout = layout_of_ty t ctx.subst e.ty in
        let%bind first = lower_expr t ctx env e ~tail:false in
        let%map second = stmts env rest ~value in
        Compiled.Expr.Seq { first; first_slot = alloc layout; second }
      | Declare ident :: rest ->
        let%bind info = Typed.Ident.info ident in
        declare_cell t ctx env ~ident ~ty:info.ty ~k:(fun env ->
          stmts env rest ~value)
      | Initialise { ident; value = body } :: rest ->
        initialise_cell t ctx env ~ident ~body ~k:(fun env ->
          stmts env rest ~value)
      | Let { ident; value = body } :: rest ->
        lower_let
          ~held:true
          t
          ctx
          env
          { Suspension_plan.Stmt.Binding.ident
          ; args = []
          ; generalized = false
          ; body
          ; loc = body.loc
          ; made = body.made
          }
          ~k:(fun env -> stmts env rest ~value)
      | Let_binding binding :: rest ->
        lower_let ~held:true t ctx env binding ~k:(fun env ->
          stmts env rest ~value)
      | Let_mut { ident; value = body } :: rest ->
        let addressed () =
          Local_uses.is_addressed local_uses ident
          || Local_uses.is_packed_mut local_uses ident
        in
        let region () =
          Option.some_if
            (addressed ())
            (Lazy.from_val Compiled.Placement.Region)
        in
        (* A frame that holds it says whether it holds the cell or its value. *)
        let%bind cell : Compiled.Placement.t Lazy.t option Or_error.t =
          match Hashtbl.find held_storage ident with
          | Some (Cell | Pending) ->
            Ok (Some (Lazy.from_val Compiled.Placement.Heap))
          | Some Value -> Ok (region ())
          | Some (Static | Instance) ->
            Or_error.error_s
              [%message
                "Lower: a frame holds a [let mut] as polymorphic or an instance"
                  (ident : Typed.Ident.t)]
          | None ->
            if Suspension_plan.is_shared_cell plan ident
               || Local_uses.is_captured_in_closure local_uses ident
            then Ok (Some (Lazy.from_val Compiled.Placement.Heap))
            else Ok (region ())
        in
        lower_let_mut t ctx env ~ident ~body ~cell ~k:(fun env ->
          stmts env rest ~value)
    in
    let protected ~(value_ty : Type.ty) ~value ~cases =
      let%bind scrutinee_ty, scrutinee_layout =
        layout_of_ty t ctx.subst value_ty
      in
      let%bind scrutinee = stmts env block.stmts ~value in
      let scrutinee_slot = alloc scrutinee_layout in
      let%bind cases = cases !end_env scrutinee_slot in
      let%bind handlers =
        goto_cases
          !end_env
          ~scrutinee_ty:Type.exn
          ~scrutinee_layout:Slot.ptr_layout
          (List.concat_map block.handlers ~f:(fun handler -> handler.cases))
      in
      let%map escape = escape env in
      Compiled.Expr.Match
        { scrutinee
        ; scrutinee_slot
        ; scrutinee_ty
        ; cases
        ; exception_cases = Array.append handlers [| escape |]
        ; loc
        }
    in
    let after body = Ok [| { Compiled.Match_case.pattern = Any; body } |] in
    let%bind body =
      match block.terminator with
      | Return value ->
        protected
          ~value_ty:value.ty
          ~value:(fun env -> lower_expr t ctx env value ~tail:false)
          ~cases:(fun env slot ->
            let%bind store_done = store_done env in
            after (seq ctx store_done (step ~case:1 (Local slot))))
      | Suspend { value; resume; loc = _ } ->
        let suspension = Suspension_plan.suspension plan ~resume in
        protected
          ~value_ty:value.ty
          ~value:(fun env -> lower_expr t ctx env value ~tail:false)
          ~cases:(fun env slot ->
            let case, fields =
              frame_case decl frame_layout (Suspended suspension.index)
            in
            let%bind saved =
              List.map fields ~f:(fun (held_index, place) ->
                let%map value = save env held_index in
                place, value)
              |> Or_error.all
            in
            after
              (seq
                 ctx
                 (store_frame (construct_case ctx state_layout ~case saved))
                 (step ~case:0 (Local slot))))
      | Match { scrutinee; cases } ->
        protected
          ~value_ty:scrutinee.ty
          ~value:(fun env -> lower_expr t ctx env scrutinee ~tail:false)
          ~cases:(fun env _ ->
            let%bind _, scrutinee_layout =
              layout_of_ty t ctx.subst scrutinee.ty
            in
            goto_cases env ~scrutinee_ty:scrutinee.ty ~scrutinee_layout cases)
      | Jump { target; args } ->
        let%bind temps =
          List.map args ~f:(fun arg ->
            let%map _, layout = layout_of_ty t ctx.subst arg.ty in
            alloc layout)
          |> Or_error.all
        in
        protected
          ~value_ty:Type.unit
          ~value:(fun env ->
            let%map assigns =
              List.map2_exn args temps ~f:(fun arg slot ->
                let%map value = lower_expr t ctx env arg ~tail:false in
                Compiled.Expr.Assign_local
                  { slot; value; value_slot = alloc slot.layout })
              |> Or_error.all
            in
            List.fold_right assigns ~init:(Compiled.Expr.Lit Unit) ~f:(seq ctx))
          ~cases:(fun _ _ ->
            after
              (jump_with
                 target
                 (List.map temps ~f:(fun slot -> Compiled.Expr.Local slot))))
    in
    (* A parameter whose address is taken has its cell made anew on entry. *)
    Ok
      (List.fold_right block.params ~init:body ~f:(fun param in_ ->
         match Hashtbl.find bindings param with
         | Some (Local { slot; cell = Imm_cell cell_slot; ty }) ->
           Compiled.Expr.Let_mut_cell
             { slot = cell_slot
             ; value_slot = alloc slot.layout
             ; content_layout = slot.layout
             ; content_ty = ty
             ; placement = Region
             ; body = Local slot
             ; in_
             }
         | _ -> in_))
  in
  let compiled_blocks =
    Array.create ~len:(List.length blocks) (Compiled.Expr.Error loc)
  in
  let%bind () =
    List.fold_result (plan_block_order plan) ~init:() ~f:(fun () block ->
      let%map body = lower_block block in
      compiled_blocks.(Suspension_plan.Block_id.to_int block.id) <- body)
  in
  (* The dispatch on the frame's state, once every binding is made. *)
  let env = env () in
  let%bind discriminant = frame_discriminant state_layout in
  let%bind dispatch =
    List.map (Frame_decl.cases decl) ~f:(fun (case, _) ->
      let index, fields = frame_case decl frame_layout case in
      let%bind restored =
        List.map fields ~f:(fun (held_index, place) ->
          let%map pattern, wrap = restore env held_index place in
          (place, pattern), wrap)
        |> Or_error.all
      in
      let pattern =
        Compiled.Pattern.Tuple
          [| ( frame_state_place frame_layout
             , Construct
                 { discriminant
                 ; case = index
                 ; args = Array.of_list_map restored ~f:fst
                 } )
          |]
      in
      let resume target =
        List.fold_right
          (List.map restored ~f:snd)
          ~init:
            (seq
               ctx
               (store_empty Running)
               (jump_with target [ Compiled.Expr.Local arg_slot ]))
          ~f:(fun wrap in_ -> wrap in_)
      in
      let%map body =
        match case with
        | Start -> Ok (resume (Suspension_plan.start plan))
        | Suspended i ->
          Ok (resume (List.nth_exn (Suspension_plan.suspensions plan) i).resume)
        | Done -> raise_prelude_exn ctx "Coroutine_done" ~loc
        | Running -> raise_prelude_exn ctx "Coroutine_running" ~loc
      in
      { Compiled.Match_case.pattern; body })
    |> Or_error.all
  in
  let dispatch =
    Compiled.Expr.Match
      { scrutinee =
          Deref
            { ptr = Local frame_ptr
            ; ptr_slot = alloc Slot.ptr_layout
            ; content_layout = frame_layout
            }
      ; scrutinee_slot = alloc frame_layout
      ; scrutinee_ty = coroutine_ty
      ; cases = Array.of_list dispatch
      ; exception_cases = [||]
      ; loc
      }
  in
  let%bind body =
    Compiled.machine
      ~entry:
        (Match
           { scrutinee = Local input_slot
           ; scrutinee_slot = alloc input_layout
           ; scrutinee_ty = input_ty
           ; cases =
               [| { pattern =
                      Tuple
                        [| input_ptr, Bind frame_ptr
                         ; input_arg, Bind arg_slot
                        |]
                  ; body = dispatch
                  }
               |]
           ; exception_cases = [||]
           ; loc
           })
      ~blocks:compiled_blocks
      ~loc
  in
  let fn : Compiled.Fn.t =
    { id = fn_id
    ; name = "resume"
    ; params = [| input_slot |]
    ; param_tys = [| input_ty |]
    ; frame = Frame_layout.Builder.finalize builder
    ; env_layout = Slot.unit_layout
    ; env_fields = [||]
    ; partials = partials_placements t ctx.subst ~arity:1 []
    ; body
    ; result_layout = step_layout
    ; result_ty = step_ty
    ; export = None
    ; owner_slot
    }
  in
  Ok (set_fn t fn_id fn)

and lower_assignment
  t
  (ctx : Frame_ctx.t)
  env
  ~loc
  (var_ref : Typed.Var_ref.t)
  (value_expr : Typed.Expr.t)
  =
  let%bind _, value_layout = layout_of_ty t ctx.subst value_expr.ty in
  let value_slot = Frame_layout.Builder.alloc ctx.builder value_layout in
  let%bind value = lower_expr t ctx env value_expr ~tail:false in
  match var_ref with
  | Bound (Local ident) | Persistent (Local ident) ->
    let store ptr =
      let ptr_slot = Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout in
      Ok
        (Compiled.Expr.Store
           { ptr
           ; ptr_slot
           ; place = Slot.root_place value_layout
           ; value
           ; value_slot
           })
    in
    (match Map.find env ident with
     | Some (Local { slot; cell = Value; _ }) ->
       Ok (Compiled.Expr.Assign_local { slot; value; value_slot })
     | Some (Local { slot; cell = Mut_cell; _ }) -> store (Local slot)
     | Some (Capture { place; cell = Mut_cell; _ }) -> store (Capture place)
     | _ ->
       Or_error.error_s
         [%message "Lower: assigning non-mutable local" (ident : Typed.Ident.t)])
  | Bound (Toplevel ident) | Persistent (Toplevel ident) | By_symbol ident ->
    (match Hashtbl.find t.toplevels ident with
     | Some top ->
       let%map global =
         specialize_toplevel_global
           t
           ~parent_subst:ctx.subst
           top
           ~instance_ty:None
       in
       Compiled.Expr.Assign_global { global; value; value_slot; loc }
     | None ->
       Or_error.error_s
         [%message
           "Lower: assigning unknown toplevel" (ident : Typed.Toplevel_ident.t)])
  | Free _ | Prim _ | Intrinsic _ ->
    Or_error.error_s
      [%message "Lower: assigning non-variable" (var_ref : Typed.Var_ref.t)]

and initialise_cell t ctx env ~ident ~(body : Typed.Expr.t) ~k =
  let%bind first =
    lower_assignment t ctx env ~loc:body.loc (Bound (Local ident)) body
  in
  let%map second = k env in
  seq ctx first second

(* A [Let] binding: [k] lowers what is in its scope, given the bindings. *)
(* With [held], of a coroutine's resume: a binding not polymorphic in its type
   is made once, as the frame may hold it, rather than at each use's modes. *)
and lower_let
  ?(held = false)
  t
  (ctx : Frame_ctx.t)
  env
  ({ ident; args; generalized; body; loc; made } :
    Suspension_plan.Stmt.Binding.t)
  ~k
  =
  match args with
  | [] ->
    let%bind info = Typed.Ident.info ident in
    let scheme = info.ty in
    let let_owner =
      if generalized
      then extend_owner ctx ~ident ~loc ~owns:made.owns
      else ctx.owner
    in
    let needs_specialization =
      generalized
      && (not (held && not info.polymorphic))
      && not
           (Mono_type.Subst.is_monomorphic
              ctx.subst
              ~scheme
              ~owner:let_owner
              ~owner_sides:(owner_sides t))
    in
    if needs_specialization
    then (
      let env' =
        Map.set
          env
          ~key:ident
          ~data:
            (Binding.Generic_value
               { body
               ; scheme
               ; owner = let_owner
               ; def_region_id = ctx.region_id
               ; evaluating = false
               })
      in
      k env')
    else if Typed.Expr.refers_to_itself ~ident body
    then
      declare_cell t ctx env ~ident ~ty:body.ty ~k:(fun env ->
        initialise_cell t { ctx with owner = let_owner } env ~ident ~body ~k)
    else (
      let%bind concrete_ty, layout = layout_of_ty t ctx.subst body.ty in
      let slot = Frame_layout.Builder.alloc ctx.builder layout in
      let body_ctx = { ctx with owner = let_owner } in
      let%bind body = lower_expr t body_ctx env body ~tail:false in
      if Local_uses.is_addressed ctx.local_uses ident
      then (
        let cell_slot =
          Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout
        in
        let env' =
          Map.set
            env
            ~key:ident
            ~data:
              (Binding.Local
                 { slot; cell = Imm_cell cell_slot; ty = concrete_ty })
        in
        let%map in_ = k env' in
        Compiled.Expr.Let_mut_cell
          { slot = cell_slot
          ; value_slot = slot
          ; content_layout = layout
          ; content_ty = concrete_ty
          ; placement = Compiled.Placement.Region
          ; body
          ; in_
          })
      else (
        let env' =
          Map.set
            env
            ~key:ident
            ~data:(Binding.Local { slot; cell = Value; ty = concrete_ty })
        in
        let%map in_ = k env' in
        Compiled.Expr.Let { slot; body; in_ }))
  | _ :: _ ->
    let params, body = merged_params args body in
    let%bind info = Typed.Ident.info ident in
    let scheme = info.ty in
    let let_owner =
      if generalized
      then extend_owner ctx ~ident ~loc ~owns:made.owns
      else ctx.owner
    in
    let needs_specialization =
      generalized
      && (not (held && not info.polymorphic))
      && not
           (Mono_type.Subst.is_monomorphic
              ctx.subst
              ~scheme
              ~owner:let_owner
              ~owner_sides:(owner_sides t))
    in
    if needs_specialization
    then (
      let env' =
        Map.set
          env
          ~key:ident
          ~data:
            (Binding.Generic_fn
               { ident
               ; params
               ; body
               ; partials = made.partials
               ; made = made.made
               ; scheme
               ; owner = let_owner
               ; scope_id = ctx.scope_id
               ; def_region_id = ctx.region_id
               })
      in
      k env')
    else (
      let arity = List.length params in
      let uses = Local_uses.analyze ~env ~params ~self:(Some ident) [ body ] in
      let%bind env_layout, env_fields, captures, child_env =
        build_capture_env
          t
          ~env
          ~addressed_set:(Local_uses.addressed_captures uses)
          (Local_uses.captured_idents uses)
      in
      let fn_id = alloc_fn_id t in
      let has_captures = not (Array.is_empty captures) in
      let placement =
        if has_captures
        then placement_of_made_in_ctx t ctx made.made
        else Compiled.Placement.Heap
      in
      let fn_ty =
        Mono_type.Subst.concretize ctx.subst ~fresh_id:(fresh_id t) scheme
      in
      let child_env =
        Map.set
          child_env
          ~key:ident
          ~data:(Binding.Self_fn { fn_id; arity; has_captures; ty = fn_ty })
      in
      let%bind () =
        compile_fn_body
          ~default_poly:ctx.default_poly
          t
          ~instance:ctx.instance
          ~export:None
          ~fn_id
          ~name:(Typed.Ident.to_string ident)
          ~params
          ~body
          ~partials:made.partials
          ~subst:ctx.subst
          ~owner:let_owner
          ~level:ctx.level
          ~viewpoint:ctx.viewpoint
          ~env:child_env
          ~env_layout
          ~env_fields
      in
      if not has_captures
      then
        if Local_uses.is_addressed ctx.local_uses ident
        then (
          let cell_slot =
            Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout
          in
          let value_slot =
            Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout
          in
          let env' =
            Map.set
              env
              ~key:ident
              ~data:
                (Binding.Known_fn
                   { fn_id; arity; ty = fn_ty; cell_slot = Some cell_slot })
          in
          let%map in_ = k env' in
          let closure =
            Compiled.Expr.Make_closure
              { fn = fn_id
              ; placement = Compiled.Placement.Heap
              ; env_layout = Slot.unit_layout
              ; captures = [||]
              }
          in
          Compiled.Expr.Let_mut_cell
            { slot = cell_slot
            ; value_slot
            ; content_layout = Slot.ptr_layout
            ; content_ty = fn_ty
            ; placement = Compiled.Placement.Region
            ; body = closure
            ; in_
            })
        else (
          let env' =
            Map.set
              env
              ~key:ident
              ~data:
                (Binding.Known_fn { fn_id; arity; ty = fn_ty; cell_slot = None })
          in
          k env')
      else (
        let slot = Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout in
        let closure =
          Compiled.Expr.Make_closure
            { fn = fn_id; placement; env_layout; captures }
        in
        if Local_uses.is_addressed ctx.local_uses ident
        then (
          let cell_slot =
            Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout
          in
          let env' =
            Map.set
              env
              ~key:ident
              ~data:
                (Binding.Local { slot; cell = Imm_cell cell_slot; ty = fn_ty })
          in
          let%map in_ = k env' in
          Compiled.Expr.Let_mut_cell
            { slot = cell_slot
            ; value_slot = slot
            ; content_layout = Slot.ptr_layout
            ; content_ty = fn_ty
            ; placement = Compiled.Placement.Region
            ; body = closure
            ; in_
            })
        else (
          let env' =
            Map.set
              env
              ~key:ident
              ~data:(Binding.Local { slot; cell = Value; ty = fn_ty })
          in
          let%map in_ = k env' in
          Compiled.Expr.Let { slot; body = closure; in_ })))

(* A [let mut], held in a cell placed as [cell] says if it has one: [k] lowers
   what is in its scope. *)
and lower_let_mut
  t
  (ctx : Frame_ctx.t)
  env
  ~ident
  ~(body : Typed.Expr.t)
  ~(cell : Compiled.Placement.t Lazy.t option)
  ~k
  =
  let%bind concrete_ty, content_layout = layout_of_ty t ctx.subst body.ty in
  let%bind body = lower_expr t ctx env body ~tail:false in
  match cell with
  | Some placement ->
    let slot = Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout in
    let value_slot = Frame_layout.Builder.alloc ctx.builder content_layout in
    let env' =
      Map.set
        env
        ~key:ident
        ~data:(Binding.Local { slot; cell = Mut_cell; ty = concrete_ty })
    in
    let%map in_ = k env' in
    Compiled.Expr.Let_mut_cell
      { slot
      ; value_slot
      ; content_layout
      ; content_ty = concrete_ty
      ; placement = force placement
      ; body
      ; in_
      }
  | None ->
    let slot = Frame_layout.Builder.alloc ctx.builder content_layout in
    let env' =
      Map.set
        env
        ~key:ident
        ~data:(Binding.Local { slot; cell = Value; ty = concrete_ty })
    in
    let%map in_ = k env' in
    Compiled.Expr.Let_mut { slot; body; in_ }

and lower_expr t (ctx : Frame_ctx.t) env (expr : Typed.Expr.t) ~tail
  : Compiled.Expr.t Or_error.t
  =
  let expr = Option.value (Typed.Expr.bind_held_instances expr) ~default:expr in
  match expr.desc with
  | Lit lit -> Ok (Compiled.Expr.Lit lit)
  | Var (var_ref, _) -> lower_var t ctx env expr ~tail var_ref
  | App _ -> lower_app t ctx env expr ~tail
  | Annotated (inner, _) -> lower_expr t ctx env inner ~tail
  | Settled_splice settled ->
    lower_expr t ctx env (Typed.Expr.Settled_splice.settled_exn settled) ~tail
  | In_viewpoint { viewpoint; sealed_ty = _; expr = inner } ->
    lower_expr t { ctx with viewpoint = Some viewpoint } env inner ~tail
  | Toplevel_splice { code = _; expansion } ->
    lower_expr t ctx env expansion ~tail
  | Marked (Stack, inner) -> lower_expr t ctx env inner ~tail
  | Marked (Nontail, inner) -> lower_expr t ctx env inner ~tail:false
  | Marked (Region, inner) ->
    Frame_layout.Builder.align_to_word ctx.builder;
    let first_word = Frame_layout.Builder.word_count ctx.builder in
    let inner_ctx = { ctx with region_id = alloc_region_id t } in
    let%map body = lower_expr t inner_ctx env inner ~tail:false in
    Frame_layout.Builder.align_to_word ctx.builder;
    let after_word = Frame_layout.Builder.word_count ctx.builder in
    Compiled.Expr.Region
      { body; clear_words = first_word, after_word - first_word }
  | Marked (Exclave, inner) ->
    let inner_ctx = { ctx with region_id = alloc_region_id t } in
    let%map inner = lower_expr t inner_ctx env inner ~tail in
    Compiled.Expr.Exclave inner
  | Seq (first, second) ->
    let%bind _, first_layout = layout_of_ty t ctx.subst first.ty in
    let first_slot = Frame_layout.Builder.alloc ctx.builder first_layout in
    let%bind first = lower_expr t ctx env first ~tail:false in
    let%map second = lower_expr t ctx env second ~tail in
    Compiled.Expr.Seq { first; first_slot; second }
  | Let { ident; args; generalized; body; in_; _ } ->
    lower_let
      t
      ctx
      env
      { ident; args; generalized; body; loc = expr.loc; made = expr.made }
      ~k:(fun env -> lower_expr t ctx env in_ ~tail)
  | Let_mut { ident; body; in_; _ } ->
    let needs_cell =
      if Local_uses.is_captured_in_closure ctx.local_uses ident
         || Local_uses.is_addressed ctx.local_uses ident
      then true
      else if Local_uses.is_packed_mut ctx.local_uses ident
      then not (is_single_tail_unsized_pack_mut ident in_)
      else false
    in
    lower_let_mut
      t
      ctx
      env
      ~ident
      ~body
      ~cell:
        (Option.some_if
           needs_cell
           (lazy (placement_of_made_in_ctx t ctx expr.made.made)))
      ~k:(fun env -> lower_expr t ctx env in_ ~tail)
  | Addr place ->
    let%bind root, steps = place_path t ctx place in
    let%bind offset, root_layout_opt =
      match steps with
      | [] -> Ok (0, None)
      | _ :: _ ->
        let%map root_ty, root_layout = layout_of_ty t ctx.subst root.ty in
        Layout.address_offset root_layout steps, Some (root_ty, root_layout)
    in
    let%map base =
      match root.desc with
      | Var (((Bound (Local ident) | Persistent (Local ident)) as var_ref), _)
        ->
        (match find_binding t env ident with
         | Some (Local { slot; cell = Mut_cell; _ }) ->
           Ok (Compiled.Expr.Local slot)
         | Some (Local { cell = Imm_cell cell_slot; _ }) ->
           Ok (Compiled.Expr.Local cell_slot)
         | Some (Known_fn { cell_slot = Some cell_slot; _ }) ->
           Ok (Compiled.Expr.Local cell_slot)
         | Some (Capture { place; cell = Mut_cell | Imm_cell _; _ }) ->
           Ok (Compiled.Expr.Capture place)
         | Some
             ( Generic_value _
             | Generic_fn _
             | Persistent_value _
             | Persistent_poly_fn _
             | Persistent_poly_value _
             | Captured_poly_fn _
             | Captured_poly_value _ ) ->
           let%bind root_ty, root_layout =
             match root_layout_opt with
             | Some pair -> Ok pair
             | None -> layout_of_ty t ctx.subst root.ty
           in
           let%map value = lower_var t ctx env root ~tail:false var_ref in
           let cell_slot =
             Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout
           in
           let value_slot =
             Frame_layout.Builder.alloc ctx.builder root_layout
           in
           Compiled.Expr.Let_mut_cell
             { slot = cell_slot
             ; value_slot
             ; content_layout = root_layout
             ; content_ty = root_ty
             ; placement = Compiled.Placement.Heap
             ; body = value
             ; in_ = Compiled.Expr.Local cell_slot
             }
         | _ ->
           Or_error.error_s
             [%message
               "Address of a variable not in a cell" (ident : Typed.Ident.t)])
      | Deref ptr -> lower_expr t ctx env ptr ~tail:false
      | Package_get_mut { pkg; index; slot_kinds; content_ty = _ } ->
        let%bind pkg_layout =
          package_fixed_layout_of_slot_kinds t ctx slot_kinds
        in
        let place = Layout.place pkg_layout [ Field index ] in
        let pkg_slot = Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout in
        let%map compiled_pkg = lower_expr t ctx env pkg ~tail:false in
        Compiled.Expr.Package_addr_ptr { pkg = compiled_pkg; pkg_slot; place }
      | Index (arr_expr, idx_expr) ->
        let%bind elem_layout =
          match root_layout_opt with
          | Some (_, layout) -> Ok layout
          | None ->
            let%map _, layout = layout_of_ty t ctx.subst root.ty in
            layout
        in
        let%bind _, arr_layout = layout_of_ty t ctx.subst arr_expr.ty in
        let arr_slot = Frame_layout.Builder.alloc ctx.builder arr_layout in
        let%bind arr = lower_expr t ctx env arr_expr ~tail:false in
        let%bind _, idx_layout = layout_of_ty t ctx.subst idx_expr.ty in
        let idx_slot = Frame_layout.Builder.alloc ctx.builder idx_layout in
        let%map idx = lower_expr t ctx env idx_expr ~tail:false in
        Compiled.Expr.Element_addr
          { arr; arr_slot; idx; idx_slot; elem_layout; loc = expr.loc }
      | _ ->
        Or_error.error_s
          [%message "Address of an unsupported place" ~loc:(expr.loc : Loc.t)]
    in
    if offset = 0
    then base
    else (
      let base_slot = Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout in
      Compiled.Expr.Interior { base; base_slot; offset })
  | Offset path ->
    let%bind root, steps = place_path t ctx path in
    let%map _, root_layout = layout_of_ty t ctx.subst root.ty in
    let offset = Layout.address_offset root_layout steps in
    Compiled.Expr.Lit (Int (Int64.of_int offset))
  | Offset_base ->
    Or_error.error_s
      [%message "Lower: a bare offset base" ~loc:(expr.loc : Loc.t)]
  | At_offset (base, offset) ->
    let base_slot = Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout in
    let%bind base = lower_expr t ctx env base ~tail:false in
    let%bind _, offset_layout = layout_of_ty t ctx.subst offset.ty in
    let offset_slot = Frame_layout.Builder.alloc ctx.builder offset_layout in
    let%map offset = lower_expr t ctx env offset ~tail:false in
    Compiled.Expr.Interior_at { base; base_slot; offset; offset_slot }
  | Assign (var_ref, _, value_expr) ->
    lower_assignment t ctx env ~loc:expr.loc var_ref value_expr
  | Fun { args; body; _ } ->
    let params, body = merged_params (Nonempty_list.to_list args) body in
    let uses = Local_uses.analyze ~env ~params ~self:None [ body ] in
    let%bind env_layout, env_fields, captures, child_env =
      build_capture_env
        t
        ~env
        ~addressed_set:(Local_uses.addressed_captures uses)
        (Local_uses.captured_idents uses)
    in
    let placement = placement_of_made_in_ctx t ctx expr.made.made in
    let fn_id = alloc_fn_id t in
    let%map () =
      compile_fn_body
        ~default_poly:ctx.default_poly
        t
        ~instance:ctx.instance
        ~export:None
        ~fn_id
        ~name:"<fun>"
        ~params
        ~body
        ~partials:expr.made.partials
        ~subst:ctx.subst
        ~owner:ctx.owner
        ~level:ctx.level
        ~viewpoint:ctx.viewpoint
        ~env:child_env
        ~env_layout
        ~env_fields
    in
    Compiled.Expr.Make_closure { fn = fn_id; placement; env_layout; captures }
  | Tuple exprs ->
    let%bind _, tuple_layout = layout_of_ty t ctx.subst expr.ty in
    let%map items =
      List.foldi exprs ~init:(Ok []) ~f:(fun i acc e ->
        let%bind acc in
        let place = Layout.place tuple_layout [ Field i ] in
        let%map compiled = lower_expr t ctx env e ~tail:false in
        (place, compiled) :: acc)
      >>| List.rev
    in
    Compiled.Expr.Tuple (Array.of_list items)
  | Array exprs ->
    let%bind elem_ty = array_elem_ty t ctx.subst expr.ty in
    let%bind _, elem_layout = layout_of_ty t ctx.subst elem_ty in
    let%map items, item_slots = lower_args t ctx env exprs in
    let placement = placement_of_made_in_ctx t ctx expr.made.made in
    Compiled.Expr.Array
      { elem_layout; items; item_slots; placement; loc = expr.loc }
  | Index (arr_expr, idx_expr) ->
    let%bind elem_ty = array_elem_ty t ctx.subst arr_expr.ty in
    let%bind _, elem_layout = layout_of_ty t ctx.subst elem_ty in
    let%bind _, arr_layout = layout_of_ty t ctx.subst arr_expr.ty in
    let arr_slot = Frame_layout.Builder.alloc ctx.builder arr_layout in
    let%bind arr = lower_expr t ctx env arr_expr ~tail:false in
    let%bind _, idx_layout = layout_of_ty t ctx.subst idx_expr.ty in
    let idx_slot = Frame_layout.Builder.alloc ctx.builder idx_layout in
    let%map idx = lower_expr t ctx env idx_expr ~tail:false in
    Compiled.Expr.Array_index
      { arr; arr_slot; idx; idx_slot; elem_layout; loc = expr.loc }
  | Index_set (arr_expr, idx_expr, value_expr) ->
    let%bind elem_ty = array_elem_ty t ctx.subst arr_expr.ty in
    let%bind _, elem_layout = layout_of_ty t ctx.subst elem_ty in
    let%bind _, arr_layout = layout_of_ty t ctx.subst arr_expr.ty in
    let arr_slot = Frame_layout.Builder.alloc ctx.builder arr_layout in
    let%bind arr = lower_expr t ctx env arr_expr ~tail:false in
    let%bind _, idx_layout = layout_of_ty t ctx.subst idx_expr.ty in
    let idx_slot = Frame_layout.Builder.alloc ctx.builder idx_layout in
    let%bind idx = lower_expr t ctx env idx_expr ~tail:false in
    let value_slot = Frame_layout.Builder.alloc ctx.builder elem_layout in
    let%map value = lower_expr t ctx env value_expr ~tail:false in
    Compiled.Expr.Array_index_set
      { arr
      ; arr_slot
      ; idx
      ; idx_slot
      ; value
      ; value_slot
      ; elem_layout
      ; loc = expr.loc
      }
  | Record { record = _; fields } ->
    let%bind _, rec_layout = layout_of_ty t ctx.subst expr.ty in
    let%map items =
      List.fold_result
        fields
        ~init:[]
        ~f:(fun acc ((field : Typed.Field_ref.t), e) ->
          let place = Layout.place rec_layout [ Field field.index ] in
          let%map compiled = lower_expr t ctx env e ~tail:false in
          (place, compiled) :: acc)
      >>| List.rev
    in
    Compiled.Expr.Record (Array.of_list items)
  | Poly_record fields ->
    let%bind concrete_ty, rec_layout = layout_of_ty t ctx.subst expr.ty in
    let%bind entries = poly_record_entries_concrete t concrete_ty in
    let%map items =
      List.fold_result fields ~init:[] ~f:(fun acc (label, e) ->
        match find_entry_index entries label with
        | None ->
          Or_error.error_s
            [%message "Lower: poly record field not in row" (label : string)]
        | Some idx ->
          let place = Layout.place rec_layout [ Field idx ] in
          let%map compiled = lower_expr t ctx env e ~tail:false in
          (place, compiled) :: acc)
      >>| List.rev
    in
    Compiled.Expr.Record (Array.of_list items)
  | Field (rec_expr, field) ->
    let%bind _, rec_layout = layout_of_ty t ctx.subst rec_expr.ty in
    let expr_slot = Frame_layout.Builder.alloc ctx.builder rec_layout in
    let place = Layout.place rec_layout [ Field field.index ] in
    let%map compiled = lower_expr t ctx env rec_expr ~tail:false in
    Compiled.Expr.Field { expr = compiled; expr_slot; place }
  | Poly_field (rec_expr, label) ->
    let%bind concrete_ty, rec_layout = layout_of_ty t ctx.subst rec_expr.ty in
    let%bind entries = poly_record_entries_concrete t concrete_ty in
    let%bind idx =
      match find_entry_index entries label with
      | Some idx -> Ok idx
      | None ->
        Or_error.error_s
          [%message "Lower: poly field not in record row" (label : string)]
    in
    let expr_slot = Frame_layout.Builder.alloc ctx.builder rec_layout in
    let place = Layout.place rec_layout [ Field idx ] in
    let%map compiled = lower_expr t ctx env rec_expr ~tail:false in
    Compiled.Expr.Field { expr = compiled; expr_slot; place }
  | Record_update { record; expr = base_expr; fields } ->
    let%bind _, base_layout = layout_of_ty t ctx.subst base_expr.ty in
    let%bind _, result_layout = layout_of_ty t ctx.subst expr.ty in
    let base_slot = Frame_layout.Builder.alloc ctx.builder base_layout in
    let%bind base = lower_expr t ctx env base_expr ~tail:false in
    let updated_indices =
      List.map fields ~f:(fun ((field : Typed.Field_ref.t), _) -> field.index)
      |> Int.Set.of_list
    in
    let copy_fields =
      List.init (Array.length record.fields) ~f:Fn.id
      |> List.filter_map ~f:(fun i ->
        if Set.mem updated_indices i
        then None
        else (
          let src_place = Layout.place base_layout [ Field i ] in
          let dst_place = Layout.place result_layout [ Field i ] in
          Some (src_place, dst_place)))
      |> Array.of_list
    in
    let%map updates =
      List.fold_result
        fields
        ~init:[]
        ~f:(fun acc ((field : Typed.Field_ref.t), e) ->
          let place = Layout.place result_layout [ Field field.index ] in
          let%map compiled = lower_expr t ctx env e ~tail:false in
          (place, compiled) :: acc)
      >>| List.rev
    in
    Compiled.Expr.Record_update
      { base; base_slot; copy_fields; updates = Array.of_list updates }
  | Poly_update (base_expr, fields) ->
    let%bind base_ty, base_layout = layout_of_ty t ctx.subst base_expr.ty in
    let%bind result_ty, result_layout = layout_of_ty t ctx.subst expr.ty in
    let%bind base_entries = poly_record_entries_concrete t base_ty in
    let%bind result_entries = poly_record_entries_concrete t result_ty in
    let base_slot = Frame_layout.Builder.alloc ctx.builder base_layout in
    let%bind base = lower_expr t ctx env base_expr ~tail:false in
    let updated_labels = List.map fields ~f:fst |> String.Set.of_list in
    let%bind copy_fields =
      List.foldi
        result_entries
        ~init:(Ok [])
        ~f:(fun dst_idx acc (label, dst_ty) ->
          let%bind acc in
          if Set.mem updated_labels label
          then Ok acc
          else (
            match find_entry_with_ty base_entries label with
            | None ->
              Or_error.error_s
                [%message
                  "Lower: poly update unchanged field missing from base"
                    (label : string)]
            | Some (src_idx, src_ty) ->
              let%map () =
                check_compatible_shapes
                  t
                  ~what:"poly update field"
                  ~label
                  ~src_ty
                  ~dst_ty
              in
              let src_place = Layout.place base_layout [ Field src_idx ] in
              let dst_place = Layout.place result_layout [ Field dst_idx ] in
              (src_place, dst_place) :: acc))
      >>| List.rev
    in
    let%map updates =
      List.fold_result fields ~init:[] ~f:(fun acc (label, e) ->
        match find_entry_index result_entries label with
        | None ->
          Or_error.error_s
            [%message
              "Lower: poly update field not in result row" (label : string)]
        | Some idx ->
          let place = Layout.place result_layout [ Field idx ] in
          let%map compiled = lower_expr t ctx env e ~tail:false in
          (place, compiled) :: acc)
      >>| List.rev
    in
    Compiled.Expr.Record_update
      { base
      ; base_slot
      ; copy_fields = Array.of_list copy_fields
      ; updates = Array.of_list updates
      }
  | Poly_extend (fields, base_expr) ->
    let%bind result_ty, result_layout = layout_of_ty t ctx.subst expr.ty in
    let%bind result_entries = poly_record_entries_concrete t result_ty in
    let%bind base_ty, base_layout = layout_of_ty t ctx.subst base_expr.ty in
    let%bind base_entries = poly_record_entries_concrete t base_ty in
    let%bind added =
      List.fold_result fields ~init:[] ~f:(fun acc (label, e) ->
        match find_entry_index result_entries label with
        | None ->
          Or_error.error_s
            [%message "Lower: poly extend field not in result" (label : string)]
        | Some dst_idx ->
          let dst_place = Layout.place result_layout [ Field dst_idx ] in
          let slot = Frame_layout.Builder.alloc ctx.builder dst_place.layout in
          let%map compiled = lower_expr t ctx env e ~tail:false in
          (dst_place, slot, compiled) :: acc)
      >>| List.rev
    in
    let base_slot = Frame_layout.Builder.alloc ctx.builder base_layout in
    let%bind base = lower_expr t ctx env base_expr ~tail:false in
    let added_labels = List.map fields ~f:fst |> String.Set.of_list in
    let%map copy_fields =
      List.foldi
        base_entries
        ~init:(Ok [])
        ~f:(fun src_idx acc (label, src_ty) ->
          let%bind acc in
          if Set.mem added_labels label
          then Ok acc
          else (
            match find_entry_with_ty result_entries label with
            | None -> Ok acc
            | Some (dst_idx, dst_ty) ->
              let%map () =
                check_compatible_shapes
                  t
                  ~what:"poly extend field"
                  ~label
                  ~src_ty
                  ~dst_ty
              in
              let src_place = Layout.place base_layout [ Field src_idx ] in
              let dst_place = Layout.place result_layout [ Field dst_idx ] in
              (src_place, dst_place) :: acc))
      >>| List.rev
    in
    Compiled.Expr.Poly_extend
      { added = Array.of_list added
      ; base
      ; base_slot
      ; copy_fields = Array.of_list copy_fields
      }
  | Poly_restrict (base_expr, _label) ->
    let%bind result_ty, result_layout = layout_of_ty t ctx.subst expr.ty in
    let%bind result_entries = poly_record_entries_concrete t result_ty in
    let%bind base_ty, base_layout = layout_of_ty t ctx.subst base_expr.ty in
    let%bind base_entries = poly_record_entries_concrete t base_ty in
    let base_slot = Frame_layout.Builder.alloc ctx.builder base_layout in
    let%bind base = lower_expr t ctx env base_expr ~tail:false in
    let%map copy_fields =
      List.foldi
        result_entries
        ~init:(Ok [])
        ~f:(fun dst_idx acc (label, dst_ty) ->
          let%bind acc in
          match find_entry_with_ty base_entries label with
          | None ->
            Or_error.error_s
              [%message
                "Lower: poly restrict field missing from base" (label : string)]
          | Some (src_idx, src_ty) ->
            let%map () =
              check_compatible_shapes
                t
                ~what:"poly restrict field"
                ~label
                ~src_ty
                ~dst_ty
            in
            let src_place = Layout.place base_layout [ Field src_idx ] in
            let dst_place = Layout.place result_layout [ Field dst_idx ] in
            (src_place, dst_place) :: acc)
      >>| List.rev
    in
    Compiled.Expr.Poly_restrict
      { base; base_slot; copy_fields = Array.of_list copy_fields }
  | Construct (ctor, args) when Typed.Constructor_ref.is_exception ctor ->
    let%bind arg_info =
      List.fold_result args ~init:[] ~f:(fun acc (arg : Typed.Expr.t) ->
        let arg_ty =
          Mono_type.Subst.concretize ctx.subst ~fresh_id:(fresh_id t) arg.ty
        in
        let%map shape = shape_of_concrete_ty t arg_ty in
        (arg, arg_ty, shape) :: acc)
      >>| List.rev
    in
    let payload_shape =
      Shape.Struct
        { repr = Default; fields = List.map arg_info ~f:(fun (_, _, s) -> s) }
    in
    let%bind payload_layout = Layout.of_shape payload_shape in
    let%map compiled_args =
      List.foldi arg_info ~init:(Ok []) ~f:(fun i acc (arg, _, _) ->
        let%bind acc in
        let place = Layout.place payload_layout [ Field i ] in
        let slot = Frame_layout.Builder.alloc ctx.builder place.layout in
        let%map compiled = lower_expr t ctx env arg ~tail:false in
        (place, slot, compiled) :: acc)
      >>| List.rev
    in
    Compiled.Expr.Construct_exn
      { name = ctor.name
      ; payload_layout
      ; args = Array.of_list compiled_args
      ; arg_tys = Array.of_list_map arg_info ~f:(fun (_, ty, _) -> ty)
      }
  | Construct (ctor, args) ->
    let%bind _, union_layout = layout_of_ty t ctx.subst expr.ty in
    let case = ctor.index in
    let write_plan = write_plan_opt union_layout ~case in
    let%map compiled_args =
      List.foldi args ~init:(Ok []) ~f:(fun j acc arg ->
        let%bind acc in
        let place = Layout.place union_layout [ Case case; Field j ] in
        let slot = Frame_layout.Builder.alloc ctx.builder place.layout in
        let%map compiled = lower_expr t ctx env arg ~tail:false in
        (place, slot, compiled) :: acc)
      >>| List.rev
    in
    Compiled.Expr.Construct
      { case; write_plan; args = Array.of_list compiled_args }
  | Poly_variant (tag, arg_opt) ->
    let%bind concrete_ty, union_layout = layout_of_ty t ctx.subst expr.ty in
    let%bind entries = poly_variant_entries_concrete t concrete_ty in
    let%bind case =
      match find_entry_index entries tag with
      | Some idx -> Ok idx
      | None ->
        Or_error.error_s
          [%message "Lower: poly variant tag not in row" (tag : string)]
    in
    let write_plan = write_plan_opt union_layout ~case in
    let%map args =
      match arg_opt with
      | None -> Ok [||]
      | Some arg ->
        let place = Layout.place union_layout [ Case case; Field 0 ] in
        let slot = Frame_layout.Builder.alloc ctx.builder place.layout in
        let%map compiled = lower_expr t ctx env arg ~tail:false in
        [| place, slot, compiled |]
    in
    Compiled.Expr.Construct { case; write_plan; args }
  | Deref ptr_expr ->
    let%bind _, content_layout = layout_of_ty t ctx.subst expr.ty in
    let ptr_slot = Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout in
    let%map ptr = lower_expr t ctx env ptr_expr ~tail:false in
    Compiled.Expr.Deref { ptr; ptr_slot; content_layout }
  | Store (target, value_expr) ->
    let%bind root, steps = place_path t ctx target in
    let%bind ptr =
      match root.desc with
      | Deref ptr -> lower_expr t ctx env ptr ~tail:false
      | Package_get_mut { pkg; index; slot_kinds; content_ty = _ } ->
        let%bind pkg_layout =
          package_fixed_layout_of_slot_kinds t ctx slot_kinds
        in
        let place = Layout.place pkg_layout [ Field index ] in
        let pkg_slot = Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout in
        let%map compiled_pkg = lower_expr t ctx env pkg ~tail:false in
        Compiled.Expr.Package_addr_ptr { pkg = compiled_pkg; pkg_slot; place }
      | _ ->
        Or_error.error_s
          [%message
            "Lower: store target is not a deref/field chain"
              (target : Typed.Expr.t)]
    in
    let%bind _, root_layout = layout_of_ty t ctx.subst root.ty in
    let place = Layout.place root_layout steps in
    let ptr_slot = Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout in
    let value_slot = Frame_layout.Builder.alloc ctx.builder place.layout in
    let%map value = lower_expr t ctx env value_expr ~tail:false in
    Compiled.Expr.Store { ptr; ptr_slot; place; value; value_slot }
  | Match { scrutinee; cases; exception_cases } ->
    let%bind scrutinee_ty, scrutinee_layout =
      layout_of_ty t ctx.subst scrutinee.ty
    in
    let scrutinee_slot =
      Frame_layout.Builder.alloc ctx.builder scrutinee_layout
    in
    let%bind compiled_scrutinee = lower_expr t ctx env scrutinee ~tail:false in
    let%bind compiled_cases =
      lower_match_cases
        t
        ctx
        env
        ~scrutinee_ty
        ~scrutinee_layout
        ~lower_body:(fun env body -> lower_expr t ctx env body ~tail)
        cases
    in
    let%map compiled_exn_cases =
      lower_match_cases
        t
        ctx
        env
        ~scrutinee_ty:Type.exn
        ~scrutinee_layout:Slot.ptr_layout
        ~lower_body:(fun env body -> lower_expr t ctx env body ~tail)
        exception_cases
    in
    Compiled.Expr.Match
      { scrutinee = compiled_scrutinee
      ; scrutinee_slot
      ; scrutinee_ty
      ; cases = compiled_cases
      ; exception_cases = compiled_exn_cases
      ; loc = expr.loc
      }
  | Quote { body; viewpoint } -> lower_quote t ctx env expr ~viewpoint body
  | Pack { slots; slot_kinds } ->
    let concrete_slot_kinds = concretize_slot_kinds t ctx slot_kinds in
    let%bind fixed_shape =
      Type_layout_util.package_fixed_shape t.runtime_types concrete_slot_kinds
    in
    let%bind fixed_layout = Layout.of_shape fixed_shape in
    let placement = placement_of_made_in_ctx t ctx expr.made.made in
    let trailing_shapes_rev = ref [] in
    let trailing_count = ref 0 in
    let add_trailing shape =
      let idx = !trailing_count in
      incr trailing_count;
      trailing_shapes_rev := shape :: !trailing_shapes_rev;
      idx
    in
    let%bind pairs =
      match List.zip slots concrete_slot_kinds with
      | Ok pairs -> Ok pairs
      | Unequal_lengths ->
        Or_error.error_s
          [%message
            "Lower: Pack slots and slot_kinds have different lengths"
              ~slots:(List.length slots : int)
              ~slot_kinds:(List.length concrete_slot_kinds : int)]
    in
    let%bind planned_slots =
      List.foldi
        pairs
        ~init:(Ok [])
        ~f:(fun i acc (slot, (sk : Type.Package_slot.t)) ->
          let%bind acc in
          let dst_place = Layout.place fixed_layout [ Field i ] in
          let%map plan =
            match slot, sk.kind with
            | Typed.Expr.Pack_slot.Val e, Type.Package_slot.Unsized_val _ ->
              let unwrapped = Typed.Expr.unwrap e in
              let repack_unsized =
                match unwrapped.desc with
                | Package_get { pkg; index = src_index; slot_kinds = src_kinds }
                  ->
                  (match List.nth src_kinds src_index with
                   | Some { kind = Unsized_val _; _ } ->
                     Some (pkg, src_index, src_kinds)
                   | Some { kind = Val _ | Mut _ | Unsized_mut _ | Exn; _ }
                   | None -> None)
                | _ -> None
              in
              (match repack_unsized with
               | Some (pkg, src_index, src_kinds) ->
                 let%bind src_pkg_layout =
                   package_fixed_layout_of_slot_kinds t ctx src_kinds
                 in
                 let src_place =
                   Layout.place src_pkg_layout [ Field src_index ]
                 in
                 let pkg_slot =
                   Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout
                 in
                 let%map compiled_pkg = lower_expr t ctx env pkg ~tail:false in
                 let fallback_ty =
                   Mono_type.Subst.concretize
                     ctx.subst
                     ~fresh_id:(fresh_id t)
                     e.ty
                 in
                 `Fixed
                   ( Compiled.Expr.Unsized_val_pkg_slot
                       { pkg = compiled_pkg; pkg_slot; place = src_place }
                   , Compiled.Expr.Meta_unsized_val_pkg_slot
                       { ptr_place = dst_place
                       ; pkg_slot
                       ; src_index
                       ; ty = fallback_ty
                       } )
               | None ->
                 let concrete_ty =
                   Mono_type.Subst.concretize
                     ctx.subst
                     ~fresh_id:(fresh_id t)
                     e.ty
                 in
                 let%bind trail_shape = shape_of_concrete_ty t concrete_ty in
                 let%bind trail_layout = Layout.of_shape trail_shape in
                 let trail_idx = add_trailing trail_shape in
                 let temp_slot =
                   Frame_layout.Builder.alloc ctx.builder trail_layout
                 in
                 let%map compiled = lower_expr t ctx env e ~tail:false in
                 `Trail_val
                   (compiled, temp_slot, trail_idx, dst_place, concrete_ty))
            | Typed.Expr.Pack_slot.Val e, _ ->
              let temp_slot =
                Frame_layout.Builder.alloc ctx.builder dst_place.layout
              in
              let%map compiled = lower_expr t ctx env e ~tail:false in
              let concrete_ty =
                Mono_type.Subst.concretize ctx.subst ~fresh_id:(fresh_id t) e.ty
              in
              let from_pkg_slot =
                match compiled, (Typed.Expr.unwrap e).desc with
                | ( Compiled.Expr.Package_get { pkg_slot; _ }
                  , Typed.Expr.Desc.Package_get { index = src_index; _ } ) ->
                  Some (pkg_slot, src_index)
                | _ -> None
              in
              `Fixed
                ( Compiled.Expr.Val { expr = compiled; slot = temp_slot }
                , Compiled.Expr.Meta_val
                    { place = dst_place; ty = concrete_ty; from_pkg_slot } )
            | Mut (Local ident), Unsized_mut _ ->
              (match find_binding t env ident with
               | Some (Local { slot; cell = Value; ty }) ->
                 let%map trail_shape = shape_of_concrete_ty t ty in
                 let trail_idx = add_trailing trail_shape in
                 `Trail_mut (slot, trail_idx, dst_place, ty)
               | Some (Local { slot; cell = Mut_cell; ty }) ->
                 Ok
                   (`Fixed
                     ( Compiled.Expr.Mut_local slot
                     , Compiled.Expr.Meta_mut_ptr
                         { ptr_place = dst_place; ty; from_pkg_slot = None } ))
               | Some (Capture { place; cell = Mut_cell; ty }) ->
                 Ok
                   (`Fixed
                     ( Compiled.Expr.Mut_capture place
                     , Compiled.Expr.Meta_mut_ptr
                         { ptr_place = dst_place; ty; from_pkg_slot = None } ))
               | _ ->
                 Or_error.error_s
                   [%message
                     "Lower: Pack Unsized_mut (Local) unexpected binding"
                       (ident : Typed.Ident.t)])
            | Mut (Local ident), _ ->
              (match find_binding t env ident with
               | Some (Local { slot; cell = Mut_cell; ty }) ->
                 Ok
                   (`Fixed
                     ( Compiled.Expr.Mut_local slot
                     , Compiled.Expr.Meta_mut_ptr
                         { ptr_place = dst_place; ty; from_pkg_slot = None } ))
               | Some (Capture { place; cell = Mut_cell; ty }) ->
                 Ok
                   (`Fixed
                     ( Compiled.Expr.Mut_capture place
                     , Compiled.Expr.Meta_mut_ptr
                         { ptr_place = dst_place; ty; from_pkg_slot = None } ))
               | _ ->
                 Or_error.error_s
                   [%message
                     "Lower: Pack Mut (Local) not in a cell"
                       (ident : Typed.Ident.t)])
            | Mut (Toplevel tid), _ ->
              (match Hashtbl.find t.toplevels tid with
               | Some top ->
                 let%map global =
                   specialize_toplevel_global
                     t
                     ~parent_subst:ctx.subst
                     top
                     ~instance_ty:None
                 in
                 let top_ty =
                   Mono_type.Subst.concretize
                     ctx.subst
                     ~fresh_id:(fresh_id t)
                     top.scheme
                 in
                 `Fixed
                   ( Compiled.Expr.Mut_global { global; loc = expr.loc }
                   , Compiled.Expr.Meta_mut_ptr
                       { ptr_place = dst_place
                       ; ty = top_ty
                       ; from_pkg_slot = None
                       } )
               | None ->
                 Or_error.error_s
                   [%message
                     "Lower: Pack Mut (Toplevel) unknown toplevel"
                       (tid : Typed.Toplevel_ident.t)])
            | ( Mut
                  (Package_slot
                    { pkg
                    ; index = src_index
                    ; slot_kinds = src_kinds
                    ; content_ty
                    })
              , _ ) ->
              let%bind src_pkg_layout =
                package_fixed_layout_of_slot_kinds t ctx src_kinds
              in
              let src_place = Layout.place src_pkg_layout [ Field src_index ] in
              let pkg_slot =
                Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout
              in
              let%map compiled_pkg = lower_expr t ctx env pkg ~tail:false in
              let fallback_ty =
                Mono_type.Subst.concretize
                  ctx.subst
                  ~fresh_id:(fresh_id t)
                  content_ty
              in
              `Fixed
                ( Compiled.Expr.Mut_pkg_slot
                    { pkg = compiled_pkg; pkg_slot; place = src_place }
                , Compiled.Expr.Meta_mut_ptr
                    { ptr_place = dst_place
                    ; ty = fallback_ty
                    ; from_pkg_slot = Some (pkg_slot, src_index)
                    } )
            | Exn (Static cn), _ ->
              Ok
                (`Fixed
                  ( Compiled.Expr.Exn_static cn
                  , Compiled.Expr.Meta_exn { place = dst_place } ))
            | Exn (Local vr), _ ->
              let tag_expr : Typed.Expr.t =
                { desc = Var (vr, [])
                ; ty = Type.exn_tag
                ; loc = expr.loc
                ; made = Typed.Expr.Made.none
                }
              in
              let slot =
                Frame_layout.Builder.alloc ctx.builder Slot.i64_layout
              in
              let%map compiled = lower_var t ctx env tag_expr ~tail:false vr in
              `Fixed
                ( Compiled.Expr.Exn_tag_expr { expr = compiled; slot }
                , Compiled.Expr.Meta_exn { place = dst_place } )
            | Exn (Package_slot { pkg; index; slot_kinds = src_kinds }), _ ->
              let%bind src_pkg_layout =
                package_fixed_layout_of_slot_kinds t ctx src_kinds
              in
              let src_place = Layout.place src_pkg_layout [ Field index ] in
              let pkg_slot =
                Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout
              in
              let%map compiled_pkg = lower_expr t ctx env pkg ~tail:false in
              `Fixed
                ( Compiled.Expr.Exn_pkg_slot
                    { pkg = compiled_pkg; pkg_slot; place = src_place }
                , Compiled.Expr.Meta_exn { place = dst_place } )
          in
          (dst_place, plan) :: acc)
      >>| List.rev
    in
    let trailing_shapes = List.rev !trailing_shapes_rev in
    let%map pkg_layout =
      Type_layout_util.package_concrete_layout ~fixed_shape ~trailing_shapes
    in
    let compiled_slots, meta_slots =
      List.map planned_slots ~f:(fun (dst_place, plan) ->
        match plan with
        | `Fixed (slot_op, meta_slot) -> (dst_place, slot_op), meta_slot
        | `Trail_val (compiled, temp_slot, trail_idx, ptr_place, concrete_ty) ->
          let trail_place = Layout.place pkg_layout [ Field (1 + trail_idx) ] in
          let trail_addr_offset =
            Layout.address_offset pkg_layout [ Field (1 + trail_idx) ]
          in
          ( ( dst_place
            , Compiled.Expr.Unsized_val_inline
                { expr = compiled
                ; slot = temp_slot
                ; trail_place
                ; trail_addr_offset
                } )
          , Compiled.Expr.Meta_unsized_val_inline
              { ptr_place; trail_place; trail_addr_offset; ty = concrete_ty } )
        | `Trail_mut (slot, trail_idx, ptr_place, concrete_ty) ->
          let trail_place = Layout.place pkg_layout [ Field (1 + trail_idx) ] in
          let trail_addr_offset =
            Layout.address_offset pkg_layout [ Field (1 + trail_idx) ]
          in
          ( ( dst_place
            , Compiled.Expr.Mut_local_inline
                { slot; trail_place; trail_addr_offset } )
          , Compiled.Expr.Meta_mut_inline
              { ptr_place; trail_place; trail_addr_offset; ty = concrete_ty } ))
      |> List.unzip
    in
    Compiled.Expr.Pack
      { placement
      ; pkg_layout
      ; slots = Array.of_list compiled_slots
      ; meta = { layout = pkg_layout; slots = Array.of_list meta_slots }
      }
  | Package_get { pkg; index; slot_kinds } ->
    let%bind pkg_layout = package_fixed_layout_of_slot_kinds t ctx slot_kinds in
    let place = Layout.place pkg_layout [ Field index ] in
    let pkg_slot = Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout in
    let%bind compiled_pkg = lower_expr t ctx env pkg ~tail:false in
    (match List.nth slot_kinds index with
     | Some { kind = Unsized_val _; _ } ->
       let%map _, content_layout = layout_of_ty t ctx.subst expr.ty in
       Compiled.Expr.Package_get_mut
         { pkg = compiled_pkg; pkg_slot; place; content_layout }
     | _ ->
       Ok (Compiled.Expr.Package_get { pkg = compiled_pkg; pkg_slot; place }))
  | Package_get_mut { pkg; index; slot_kinds; content_ty } ->
    let%bind pkg_layout = package_fixed_layout_of_slot_kinds t ctx slot_kinds in
    let place = Layout.place pkg_layout [ Field index ] in
    let%bind _, content_layout = layout_of_ty t ctx.subst content_ty in
    let pkg_slot = Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout in
    let%map compiled_pkg = lower_expr t ctx env pkg ~tail:false in
    Compiled.Expr.Package_get_mut
      { pkg = compiled_pkg; pkg_slot; place; content_layout }
  | Package_set_mut { pkg; index; slot_kinds; content_ty; value } ->
    let%bind pkg_layout = package_fixed_layout_of_slot_kinds t ctx slot_kinds in
    let place = Layout.place pkg_layout [ Field index ] in
    let%bind _, content_layout = layout_of_ty t ctx.subst content_ty in
    let pkg_slot = Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout in
    let value_slot = Frame_layout.Builder.alloc ctx.builder content_layout in
    let%bind compiled_pkg = lower_expr t ctx env pkg ~tail:false in
    let%map compiled_val = lower_expr t ctx env value ~tail:false in
    Compiled.Expr.Package_set_mut
      { pkg = compiled_pkg
      ; pkg_slot
      ; place
      ; content_layout
      ; value = compiled_val
      ; value_slot
      }
  | Package_addr { pkg; index; slot_kinds; content_ty = _ } ->
    let%bind pkg_layout = package_fixed_layout_of_slot_kinds t ctx slot_kinds in
    let pkg_slot = Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout in
    let%bind compiled_pkg = lower_expr t ctx env pkg ~tail:false in
    (match List.nth slot_kinds index with
     | Some { kind = Val _; _ } ->
       let offset = Layout.address_offset pkg_layout [ Field index ] in
       Ok
         (Compiled.Expr.Package_addr_inline
            { pkg = compiled_pkg; pkg_slot; offset })
     | Some { kind = Unsized_val _ | Mut _ | Unsized_mut _; _ } ->
       let place = Layout.place pkg_layout [ Field index ] in
       Ok
         (Compiled.Expr.Package_addr_ptr { pkg = compiled_pkg; pkg_slot; place })
     | Some { kind = Exn; _ } | None ->
       Or_error.error_s
         [%message "Lower: Package_addr on invalid slot" (index : int)])
  | Package_addr_mut { pkg; index; slot_kinds; content_ty = _ } ->
    let%bind pkg_layout = package_fixed_layout_of_slot_kinds t ctx slot_kinds in
    let place = Layout.place pkg_layout [ Field index ] in
    let pkg_slot = Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout in
    let%map compiled_pkg = lower_expr t ctx env pkg ~tail:false in
    Compiled.Expr.Package_addr_ptr { pkg = compiled_pkg; pkg_slot; place }
  | Fresh_exn { name } -> Ok (Compiled.Expr.Fresh_exn { name })
  | Dynamic_exn_construct { source; modalities = _; args } ->
    let%bind compiled_source =
      match source with
      | Static cn -> Ok (Compiled.Expr.Static cn)
      | Local vr ->
        let tag_expr : Typed.Expr.t =
          { desc = Var (vr, [])
          ; ty = Type.exn_tag
          ; loc = expr.loc
          ; made = Typed.Expr.Made.none
          }
        in
        let slot = Frame_layout.Builder.alloc ctx.builder Slot.i64_layout in
        let%map compiled = lower_var t ctx env tag_expr ~tail:false vr in
        Compiled.Expr.Tag_expr { expr = compiled; slot }
      | Package_slot { pkg; index; slot_kinds } ->
        let%bind pkg_layout =
          package_fixed_layout_of_slot_kinds t ctx slot_kinds
        in
        let place = Layout.place pkg_layout [ Field index ] in
        let pkg_slot = Frame_layout.Builder.alloc ctx.builder Slot.ptr_layout in
        let%map compiled_pkg = lower_expr t ctx env pkg ~tail:false in
        Compiled.Expr.Pkg_slot { pkg = compiled_pkg; pkg_slot; place }
    in
    let%bind arg_info =
      List.fold_result args ~init:[] ~f:(fun acc (arg : Typed.Expr.t) ->
        let arg_ty =
          Mono_type.Subst.concretize ctx.subst ~fresh_id:(fresh_id t) arg.ty
        in
        let%map shape = shape_of_concrete_ty t arg_ty in
        (arg, arg_ty, shape) :: acc)
      >>| List.rev
    in
    let payload_shape =
      Shape.Struct
        { repr = Default; fields = List.map arg_info ~f:(fun (_, _, s) -> s) }
    in
    let%bind payload_layout = Layout.of_shape payload_shape in
    let%map compiled_args =
      List.foldi arg_info ~init:(Ok []) ~f:(fun i acc (arg, _, _) ->
        let%bind acc in
        let arg_place = Layout.place payload_layout [ Field i ] in
        let slot = Frame_layout.Builder.alloc ctx.builder arg_place.layout in
        let%map compiled = lower_expr t ctx env arg ~tail:false in
        (arg_place, slot, compiled) :: acc)
      >>| List.rev
    in
    Compiled.Expr.Dynamic_exn_construct
      { source = compiled_source
      ; payload_layout
      ; args = Array.of_list compiled_args
      ; arg_tys = Array.of_list_map arg_info ~f:(fun (_, ty, _) -> ty)
      }
  | Type ty -> Ok (Compiled.Expr.Type_val ty)
  | Expect expected -> Ok (Compiled.Expr.Expect expected)
  | External { symbol; kind } ->
    Ok (Compiled.Expr.External_val { symbol; kind; loc = expr.loc })
  | Coroutine { id; arg; body; unboxed_closure; reached; instances; held; _ } ->
    lower_coroutine
      t
      ctx
      env
      expr
      ~id
      ~arg
      ~body
      ~reached
      ~instances:(Typed.Expr.Instance_slot.held_idents_exn instances held)
      ~unboxed_closure
  | Coroutine_frame { op; frame; captures; live } ->
    lower_coroutine_frame t ctx env expr ~op ~frame ~captures ~live
  | Yield _ | Yield_from _ ->
    Or_error.error_s
      [%message
        "Lower: a yield outside its coroutine's suspension plan"
          ~loc:(expr.loc : Loc.t)]
  | Error _ | Splice _ -> Ok (Compiled.Expr.Error expr.loc)
;;

let specialize_toplevel t ~ident ?ty () =
  with_transaction t ~f:(fun () ->
    match Hashtbl.find t.toplevels ident with
    | None ->
      Or_error.error_s
        [%message
          "Lower.specialize_toplevel: unknown toplevel"
            (ident : Typed.Toplevel_ident.t)]
    | Some top ->
      specialize_toplevel_global
        t
        ~parent_subst:Mono_type.Subst.empty
        top
        ~instance_ty:ty)
;;

let compile_expr
  t
  ?run_owner
  ?(bindings = [])
  ?(poly_bindings = [])
  ?(level = 0)
  ?viewpoint
  (expr : Typed.Expr.t)
  =
  let saved = t.run_owner in
  t.run_owner
  <- Option.map run_owner ~f:(fun owner ->
       ( owner
       , Hashtbl.find_or_add t.owned (Run_owner.id owner) ~default:Added.create
       ));
  Exn.protect
    ~finally:(fun () -> t.run_owner <- saved)
    ~f:(fun () ->
      with_transaction t ~f:(fun () ->
        add_literals t ~level ~viewpoint expr;
        let builder = Frame_layout.Builder.create ~with_owner:false () in
        let%bind bound_pairs =
          List.fold_result bindings ~init:[] ~f:(fun acc (ident, ty) ->
            let%map concrete_ty, layout =
              layout_of_ty t Mono_type.Subst.empty ty
            in
            let slot = Frame_layout.Builder.alloc builder layout in
            (ident, slot, concrete_ty) :: acc)
          >>| List.rev
        in
        let env =
          List.fold
            poly_bindings
            ~init:Typed.Ident.Map.empty
            ~f:
              (fun
                env
                ({ ident
                 ; kind
                 ; scheme
                 ; mode
                 ; owner
                 ; viewpoint
                 ; parent_subst
                 ; parent_default_poly
                 ; sub_captures
                 } :
                  Poly_binding.t)
              ->
              let binding : Binding.t =
                match kind with
                | Fn { self; params; body; partials; made } ->
                  Captured_poly_fn
                    { memo_ident = ident
                    ; self
                    ; params
                    ; body
                    ; partials
                    ; made
                    ; scheme
                    ; mode
                    ; owner
                    ; viewpoint
                    ; parent_subst
                    ; parent_default_poly
                    ; sub_captures
                    ; scope_id = alloc_scope_id t
                    }
                | Value { body } ->
                  Captured_poly_value
                    { memo_ident = ident
                    ; body
                    ; scheme
                    ; mode
                    ; owner
                    ; viewpoint
                    ; parent_subst
                    ; parent_default_poly
                    ; sub_captures
                    ; evaluating = false
                    }
              in
              Map.set env ~key:ident ~data:binding)
        in
        let local_uses =
          Local_uses.analyze
            ~env
            ~params:(List.map bound_pairs ~f:(fun (ident, _, _) -> ident))
            ~self:None
            [ expr ]
        in
        let env, bound_cells =
          List.fold
            bound_pairs
            ~init:(env, [])
            ~f:(fun (env, cells) (ident, slot, ty) ->
              if Local_uses.is_addressed local_uses ident
              then (
                let cell_slot =
                  Frame_layout.Builder.alloc builder Slot.ptr_layout
                in
                let value_slot =
                  Frame_layout.Builder.alloc builder slot.layout
                in
                let env =
                  Map.set
                    env
                    ~key:ident
                    ~data:
                      (Binding.Local { slot; cell = Imm_cell cell_slot; ty })
                in
                env, (cell_slot, value_slot, slot.layout, ty, slot) :: cells)
              else (
                let env =
                  Map.set
                    env
                    ~key:ident
                    ~data:(Binding.Local { slot; cell = Value; ty })
                in
                env, cells))
        in
        let ctx : Frame_ctx.t =
          { builder
          ; subst = Mono_type.Subst.empty_global
          ; owner = None
          ; scope_id = alloc_scope_id t
          ; region_id = alloc_region_id t
          ; cross_region_inline = false
          ; instance = Root
          ; level
          ; viewpoint
          ; local_uses
          ; default_poly = false
          }
        in
        let%bind body = lower_expr t ctx env expr ~tail:false in
        let body =
          List.fold
            bound_cells
            ~init:body
            ~f:
              (fun
                in_ (cell_slot, value_slot, content_layout, content_ty, slot) ->
              Compiled.Expr.Let_mut_cell
                { slot = cell_slot
                ; value_slot
                ; content_layout
                ; content_ty
                ; placement = Compiled.Placement.Region
                ; body = Compiled.Expr.Local slot
                ; in_
                })
        in
        let%map result_ty, result_layout =
          match expr.desc with
          | Error _ -> Ok (Type.unit, Slot.unit_layout)
          | _ -> layout_of_ty t Mono_type.Subst.empty expr.ty
        in
        let frame = Frame_layout.Builder.finalize builder in
        { Compiled.Expr_unit.bindings =
            Array.of_list_map bound_pairs ~f:(fun (ident, slot, _) ->
              ident, slot)
        ; frame
        ; body
        ; result_layout
        ; result_ty
        }))
;;

let fn t id = Hashtbl.find_exn t.fns id
let global t id = Hashtbl.find_exn t.globals id

let fns t =
  Hashtbl.to_alist t.fns
  |> List.sort ~compare:(fun (a, _) (b, _) -> Compiled.Fn_id.compare a b)
  |> List.map ~f:snd
;;

let globals t =
  Hashtbl.to_alist t.globals
  |> List.sort ~compare:(fun (a, _) (b, _) -> Compiled.Global_id.compare a b)
  |> List.map ~f:snd
;;

let exported_toplevels t = Queue.to_list t.exported_toplevels
let mem_toplevel t ident = Hashtbl.mem t.toplevels ident
let collect t = Observes_modes.Memo.clean t.observes_memo

let table_sizes t =
  [ "sites", Hashtbl.length t.sites
  ; "owner_sides", Hashtbl.length t.owner_sides
  ; "persistent", Hashtbl.length t.persistent
  ; "fn_memo", Hashtbl.length t.fn_memo
  ; "global_memo", Hashtbl.length t.global_memo
  ; "fns", Hashtbl.length t.fns
  ; "globals", Hashtbl.length t.globals
  ; "layout_cache", Hashtbl.length t.layout_cache
  ; "shape_cache", Hashtbl.length t.shape_cache
  ]
;;
