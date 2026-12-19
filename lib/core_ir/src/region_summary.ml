open! Import

type t =
  { uses_caller_region : bool Compiled.Fn_id.Table.t
  ; needs_region : bool Compiled.Fn_id.Table.t
  }

let placement_is_caller = function
  | Compiled.Placement.Caller_region -> true
  | Heap | Region -> false
;;

let placement_is_region = function
  | Compiled.Placement.Region -> true
  | Heap | Caller_region -> false
;;

let scan_expr ?(has_env_ptrs = false) (expr : Compiled.Expr.t) =
  let direct_caller_region = ref false in
  let direct_needs_region = ref false in
  let tail_callees = Compiled.Fn_id.Hash_set.create () in
  let non_tail_callees = Compiled.Fn_id.Hash_set.create () in
  let note_placement ~region_depth ~exited_fn_region placement =
    if placement_is_region placement || placement_is_caller placement
    then
      if region_depth = 0
      then
        if exited_fn_region
        then direct_caller_region := true
        else direct_needs_region := true
  in
  let rec go ~region_depth ~exited_fn_region (e : Compiled.Expr.t) =
    match e with
    | Lit _
    | Local _
    | Capture _
    | Global _
    | Free_var _
    | Prim_val _
    | Intrinsic_val _
    | External_val _
    | Type_val _
    | Expect _
    | Error _ -> ()
    | Self_closure ->
      if has_env_ptrs
      then (
        direct_caller_region := true;
        direct_needs_region := true)
    | Make_closure { placement; captures; env_layout; _ } ->
      note_placement ~region_depth ~exited_fn_region placement;
      let may_detach =
        (not (Array.is_empty captures))
        && (Layout.has_ptrs env_layout
            || (has_env_ptrs
                && Array.exists captures ~f:(fun cap ->
                  match cap.src with
                  | Self_closure -> true
                  | Local _ | Outer_capture _ -> false)))
      in
      if may_detach
      then (
        direct_caller_region := true;
        direct_needs_region := true)
    | Call_direct { fn; args; tail; _ } ->
      Array.iter args ~f:(go ~region_depth ~exited_fn_region);
      if region_depth = 0
      then
        if tail || exited_fn_region
        then Hash_set.add tail_callees fn
        else Hash_set.add non_tail_callees fn
    | Call_indirect { fn; arg; tail; _ } ->
      go ~region_depth ~exited_fn_region fn;
      go ~region_depth ~exited_fn_region arg;
      if region_depth = 0
      then
        if tail || exited_fn_region
        then direct_caller_region := true
        else direct_needs_region := true
    | Prim_op { args; _ } | Prim_call { args; _ } | External_call { args; _ } ->
      Array.iter args ~f:(go ~region_depth ~exited_fn_region)
    | Prim_partial { args; placement; _ }
    | Intrinsic_call { args; placement; _ }
    | Intrinsic_partial { args; placement; _ } ->
      note_placement ~region_depth ~exited_fn_region placement;
      Array.iter args ~f:(go ~region_depth ~exited_fn_region)
    | Ptr_make { value; placement; _ } | Box_make { value; placement; _ } ->
      note_placement ~region_depth ~exited_fn_region placement;
      go ~region_depth ~exited_fn_region value
    | Tuple items | Record items ->
      Array.iter items ~f:(fun (_, sub) ->
        go ~region_depth ~exited_fn_region sub)
    | Array { items; placement; _ } ->
      note_placement ~region_depth ~exited_fn_region placement;
      Array.iter items ~f:(go ~region_depth ~exited_fn_region)
    | Array_index { arr; idx; _ } ->
      go ~region_depth ~exited_fn_region arr;
      go ~region_depth ~exited_fn_region idx
    | Element_addr { arr; idx; _ } ->
      go ~region_depth ~exited_fn_region arr;
      go ~region_depth ~exited_fn_region idx
    | Interior { base; _ } -> go ~region_depth ~exited_fn_region base
    | Interior_at { base; offset; _ } ->
      go ~region_depth ~exited_fn_region base;
      go ~region_depth ~exited_fn_region offset
    | Array_index_set { arr; idx; value; _ } ->
      go ~region_depth ~exited_fn_region arr;
      go ~region_depth ~exited_fn_region idx;
      go ~region_depth ~exited_fn_region value
    | Record_update { base; updates; _ } ->
      go ~region_depth ~exited_fn_region base;
      Array.iter updates ~f:(fun (_, sub) ->
        go ~region_depth ~exited_fn_region sub)
    | Poly_extend { added; base; _ } ->
      Array.iter added ~f:(fun (_, _, sub) ->
        go ~region_depth ~exited_fn_region sub);
      go ~region_depth ~exited_fn_region base
    | Poly_restrict { base; _ } | Field { expr = base; _ } ->
      go ~region_depth ~exited_fn_region base
    | Construct { args; _ } | Construct_exn { args; _ } ->
      Array.iter args ~f:(fun (_, _, sub) ->
        go ~region_depth ~exited_fn_region sub)
    | Deref { ptr; _ } -> go ~region_depth ~exited_fn_region ptr
    | Store { ptr; value; _ } ->
      go ~region_depth ~exited_fn_region ptr;
      go ~region_depth ~exited_fn_region value
    | Let { body; in_; _ } | Let_mut { body; in_; _ } ->
      go ~region_depth ~exited_fn_region body;
      go ~region_depth ~exited_fn_region in_
    | Empty_cell _ -> ()
    | Let_mut_cell { body; in_; placement; _ } ->
      note_placement ~region_depth ~exited_fn_region placement;
      go ~region_depth ~exited_fn_region body;
      go ~region_depth ~exited_fn_region in_
    | Assign_local { value; _ } | Assign_global { value; _ } ->
      go ~region_depth ~exited_fn_region value
    | Seq { first; second; _ } ->
      go ~region_depth ~exited_fn_region first;
      go ~region_depth ~exited_fn_region second
    | Region { body; _ } ->
      go ~region_depth:(region_depth + 1) ~exited_fn_region body
    | Exclave inner ->
      if region_depth = 0
      then (
        direct_caller_region := true;
        direct_needs_region := true;
        go ~region_depth:0 ~exited_fn_region:true inner)
      else if region_depth = 1
      then (
        if exited_fn_region
        then direct_caller_region := true
        else direct_needs_region := true;
        go ~region_depth:0 ~exited_fn_region inner)
      else go ~region_depth:(region_depth - 1) ~exited_fn_region inner
    | Machine { entry; blocks } ->
      go ~region_depth ~exited_fn_region entry;
      Array.iter blocks ~f:(go ~region_depth ~exited_fn_region)
    | Goto _ -> ()
    | Match { scrutinee; cases; exception_cases; _ } ->
      go ~region_depth ~exited_fn_region scrutinee;
      Array.iter cases ~f:(fun (c : Compiled.Match_case.t) ->
        go ~region_depth ~exited_fn_region c.body);
      Array.iter exception_cases ~f:(fun (c : Compiled.Match_case.t) ->
        go ~region_depth ~exited_fn_region c.body)
    | Quote { splices; _ } ->
      Array.iter splices ~f:(fun (sub, _, _) ->
        go ~region_depth ~exited_fn_region sub)
    | Pack { placement; pkg_layout; slots; meta = _ } ->
      note_placement ~region_depth ~exited_fn_region placement;
      if region_depth = 0 && Layout.has_ptrs pkg_layout
      then
        if exited_fn_region
        then direct_caller_region := true
        else direct_needs_region := true;
      Array.iter slots ~f:(fun (_, slot_op) ->
        match slot_op with
        | Val { expr; _ }
        | Unsized_val_inline { expr; _ }
        | Exn_tag_expr { expr; _ } -> go ~region_depth ~exited_fn_region expr
        | Unsized_val_pkg_slot { pkg; _ }
        | Mut_pkg_slot { pkg; _ }
        | Exn_pkg_slot { pkg; _ } -> go ~region_depth ~exited_fn_region pkg
        | Mut_local _
        | Mut_local_inline _
        | Mut_capture _
        | Mut_global _
        | Exn_static _ -> ())
    | Package_get { pkg; _ }
    | Package_get_mut { pkg; _ }
    | Package_addr_inline { pkg; _ }
    | Package_addr_ptr { pkg; _ } -> go ~region_depth ~exited_fn_region pkg
    | Package_set_mut { pkg; value; _ } ->
      go ~region_depth ~exited_fn_region pkg;
      go ~region_depth ~exited_fn_region value
    | Fresh_exn _ -> ()
    | Dynamic_exn_construct { source; args; _ } ->
      (match source with
       | Static _ -> ()
       | Tag_expr { expr; _ } -> go ~region_depth ~exited_fn_region expr
       | Pkg_slot { pkg; _ } -> go ~region_depth ~exited_fn_region pkg);
      Array.iter args ~f:(fun (_, _, sub) ->
        go ~region_depth ~exited_fn_region sub)
  in
  go ~region_depth:0 ~exited_fn_region:false expr;
  ( !direct_caller_region
  , !direct_needs_region
  , Hash_set.to_list tail_callees
  , Hash_set.to_list non_tail_callees )
;;

let create () =
  { uses_caller_region = Compiled.Fn_id.Table.create ()
  ; needs_region = Compiled.Fn_id.Table.create ()
  }
;;

(* Adds [fns], whose callees are in [t] or [fns] (raises otherwise): what is in
   [t] calls nothing of [fns], so its summaries stay as they are. *)
let extend { uses_caller_region; needs_region } (fns : Compiled.Fn.t list) =
  let scanned =
    List.map fns ~f:(fun fn ->
      let has_env_ptrs = Layout.has_ptrs fn.env_layout in
      let cr, nr, tail_callees, non_tail_callees =
        scan_expr ~has_env_ptrs fn.body
      in
      Hashtbl.set uses_caller_region ~key:fn.id ~data:cr;
      Hashtbl.set needs_region ~key:fn.id ~data:nr;
      fn.id, tail_callees, non_tail_callees)
  in
  let callee_uses_caller_region callee =
    match Hashtbl.find uses_caller_region callee with
    | Some uses -> uses
    | None ->
      raise_s
        [%message
          "Region_summary.extend: a callee neither summarised nor added"
            (callee : Compiled.Fn_id.t)]
  in
  List.iter scanned ~f:(fun (_, tail_callees, non_tail_callees) ->
    List.iter (tail_callees @ non_tail_callees) ~f:(fun callee ->
      ignore (callee_uses_caller_region callee : bool)));
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter scanned ~f:(fun (id, tail_callees, non_tail_callees) ->
      if not (Hashtbl.find_exn uses_caller_region id)
      then
        if List.exists tail_callees ~f:(fun c -> callee_uses_caller_region c)
        then (
          Hashtbl.set uses_caller_region ~key:id ~data:true;
          changed := true);
      if not (Hashtbl.find_exn needs_region id)
      then
        if List.exists non_tail_callees ~f:(fun c ->
             callee_uses_caller_region c)
        then (
          Hashtbl.set needs_region ~key:id ~data:true;
          changed := true))
  done
;;

let compute fns =
  let t = create () in
  extend t fns;
  t
;;

let remove t id =
  Hashtbl.remove t.uses_caller_region id;
  Hashtbl.remove t.needs_region id
;;

let find table ~what id =
  match Hashtbl.find table id with
  | Some b -> b
  | None ->
    raise_s
      [%message
        "Region_summary: a function not summarised" what (id : Compiled.Fn_id.t)]
;;

let uses_caller_region t id =
  find t.uses_caller_region ~what:"uses_caller_region" id
;;

let needs_region t id = find t.needs_region ~what:"needs_region" id

let body_needs_region t body =
  let direct_caller_region, direct_needs_region, tail_callees, non_tail_callees =
    scan_expr body
  in
  direct_caller_region
  || direct_needs_region
  || List.exists (tail_callees @ non_tail_callees) ~f:(uses_caller_region t)
;;
