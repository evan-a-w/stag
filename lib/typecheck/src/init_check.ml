open! Import

(* Calls [f] on each use of a variable that evaluating [expr] (at [depth] quotes
   in) may need: not those in a function it only builds, nor in the code a quote
   builds (but those in the splices that run while it does). [built] is whether
   [expr]'s value is only built by what encloses it, rather than maybe called
   (or otherwise looked into): [f ~called:false] uses only need the variable's
   value. A splice's implicit providers are not uses: whether its code uses one
   at all, let alone while the provider's value is computed, is only known of
   the expansion, which is checked in turn. Explicit substitutions are, though
   the code may not read them. Returns the locals it may call (or look into). *)
let rec pattern_reads_cell (pat : Typed.Pattern.t) =
  match pat.desc with
  | Deref _ | Array _ -> true
  | Any | Var _ | Lit _ -> false
  | Tuple ps | Construct (_, ps) | Error ps ->
    List.exists ps ~f:pattern_reads_cell
  | Record fields -> List.exists fields ~f:(fun (_, p) -> pattern_reads_cell p)
  | Poly_variant (_, p) -> Option.exists p ~f:pattern_reads_cell
  | Poly_record { fields; rest = _ } ->
    List.exists fields ~f:(fun (_, p) -> pattern_reads_cell p)
  | Dynamic_exception { args; _ } -> List.exists args ~f:pattern_reads_cell
  | Or (a, b) -> pattern_reads_cell a || pattern_reads_cell b
;;

let rec eager_uses
  ?(can_run = false)
  ?(in_run_quote = false)
  ?(on_intrinsic = fun _ ~called:_ -> ())
  ?(on_indirect_read = fun ~called:_ -> ())
  (expr : Typed.Expr.t)
  ~depth
  ~built
  ~f
  : Typed.Ident.Set.t
  =
  let go = eager_uses ~can_run ~on_intrinsic ~on_indirect_read ~f in
  let all ~built exprs =
    Typed.Ident.Set.union_list
      (List.map exprs ~f:(go ~depth ~in_run_quote ~built))
  in
  let active = depth = 0 || (depth > 0 && in_run_quote) in
  let use ~built (binder : Typed.Binder.t) =
    match binder with
    | _ when not active -> Typed.Ident.Set.empty
    | Toplevel _ ->
      f binder ~called:(not built) expr.loc;
      Typed.Ident.Set.empty
    | Local ident ->
      f binder ~called:(not built) expr.loc;
      if built then Typed.Ident.Set.empty else Typed.Ident.Set.singleton ident
  in
  match expr.desc with
  | Var ((Bound binder | Persistent binder), _) -> use ~built binder
  | Var (By_symbol ident, _) -> use ~built (Toplevel ident)
  | Var (Intrinsic intrinsic, _) ->
    if active then on_intrinsic intrinsic ~called:(not built);
    Typed.Ident.Set.empty
  | Assign ((Bound binder | Persistent binder), _, value) ->
    Set.union
      (use ~built:true binder)
      (go value ~depth ~in_run_quote ~built:false)
  | Assign (By_symbol ident, _, value) ->
    Set.union
      (use ~built:true (Toplevel ident))
      (go value ~depth ~in_run_quote ~built:false)
  | Quote { body; viewpoint = _ } ->
    let in_run_quote = in_run_quote || (depth = 0 && can_run && not built) in
    go body ~depth:(depth + 1) ~in_run_quote ~built:false
  | In_viewpoint { expr; _ } -> go expr ~depth ~in_run_quote ~built
  | Splice { code; subs } ->
    let code_depth = depth - 1 in
    let code_in_run_quote = if code_depth <= 0 then false else in_run_quote in
    Set.union
      (go code ~depth:code_depth ~in_run_quote:code_in_run_quote ~built:false)
      (match subs with
       | Explicit subs -> all ~built:false (List.map subs ~f:snd)
       | Implicit _ -> Typed.Ident.Set.empty)
  | Toplevel_splice { expansion; code = _ } ->
    go expansion ~depth ~in_run_quote ~built
  | Fun _ when depth = 0 && built -> Typed.Ident.Set.empty
  | Let { ident; args; body; in_; _ } when depth = 0 ->
    let called = go in_ ~depth ~in_run_quote ~built in
    (* [ident]'s value is only built if [in_] only builds what it uses it in. *)
    let only_built = not (Set.mem called ident) in
    let body =
      if List.is_empty args
      then go body ~depth ~in_run_quote ~built:only_built
      else if not only_built
      then go body ~depth ~in_run_quote ~built:false
      else Typed.Ident.Set.empty
    in
    Set.remove (Set.union called body) ident
  | Seq (first, second) ->
    Set.union
      (go first ~depth ~in_run_quote ~built:true)
      (go second ~depth ~in_run_quote ~built)
  | Let_mut { body; in_; _ } ->
    Set.union
      (go body ~depth ~in_run_quote ~built:false)
      (go in_ ~depth ~in_run_quote ~built)
  | Deref inner ->
    if active then on_indirect_read ~called:(not built);
    go inner ~depth ~in_run_quote ~built:false
  | Index (arr, idx) ->
    if active then on_indirect_read ~called:(not built);
    Set.union
      (go arr ~depth ~in_run_quote ~built:false)
      (go idx ~depth ~in_run_quote ~built:false)
  | Match { scrutinee; cases; exception_cases } ->
    let all_cases = cases @ exception_cases in
    if active
       && List.exists all_cases ~f:(fun (pat, _) -> pattern_reads_cell pat)
    then on_indirect_read ~called:true;
    Set.union
      (go scrutinee ~depth ~in_run_quote ~built:false)
      (all ~built (List.map all_cases ~f:snd))
  (* What failed to check is not known to call its parts: rather than blame them
     on its failure, as [(fun x -> f) : 'a] referring to [f] in [f]'s cyclic
     type. *)
  | Error _
  | Annotated _
  | Marked _
  | Tuple _
  | Array _
  | Construct _
  | Record _
  | Poly_record _
  | Poly_variant _ -> all ~built (Typed.Expr.sub_exprs expr)
  | Pack { slots; slot_kinds = _ } ->
    let mut_uses =
      List.fold slots ~init:Typed.Ident.Set.empty ~f:(fun acc -> function
        | Typed.Expr.Pack_slot.Mut (Local ident) ->
          Set.union acc (use ~built:true (Local ident))
        | Mut (Toplevel ident) ->
          Set.union acc (use ~built:true (Toplevel ident))
        | Val _ | Mut (Package_slot _) | Exn _ -> acc)
    in
    Set.union mut_uses (all ~built (Typed.Expr.sub_exprs expr))
  | Package_get_mut { pkg; _ } ->
    if active then on_indirect_read ~called:(not built);
    go pkg ~depth ~in_run_quote ~built:false
  | _ -> all ~built:false (Typed.Expr.sub_exprs expr)
;;

let self_uses ~body ident =
  let uses = Queue.create () in
  eager_uses body ~depth:0 ~built:true ~f:(fun binder ~called:_ loc ->
    match binder with
    | Local used when Typed.Ident.equal used ident -> Queue.enqueue uses loc
    | Local _ | Toplevel _ -> ())
  |> (ignore : Typed.Ident.Set.t -> unit);
  Queue.to_list uses
;;

let rec run_toplevels_with_quotes
  ~include_quotes
  (expr : Typed.Expr.t)
  ~depth
  ~f
  =
  (match expr.desc with
   | Var
       ( (Bound (Toplevel ident) | Persistent (Toplevel ident) | By_symbol ident)
       , views )
   | Assign
       ( (Bound (Toplevel ident) | Persistent (Toplevel ident) | By_symbol ident)
       , views
       , _ ) -> if depth = 0 || (include_quotes && depth > 0) then f ident views
   | Pack { slots; slot_kinds = _ } ->
     if depth = 0 || (include_quotes && depth > 0)
     then
       List.iter slots ~f:(function
         | Typed.Expr.Pack_slot.Mut (Toplevel ident) -> f ident []
         | Val _ | Mut (Local _ | Package_slot _) | Exn _ -> ())
   | _ -> ());
  Typed.Expr.iter_children expr ~f:(fun child expr ->
    run_toplevels_with_quotes
      ~include_quotes
      expr
      ~depth:(depth + child.depth)
      ~f)
;;

let run_toplevels expr ~depth ~f =
  run_toplevels_with_quotes ~include_quotes:false expr ~depth ~f
;;

let rec contains_quote (expr : Typed.Expr.t) =
  match expr.desc with
  | Quote _ -> true
  | _ ->
    With_return.with_return (fun { return } ->
      Typed.Expr.iter_children expr ~f:(fun _ sub ->
        if contains_quote sub then return true);
      false)
;;

(* Whether calling a toplevel (by canonical name) may reach [Intrinsic.Run] at
   depth 0, memoized across the component. Stubbed external toplevels, mutable
   toplevels, and reads from mutable cells ([Deref] / [Index] / [Array_get] /
   [Array_pop] / cell patterns) are conservatively treated as able to reach
   [Run]. *)
let intrinsic_may_run : Intrinsic.t -> bool = function
  | Run | Array_get | Array_pop -> true
  | _ -> false
;;

let make_toplevel_reaches_run
  (program : Program_env.t)
  (members : Typed.Toplevel.t list)
  =
  let member_by_name =
    List.map members ~f:(fun (m : Typed.Toplevel.t) ->
      Typed.Toplevel_ident.name m.ident, m)
    |> Canonical_name.Table.of_alist_exn
  in
  let classify name =
    match Hashtbl.find member_by_name name with
    | Some { kind = Mut; _ } -> `May_run
    | Some { body; kind = Value | Function _ } -> `Body body
    | None ->
      (match Program_env.find_toplevel program name with
       | Some toplevel
         when toplevel.declared || Toplevel_binding.is_mut toplevel -> `May_run
       | Some { state = Done { typed; _ }; _ } -> `Body typed.body
       | Some _ | None -> `Unknown)
  in
  let cache = Canonical_name.Table.create () in
  let rec expr_reaches_run ~visiting ~visited (expr : Typed.Expr.t) =
    let found = ref false in
    let hit_cycle = ref false in
    let rec walk (expr : Typed.Expr.t) ~depth =
      if not !found
      then (
        (match expr.desc with
         | Var (Intrinsic intrinsic, _)
           when depth = 0 && intrinsic_may_run intrinsic -> found := true
         | (Deref _ | Index _) when depth = 0 -> found := true
         | Match { cases; exception_cases; _ }
           when depth = 0
                && List.exists (cases @ exception_cases) ~f:(fun (pat, _) ->
                  pattern_reads_cell pat) -> found := true
         | Var
             ( ( Bound (Toplevel ident)
               | Persistent (Toplevel ident)
               | By_symbol ident )
             , _ )
         | Assign
             ( ( Bound (Toplevel ident)
               | Persistent (Toplevel ident)
               | By_symbol ident )
             , _
             , _ )
           when depth = 0 ->
           let reaches, cycle =
             toplevel_reaches_run
               ~visiting
               ~visited
               (Typed.Toplevel_ident.name ident)
           in
           if reaches then found := true else if cycle then hit_cycle := true
         | _ -> ());
        if not !found
        then
          Typed.Expr.iter_children expr ~f:(fun child sub ->
            walk sub ~depth:(depth + child.depth)))
    in
    walk expr ~depth:0;
    !found, !hit_cycle
  and toplevel_reaches_run ~visiting ~visited name =
    match Hashtbl.find cache name with
    | Some result -> result, false
    | None ->
      if Set.mem visiting name || Hash_set.mem visited name
      then false, true
      else (
        let result, hit_cycle =
          match classify name with
          | `May_run -> true, false
          | `Unknown -> false, false
          | `Body body ->
            expr_reaches_run ~visiting:(Set.add visiting name) ~visited body
        in
        if result
        then Hashtbl.set cache ~key:name ~data:true
        else if not hit_cycle
        then Hashtbl.set cache ~key:name ~data:false
        else Hash_set.add visited name;
        result, hit_cycle)
  in
  fun name ->
    match Hashtbl.find cache name with
    | Some result -> result
    | None ->
      let visited = Canonical_name.Hash_set.create () in
      let result, _ =
        toplevel_reaches_run ~visiting:Canonical_name.Set.empty ~visited name
      in
      Hashtbl.set cache ~key:name ~data:result;
      result
;;

module Init_need = struct
  (* A toplevel's value, or everything calling (or looking into) it may need. *)
  type t =
    | Value of Typed.Toplevel_ident.t
    | Call of Typed.Toplevel_ident.t
  [@@deriving compare, sexp_of]

  include functor Comparable.Make_plain

  let ident (Value ident | Call ident) = ident
end

let check_initialization_cycles
  ?(in_instance = false)
  (program : Program_env.t)
  (members : Typed.Toplevel.t list)
  =
  let member ident =
    List.find members ~f:(fun (member : Typed.Toplevel.t) ->
      Typed.Toplevel_ident.equal member.ident ident)
  in
  let is_function (member : Typed.Toplevel.t) =
    match member.kind with
    | Function _ -> true
    | Value | Mut -> false
  in
  let has_quotes =
    List.exists members ~f:(fun (m : Typed.Toplevel.t) -> contains_quote m.body)
  in
  let toplevel_reaches_run = lazy (make_toplevel_reaches_run program members) in
  (* Each need's direct needs, with where they are needed. *)
  let needs ~can_run (need : Init_need.t) =
    let found = Queue.create () in
    let add need loc = Queue.enqueue found (need, loc) in
    (match need with
     | Value ident ->
       let toplevel = Option.value_exn (member ident) in
       if not (is_function toplevel)
       then
         eager_uses
           ~can_run
           toplevel.body
           ~depth:0
           ~built:true
           ~f:(fun binder ~called loc ->
             match binder with
             | Local _ -> ()
             | Toplevel ident ->
               (match member ident with
                | None -> ()
                | Some used ->
                  if called
                  then add (Init_need.Call ident) loc
                  else if not (is_function used)
                  then add (Init_need.Value ident) loc))
         |> (ignore : Typed.Ident.Set.t -> unit)
     | Call ident ->
       let toplevel = Option.value_exn (member ident) in
       add (Value ident) toplevel.body.loc;
       run_toplevels_with_quotes
         ~include_quotes:can_run
         toplevel.body
         ~depth:0
         ~f:(fun used _ ->
           if Option.is_some (member used)
           then add (Call used) toplevel.body.loc));
    Queue.to_list found
  in
  (* Whether initializing [start] can invoke [Intrinsic.Run] at depth 0. *)
  let init_can_run start =
    if not has_quotes
    then false
    else (
      let reaches_run = force toplevel_reaches_run in
      let seen = ref Init_need.Set.empty in
      let queue = Queue.create () in
      let found = ref false in
      seen := Set.add !seen start;
      Queue.enqueue queue start;
      while (not !found) && not (Queue.is_empty queue) do
        let current = Queue.dequeue_exn queue in
        (match current with
         | Value ident ->
           let toplevel = Option.value_exn (member ident) in
           if not (is_function toplevel)
           then
             eager_uses
               ~can_run:false
               ~on_intrinsic:(fun intrinsic ~called ->
                 if called && intrinsic_may_run intrinsic then found := true)
               ~on_indirect_read:(fun ~called -> if called then found := true)
               toplevel.body
               ~depth:0
               ~built:true
               ~f:(fun binder ~called _ ->
                 match binder with
                 | Local _ -> ()
                 | Toplevel used ->
                   if called && reaches_run (Typed.Toplevel_ident.name used)
                   then found := true)
             |> (ignore : Typed.Ident.Set.t -> unit)
         | Call ident ->
           if reaches_run (Typed.Toplevel_ident.name ident) then found := true);
        if not !found
        then
          List.iter (needs ~can_run:false current) ~f:(fun (next, _) ->
            if not (Set.mem !seen next)
            then (
              seen := Set.add !seen next;
              Queue.enqueue queue next))
      done;
      !found)
  in
  List.fold members ~init:None ~f:(fun failed (toplevel : Typed.Toplevel.t) ->
    if Option.is_some failed || is_function toplevel
    then failed
    else (
      let start = Init_need.Value toplevel.ident in
      let can_run = init_can_run start in
      (* Breadth first, for the shortest cycle. *)
      let parent = ref Init_need.Map.empty in
      let queue = Queue.create () in
      let found = ref None in
      Queue.enqueue queue start;
      while Option.is_none !found && not (Queue.is_empty queue) do
        let current = Queue.dequeue_exn queue in
        List.iter (needs ~can_run current) ~f:(fun (need, loc) ->
          if Option.is_none !found
          then
            if [%compare.equal: Init_need.t] need start
            then found := Some (current, loc)
            else if not (Map.mem !parent need)
            then (
              parent := Map.set !parent ~key:need ~data:(current, loc);
              Queue.enqueue queue need))
      done;
      match !found with
      | None -> failed
      | Some (last, last_loc) ->
        let rec path need acc =
          if [%compare.equal: Init_need.t] need start
          then need :: acc
          else path (fst (Map.find_exn !parent need)) (need :: acc)
        in
        let chain = path last [] in
        (* Where the first step is needed, in [toplevel]'s own body. *)
        let loc =
          match chain with
          | _ :: second :: _ -> snd (Map.find_exn !parent second)
          | [ _ ] | [] -> last_loc
        in
        let names =
          List.remove_consecutive_duplicates
            (List.map chain ~f:(fun need ->
               Typed.Toplevel_ident.name (Init_need.ident need))
             @ [ Typed.Toplevel_ident.name toplevel.ident ])
            ~equal:Canonical_name.equal
        in
        let names =
          match names with
          | [ name ] -> [ name; name ]
          | names -> names
        in
        (* An instance's cycle may be its own, as through its arguments or an
           application to the same ones: its functor's check does not find it,
           and finds the others at the same place. *)
        let error =
          Typecheck_error.create ~loc (Toplevel_initialization_cycle names)
        in
        let once = Once_key.Initialization_cycle loc in
        Some
          (if in_instance
           then Program_env.report_unmuted ~once program error
           else Program_env.report ~once program error)))
;;
