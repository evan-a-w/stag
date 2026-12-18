open! Import
open Or_error.Let_syntax
module Env = Env
module Scope = Scope
module Syntax_value = Syntax_value

module Value = struct
  include Value

  let type_id = Type_equal.Id.create ~name:"Treewalk.Value" sexp_of_t

  let captures (persistent : captured Typed.Ident.Map.t) =
    Captures.of_entries
      (Map.to_alist persistent
       |> List.map ~f:(fun (ident, ({ entry; value = _ } : captured)) ->
         ident, entry))
  ;;

  let to_syntax : type a. a Generated_syntax.t -> t -> loc:Loc.t -> a Or_error.t
    =
    fun syntax value ~loc ->
    match syntax with
    | Expr -> Syntax_value.Expr.of_value value ~loc
    | Type_expr -> Syntax_value.Type_expr.of_value value ~loc
    | Type_decl_kind -> Syntax_value.Type_decl.Kind.of_value value ~loc
    | Toplevel -> Syntax_value.Toplevel.of_value value ~loc
    | Program -> Syntax_value.Program.of_value value ~loc
    | Sig_item -> Syntax_value.Sig_item.of_value value ~loc
    | Sig_items -> Syntax_value.Sig_items.of_value value ~loc
  ;;

  let of_syntax : type a. a Generated_syntax.t -> a -> t =
    fun syntax value ->
    match syntax with
    | Expr -> Syntax_value.Expr.to_value value
    | Type_expr -> Syntax_value.Type_expr.to_value value
    | Type_decl_kind -> Syntax_value.Type_decl.Kind.to_value value
    | Toplevel -> Syntax_value.Toplevel.to_value value
    | Program -> Syntax_value.Program.to_value value
    | Sig_item -> Syntax_value.Sig_item.to_value value
    | Sig_items -> Syntax_value.Sig_items.to_value value
  ;;
end

(* The values embedded by a quote being built. [renames] are its own embeddings,
   of binders it refers to. *)
module Embedded = struct
  type t =
    { renames : Typed.Ident.t Typed.Ident.Table.t
    ; mutable values : Value.captured Typed.Ident.Map.t
    }

  let create () =
    { renames = Typed.Ident.Table.create (); values = Typed.Ident.Map.empty }
  ;;

  let add t ~ident ~captured =
    t.values <- Map.set t.values ~key:ident ~data:captured
  ;;
end

(* A place that a [Store] writes to: a pointer's cell, and the fields of the
   value in it to reach the part stored. *)
module Store_place = struct
  type t =
    { cell : Value.cell
    ; path : Value.Field_path.t
    }
end

(* What a step evaluates to: a value, or an expression in tail position, to
   evaluate in place of the step so that tail calls take no stack. *)
module Next = struct
  (* Usually stack allocated, by [step]. *)
  type t =
    | Value of Value.t @@ global
    | Eval of
        { env : Value.t Env.t @@ global
        ; level : int
        ; type_subst : Type_subst.t @@ global
        ; expr : Typed.Expr.t @@ global
        }
    | Failed of Error.t @@ global

  let of_local_result : Value.t Eval_result.t @ local -> t @ local = function
    | Ok { global = value } -> exclave_ Value value
    | Error { global = error } -> exclave_ Failed error
  ;;
end

module Toplevel_state = struct
  type t =
    | Component of Typed.Scc.t (** None of its members' closures are bound. *)
    | Unevaluated of
        { body : Typed.Expr.t
        ; viewpoint : Module_path.t
        }
    | Evaluating
    | Evaluated
    | Failed of
        { error : Error.t
        ; uncatchable : Error.t
        (** As [error], but no [match] can handle it, as the toplevel's users
            can't handle its failure. *)
        }
end

module Phase = struct
  type t =
    | Run_time
    | Compile_time of
        { reflect : Syntax.Decl_name.t -> Value.t Or_error.t
        ; type_path :
            Decl_ref.t
            -> [ `Prelude of string list | `Program of string list ] option
        }
    | Expect_test of { on_expect : string Located.t -> unit }

  let is_compile_time = function
    | Compile_time _ -> true
    | Run_time | Expect_test _ -> false
  ;;
end

type t =
  { toplevels : Toplevel_state.t Typed.Toplevel_ident.Table.t
  (** Each has a slot in [env] once queued, filled once [Evaluated]. Once
      queued, only [force] and [bind_functions] change its state. *)
  ; root : Scope.t (** Of the program's binders. *)
  ; runtime_types : Runtime_types.t
  ; toplevel_bodies : Typed.Expr.t Typed.Toplevel_ident.Table.t
  ; observes_memo : Observes_modes.Memo.t
  ; followed_lets : Typed.Allocation.Id.Hash_set.t
  (** The [let]s whose instances make some allocation differently. *)
  ; mutable env : Value.t Env.t
  ; stamps : Stamp_counter.t
  ; mutable fresh_type_id : unit -> Type.Id.t
  ; budget : Budget.t
  ; mutable output : string -> unit
  ; mutable input : In_channel.t
  ; mutable argv : string list
  ; mutable phase : Phase.t
  ; mutable check_code :
      (Run_code.t -> ty:Type.ty option -> level:int -> Typed.Expr.t Or_error.t)
        option
  ; mutable viewpoint_seal : Viewpoint_seal.t option
  ; mutable viewpoint : Module_path.t option
  ; c_functions : C_call.t
  ; mutable next_fresh_exn_id : int64
  ; fresh_exn_names : Canonical_name.t Int64.Table.t
  ; coroutine_plans :
      (Typed.Expr.t * Suspension_plan.t) list Coroutine_id.Table.t
  (** By literal: each instance of one is a tree of its own. *)
  }

let captures ~ident ~args ~body =
  let level (ident : Typed.Ident.t) = (ok_exn (Typed.Ident.info ident)).level in
  let closure_level = level ident in
  let defined = Typed.Ident.Hash_set.of_list args in
  let captures = Typed.Ident.Hash_set.create () in
  let use_at ~depth ident ~level =
    if depth >= 0
       && (not (Hash_set.mem defined ident))
       && level <= closure_level
    then Hash_set.add captures ident
  in
  let use ~depth ident = use_at ~depth ident ~level:(level ident) in
  let rec go ~depth (expr : Typed.Expr.t) =
    Typed.Expr.iter_own_refs expr ~f:(function
      | Free _ -> ()
      (* In a quote, a toplevel is referred to by symbol: only its value is
         captured, and it may still be being checked. *)
      | Binder (Toplevel ident) ->
        if depth = 0
        then use_at ~depth (Typed.Toplevel_ident.to_ident ident) ~level:0
      | Binder (Local ident) -> use ~depth ident);
    Typed.Expr.iter_children expr ~f:(fun child expr ->
      List.iter child.binds ~f:(Hash_set.add defined);
      go ~depth:(depth + child.depth) expr)
  in
  go ~depth:0 body;
  captures
;;

let type_id = Type_equal.Id.create ~name:"Treewalk" sexp_of_opaque

let create ~stamps () =
  let next_type_id = ref (Stamp_counter.peek stamps) in
  let fresh_type_id () =
    let id = !next_type_id in
    incr next_type_id;
    id
  in
  let root = Scope.root () in
  { toplevels = Typed.Toplevel_ident.Table.create ()
  ; root
  ; runtime_types = Runtime_types.create Runtime_types.Resolver.empty
  ; toplevel_bodies = Typed.Toplevel_ident.Table.create ()
  ; observes_memo = Observes_modes.Memo.create ()
  ; followed_lets = Typed.Allocation.Id.Hash_set.create ()
  ; env = Env.create ~scope:root
  ; stamps
  ; fresh_type_id
  ; budget = Budget.create Limits.unlimited
  ; output = Out_channel.output_string stdout
  ; input = In_channel.stdin
  ; argv = []
  ; phase = Run_time
  ; check_code = None
  ; viewpoint_seal = None
  ; viewpoint = None
  ; c_functions = C_call.create ()
  ; next_fresh_exn_id = Int64.shift_left 1L 62
  ; fresh_exn_names = Int64.Table.create ()
  ; coroutine_plans = Coroutine_id.Table.create ()
  }
;;

let set_output t output = t.output <- output
let set_argv t argv = t.argv <- argv

let with_input t input ~f =
  let previous = t.input in
  t.input <- input;
  Exn.protect ~f ~finally:(fun () -> t.input <- previous)
;;

let with_output t output ~f =
  let previous = t.output in
  t.output <- output;
  Exn.protect ~f ~finally:(fun () -> t.output <- previous)
;;

let set_limits t limits = Budget.set_limits t.budget limits
let set_check_code t check = t.check_code <- Some check
let set_viewpoint_seal t seal = t.viewpoint_seal <- Some seal
let set_fresh_type_id t fresh = t.fresh_type_id <- fresh
let set_frames t frames = Runtime_types.set_frames t.runtime_types frames

let add_type_decl t ~name ~decl =
  Runtime_types.add_decl t.runtime_types ~name ~decl
;;

let head_expand t ty =
  let rec go ~fuel ty =
    let ty = Type.canonical_ty ty in
    match ty with
    | Type.TCon (name, args) when fuel > 0 ->
      (match
         Type_subst.expand_alias_once
           (Runtime_types.resolver t.runtime_types)
           ~fresh_id:t.fresh_type_id
           name
           args
       with
       | Some ty -> go ~fuel:(fuel - 1) ty
       | None -> ty)
    | _ -> ty
  in
  go ~fuel:128 ty
;;

let array_layout t ~type_subst ~ty : Layout.t option Eval_result.t @ local
  = exclave_
  let fresh_id = t.fresh_type_id in
  let inst =
    match ty with
    | `Element ty | `Literal ty -> Type_subst.apply type_subst ~fresh_id ty
  in
  let%bindl.Local_result { global = element } =
    match ty with
    | `Element _ -> Eval_result.return inst
    | `Literal _ ->
      (match Type.of_array (head_expand t inst) with
       | Some element -> Eval_result.return element
       | None -> Eval_result.error_s [%message "Treewalk: expected array type"])
  in
  match Runtime_types.layout t.runtime_types element with
  | Ok layout ->
    (match
       Stag_runtime.Type_desc.catch (fun () ->
         Ok (Runtime_block.max_array_capacity layout))
     with
     | Ok (_ : int) -> Eval_result.return (Some layout)
     | Error err -> Eval_result.error err)
  | Error (Unresolved_ty _ | Unresolved_row _ | Unresolved_presence _) ->
    Eval_result.return None
  | Error err ->
    Eval_result.error_s
      [%message "Treewalk: array element layout" (err : Runtime_types.Error.t)]
;;

let add_scc t (scc : Typed.Scc.t) ~allocations =
  List.iter scc.members ~f:(fun { ident; body; _ } ->
    Hashtbl.set t.toplevel_bodies ~key:ident ~data:body;
    Scope.index_generic_lets t.root body);
  List.iter allocations ~f:(fun (allocation : Typed.Allocation.t) ->
    Option.iter allocation.follows ~f:(fun { owner; _ } ->
      Option.iter (List.last owner.lets) ~f:(fun let_ ->
        Hash_set.add t.followed_lets let_.id)));
  List.iter scc.members ~f:(fun { ident; _ } ->
    match Hashtbl.find t.toplevels ident with
    | Some (Evaluating | Evaluated) ->
      raise_s
        [%message
          "Treewalk.add_scc: toplevel already evaluated"
            (ident : Typed.Toplevel_ident.t)]
    | Some (Component _ | Unevaluated _ | Failed _) | None -> ());
  List.iter scc.members ~f:(fun { ident; _ } ->
    let ident' = Typed.Toplevel_ident.to_ident ident in
    if not (Env.mem t.env ident') then Env.declare t.env ~ident:ident';
    Hashtbl.set t.toplevels ~key:ident ~data:(Component scc))
;;

let map_result list ~(f @ local) =
  List.fold_result list ~init:[] ~f:(fun acc x ->
    let%map y = f x in
    y :: acc)
  >>| List.rev
;;

let map_fields fields ~(f @ local) =
  map_result fields ~f:(fun (key, expr) ->
    let%map expr = f expr in
    key, expr)
  [@nontail]
;;

module Traverse_or_error = Typed.Expr.Traverse (struct
    type 'a t = 'a Or_error.t

    let return = Or_error.return

    let bind x ~(f @ local) =
      match x with
      | Ok x -> f x
      | Error _ as error -> error
    ;;
  end)

(* [expr] with [f ~depth] applied to its children, where [depth] is that of
   [expr], counting quotes up and splices down. Children are visited in order. *)
let map_children ~depth (expr : Typed.Expr.t) ~(f @ local) =
  Traverse_or_error.map_children expr ~f:(fun child expr ->
    f ~depth:(depth + child.depth) expr)
  [@nontail]
;;

(* [ident], a local in [env] the quote being built embeds, as [Captures] sees
   it: a polymorphic local reaches the locals its definition refers to. *)
let rec capture_entry t ~env ~type_subst ~visiting ident : Captures.Entry.t =
  let scope = Env.scope env in
  match Scope.find_embedded scope ident with
  | Some entry -> entry
  | None ->
    let info = ok_exn (Typed.Ident.info ident) in
    let modes = Type_subst.modes type_subst in
    let ty = Type_subst.apply type_subst ~fresh_id:t.fresh_type_id info.ty in
    let modes_of ~polymorphic =
      { Captures.Modes.binding =
          Mode_instance.binding modes (ok_exn (Typed.Ident.mode ident))
      ; fixed = Mode_instance.fixed modes ty ~polymorphic
      ; bounds =
          (if polymorphic
           then Mode_instance.bounds_fixed modes ty
           else Int.Map.empty)
      }
    in
    (match Scope.generic_let scope ident with
     | Some { args; body; owns }
       when Captures.is_polymorphic
              ty
              ~instance:
                { fixes = (fun _ -> false)
                ; bounds = Mode_instance.bounds modes
                }
              ~followed:(Option.exists owns ~f:(Hash_set.mem t.followed_lets))
            && not (Set.mem visiting ident) ->
       let visiting = Set.add visiting ident in
       Polymorphic
         { ty
         ; modes = modes_of ~polymorphic:true
         ; reaches =
             Captures.free_locals
               ~bound:(Typed.Ident.Set.of_list (ident :: args))
               ~in_scope:(Env.mem env)
               body
             |> List.map ~f:(fun reached ->
               reached, capture_entry t ~env ~type_subst ~visiting reached)
         }
     | Some _ | None -> Plain { ty; modes = modes_of ~polymorphic:false })
;;

(* As [Observes_modes.observes], of a function whose binder (its last parameter)
   is [ident] and body is [body], made in [scope]. *)
let observes_modes t ~scope ident ~body =
  Observes_modes.observes
    ident
    ~memo:t.observes_memo
    ~body
    ~context:()
    ~toplevel:(Hashtbl.find t.toplevel_bodies)
    ~local:(fun ident () ->
      Scope.generic_let scope ident
      |> Option.map ~f:(fun ({ body; _ } : Scope.Generic_let.t) -> body, ()))
;;

let instantiate_function
  t
  ~mark_captures
  ~caller
  ~scheme
  ~instance
  (v : Value.t)
  =
  match v with
  | Value.Function fn ->
    let type_subst =
      Type_subst.match_scheme
        ~aliases:(Runtime_types.resolver t.runtime_types)
        ~fresh_id:t.fresh_type_id
        ~parent:fn.type_subst
        ~caller
        ~observed:
          (observes_modes
             t
             ~scope:(Env.scope fn.env)
             (List.last_exn fn.args)
             ~body:fn.body)
        ~scheme
        ~instance
    in
    if phys_equal type_subst fn.type_subst
    then v
    else (
      let env =
        if mark_captures
        then Env.mark_captures_for_instantiation fn.env
        else fn.env
      in
      Value.Function { fn with type_subst; env })
  | _ -> v
;;

(* Physical-identity memo table keyed by a shallow structural hash with a
   bounded bucket size, so shared DAGs reuse entries in O(1) while linear
   structures with hash collisions never degrade to quadratic time. *)
module Phys_memo = struct
  type ('k, 'v) t = ('k * 'v) list Int.Table.t

  let bucket_limit = 64
  let create () : ('k, 'v) t = Int.Table.create ()
  let key x = Stdlib.Hashtbl.hash_param 4 8 x

  let find t x =
    match Hashtbl.find t (key x) with
    | None -> None
    | Some bucket ->
      List.find_map bucket ~f:(fun (k, v) ->
        if phys_equal k x then Some v else None)
  ;;

  let add t x v =
    let h = key x in
    let bucket =
      match Hashtbl.find t h with
      | None -> [ x, v ]
      | Some prev -> (x, v) :: List.take prev (bucket_limit - 1)
    in
    Hashtbl.set t ~key:h ~data:bucket
  ;;
end

let rec peel_aliases aliases ~fresh_id ~fuel (ty : Type.ty) =
  let ty = Type.canonical_ty ty in
  if fuel <= 0
  then ty
  else (
    match ty with
    | TCon (name, args) ->
      (match Type_subst.expand_alias_once aliases ~fresh_id name args with
       | Some expanded ->
         peel_aliases aliases ~fresh_id ~fuel:(fuel - 1) expanded
       | None -> ty)
    | _ -> ty)
;;

(* Sound conservative check: returns [false] only when values of [ty] cannot
   contain any [Value.Function] or [Value.Code] that [instantiate_value] needs
   to rewrite. *)
let may_contain_instantiable ~aliases ~memo (ty : Type.ty) : bool =
  let rec check_ty
    ~env_ty
    ~env_row
    ~visiting_cons
    ~visiting_nodes
    ~visiting_ty_links
    ~visiting_row_links
    (ty : Type.ty)
    =
    let cacheable =
      Map.is_empty env_ty
      && Map.is_empty env_row
      && Set.is_empty visiting_cons
      && Set.is_empty visiting_nodes
      && Set.is_empty visiting_ty_links
      && Set.is_empty visiting_row_links
    in
    match if cacheable then Phys_memo.find memo ty else None with
    | Some cached -> cached
    | None ->
      let res =
        match ty with
        | TVar { id; state = Link target; _ } ->
          if Set.mem visiting_ty_links id
          then false
          else
            check_ty
              ~env_ty
              ~env_row
              ~visiting_cons
              ~visiting_nodes
              ~visiting_ty_links:(Set.add visiting_ty_links id)
              ~visiting_row_links
              target
        | TVar { id; state = Generic | Unbound _; _ } ->
          (match Map.find env_ty id with
           | Some bound -> Lazy.force bound
           | None -> true)
        | TArrow _
        | TCode _
        | TPackage _
        | TImplicit _
        | TCoroutine _
        | TFrame _ -> true
        | TTuple ts ->
          List.exists
            ts
            ~f:
              (check_ty
                 ~env_ty
                 ~env_row
                 ~visiting_cons
                 ~visiting_nodes
                 ~visiting_ty_links
                 ~visiting_row_links)
        | TRecord { id; row } | TVariant { id; row } ->
          if Set.mem visiting_nodes id
          then false
          else
            check_row
              ~env_ty
              ~env_row
              ~visiting_cons
              ~visiting_nodes:(Set.add visiting_nodes id)
              ~visiting_ty_links
              ~visiting_row_links
              row
        | TCon (name, args) ->
          (match Stag_types.Builtin_type.find_kind name with
           | Some
               ( Int
               | Bool
               | Char
               | Unit
               | String
               | Exn_tag
               | Error
               | Ptr
               | Array
               | Offset
               | Raw_ptr ) -> false
           | Some Exn -> true
           | Some Box ->
             check_args
               ~env_ty
               ~env_row
               ~visiting_cons
               ~visiting_nodes
               ~visiting_ty_links
               ~visiting_row_links
               args
           | None ->
             (match Prelude_type.find name with
              | Some
                  ( Stag_type
                  | Type_ref
                  | Constructor_ref
                  | Field_ref
                  | Value_ref
                  | Module_ref
                  | Sealed_expr ) -> false
              | Some (List | Option) | None ->
                (match Runtime_types.Resolver.find aliases name with
                 | None | Some { kind = Abstract; _ } -> true
                 | Some decl ->
                   if Set.mem visiting_cons name
                   then
                     check_args
                       ~env_ty
                       ~env_row
                       ~visiting_cons
                       ~visiting_nodes
                       ~visiting_ty_links
                       ~visiting_row_links
                       args
                   else if List.length decl.params <> List.length args
                   then true
                   else (
                     let inner_ty = ref Int.Map.empty in
                     let inner_row = ref Int.Map.empty in
                     List.iter2_exn
                       decl.params
                       args
                       ~f:(fun (param : Type.arg) (arg : Type.arg) ->
                         match param, arg with
                         | ATy param, ATy arg ->
                           (match Type.canonical_ty param with
                            | TVar { id; _ } ->
                              let v =
                                lazy
                                  (check_ty
                                     ~env_ty
                                     ~env_row
                                     ~visiting_cons
                                     ~visiting_nodes
                                     ~visiting_ty_links
                                     ~visiting_row_links
                                     arg)
                              in
                              inner_ty := Map.set !inner_ty ~key:id ~data:v
                            | _ -> ())
                         | ATy param, ARow row ->
                           (match Type.canonical_ty param with
                            | TVar { id; _ } ->
                              let v =
                                lazy
                                  (check_row
                                     ~env_ty
                                     ~env_row
                                     ~visiting_cons
                                     ~visiting_nodes
                                     ~visiting_ty_links
                                     ~visiting_row_links
                                     row)
                              in
                              inner_ty := Map.set !inner_ty ~key:id ~data:v
                            | _ -> ())
                         | ARow param, ARow arg ->
                           (match Type.canonical_row param with
                            | RVar { id; _ } ->
                              let v =
                                lazy
                                  (check_row
                                     ~env_ty
                                     ~env_row
                                     ~visiting_cons
                                     ~visiting_nodes
                                     ~visiting_ty_links
                                     ~visiting_row_links
                                     arg)
                              in
                              inner_row := Map.set !inner_row ~key:id ~data:v
                            | _ -> ())
                         | AMode _, _ | _, AMode _ | ARow _, ATy _ -> ());
                     let visiting_cons = Set.add visiting_cons name in
                     let check_member =
                       check_ty
                         ~env_ty:!inner_ty
                         ~env_row:!inner_row
                         ~visiting_cons
                         ~visiting_nodes
                         ~visiting_ty_links
                         ~visiting_row_links
                     in
                     match decl.kind with
                     | Alias body -> check_member body
                     | Record fields ->
                       List.exists fields ~f:(fun (f : Signature.Field.t) ->
                         check_member f.ty)
                     | Variant ctors ->
                       List.exists
                         ctors
                         ~f:(fun (c : Signature.Constructor.t) ->
                           List.exists c.args ~f:check_member)
                     | Abstract | Abstract_unsized -> true))))
      in
      if cacheable then Phys_memo.add memo ty res;
      res
  and check_args
    ~env_ty
    ~env_row
    ~visiting_cons
    ~visiting_nodes
    ~visiting_ty_links
    ~visiting_row_links
    args
    =
    List.exists args ~f:(function
      | Type.ATy ty ->
        check_ty
          ~env_ty
          ~env_row
          ~visiting_cons
          ~visiting_nodes
          ~visiting_ty_links
          ~visiting_row_links
          ty
      | Type.ARow row ->
        check_row
          ~env_ty
          ~env_row
          ~visiting_cons
          ~visiting_nodes
          ~visiting_ty_links
          ~visiting_row_links
          row
      | Type.AMode _ -> false)
  and check_row
    ~env_ty
    ~env_row
    ~visiting_cons
    ~visiting_nodes
    ~visiting_ty_links
    ~visiting_row_links
    (row : Type.row)
    =
    match row with
    | REmpty -> false
    | RVar { id; state = Link target; _ } ->
      if Set.mem visiting_row_links id
      then false
      else
        check_row
          ~env_ty
          ~env_row
          ~visiting_cons
          ~visiting_nodes
          ~visiting_ty_links
          ~visiting_row_links:(Set.add visiting_row_links id)
          target
    | RVar { id; state = Generic | Unbound _; _ } ->
      (match Map.find env_row id with
       | Some bound -> Lazy.force bound
       | None -> true)
    | RExtend (_, presence, _, _, field_ty, rest) ->
      (match Type.canonical_presence presence with
       | Absent ->
         check_row
           ~env_ty
           ~env_row
           ~visiting_cons
           ~visiting_nodes
           ~visiting_ty_links
           ~visiting_row_links
           rest
       | Present | PVar _ ->
         check_ty
           ~env_ty
           ~env_row
           ~visiting_cons
           ~visiting_nodes
           ~visiting_ty_links
           ~visiting_row_links
           field_ty
         || check_row
              ~env_ty
              ~env_row
              ~visiting_cons
              ~visiting_nodes
              ~visiting_ty_links
              ~visiting_row_links
              rest)
  in
  check_ty
    ~env_ty:Int.Map.empty
    ~env_row:Int.Map.empty
    ~visiting_cons:Canonical_name.Set.empty
    ~visiting_nodes:Int.Set.empty
    ~visiting_ty_links:Int.Set.empty
    ~visiting_row_links:Int.Set.empty
    ty
;;

let substitute_decl_ty ~fresh_id (params : Type.arg list) (args : Type.arg list)
  =
  let tys = ref Int.Map.empty in
  let rows = ref Int.Map.empty in
  List.iter2_exn params args ~f:(fun (param : Type.arg) (arg : Type.arg) ->
    match param, arg with
    | ATy param, ATy arg ->
      (match Type.canonical_ty param with
       | TVar { id; _ } -> tys := Map.set !tys ~key:id ~data:arg
       | _ -> ())
    | ATy param, ARow row ->
      (match Type.canonical_ty param with
       | TVar { id; _ } ->
         tys
         := Map.set !tys ~key:id ~data:(Type.TRecord { id = fresh_id (); row })
       | _ -> ())
    | ARow param, ARow arg ->
      (match Type.canonical_row param with
       | RVar { id; _ } -> rows := Map.set !rows ~key:id ~data:arg
       | _ -> ())
    | AMode _, _ | _, AMode _ | ARow _, ATy _ -> ());
  let tys = !tys
  and rows = !rows in
  if Map.is_empty tys && Map.is_empty rows
  then Fn.id
  else (
    let mapper : Type.Mapper.t =
      { keeps =
          (fun var -> (not (Map.mem tys var.id)) && not (Map.mem rows var.id))
      ; ty =
          (fun var ->
            match Map.find tys var.id with
            | Some ty -> ty
            | None -> TVar var)
      ; row =
          (fun var ->
            match Map.find rows var.id with
            | Some row -> row
            | None -> RVar var)
      ; presence = (fun var -> PVar var)
      ; mode = Fn.id
      ; id = fresh_id
      }
    in
    Type.map_ty mapper)
;;

let row_field_types (row : Type.row) : Type.ty String.Map.t =
  let rec loop visiting seen acc (row : Type.row) =
    match row with
    | REmpty -> acc
    | RVar { id; state = Link target; _ } ->
      if Set.mem visiting id
      then acc
      else loop (Set.add visiting id) seen acc target
    | RVar _ -> acc
    | RExtend (label, presence, _, _, ty, rest) ->
      if Set.mem seen label
      then loop visiting seen acc rest
      else (
        let seen = Set.add seen label in
        let acc =
          match Type.canonical_presence presence with
          | Absent -> acc
          | Present | PVar _ -> Map.set acc ~key:label ~data:ty
        in
        loop visiting seen acc rest)
  in
  loop Int.Set.empty String.Set.empty String.Map.empty row
;;

let find_row_entry (row : Type.row) ~tag : Type.ty option =
  let rec loop visiting (row : Type.row) =
    match row with
    | REmpty -> None
    | RVar { id; state = Link target; _ } ->
      if Set.mem visiting id then None else loop (Set.add visiting id) target
    | RVar _ -> None
    | RExtend (label, presence, _, _, ty, rest) ->
      if String.equal label tag
      then (
        match Type.canonical_presence presence with
        | Absent -> None
        | Present | PVar _ -> Some ty)
      else loop visiting rest
  in
  loop Int.Set.empty row
;;

let instantiate_value
  t
  ~caller
  ~scheme
  ~instance
  ~matched
  ~ty_memo
  (v : Value.t)
  =
  let aliases = Runtime_types.resolver t.runtime_types in
  let val_memo = Phys_memo.create () in
  let matched_unobserved =
    lazy
      (Type_subst.match_scheme
         ~aliases
         ~fresh_id:t.fresh_type_id
         ~parent:Type_subst.empty
         ~caller
         ~observed:false
         ~scheme
         ~instance)
  in
  let rec map_list_untyped xs =
    match xs with
    | [] -> xs
    | x :: rest ->
      let x' = go None x in
      let rest' = map_list_untyped rest in
      if phys_equal x' x && phys_equal rest' rest then xs else x' :: rest'
  and map_list_typed tys xs =
    match tys, xs with
    | [], [] -> xs
    | ty :: ty_rest, x :: rest ->
      let x' = go (Some ty) x in
      let rest' = map_list_typed ty_rest rest in
      if phys_equal x' x && phys_equal rest' rest then xs else x' :: rest'
    | _, _ -> map_list_untyped xs
  and map_array_with_ty ~field_ty arr =
    let n = Array.length arr in
    let rec loop i =
      if i = n
      then arr
      else (
        let x = arr.(i) in
        let x' = go (field_ty i) x in
        if phys_equal x' x
        then loop (i + 1)
        else (
          let copy = Array.copy arr in
          copy.(i) <- x';
          for j = i + 1 to n - 1 do
            copy.(j) <- go (field_ty j) arr.(j)
          done;
          copy))
    in
    loop 0
  and go (ty_opt : Type.ty option) (v : Value.t) : Value.t =
    match v with
    | Value.Int _
    | Value.Bool _
    | Value.String _
    | Value.Char _
    | Value.Unit
    | Value.Array _
    | Value.Ptr _
    | Value.Raw_ptr _
    | Value.Offset _
    | Value.Prim _
    | Value.External _
    | Value.Intrinsic _
    | Value.Type _
    | Value.Ref _
    | Value.Sealed_expr _
    | Value.Construct (_, []) -> v
    | Value.Function _
    | Value.Code _
    | Value.Coroutine _
    | Value.Tuple _
    | Value.Record _
    | Value.Poly_record _
    | Value.Construct (_, _ :: _)
    | Value.Dynamic_exn _ | Value.Poly_variant _ | Value.Box _ | Value.Package _
      ->
      (match ty_opt with
       | Some ty when not (may_contain_instantiable ~aliases ~memo:ty_memo ty)
         -> v
       | _ ->
         (match Phys_memo.find val_memo v with
          | Some cached -> cached
          | None ->
            let v' =
              match v with
              | Value.Function fn ->
                let observed =
                  observes_modes
                    t
                    ~scope:(Env.scope fn.env)
                    (List.last_exn fn.args)
                    ~body:fn.body
                in
                let type_subst =
                  if phys_equal fn.type_subst Type_subst.empty
                  then
                    if observed then matched else Lazy.force matched_unobserved
                  else
                    Type_subst.match_scheme
                      ~aliases
                      ~fresh_id:t.fresh_type_id
                      ~parent:fn.type_subst
                      ~caller
                      ~observed
                      ~scheme
                      ~instance
                in
                if phys_equal type_subst fn.type_subst
                then v
                else
                  Value.Function
                    { fn with
                      type_subst
                    ; env = Env.mark_captures_for_instantiation fn.env
                    }
              | Value.Code code ->
                let type_subst =
                  if phys_equal code.type_subst Type_subst.empty
                  then matched
                  else
                    Type_subst.match_scheme
                      ~aliases
                      ~fresh_id:t.fresh_type_id
                      ~parent:code.type_subst
                      ~caller
                      ~observed:true
                      ~scheme
                      ~instance
                in
                if phys_equal type_subst code.type_subst
                then v
                else Value.Code { code with type_subst }
              | Value.Coroutine co ->
                let type_subst =
                  if phys_equal co.type_subst Type_subst.empty
                  then matched
                  else
                    Type_subst.match_scheme
                      ~aliases
                      ~fresh_id:t.fresh_type_id
                      ~parent:co.type_subst
                      ~caller
                      ~observed:true
                      ~scheme
                      ~instance
                in
                if phys_equal type_subst co.type_subst
                then v
                else
                  Value.Coroutine
                    { co with
                      type_subst
                    ; env = Env.mark_captures_for_instantiation co.env
                    }
              | Value.Tuple vs ->
                let peeled =
                  Option.map
                    ty_opt
                    ~f:
                      (peel_aliases aliases ~fresh_id:t.fresh_type_id ~fuel:128)
                in
                let vs' =
                  match peeled with
                  | Some (Type.TTuple ts) when List.length ts = List.length vs
                    -> map_list_typed ts vs
                  | _ -> map_list_untyped vs
                in
                if phys_equal vs' vs then v else Value.Tuple vs'
              | Value.Record (r, vs) ->
                let peeled =
                  Option.map
                    ty_opt
                    ~f:
                      (peel_aliases aliases ~fresh_id:t.fresh_type_id ~fuel:128)
                in
                let field_tys =
                  match peeled with
                  | Some (Type.TCon (name, args)) ->
                    (match Runtime_types.Resolver.find aliases name with
                     | Some { params; kind = Record fields; _ }
                       when List.length params = List.length args
                            && List.length fields = Array.length vs ->
                       let subst =
                         substitute_decl_ty
                           ~fresh_id:t.fresh_type_id
                           params
                           args
                       in
                       Some
                         (Array.of_list_map
                            fields
                            ~f:(fun (f : Signature.Field.t) -> subst f.ty))
                     | _ -> None)
                  | _ -> None
                in
                let field_ty =
                  match field_tys with
                  | Some arr -> fun i -> Some arr.(i)
                  | None -> fun _ -> None
                in
                let vs' = map_array_with_ty ~field_ty vs in
                if phys_equal vs' vs then v else Value.Record (r, vs')
              | Value.Poly_record fields ->
                if Map.is_empty fields
                then v
                else (
                  let peeled =
                    Option.map
                      ty_opt
                      ~f:
                        (peel_aliases
                           aliases
                           ~fresh_id:t.fresh_type_id
                           ~fuel:128)
                  in
                  let field_tys =
                    match peeled with
                    | Some (Type.TRecord { row; _ }) ->
                      Some (row_field_types row)
                    | _ -> None
                  in
                  let changed = ref false in
                  let fields' =
                    Map.mapi fields ~f:(fun ~key ~data:x ->
                      let child_ty =
                        Option.bind field_tys ~f:(fun m -> Map.find m key)
                      in
                      let x' = go child_ty x in
                      if not (phys_equal x' x) then changed := true;
                      x')
                  in
                  if !changed then Value.Poly_record fields' else v)
              | Value.Construct (ctor, vs) ->
                let peeled =
                  if Typed.Constructor_ref.is_exception ctor
                  then None
                  else
                    Option.map
                      ty_opt
                      ~f:
                        (peel_aliases
                           aliases
                           ~fresh_id:t.fresh_type_id
                           ~fuel:128)
                in
                let arg_tys =
                  match peeled with
                  | Some (Type.TCon (name, args)) ->
                    (match Runtime_types.Resolver.find aliases name with
                     | Some { params; kind = Variant ctors; _ }
                       when List.length params = List.length args ->
                       (match List.nth ctors ctor.index with
                        | Some (c : Signature.Constructor.t)
                          when List.length c.args = List.length vs ->
                          let subst =
                            substitute_decl_ty
                              ~fresh_id:t.fresh_type_id
                              params
                              args
                          in
                          Some (List.map c.args ~f:subst)
                        | _ -> None)
                     | _ -> None)
                  | _ -> None
                in
                let vs' =
                  match arg_tys with
                  | Some ts -> map_list_typed ts vs
                  | None -> map_list_untyped vs
                in
                if phys_equal vs' vs then v else Value.Construct (ctor, vs')
              | Value.Dynamic_exn ({ args; _ } as e) ->
                let args' = map_list_untyped args in
                if phys_equal args' args
                then v
                else Value.Dynamic_exn { e with args = args' }
              | Value.Poly_variant (tag, arg) ->
                let peeled =
                  Option.map
                    ty_opt
                    ~f:
                      (peel_aliases aliases ~fresh_id:t.fresh_type_id ~fuel:128)
                in
                let arg_ty =
                  match peeled with
                  | Some (Type.TVariant { row; _ }) -> find_row_entry row ~tag
                  | _ -> None
                in
                let arg' = go arg_ty arg in
                if phys_equal arg' arg then v else Value.Poly_variant (tag, arg')
              | Value.Box x ->
                let peeled =
                  Option.map
                    ty_opt
                    ~f:
                      (peel_aliases aliases ~fresh_id:t.fresh_type_id ~fuel:128)
                in
                let inner_ty =
                  match peeled with
                  | Some (Type.TCon (name, [ Type.ATy inner ]))
                    when Option.equal
                           Stag_types.Builtin_type.Kind.equal
                           (Stag_types.Builtin_type.find_kind name)
                           (Some Stag_types.Builtin_type.Kind.Box) -> Some inner
                  | _ -> None
                in
                let x' = go inner_ty x in
                if phys_equal x' x then v else Value.Box x'
              | Value.Package slots ->
                let n = Array.length slots in
                let rec loop i =
                  if i = n
                  then v
                  else (
                    match slots.(i) with
                    | Value.Val x ->
                      let x' = go None x in
                      if phys_equal x' x
                      then loop (i + 1)
                      else (
                        let copy = Array.copy slots in
                        copy.(i) <- Value.Val x';
                        for j = i + 1 to n - 1 do
                          match slots.(j) with
                          | Value.Val y -> copy.(j) <- Value.Val (go None y)
                          | Value.Mut _ | Value.Exn _ -> ()
                        done;
                        Value.Package copy)
                    | Value.Mut _ | Value.Exn _ -> loop (i + 1))
                in
                loop 0
              | Value.Int _
              | Value.Bool _
              | Value.String _
              | Value.Char _
              | Value.Unit
              | Value.Array _
              | Value.Ptr _
              | Value.Raw_ptr _
              | Value.Offset _
              | Value.Prim _
              | Value.External _
              | Value.Intrinsic _
              | Value.Type _
              | Value.Ref _
              | Value.Sealed_expr _ -> v
            in
            Phys_memo.add val_memo v v';
            v'))
  in
  go (Some scheme) v
;;

let instantiate_var t ~env ~ident ~caller ~instance (v : Value.t) : Value.t =
  match v with
  | Value.Function _ ->
    (match Typed.Ident.find_info ident with
     | Some info ->
       let mark_captures =
         Option.is_some (Typed.Toplevel_ident.of_ident ident)
         || Option.is_some (Scope.generic_let (Env.scope env) ident)
         || Option.is_some (Scope.find_embedded (Env.scope env) ident)
         || Env.needs_instantiation env ident
       in
       instantiate_function t ~mark_captures ~caller ~scheme:info.ty ~instance v
     | None -> v)
  | Value.Intrinsic ({ intrinsic = Erase; applied = []; viewpoint = None } as r)
    ->
    (match t.viewpoint with
     | Some ({ root = Program; _ } as vp) ->
       Value.Intrinsic { r with viewpoint = Some vp }
     | Some { root = Prelude | Self _ | Local _; _ } | None -> v)
  | Value.Code _
  | Value.Coroutine _
  | Value.Tuple _
  | Value.Record _
  | Value.Poly_record _
  | Value.Construct (_, _ :: _)
  | Value.Dynamic_exn _ | Value.Poly_variant _ | Value.Box _ | Value.Package _
    ->
    let is_generalized =
      Option.is_some (Typed.Toplevel_ident.of_ident ident)
      || Option.is_some (Scope.generic_let (Env.scope env) ident)
      || Option.is_some (Scope.find_embedded (Env.scope env) ident)
      || ((not (phys_equal caller Type_subst.empty))
          && Env.needs_instantiation env ident)
    in
    if not is_generalized
    then v
    else (
      match Typed.Ident.find_info ident with
      | None -> v
      | Some info ->
        let aliases = Runtime_types.resolver t.runtime_types in
        let ty_memo = Phys_memo.create () in
        let applied_instance =
          if phys_equal caller Type_subst.empty
          then instance
          else Type_subst.apply caller ~fresh_id:t.fresh_type_id instance
        in
        if (not (may_contain_instantiable ~aliases ~memo:ty_memo info.ty))
           || not
                (may_contain_instantiable
                   ~aliases
                   ~memo:ty_memo
                   applied_instance)
        then v
        else (
          let matched =
            Type_subst.match_scheme
              ~aliases
              ~fresh_id:t.fresh_type_id
              ~parent:Type_subst.empty
              ~caller
              ~observed:true
              ~scheme:info.ty
              ~instance
          in
          if phys_equal matched Type_subst.empty
          then v
          else
            instantiate_value
              t
              ~caller
              ~scheme:info.ty
              ~instance
              ~matched
              ~ty_memo
              v))
  | Value.Construct (_, [])
  | Value.Int _
  | Value.Bool _
  | Value.String _
  | Value.Char _
  | Value.Unit
  | Value.Array _
  | Value.Ptr _
  | Value.Raw_ptr _
  | Value.Offset _
  | Value.Prim _
  | Value.External _
  | Value.Intrinsic _
  | Value.Type _
  | Value.Ref _
  | Value.Sealed_expr _ -> v
;;

let instantiate_ctx t : Code_instantiate.Ctx.t =
  { stamps = t.stamps; budget = t.budget }
;;

let runtime_error ~loc message = exclave_
  Eval_result.error (Runtime_error.to_error (Runtime_error.create ~loc message))
;;

let raise_exn ~loc exn = exclave_
  Eval_result.error (Runtime_error.to_error (Runtime_error.raise_exn ~loc exn))
;;

let prelude_exception name : Typed.Constructor_ref.t =
  Typed.Constructor_ref.exception_ (Canonical_name.prelude [] name)
;;

let prim_exception : Prim.Exception.t -> Value.t = function
  | Division_by_zero -> Construct (prelude_exception "Division_by_zero", [])
  | Invalid_argument message ->
    Construct (prelude_exception "Invalid_argument", [ String message ])
  | Failure message ->
    Construct (prelude_exception "Failure", [ String message ])
  | Sys_error message ->
    Construct (prelude_exception "Sys_error", [ String message ])
;;

let pattern_mismatch pattern value = exclave_
  Eval_result.error_s
    [%message
      "Pattern does not fit value" (pattern : Typed.Pattern.t) (value : Value.t)]
;;

let reached_error ~loc = exclave_
  Eval_result.error
    (Runtime_error.to_error { Runtime_error.loc; kind = Reached_error })
;;

(* Binds the variables of [pattern] in [env] if it matches [value]. *)
let rec match_pattern
  ~lookup_pkg
  env
  (pattern : Typed.Pattern.t)
  (value : Value.t)
  : bool Eval_result.t @ local
  = exclave_
  match pattern.desc, value with
  | Any, _ -> Eval_result.return true
  | Error _, _ -> reached_error ~loc:pattern.loc
  | Or (left, right), _ ->
    (match match_pattern ~lookup_pkg env left value with
     | Ok { global = true } -> Eval_result.return true
     | Ok { global = false } -> match_pattern ~lookup_pkg env right value
     | Error { global = error } -> Error { global = error })
  | Var ident, _ ->
    Env.set env ~ident ~value;
    Eval_result.return true
  | Lit (Int a), Int b -> Eval_result.return (Int64.equal a b)
  | Lit (Bool a), Bool b -> Eval_result.return (Bool.equal a b)
  | Lit (String a), String b -> Eval_result.return (String.equal a b)
  | Lit (Char a), Char b -> Eval_result.return (Char.equal a b)
  | Lit Unit, Unit -> Eval_result.return true
  | Tuple patterns, Tuple values ->
    match_all ~lookup_pkg env pattern patterns values
  | Array { items; open_ }, Array buf ->
    let n = List.length items in
    let length = Value.Array_buf.length buf in
    if if open_ then length < n else length <> n
    then Eval_result.return false
    else
      match_all
        ~lookup_pkg
        env
        pattern
        items
        (List.init n ~f:(Value.Array_buf.get_unchecked buf))
  | Deref inner, Ptr { cell; path } ->
    (match Value.load ~cell ~path with
     | Ok value -> match_pattern ~lookup_pkg env inner value
     | Error error -> Eval_result.error error)
  | Deref inner, Box value -> match_pattern ~lookup_pkg env inner value
  | Construct (constructor, patterns), Construct (constructor', values) ->
    if constructor.index = constructor'.index
       && ((not (Typed.Constructor_ref.is_exception constructor))
           || Canonical_name.equal constructor.name constructor'.name)
    then match_all ~lookup_pkg env pattern patterns values
    else Eval_result.return false
  | Construct (constructor, _), Dynamic_exn _
    when Typed.Constructor_ref.is_exception constructor ->
    Eval_result.return false
  | Dynamic_exception { tag; arg_tys = _; modalities = _; args }, value ->
    let%bindl.Local_result { global = expected_tag } =
      match tag with
      | Local vr ->
        let%bindl.Local_result { global = tag_val } =
          lookup_pkg vr ~loc:pattern.loc
        in
        (match tag_val with
         | Value.Int id ->
           Eval_result.return
             (Value.Exn_tag.Generative
                { id
                ; name = Canonical_name.create (Module_path.program []) "<exn>"
                })
         | _ ->
           Eval_result.error_s
             [%message
               "Dynamic_exception: local exn tag is not an int"
                 (tag_val : Value.t)])
      | Package_slot { pkg; index; slot_kinds = _ } ->
        let%bindl.Local_result { global = pkg_val } =
          lookup_pkg pkg ~loc:pattern.loc
        in
        (match pkg_val with
         | Value.Package slots when index < Array.length slots ->
           (match slots.(index) with
            | Value.Exn exn_tag -> Eval_result.return exn_tag
            | Val _ | Mut _ ->
              Eval_result.error_s
                [%message
                  "Dynamic_exception: slot is not an exception" (index : int)])
         | _ ->
           Eval_result.error_s
             [%message
               "Dynamic_exception: expected a package"
                 (pkg_val : Value.t)
                 (index : int)])
    in
    (match expected_tag, value with
     | Static expected_cn, Construct (ctor, values)
       when Typed.Constructor_ref.is_exception ctor ->
       if Canonical_name.equal expected_cn ctor.name
       then match_all ~lookup_pkg env pattern args values
       else Eval_result.return false
     | Generative { id = expected_id; _ }, Dynamic_exn { id; args = values; _ }
       ->
       if Int64.equal expected_id id
       then match_all ~lookup_pkg env pattern args values
       else Eval_result.return false
     | Static _, Dynamic_exn _ -> Eval_result.return false
     | Generative _, Construct (ctor, _)
       when Typed.Constructor_ref.is_exception ctor -> Eval_result.return false
     | _ -> pattern_mismatch pattern value)
  | Record fields, Record (_, values) ->
    if List.exists fields ~f:(fun ((field : Typed.Field_ref.t), _) ->
         field.index >= Array.length values)
    then pattern_mismatch pattern value
    else
      match_all
        ~lookup_pkg
        env
        pattern
        (List.map fields ~f:snd)
        (List.map fields ~f:(fun (field, _) -> values.(field.index)))
  | Poly_variant (tag, arg), Poly_variant (tag', value) ->
    if not (String.equal tag tag')
    then Eval_result.return false
    else (
      match arg with
      | None -> Eval_result.return true
      | Some arg -> match_pattern ~lookup_pkg env arg value)
  | Poly_record { fields; rest }, Poly_record values ->
    (match
       List.map fields ~f:(fun (label, p) ->
         Map.find values label |> Option.map ~f:(fun v -> p, v))
       |> Option.all
     with
     | None -> pattern_mismatch pattern value
     | Some pairs ->
       let%mapl_fun.Local_result { global = matched } =
         match_all
           ~lookup_pkg
           env
           pattern
           (List.map pairs ~f:fst)
           (List.map pairs ~f:snd)
       in
       (match rest with
        | Bind ident when matched ->
          let rest =
            List.fold fields ~init:values ~f:(fun values (label, _) ->
              Map.remove values label)
          in
          Env.set env ~ident ~value:(Poly_record rest)
        | Bind _ | Closed | Open -> ());
       { global = matched })
  | ( ( Lit _
      | Tuple _
      | Array _
      | Deref _
      | Construct _
      | Record _
      | Poly_variant _
      | Poly_record _ )
    , _ ) -> pattern_mismatch pattern value

and match_all ~lookup_pkg env pattern patterns values
  : bool Eval_result.t @ local
  =
  (* [go] returns on the heap, so each pattern's result is freed by its tail
     call. *)
  let rec go ps vs : bool Or_error.t =
    match ps, vs with
    | p :: ps, v :: vs ->
      (match match_pattern ~lookup_pkg env p v with
       | Ok { global = true } -> go ps vs
       | Ok { global = false } -> Ok false
       | Error { global = error } -> Error error)
    | [], [] -> Ok true
    | [], _ :: _ | _ :: _, [] -> assert false
  in
  if List.length patterns <> List.length values
  then exclave_ pattern_mismatch pattern (Tuple values)
  else exclave_ Eval_result.of_or_error (go patterns values)
;;

(* [applied], latest first, as prim values in order, or [Null] if one isn't. *)
let prim_args applied =
  List.fold_until
    applied
    ~init:[]
    ~f:(fun args value ->
      match Value.to_prim value with
      | This arg -> Continue (arg :: args)
      | Null -> Stop Null)
    ~finish:(fun args -> This args)
;;

let poly_record (value : Value.t) : Value.t String.Map.t Eval_result.t @ local
  = exclave_
  match value with
  | Poly_record fields -> Eval_result.return fields
  | _ -> Eval_result.error_s [%message "Expected a record" (value : Value.t)]
;;

let poly_field fields label : Value.t Eval_result.t @ local = exclave_
  match Map.find fields label with
  | Some value -> Eval_result.return value
  | None ->
    Eval_result.error_s
      [%message "Missing field" label (fields : Value.t String.Map.t)]
;;

let code_of_value (value : Value.t) : Value.code Eval_result.t @ local
  = exclave_
  match value with
  | Code code -> Eval_result.return code
  | _ ->
    Eval_result.error_s [%message "Spliced a non-code value" (value : Value.t)]
;;

(* Toplevels are evaluated on first use, so compile time evaluation only runs
   what it needs. *)
let rec force t ident : unit Eval_result.t @ local = exclave_
  match Hashtbl.find t.toplevels ident with
  | None | Some Evaluated -> Eval_result.return ()
  | Some Evaluating ->
    runtime_error
      ~loc:Loc.none
      (sprintf
         "%s is used before its value is defined (a value may not depend on \
          itself)"
         (Typed.Toplevel_ident.to_string ident))
  | Some (Component scc) ->
    let%bindl.Local_result { global = () } = bind_functions t scc in
    force t ident
  | Some (Failed { error; uncatchable = _ }) -> Eval_result.error error
  | Some (Unevaluated { body; viewpoint }) ->
    Hashtbl.set t.toplevels ~key:ident ~data:Evaluating;
    let prev_vp = t.viewpoint in
    t.viewpoint <- Some viewpoint;
    (* An exception, eg. from [reflect], abandons the evaluation, to be done
       again when next forced. *)
    (match
       eval
         t
         ~env:(Env.create ~scope:t.root)
         ~level:0
         ~type_subst:Type_subst.empty_global
         body
     with
     | exception exn ->
       t.viewpoint <- prev_vp;
       Hashtbl.set
         t.toplevels
         ~key:ident
         ~data:(Unevaluated { body; viewpoint });
       raise exn
     | Ok { global = value } ->
       t.viewpoint <- prev_vp;
       Env.set t.env ~ident:(Typed.Toplevel_ident.to_ident ident) ~value;
       Hashtbl.set t.toplevels ~key:ident ~data:Evaluated;
       Eval_result.return ()
     | Error { global = error } ->
       t.viewpoint <- prev_vp;
       let uncatchable =
         match Runtime_error.of_error error with
         | Some { kind = Raised exn; loc } ->
           Runtime_error.to_error
             (Runtime_error.create
                ~loc
                (sprintf
                   "Initialization of %s raised %s"
                   (Typed.Toplevel_ident.to_string ident)
                   (Runtime_error.Raised.to_string_for_message exn)))
         | Some
             { kind =
                 ( Message _
                 | Reached_error
                 | Exited _
                 | Abstract_type _
                 | Exceeded _ )
             ; loc = _
             }
         | None -> error
       in
       Hashtbl.set t.toplevels ~key:ident ~data:(Failed { error; uncatchable });
       Eval_result.error error)

and ensure_ready t (ident : Typed.Ident.t) ~loc : unit Eval_result.t @ local
  = exclave_
  match Typed.Toplevel_ident.of_ident ident with
  | Some toplevel -> ensure_toplevel_ready t toplevel ~loc
  | None -> Eval_result.return ()

and ensure_toplevel_ready t ident ~loc : unit Eval_result.t @ local = exclave_
  match Hashtbl.find t.toplevels ident with
  | None | Some Evaluated -> Eval_result.return ()
  | Some Evaluating ->
    runtime_error
      ~loc
      (sprintf
         "%s is used before its value is defined (a value may not depend on \
          itself)"
         (Typed.Toplevel_ident.to_string ident))
  | Some (Failed { uncatchable; error = _ }) -> Eval_result.error uncatchable
  | Some (Component _ | Unevaluated _) ->
    (match force t ident with
     | Ok _ as ok -> ok
     | Error error ->
       (match Hashtbl.find t.toplevels ident with
        | Some (Failed { uncatchable; error = _ }) ->
          Eval_result.error uncatchable
        | Some (Component _ | Unevaluated _ | Evaluating | Evaluated) | None ->
          Error error))

(* A filled slot's toplevel is [Evaluated], so needs no [force]. *)
and lookup t env ident ~loc : Value.t Eval_result.t @ local = exclave_
  match Env.find_slot env ~fallback:t.env ident with
  | This { value = This value } -> Eval_result.return value
  | This { value = Null } | Null -> lookup_forcing t env ident ~loc

and lookup_forcing t env ident ~loc : Value.t Eval_result.t @ local = exclave_
  let%bindl.Local_result { global = () } = ensure_ready t ident ~loc in
  match Env.find_slot env ~fallback:t.env ident with
  | This { value = This value } -> Eval_result.return value
  | This { value = Null } ->
    runtime_error
      ~loc
      (sprintf
         "%s is used before its value is defined (a value may not depend on \
          itself)"
         (Typed.Ident.to_string ident))
  | Null -> Eval_result.of_or_error (Env.lookup env ~fallback:t.env ~ident)

(* Making closures reads nothing, so a component's functions are all bound at
   once, and its values evaluated each when first used. Its members leave
   [Component] together, here. *)
and bind_functions t ({ members } : Typed.Scc.t) : unit Eval_result.t @ local
  = exclave_
  let members =
    List.filter members ~f:(fun { ident; _ } ->
      match Hashtbl.find t.toplevels ident with
      | Some (Component _) -> true
      | Some (Unevaluated _ | Evaluating | Evaluated | Failed _) | None -> false)
  in
  let functions, values =
    List.partition_map members ~f:(fun member ->
      match member.kind with
      | Function args -> First (member, Nonempty_list.to_list args)
      | Value | Mut -> Second member)
  in
  match
    Eval_result.List.map
      functions
      ~f:(fun ({ ident; body; viewpoint; _ }, args) -> exclave_
        closure
          t
          ~env:t.env
          ~level:0
          ~type_subst:Type_subst.empty
          ~viewpoint:(Some viewpoint)
          ~ident:(Typed.Toplevel_ident.to_ident ident)
          ~args
          ~body)
  with
  | Error { global = error } ->
    List.iter members ~f:(fun { ident; _ } ->
      Hashtbl.set
        t.toplevels
        ~key:ident
        ~data:(Failed { error; uncatchable = error }));
    Eval_result.error error
  | Ok { global = closures } ->
    List.iter2_exn functions closures ~f:(fun ({ ident; _ }, _) value ->
      Env.set t.env ~ident:(Typed.Toplevel_ident.to_ident ident) ~value;
      Hashtbl.set t.toplevels ~key:ident ~data:Evaluated);
    List.iter values ~f:(fun { ident; body; viewpoint; _ } ->
      Hashtbl.set t.toplevels ~key:ident ~data:(Unevaluated { body; viewpoint }));
    Eval_result.return ()

and store_place t ~env ~level ~type_subst (expr : Typed.Expr.t)
  : Store_place.t Eval_result.t @ local
  = exclave_
  let expr = Typed.Expr.unwrap expr in
  match expr.desc with
  | Deref pointer ->
    let%bindl.Local_result { global = pointer } =
      eval t ~env ~level ~type_subst pointer
    in
    (match pointer with
     | Ptr { cell; path } -> Eval_result.return { Store_place.cell; path }
     | Box value ->
       Eval_result.return
         { Store_place.cell = Slot { Env.Slot.value = This value }; path = [] }
     | _ ->
       Eval_result.error_s
         [%message "Dereferenced a non-pointer" (pointer : Value.t)])
  | Field (inner, field) ->
    let%bindl.Local_result { global = place } =
      store_place t ~env ~level ~type_subst inner
    in
    let step =
      Value.Field_path.Step.Field
        { index = field.index; name = field.record.fields.(field.index).name }
    in
    Eval_result.return { place with path = place.path @ [ step ] }
  | Poly_field (inner, label) ->
    let%bindl.Local_result { global = place } =
      store_place t ~env ~level ~type_subst inner
    in
    Eval_result.return { place with path = place.path @ [ Poly_field label ] }
  | Index (arr, idx) ->
    let%bindl.Local_result { global = arr } =
      eval t ~env ~level ~type_subst arr
    in
    let%bindl.Local_result { global = idx } =
      eval t ~env ~level ~type_subst idx
    in
    (match arr, idx with
     | Array buf, Int index ->
       (match Value.Array_buf.check_index buf index with
        | None ->
          raise_exn
            ~loc:expr.loc
            (prim_exception (Invalid_argument "index out of bounds"))
        | Some index ->
          let data, index = Value.Array_buf.address buf index in
          Eval_result.return
            { Store_place.cell = Element { data; index }; path = [] })
     | _ ->
       Eval_result.error_s
         [%message "Indexed a non-array" (arr : Value.t) (idx : Value.t)])
  | Var ((Bound (Local ident) | Persistent (Local ident)), _) ->
    (match Env.find_slot env ~fallback:t.env ident with
     | This cell ->
       let cell =
         if Option.is_some (Scope.generic_let (Env.scope env) ident)
         then (
           match cell.value with
           | This v ->
             let v' =
               instantiate_var
                 t
                 ~env
                 ~ident
                 ~caller:type_subst
                 ~instance:expr.ty
                 v
             in
             if phys_equal v' v then cell else { Env.Slot.value = This v' }
           | Null -> cell)
         else cell
       in
       Eval_result.return { Store_place.cell = Slot cell; path = [] }
     | Null ->
       Eval_result.error_s
         [%message "Addressed an unbound ident" (ident : Typed.Ident.t)])
  | Package_get_mut { pkg; index; _ } ->
    let%bindl.Local_result { global = pkg_val } =
      eval t ~env ~level ~type_subst pkg
    in
    (match pkg_val with
     | Value.Package slots when index < Array.length slots ->
       (match slots.(index) with
        | Mut slot ->
          Eval_result.return { Store_place.cell = Slot slot; path = [] }
        | Val _ | Exn _ ->
          Eval_result.error_s
            [%message "Package_get_mut: slot is not mutable" (index : int)])
     | _ ->
       Eval_result.error_s
         [%message
           "Package_get_mut: expected a package"
             (pkg_val : Value.t)
             (index : int)])
  | _ ->
    Eval_result.error_s
      [%message "Not a place to store to" (expr : Typed.Expr.t)]

(* [env] has the bindings of the current activation, at [level]. *)
and eval t ~env ~level ~type_subst expr : Value.t Eval_result.t @ local
  = exclave_
  match Budget.enter t.budget ~loc:expr.loc with
  | Error error -> Eval_result.error error
  | Ok () ->
    let prev_vp = t.viewpoint in
    let result = run t ~env ~level ~type_subst expr in
    t.viewpoint <- prev_vp;
    Budget.exit t.budget;
    result

(* Steps until a value, each tail step counted but no deeper. The [Next.t] of a
   step is on [run]'s stack, freed by the tail call, its fields being global. *)
and run t ~env ~level ~type_subst expr : Value.t Eval_result.t @ local =
  match step t ~env ~level ~type_subst expr with
  | Value value -> exclave_ Eval_result.return value
  | Failed error -> exclave_ Eval_result.error error
  | Eval { env; level; type_subst; expr } ->
    (match Budget.tail_step t.budget ~loc:expr.loc with
     | Error error -> exclave_ Eval_result.error error
     | Ok () -> exclave_ run t ~env ~level ~type_subst expr)

and step t ~env ~level ~type_subst (expr : Typed.Expr.t) : Next.t =
  match expr.desc with
  | App (f, arg) ->
    (match eval t ~env ~level ~type_subst f with
     | Error { global = error } -> exclave_ Failed error
     | Ok { global = f } ->
       (match eval t ~env ~level ~type_subst arg with
        | Error { global = error } -> exclave_ Failed error
        | Ok { global = arg_val } ->
          exclave_ apply t f arg_val ~arg_ty:arg.ty ~type_subst ~loc:expr.loc))
  | Annotated (expr, _) | Marked (_, expr) ->
    exclave_ Eval { env; level; type_subst; expr }
  | Coroutine _ ->
    (match Typed.Expr.bind_held_instances expr with
     | Some expr -> exclave_ Eval { env; level; type_subst; expr }
     | None ->
       exclave_ Next.of_local_result (step_value t ~env ~level ~type_subst expr))
  | Settled_splice settled ->
    (* Transparent, not a step of its own. *)
    exclave_
    step
      t
      ~env
      ~level
      ~type_subst
      (Typed.Expr.Settled_splice.settled_exn settled)
  | In_viewpoint { viewpoint; sealed_ty = _; expr } ->
    t.viewpoint <- Some viewpoint;
    exclave_ Eval { env; level; type_subst; expr }
  | Let { ident; args; body; in_; generalized = _; _ } ->
    (match bind_let t ~env ~level ~type_subst ~ident ~args ~body with
     | Error { global = error } -> exclave_ Failed error
     | Ok { global = () } ->
       exclave_ Eval { env; level; type_subst; expr = in_ })
  | Seq (first, second) ->
    (match eval t ~env ~level ~type_subst first with
     | Error { global = error } -> exclave_ Failed error
     | Ok { global = (_ : Value.t) } ->
       exclave_ Eval { env; level; type_subst; expr = second })
  | Let_mut { ident; body; in_; annot = _ } ->
    (match eval t ~env ~level ~type_subst body with
     | Error { global = error } -> exclave_ Failed error
     | Ok { global = value } ->
       Env.declare env ~ident;
       Env.set env ~ident ~value;
       exclave_ Eval { env; level; type_subst; expr = in_ })
  | Toplevel_splice { code = _; expansion } ->
    exclave_ Eval { env; level; type_subst; expr = expansion }
  | Match { scrutinee; cases; exception_cases } ->
    (match eval t ~env ~level ~type_subst scrutinee with
     | Ok { global = value } ->
       exclave_ eval_match t ~env ~level ~type_subst value cases ~loc:expr.loc
     | Error { global = error } ->
       (match exception_cases, Runtime_error.raised error with
        | _ :: _, Some exn ->
          exclave_
          handle t ~env ~level ~type_subst exn exception_cases ~unhandled:error
        | _ -> exclave_ Failed error))
  | _ ->
    exclave_ Next.of_local_result (step_value t ~env ~level ~type_subst expr)

and step_value t ~env ~level ~type_subst (expr : Typed.Expr.t)
  : Value.t Eval_result.t @ local
  = exclave_
  match expr.desc with
  | Coroutine { id; arg; body; unboxed_closure; reached; instances; held; _ }
    ->
    let plan =
      coroutine_plan
        t
        ~env
        ~id
        ~level
        expr
        ~arg
        ~body
        ~reached
        ~instances:(Typed.Expr.Instance_slot.held_idents_exn instances held)
        ~unboxed_closure
    in
    let captures =
      Typed.Ident.Hash_set.of_list (Suspension_plan.captures plan)
    in
    (match Env.of_captures env ~fallback:t.env ~captures with
     | Ok env ->
       Eval_result.return
         (Value.Coroutine
            { plan
            ; env
            ; level
            ; type_subst
            ; viewpoint = t.viewpoint
            ; state = Start
            })
     | Error error -> Eval_result.error error)
  | Coroutine_frame { op; frame; captures; live } ->
    let%bindl.Local_result { global = frame } =
      eval t ~env ~level ~type_subst frame
    in
    Eval_result.of_or_error
      (coroutine_frame_op
         t
         ~env
         ~level
         ~type_subst
         ~loc:expr.loc
         op
         frame
         ~captures
         ~live)
  | Yield _ | Yield_from _ ->
    Eval_result.error_s
      [%message
        "A yield outside its coroutine's suspension plan"
          ~loc:(expr.loc : Loc.t)]
  | Lit lit -> Eval_result.return (Value.of_lit lit)
  | Expect expected ->
    (match t.phase with
     | Expect_test { on_expect } ->
       on_expect expected;
       Eval_result.return Value.Unit
     | Run_time | Compile_time _ ->
       Eval_result.error_s [%message "[%expect] outside a running expect test"])
  | Var (((Bound _ | Persistent _ | By_symbol _) as var_ref), _) ->
    let ident =
      match var_ref with
      | Bound binder | Persistent binder -> Typed.Binder.ident binder
      | By_symbol ident -> Typed.Toplevel_ident.to_ident ident
      | Free _ | Prim _ | Intrinsic _ -> assert false
    in
    (match lookup t env ident ~loc:expr.loc with
     | Error _ as err -> err
     | Ok { global = v } ->
       let v =
         instantiate_var t ~env ~ident ~caller:type_subst ~instance:expr.ty v
       in
       Eval_result.return v)
  | Var (Free name, _) ->
    Eval_result.error_s [%message "Free variable of code evaluated" name]
  | Var (Prim prim, _) -> Eval_result.return (Value.Prim { prim; applied = [] })
  | External { symbol; kind = Js { arity = 0; _ } } ->
    runtime_error
      ~loc:expr.loc
      (sprintf
         "JS external %S cannot be evaluated outside the JS backend"
         symbol)
  | External { symbol; kind } ->
    Eval_result.return (Value.External { symbol; kind; applied = [] })
  | Var (Intrinsic intrinsic, _) ->
    let viewpoint =
      match intrinsic, t.viewpoint with
      | Erase, Some ({ root = Program; _ } as vp) -> Some vp
      | _ -> None
    in
    Eval_result.return (Value.Intrinsic { intrinsic; applied = []; viewpoint })
  | Type ty -> Eval_result.return (Value.Type ty)
  | Assign (var_ref, _, value) ->
    let%bindl.Local_result { global = value } =
      eval t ~env ~level ~type_subst value
    in
    (match var_ref with
     | Bound _ | Persistent _ | By_symbol _ ->
       let ident =
         match var_ref with
         | Bound binder | Persistent binder -> Typed.Binder.ident binder
         | By_symbol ident -> Typed.Toplevel_ident.to_ident ident
         | Free _ | Prim _ | Intrinsic _ -> assert false
       in
       let%bindl.Local_result { global = () } =
         ensure_ready t ident ~loc:expr.loc
       in
       (match Env.find_slot env ~fallback:t.env ident with
        | This { value = Null } ->
          runtime_error
            ~loc:expr.loc
            (sprintf
               "%s is used before its value is defined (a value may not depend \
                on itself)"
               (Typed.Ident.to_string ident))
        | This slot ->
          slot.value <- This value;
          Eval_result.return Value.Unit
        | Null ->
          Eval_result.error_s
            [%message "Assigned an unbound ident" (ident : Typed.Ident.t)])
     | Free _ | Prim _ | Intrinsic _ ->
       Eval_result.error_s
         [%message "Assigned a non-variable" (var_ref : Typed.Var_ref.t)])
  | App _
  | Let _
  | Seq _
  | Let_mut _
  | Settled_splice _
  | Annotated _
  | Marked _
  | In_viewpoint _
  | Toplevel_splice _
  | Match _ -> run t ~env ~level ~type_subst expr
  | Fun { args = first :: _ as args; annots = _; body } ->
    (* Its first parameter identifies it, as a let's name does. *)
    closure
      t
      ~env
      ~level
      ~type_subst
      ~viewpoint:t.viewpoint
      ~ident:first
      ~args:(Nonempty_list.to_list args)
      ~body
  | Splice _ ->
    Eval_result.error_s [%message "Splice outside a quote evaluated"]
  | Error _ -> reached_error ~loc:expr.loc
  | Quote { body; viewpoint } ->
    let scope = Scope.child (Env.scope env) in
    let embedded = Embedded.create () in
    (match
       build t ~env ~level ~type_subst ~viewpoint ~embedded ~depth:1 body
     with
     | Ok expr ->
       Eval_result.return
         (Value.Code
            { expr
            ; persistent = embedded.values
            ; type_subst
            ; level = level + 1
            ; viewpoint
            ; scope
            })
     | Error error -> Eval_result.error error)
  | Tuple exprs ->
    let%mapl_fun.Local_result { global = values } =
      eval_all t ~env ~level ~type_subst exprs
    in
    { global = Value.Tuple values }
  | Array exprs ->
    let%bindl.Local_result { global = values } =
      eval_all t ~env ~level ~type_subst exprs
    in
    let%bindl.Local_result { global = layout } =
      array_layout t ~type_subst ~ty:(`Literal expr.ty)
    in
    (match Value.Array_buf.create ?layout ~dummy:Value.Unit values with
     | Some buf -> Eval_result.return (Value.Array buf)
     | None ->
       raise_exn
         ~loc:expr.loc
         (prim_exception (Invalid_argument "array literal overflow")))
  | Index (arr, idx) ->
    let%bindl.Local_result { global = arr } =
      eval t ~env ~level ~type_subst arr
    in
    let%bindl.Local_result { global = idx } =
      eval t ~env ~level ~type_subst idx
    in
    (match arr, idx with
     | Array buf, Int i ->
       (match Value.Array_buf.get buf i with
        | Some value -> Eval_result.return value
        | None ->
          raise_exn
            ~loc:expr.loc
            (prim_exception (Invalid_argument "index out of bounds")))
     | _ ->
       Eval_result.error_s
         [%message "Indexed a non-array" (arr : Value.t) (idx : Value.t)])
  | Index_set (arr, idx, value) ->
    let%bindl.Local_result { global = arr } =
      eval t ~env ~level ~type_subst arr
    in
    let%bindl.Local_result { global = idx } =
      eval t ~env ~level ~type_subst idx
    in
    let%bindl.Local_result { global = value } =
      eval t ~env ~level ~type_subst value
    in
    (match arr, idx with
     | Array buf, Int i ->
       if Value.Array_buf.set buf i value
       then Eval_result.return Value.Unit
       else
         raise_exn
           ~loc:expr.loc
           (prim_exception (Invalid_argument "index out of bounds"))
     | _ ->
       Eval_result.error_s
         [%message
           "Indexed assignment on a non-array" (arr : Value.t) (idx : Value.t)])
  | Construct (constructor, exprs) ->
    let%mapl_fun.Local_result { global = values } =
      eval_all t ~env ~level ~type_subst exprs
    in
    { global = Value.Construct (constructor, values) }
  | Record { record = record_type; fields } ->
    let%mapl_fun.Local_result { global = values } =
      eval_fields t ~env ~level ~type_subst fields
    in
    let record =
      Array.create ~len:(Array.length record_type.fields) Value.Unit
    in
    List.iter values ~f:(fun ((field : Typed.Field_ref.t), value) ->
      record.(field.index) <- value);
    { global = Value.Record (record_type, record) }
  | Deref pointer ->
    let%bindl.Local_result { global = pointer } =
      eval t ~env ~level ~type_subst pointer
    in
    (match pointer with
     | Ptr { cell; path } -> Eval_result.of_or_error (Value.load ~cell ~path)
     | Box value -> Eval_result.return value
     | _ ->
       Eval_result.error_s
         [%message "Dereferenced a non-pointer" (pointer : Value.t)])
  | Field (expr, field) ->
    let%bindl.Local_result { global = value } =
      eval t ~env ~level ~type_subst expr
    in
    (match value with
     | Record (_, values) when field.index < Array.length values ->
       Eval_result.return values.(field.index)
     | _ ->
       Eval_result.error_s
         [%message
           "Field of a non-record" (field : Typed.Field_ref.t) (value : Value.t)])
  | Addr place ->
    (match Type.of_box expr.ty with
     | Some _ ->
       let%bindl.Local_result { global = value } =
         eval t ~env ~level ~type_subst place
       in
       Eval_result.return (Value.Box value)
     | None ->
       let%bindl.Local_result { global = { cell; path } } =
         store_place t ~env ~level ~type_subst place
       in
       Eval_result.return (Value.Ptr { cell; path }))
  | Offset path ->
    let rec steps (e : Typed.Expr.t) acc : Value.Field_path.t =
      let e = Typed.Expr.unwrap e in
      match e.desc with
      | Field (inner, field) ->
        let step =
          Value.Field_path.Step.Field
            { index = field.index
            ; name = field.record.fields.(field.index).name
            }
        in
        steps inner (step :: acc)
      | Poly_field (inner, label) -> steps inner (Poly_field label :: acc)
      | _ -> acc
    in
    Eval_result.return (Value.Offset (steps path []))
  | Offset_base -> Eval_result.error_s [%message "Evaluated a bare offset base"]
  | At_offset (pointer, offset) ->
    let%bindl.Local_result { global = pointer } =
      eval t ~env ~level ~type_subst pointer
    in
    let%bindl.Local_result { global = offset } =
      eval t ~env ~level ~type_subst offset
    in
    (match pointer, offset with
     | Ptr { cell; path }, Offset steps ->
       Eval_result.return (Value.Ptr { cell; path = path @ steps })
     | Box value, Offset steps ->
       let%bindl.Local_result { global = part } =
         Eval_result.of_or_error (Value.project value steps)
       in
       Eval_result.return (Value.Box part)
     | _ ->
       Eval_result.error_s
         [%message
           "Moved a non-pointer by an offset"
             (pointer : Value.t)
             (offset : Value.t)])
  | Store (target, value) ->
    let%bindl.Local_result { global = place } =
      store_place t ~env ~level ~type_subst target
    in
    let%bindl.Local_result { global = value } =
      eval t ~env ~level ~type_subst value
    in
    let%bindl.Local_result (_ : unit Global.t) =
      Value.store ~cell:place.cell ~path:place.path ~value
      |> Eval_result.of_or_error
    in
    Eval_result.return Value.Unit
  | Record_update { expr; fields; record = _ } ->
    let%bindl.Local_result { global = value } =
      eval t ~env ~level ~type_subst expr
    in
    let%bindl.Local_result { global = values } =
      eval_fields t ~env ~level ~type_subst fields
    in
    (match value with
     | Record (record_type, record)
       when List.for_all values ~f:(fun ((field : Typed.Field_ref.t), _) ->
              field.index < Array.length record) ->
       let record = Array.copy record in
       List.iter values ~f:(fun ((field : Typed.Field_ref.t), value) ->
         record.(field.index) <- value);
       Eval_result.return (Value.Record (record_type, record))
     | _ ->
       Eval_result.error_s [%message "Update of a non-record" (value : Value.t)])
  | Poly_record fields ->
    let%bindl.Local_result { global = fields } =
      eval_fields t ~env ~level ~type_subst fields
    in
    (match String.Map.of_alist_or_error fields with
     | Ok fields -> Eval_result.return (Value.Poly_record fields)
     | Error error -> Eval_result.error error)
  | Poly_field (expr, label) ->
    let%bindl.Local_result { global = value } =
      eval t ~env ~level ~type_subst expr
    in
    let%bindl.Local_result { global = fields } = poly_record value in
    poly_field fields label
  | Poly_extend (fields, expr) ->
    let%bindl.Local_result { global = added } =
      eval_fields t ~env ~level ~type_subst fields
    in
    let%bindl.Local_result { global = value } =
      eval t ~env ~level ~type_subst expr
    in
    let%mapl_fun.Local_result { global = fields } = poly_record value in
    { global =
        Value.Poly_record
          (List.fold added ~init:fields ~f:(fun fields (key, data) ->
             Map.set fields ~key ~data))
    }
  | Poly_restrict (expr, label) ->
    let%bindl.Local_result { global = value } =
      eval t ~env ~level ~type_subst expr
    in
    let%mapl_fun.Local_result { global = fields } = poly_record value in
    { global = Value.Poly_record (Map.remove fields label) }
  | Poly_update (expr, updates) ->
    let%bindl.Local_result { global = value } =
      eval t ~env ~level ~type_subst expr
    in
    let%bindl.Local_result { global = fields } = poly_record value in
    let%mapl_fun.Local_result { global = updates } =
      eval_fields t ~env ~level ~type_subst updates
    in
    { global =
        Value.Poly_record
          (List.fold updates ~init:fields ~f:(fun fields (key, data) ->
             Map.set fields ~key ~data))
    }
  | Poly_variant (tag, None) ->
    Eval_result.return (Value.Poly_variant (tag, Unit))
  | Poly_variant (tag, Some expr) ->
    let%mapl_fun.Local_result { global = value } =
      eval t ~env ~level ~type_subst expr
    in
    { global = Value.Poly_variant (tag, value) }
  | Pack { slots; slot_kinds = _ } ->
    let%mapl_fun.Local_result { global = slot_vals } =
      Eval_result.List.map slots ~f:(fun slot -> exclave_
        match slot with
        | Typed.Expr.Pack_slot.Val e ->
          let%mapl_fun.Local_result { global = v } =
            eval t ~env ~level ~type_subst e
          in
          { global = Value.Val v }
        | Mut (Local ident) ->
          (match Env.find_slot env ~fallback:t.env ident with
           | This slot -> Eval_result.return (Value.Mut slot)
           | Null ->
             Eval_result.error_s
               [%message
                 "Pack: unbound local mutable variable" (ident : Typed.Ident.t)])
        | Mut (Toplevel tid) ->
          let ident = Typed.Toplevel_ident.to_ident tid in
          let%bindl.Local_result { global = () } =
            ensure_ready t ident ~loc:expr.loc
          in
          (match Env.find_slot env ~fallback:t.env ident with
           | This { value = Null } ->
             runtime_error
               ~loc:expr.loc
               (sprintf
                  "%s is used before its value is defined (a value may not \
                   depend on itself)"
                  (Typed.Ident.to_string ident))
           | This slot -> Eval_result.return (Value.Mut slot)
           | Null ->
             Eval_result.error_s
               [%message
                 "Pack: unbound toplevel mutable variable"
                   (tid : Typed.Toplevel_ident.t)])
        | Mut (Package_slot { pkg; index; _ }) ->
          let%bindl.Local_result { global = pkg_val } =
            eval t ~env ~level ~type_subst pkg
          in
          (match pkg_val with
           | Value.Package pkg_slots when index < Array.length pkg_slots ->
             (match pkg_slots.(index) with
              | Mut slot -> Eval_result.return (Value.Mut slot)
              | Val _ | Exn _ ->
                Eval_result.error_s
                  [%message "Pack: package slot is not mutable" (index : int)])
           | _ ->
             Eval_result.error_s
               [%message
                 "Pack: expected a package" (pkg_val : Value.t) (index : int)])
        | Exn (Static cn) -> Eval_result.return (Value.Exn (Static cn))
        | Exn (Local vr) ->
          let%bindl.Local_result { global = tag_val } =
            lookup_pkg_var t env vr ~loc:expr.loc
          in
          (match tag_val with
           | Value.Int id ->
             let name =
               Hashtbl.find t.fresh_exn_names id
               |> Option.value
                    ~default:
                      (Canonical_name.create (Module_path.program []) "<exn>")
             in
             Eval_result.return (Value.Exn (Generative { id; name }))
           | _ ->
             Eval_result.error_s
               [%message
                 "Pack: local exn tag is not an int" (tag_val : Value.t)])
        | Exn (Package_slot { pkg; index; _ }) ->
          let%bindl.Local_result { global = pkg_val } =
            eval t ~env ~level ~type_subst pkg
          in
          (match pkg_val with
           | Value.Package pkg_slots when index < Array.length pkg_slots ->
             (match pkg_slots.(index) with
              | Exn tag -> Eval_result.return (Value.Exn tag)
              | Val _ | Mut _ ->
                Eval_result.error_s
                  [%message
                    "Pack: package slot is not an exception" (index : int)])
           | _ ->
             Eval_result.error_s
               [%message
                 "Pack: expected a package" (pkg_val : Value.t) (index : int)]))
    in
    { global = Value.Package (Array.of_list slot_vals) }
  | Package_get { pkg; index; slot_kinds = _ } ->
    let%bindl.Local_result { global = pkg_val } =
      eval t ~env ~level ~type_subst pkg
    in
    (match pkg_val with
     | Value.Package slots when index < Array.length slots ->
       (match slots.(index) with
        | Val v -> Eval_result.return v
        | Mut _ | Exn _ ->
          Eval_result.error_s
            [%message
              "Package_get: slot is not an immutable value" (index : int)])
     | _ ->
       Eval_result.error_s
         [%message
           "Package_get: expected a package" (pkg_val : Value.t) (index : int)])
  | Package_get_mut { pkg; index; slot_kinds = _; content_ty = _ } ->
    let%bindl.Local_result { global = pkg_val } =
      eval t ~env ~level ~type_subst pkg
    in
    (match pkg_val with
     | Value.Package slots when index < Array.length slots ->
       (match slots.(index) with
        | Mut { value = This v } -> Eval_result.return v
        | Mut { value = Null } ->
          Eval_result.error_s
            [%message "Package_get_mut: slot is uninitialized" (index : int)]
        | Val _ | Exn _ ->
          Eval_result.error_s
            [%message "Package_get_mut: slot is not mutable" (index : int)])
     | _ ->
       Eval_result.error_s
         [%message
           "Package_get_mut: expected a package"
             (pkg_val : Value.t)
             (index : int)])
  | Package_set_mut { pkg; index; slot_kinds = _; content_ty = _; value } ->
    let%bindl.Local_result { global = pkg_val } =
      eval t ~env ~level ~type_subst pkg
    in
    let%bindl.Local_result { global = v } =
      eval t ~env ~level ~type_subst value
    in
    (match pkg_val with
     | Value.Package slots when index < Array.length slots ->
       (match slots.(index) with
        | Mut slot ->
          slot.value <- This v;
          Eval_result.return Value.Unit
        | Val _ | Exn _ ->
          Eval_result.error_s
            [%message "Package_set_mut: slot is not mutable" (index : int)])
     | _ ->
       Eval_result.error_s
         [%message
           "Package_set_mut: expected a package"
             (pkg_val : Value.t)
             (index : int)])
  | Package_addr { pkg; index; slot_kinds = _; content_ty = _ } ->
    let%bindl.Local_result { global = pkg_val } =
      eval t ~env ~level ~type_subst pkg
    in
    (match pkg_val with
     | Value.Package slots when index < Array.length slots ->
       (match slots.(index) with
        | Val v ->
          Eval_result.return
            (Value.Ptr { cell = Slot { Env.Slot.value = This v }; path = [] })
        | Mut slot ->
          Eval_result.return (Value.Ptr { cell = Slot slot; path = [] })
        | Exn _ ->
          Eval_result.error_s
            [%message "Package_addr: slot is an exception" (index : int)])
     | _ ->
       Eval_result.error_s
         [%message
           "Package_addr: expected a package" (pkg_val : Value.t) (index : int)])
  | Package_addr_mut { pkg; index; slot_kinds = _; content_ty = _ } ->
    let%bindl.Local_result { global = pkg_val } =
      eval t ~env ~level ~type_subst pkg
    in
    (match pkg_val with
     | Value.Package slots when index < Array.length slots ->
       (match slots.(index) with
        | Mut slot ->
          Eval_result.return (Value.Ptr { cell = Slot slot; path = [] })
        | Val _ | Exn _ ->
          Eval_result.error_s
            [%message "Package_addr_mut: slot is not mutable" (index : int)])
     | _ ->
       Eval_result.error_s
         [%message
           "Package_addr_mut: expected a package"
             (pkg_val : Value.t)
             (index : int)])
  | Fresh_exn { name } ->
    let id = t.next_fresh_exn_id in
    t.next_fresh_exn_id <- Int64.(id + 1L);
    Hashtbl.set t.fresh_exn_names ~key:id ~data:name;
    Eval_result.return (Value.Int id)
  | Dynamic_exn_construct { source; modalities = _; args } ->
    let%bindl.Local_result { global = tag } =
      match source with
      | Static cn -> Eval_result.return (Value.Exn_tag.Static cn)
      | Local vr ->
        let%bindl.Local_result { global = tag_val } =
          lookup_pkg_var t env vr ~loc:expr.loc
        in
        (match tag_val with
         | Value.Int id ->
           let name =
             Hashtbl.find t.fresh_exn_names id
             |> Option.value
                  ~default:
                    (Canonical_name.create (Module_path.program []) "<exn>")
           in
           Eval_result.return (Value.Exn_tag.Generative { id; name })
         | _ ->
           Eval_result.error_s
             [%message
               "Dynamic_exn_construct: local exn tag is not an int"
                 (tag_val : Value.t)])
      | Package_slot { pkg; index; slot_kinds = _ } ->
        let%bindl.Local_result { global = pkg_val } =
          eval t ~env ~level ~type_subst pkg
        in
        (match pkg_val with
         | Value.Package slots when index < Array.length slots ->
           (match slots.(index) with
            | Exn tag -> Eval_result.return tag
            | Val _ | Mut _ ->
              Eval_result.error_s
                [%message
                  "Dynamic_exn_construct: slot is not an exception"
                    (index : int)])
         | _ ->
           Eval_result.error_s
             [%message
               "Dynamic_exn_construct: expected a package"
                 (pkg_val : Value.t)
                 (index : int)])
    in
    let%bindl.Local_result { global = arg_vals } =
      eval_all t ~env ~level ~type_subst args
    in
    (match tag with
     | Static cn ->
       Eval_result.return
         (Value.Construct (Typed.Constructor_ref.exception_ cn, arg_vals))
     | Generative { id; name } ->
       Eval_result.return (Value.Dynamic_exn { id; name; args = arg_vals }))

and eval_all t ~env ~level ~type_subst exprs
  : Value.t list Eval_result.t @ local
  = exclave_
  Eval_result.List.map exprs ~f:(fun expr -> exclave_
    eval t ~env ~level ~type_subst expr)

and eval_fields
  : 'key.
  _
  -> env:_
  -> level:_
  -> type_subst:_
  -> ('key * Typed.Expr.t) list
  -> ('key * Value.t) list Eval_result.t @ local
  =
  fun t ~env ~level ~type_subst fields -> exclave_
  Eval_result.List.map fields ~f:(fun (key, expr) -> exclave_
    let%mapl_fun.Local_result { global = value } =
      eval t ~env ~level ~type_subst expr
    in
    { global = key, value })

and bind_let t ~env ~level ~type_subst ~ident ~args ~body
  : unit Eval_result.t @ local
  = exclave_
  Env.declare env ~ident;
  let%mapl_fun.Local_result { global = value } =
    match args with
    | [] -> eval t ~env ~level ~type_subst body
    | _ :: _ ->
      closure
        t
        ~env
        ~level
        ~type_subst
        ~viewpoint:t.viewpoint
        ~ident
        ~args
        ~body
  in
  { global = Env.set env ~ident ~value }

and coroutine_plan
  t
  ~env
  ~id
  ~level
  (expr : Typed.Expr.t)
  ~arg
  ~body
  ~reached
  ~instances
  ~unboxed_closure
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
    (* Its inlined copies of yielding functions have binders of their own. *)
    List.iter
      (Suspension_plan.exprs plan)
      ~f:(Scope.index_generic_lets (Env.scope env));
    List.iter
      (Suspension_plan.bindings plan)
      ~f:(Scope.index_generic_binding (Env.scope env));
    Hashtbl.set t.coroutine_plans ~key:id ~data:((expr, plan) :: plans);
    plan

(* Runs the frame at [cell]/[path] to its next suspension or its end, keeping it
   there [Running] meanwhile. *)
and resume_coroutine t ~loc ~cell ~path arg : Value.t Or_error.t =
  let open Or_error.Let_syntax in
  let%bind frame = Value.load ~cell ~path in
  match frame with
  | Coroutine { state = Done; _ } ->
    Error
      (Runtime_error.to_error
         (Runtime_error.raise_exn
            ~loc
            (Construct (prelude_exception "Coroutine_done", []))))
  | Coroutine { state = Running; _ } ->
    Error
      (Runtime_error.to_error
         (Runtime_error.raise_exn
            ~loc
            (Construct (prelude_exception "Coroutine_running", []))))
  | Coroutine ({ state = (Start | Suspended _) as state; _ } as co) ->
    let env = Env.extend co.env in
    let block =
      match state with
      | Start -> Suspension_plan.start co.plan
      | Suspended { resume; live } ->
        List.iter live ~f:(fun (ident, slot) -> Env.bind env ~ident slot);
        resume
      | Done | Running -> assert false
    in
    let%bind () =
      Value.store ~cell ~path ~value:(Coroutine { co with state = Running })
    in
    let finish state =
      Value.store ~cell ~path ~value:(Coroutine { co with state })
    in
    let caller_viewpoint = t.viewpoint in
    t.viewpoint <- co.viewpoint;
    let ran =
      Exn.protect
        ~f:(fun () -> run_blocks t co ~loc ~env ~block ~args:[ arg ])
        ~finally:(fun () -> t.viewpoint <- caller_viewpoint)
    in
    (match ran with
     | Ok (`Suspend (value, resume, env)) ->
       let%bind live =
         (Suspension_plan.suspension co.plan ~resume).live
         |> List.map ~f:(fun ident ->
           match Env.find_slot env ~fallback:t.env ident with
           | This slot -> Ok (ident, slot)
           | Null ->
             Or_error.error_s
               [%message
                 "A local live across a suspension is unbound"
                   (ident : Typed.Ident.t)])
         |> Or_error.all
       in
       let%map () = finish (Suspended { resume; live }) in
       step_value_of ~yield:true value
     | Ok (`Return value) ->
       let%map () = finish Done in
       step_value_of ~yield:false value
     | Error error ->
       let%bind () = finish Done in
       Error error)
  | _ -> Or_error.error_s [%message "Resumed a non-coroutine" (frame : Value.t)]

(* Applies [f] to [arg], to the end. *)
and call_value t f arg ~arg_ty ~type_subst ~loc : Value.t Or_error.t =
  match apply t f arg ~arg_ty ~type_subst ~loc with
  | Value value -> Ok value
  | Failed error -> Error error
  | Eval { env; level; type_subst; expr } ->
    Eval_result.to_or_error (run t ~env ~level ~type_subst expr) [@nontail]

(* [Copy] or [Free] of a frame: each value it holds goes through its instance,
   if it has one, and a copy holds the results in slots of its own. *)
and coroutine_frame_op
  t
  ~env
  ~level
  ~type_subst
  ~loc
  (op : Typed.Frame_op.t)
  frame
  ~captures
  ~live
  : Value.t Or_error.t
  =
  let open Or_error.Let_syntax in
  let through (instance : Typed.Expr.t option) value =
    match instance with
    | None -> Ok value
    | Some instance ->
      let%bind f =
        Eval_result.to_or_error (eval t ~env ~level ~type_subst instance)
      in
      let arg_ty =
        match Type.canonical_ty instance.ty with
        | TArrow (arg_ty, _, _) -> arg_ty
        | ty ->
          raise_s
            [%message "A frame's instance is not a function" (ty : Type.ty)]
      in
      call_value t f value ~arg_ty ~type_subst ~loc
  in
  let zip what idents instances =
    match List.zip idents instances with
    | Ok pairs -> Ok pairs
    | Unequal_lengths ->
      Or_error.error_s
        [%message "A frame's instances do not fit its plan" (what : string)]
  in
  match frame with
  | Value.Coroutine { state = Running; _ } ->
    Error
      (Runtime_error.to_error
         (Runtime_error.raise_exn
            ~loc
            (Construct (prelude_exception "Coroutine_running", []))))
  | Coroutine co ->
    (* What the frame's own literal stores, which another literal laid out
       alike, whose instances these are, stores alike. *)
    let%bind decl =
      let id = Suspension_plan.coroutine_id co.plan in
      match Frames.find_literal (Runtime_types.frames t.runtime_types) id with
      | Some decl -> Ok decl
      | None ->
        Or_error.error_s
          [%message "A frame's literal is unknown" (id : Coroutine_id.t)]
    in
    let held = Array.of_list decl.held in
    let is_stored index = Frame_decl.Held.is_stored held.(index) in
    let stored pairs =
      List.filter_map pairs ~f:(fun (index, ident) ->
        Option.some_if (is_stored index) ident)
    in
    let%bind plan_captures =
      match
        List.zip decl.layout.captures (Suspension_plan.captures co.plan)
      with
      | Ok pairs -> Ok pairs
      | Unequal_lengths ->
        Or_error.error_s [%message "A frame's captures do not fit its literal"]
    in
    let%bind captured = zip "captures" (stored plan_captures) captures in
    let%bind static =
      List.filter_map plan_captures ~f:(fun (index, ident) ->
        Option.some_if (not (is_stored index)) ident)
      |> List.map ~f:(fun ident ->
        let%map value = Env.lookup co.env ~fallback:t.env ~ident in
        ident, value)
      |> Or_error.all
    in
    let%bind captured =
      List.map captured ~f:(fun (ident, instance) ->
        let%bind value = Env.lookup co.env ~fallback:t.env ~ident in
        let%map value = through instance value in
        ident, value)
      |> Or_error.all
    in
    let%bind (state : Value.coroutine_state) =
      match co.state with
      | (Start | Done | Running) as state -> Ok state
      | Suspended { resume; live = slots } ->
        let suspension = Suspension_plan.suspension co.plan ~resume in
        let%bind indexed =
          match
            List.zip (List.nth_exn decl.layout.live suspension.index) slots
          with
          | Ok pairs -> Ok pairs
          | Unequal_lengths ->
            Or_error.error_s
              [%message "A frame's live locals do not fit its literal"]
        in
        let%bind instances =
          let stored_count =
            List.count indexed ~f:(fun (index, _) -> is_stored index)
          in
          let instances = List.nth_exn live suspension.index in
          if List.length instances = stored_count
          then Ok (Queue.of_list instances)
          else
            Or_error.error_s
              [%message "A frame's instances do not fit its plan" "live"]
        in
        let%map live =
          List.map indexed ~f:(fun (index, (ident, (slot : _ Env.Slot.t))) ->
            if not (is_stored index)
            then Ok (ident, slot)
            else (
              let instance = Queue.dequeue_exn instances in
              match slot.value with
              | _
                when Frame_decl.Held.Storage.equal held.(index).storage Pending
                -> Ok (ident, slot)
              | Null ->
                Or_error.error_s
                  [%message
                    "A frame's live local is unset" (ident : Typed.Ident.t)]
              | This value ->
                let%map value = through instance value in
                ident, { Env.Slot.value = This value }))
          |> Or_error.all
        in
        Value.Suspended { resume; live }
    in
    (match op with
     | Free -> Ok Value.Unit
     | Copy ->
       let env = Env.create ~scope:(Env.scope co.env) in
       List.iter (static @ captured) ~f:(fun (ident, value) ->
         Env.set env ~ident ~value);
       Ok (Value.Coroutine { co with env; state }))
  | _ ->
    Or_error.error_s [%message "Copied or freed a non-frame" (frame : Value.t)]

and step_value_of ~yield value : Value.t =
  Construct
    ( { Typed.Constructor_ref.type_name = Prelude_name.step
      ; name = (if yield then Prelude_name.yield else Prelude_name.return_)
      ; index = (if yield then 0 else 1)
      ; views = []
      }
    , [ value ] )

(* Each block entered binds in an env of its own, so a loop's next iteration
   does not overwrite the slots closures of the last one captured. *)
and run_blocks t (co : Value.coroutine) ~loc ~env ~block ~args =
  let open Or_error.Let_syntax in
  let level = co.level in
  let type_subst = co.type_subst in
  let eval_in env e =
    Eval_result.to_or_error (eval t ~env ~level ~type_subst e) [@nontail]
  in
  let bind env ident value =
    Env.declare env ~ident;
    Env.set env ~ident ~value
  in
  let match_in env (pattern : Typed.Pattern.t) value =
    List.iter (Typed.Pattern.idents pattern) ~f:(fun ident ->
      Env.declare env ~ident);
    Eval_result.to_or_error
      (match_pattern ~lookup_pkg:(lookup_pkg_var t env) env pattern value)
    [@nontail]
  in
  let base = env in
  let rec enter env block_id args =
    let block = Suspension_plan.block co.plan block_id in
    let%bind () = Budget.tail_step t.budget ~loc in
    (* Flattened onto the resume's env, so that a loop's envs do not chain. *)
    let env = Env.flatten env ~onto:base in
    List.iter2_exn block.params args ~f:(bind env);
    match run_block env block with
    | Ok (`Jump (env, target, args)) -> enter env target args
    | Ok (`Done result) -> Ok result
    | Error error ->
      (match Runtime_error.raised error with
       | None -> Error error
       | Some exn ->
         (match handle env block.handlers exn ~unhandled:error with
          | Ok (env, target) -> enter env target []
          | Error error -> Error error))
  and run_block env (block : Suspension_plan.Block.t) =
    let%bind () =
      List.fold_result
        block.stmts
        ~init:()
        ~f:(fun () (stmt : Suspension_plan.Stmt.t) ->
          match stmt with
          | Declare ident ->
            Env.declare env ~ident;
            Ok ()
          | Initialise { ident; value } ->
            let%map value = eval_in env value in
            Env.set env ~ident ~value
          | Let { ident; value } ->
            Env.declare env ~ident;
            let%map value = eval_in env value in
            Env.set env ~ident ~value
          | Let_mut { ident; value } ->
            let%map value = eval_in env value in
            bind env ident value
          | Drop value ->
            let%map (_ : Value.t) = eval_in env value in
            ()
          | Let_binding { ident; args; body; _ } ->
            Eval_result.to_or_error
              (bind_let t ~env ~level ~type_subst ~ident ~args ~body) [@nontail])
    in
    match block.terminator with
    | Return value ->
      let%map value = eval_in env value in
      `Done (`Return value)
    | Suspend { value; resume; loc = _ } ->
      let%map value = eval_in env value in
      `Done (`Suspend (value, resume, env))
    | Jump { target; args } ->
      let%map args = List.map args ~f:(eval_in env) |> Or_error.all in
      `Jump (env, target, args)
    | Match { scrutinee; cases } ->
      let%bind value = eval_in env scrutinee in
      let rec go = function
        | [] ->
          Error
            (Runtime_error.to_error
               (Runtime_error.create
                  ~loc:scrutinee.loc
                  ("Match failure: no case matches the value "
                   ^ Value.to_string_for_message value)))
        | (pattern, target) :: cases ->
          let arm_env = Env.extend env in
          let%bind matched = match_in arm_env pattern value in
          if matched then Ok (`Jump (arm_env, target, [])) else go cases
      in
      go cases
  and handle env handlers exn ~unhandled =
    match (handlers : Suspension_plan.Handler.t list) with
    | [] -> Error unhandled
    | { cases } :: outer ->
      let rec go = function
        | [] -> handle env outer exn ~unhandled
        | (pattern, target) :: cases ->
          let arm_env = Env.extend env in
          let%bind matched = match_in arm_env pattern exn in
          if matched then Ok (arm_env, target) else go cases
      in
      go cases
  in
  enter env block args

and closure t ~env ~level ~type_subst ~viewpoint ~ident ~args ~body
  : Value.t Eval_result.t @ local
  = exclave_
  let scope = Env.scope env in
  let captures =
    Scope.closure_captures scope ~param:ident ~body ~find:(fun () ->
      captures ~ident ~args ~body)
  in
  match Env.of_captures env ~fallback:t.env ~captures with
  | Ok env ->
    Eval_result.return
      (Value.Function { args; body; env; level; type_subst; viewpoint })
  | Error error -> Eval_result.error error

(* Checks [code] as [Stag.Code.run] runs it: a copy with fresh binders, a level
   below the code's, checked at [run_ty] where it runs: what runs, at its level,
   in the scope of its binders, as each run checks it anew. A [run_ty] that is
   still a scheme is not checked against: the copy would keep its variables
   after the check. Without a checker, [code] itself runs. *)
and check_run t (code : Value.code) ~run_ty ~modes
  : (Typed.Expr.t * int * Scope.t * Value.captured Typed.Ident.Map.t) Or_error.t
  =
  match t.check_code with
  | None -> Ok (code.expr, code.level, code.scope, code.persistent)
  | Some check_code ->
    let scope = Scope.child code.scope in
    let ty =
      Option.filter run_ty ~f:(fun ty -> not (Type.has_generic_variable ty))
      |> Option.map ~f:(Mode_instance.close modes ~id:t.fresh_type_id)
    in
    Code_instantiate.with_run_copy
      (instantiate_ctx t)
      code.expr
      ~captured:(Map.keys code.persistent)
      ~viewpoint:code.viewpoint
      ~level:code.level
      ~compile_time:(Phase.is_compile_time t.phase)
      ~f:(fun copy ~run_level ~owner ~captured ->
        let persistent =
          Map.to_alist code.persistent
          |> List.map ~f:(fun (ident, value) ->
            Map.find_exn captured ident, value)
          |> Typed.Ident.Map.of_alist_exn
        in
        let%map checked =
          check_code
            { Run_code.expr =
                Typed { expr = copy; captures = Value.captures persistent }
            ; owner
            }
            ~ty
            ~level:run_level
        in
        checked, run_level, scope, persistent)

and code_inner_ty t ~type_subst (arg_ty : Type.ty) =
  let inst = Type_subst.apply type_subst ~fresh_id:t.fresh_type_id arg_ty in
  match head_expand t inst with
  | Type.TCode { inner; _ } -> Some inner
  | _ -> None

and apply t (f : Value.t) arg ~arg_ty ~type_subst ~loc : Next.t =
  match f with
  | Function { args = param :: args; body; env; level; type_subst; viewpoint }
    ->
    let env = Env.extend env in
    Env.set env ~ident:param ~value:arg;
    (match args with
     | [] ->
       t.viewpoint <- viewpoint;
       exclave_ Eval { env; level; type_subst; expr = body }
     | _ :: _ ->
       exclave_
       Value (Function { args; body; env; level; type_subst; viewpoint }))
  | Intrinsic { intrinsic = Run; applied = []; viewpoint = _ } ->
    (match arg with
     | Code ({ expr; level; _ } as code) ->
       let run_ty = code_inner_ty t ~type_subst arg_ty in
       (match check_run t code ~run_ty ~modes:(Type_subst.modes type_subst) with
        | Error error -> exclave_ Next.of_local_result (Eval_result.error error)
        | Ok (expr, level, scope, persistent) ->
          Scope.index_generic_lets scope expr;
          let env = Env.create ~scope in
          Map.iteri persistent ~f:(fun ~key ~data:{ value; entry } ->
            Env.set env ~ident:key ~value;
            Scope.add_embedded scope ~ident:key ~entry);
          let type_subst =
            Type_subst.global
              (match run_ty with
               | None -> code.type_subst
               | Some instance ->
                 Type_subst.match_scheme
                   ~aliases:(Runtime_types.resolver t.runtime_types)
                   ~fresh_id:t.fresh_type_id
                   ~parent:code.type_subst
                   ~caller:Type_subst.empty_global
                   ~observed:true
                   ~scheme:expr.ty
                   ~instance)
          in
          exclave_ Eval { env; level; type_subst; expr })
     | _ ->
       raise_s
         [%message "Intrinsic applied to an ill-typed argument" (arg : Value.t)])
  | _ ->
    exclave_
    Next.of_local_result (apply_non_function t f arg ~arg_ty ~type_subst ~loc)

and apply_non_function t (f : Value.t) arg ~arg_ty ~type_subst ~loc
  : Value.t Eval_result.t @ local
  = exclave_
  match f with
  | Prim { prim; applied } ->
    let applied = arg :: applied in
    if List.length applied < Prim.arity prim
    then Eval_result.return (Value.Prim { prim; applied })
    else (
      match prim_args applied with
      | Null ->
        Eval_result.error_s
          [%message
            "Prim applied to a non-base value"
              (prim : Prim.t)
              (applied : Value.t list)]
      | This _ when Prim.run_time_only prim && Phase.is_compile_time t.phase ->
        runtime_error
          ~loc
          (sprintf "%s can't be called at compile time" (Prim.name prim))
      | This args ->
        (match
           Prim.apply
             prim
             ~io:{ output = t.output; input = t.input; argv = t.argv }
             args
         with
         | Ok result -> Eval_result.return (Syntax_value.of_prim result)
         | Error exn -> raise_exn ~loc (prim_exception exn)))
  | External { symbol; kind; applied } ->
    let applied = arg :: applied in
    if List.length applied < External_kind.arity kind
    then Eval_result.return (Value.External { symbol; kind; applied })
    else (
      match kind with
      | Js _ ->
        runtime_error
          ~loc
          (sprintf
             "JS external %S cannot be called outside the JS backend"
             symbol)
      | C { signature; at_compile_time } ->
        (match
           C_call.call
             t.c_functions
             ~symbol
             ~signature
             ~at_compile_time
             ~is_compile_time:(Phase.is_compile_time t.phase)
             (List.rev applied)
         with
         | Ok result -> Eval_result.return result
         | Error (Sys_error message) ->
           raise_exn ~loc (prim_exception (Sys_error message))
         | Error (Failure message) ->
           raise_exn ~loc (prim_exception (Failure message))
         | Error (Runtime_error message) -> runtime_error ~loc message))
  | Intrinsic { intrinsic; applied; viewpoint = intrinsic_vp } ->
    let applied = arg :: applied in
    if List.length applied < Intrinsic.arity intrinsic
    then
      Eval_result.return
        (Value.Intrinsic { intrinsic; applied; viewpoint = intrinsic_vp })
    else (
      let args = List.rev applied in
      let option_none =
        Value.Construct
          ( { Typed.Constructor_ref.type_name =
                Prelude_type.canonical_name Option
            ; name = Prelude_type.Constructor.canonical_name None_
            ; index = 0
            ; views = []
            }
          , [] )
      in
      let option_some v =
        Value.Construct
          ( { Typed.Constructor_ref.type_name =
                Prelude_type.canonical_name Option
            ; name = Prelude_type.Constructor.canonical_name Some_
            ; index = 1
            ; views = []
            }
          , [ v ] )
      in
      match intrinsic, args with
      | Type_expr, [ Type ty ] ->
        Eval_result.return (Syntax_value.Type_expr.to_value ty)
      | Layout_size_of, [ Type _ ] ->
        let fresh_id = t.fresh_type_id in
        let inst =
          head_expand t (Type_subst.apply type_subst ~fresh_id arg_ty)
        in
        (match Type.canonical_ty inst with
         | TCon (name, [ ATy target_ty ])
           when Canonical_name.equal name Prelude_name.Stag.Type.t ->
           let target_ty =
             Type_subst.apply type_subst ~fresh_id (head_expand t target_ty)
           in
           (match Runtime_types.layout t.runtime_types target_ty with
            | Ok layout ->
              Eval_result.return
                (Value.Int (Int64.of_int (Layout.bytes layout)))
            | Error (Unresolved_ty _ | Unresolved_row _ | Unresolved_presence _)
              ->
              runtime_error
                ~loc
                (sprintf
                   "Stag.Layout.size_of's type is unconstrained: annotate it \
                    (%s)"
                   (Type.to_string_hum target_ty))
            | Error err ->
              Eval_result.error_s
                [%message
                  "Treewalk: Stag.Layout.size_of layout failed"
                    ~ty:(Type.to_string_hum target_ty : string)
                    (err : Runtime_types.Error.t)])
         | _ ->
           Eval_result.error_s
             [%message
               "Treewalk: expected Stag.Type.t argument for Stag.Layout.size_of"
                 ~ty:(Type.to_string_hum inst : string)])
      | ( ( Type_ref_name
          | Constructor_ref_name
          | Field_ref_name
          | Value_ref_name )
        , [ Ref ref_ ] ) ->
        Eval_result.return (Value.String (Decl_ref.short_name ref_))
      | Type_ref_path, [ Ref ref_ ] ->
        (match
           match t.phase with
           | Compile_time { type_path; _ } -> type_path ref_
           | Run_time | Expect_test _ -> Decl_ref.root_path_opt ref_
         with
         | Some path -> Eval_result.return (Syntax_value.type_ref_path path)
         | None ->
           runtime_error
             ~loc
             "Stag.Type_ref.path: local or package type has no global path")
      | Raise, [ exn ] -> raise_exn ~loc exn
      | Exit, [ Int code ] ->
        if Phase.is_compile_time t.phase
        then runtime_error ~loc "exit can't be called at compile time"
        else if Int64.(code < 0L || code > 255L)
        then
          runtime_error
            ~loc
            (sprintf "exit %Ld: the exit code must be in 0..255" code)
        else
          Eval_result.error
            (Runtime_error.to_error
               { Runtime_error.loc; kind = Exited (Int64.to_int_trunc code) })
      | Coroutine_resume, [ Ptr { cell; path }; arg ] ->
        Eval_result.of_or_error (resume_coroutine t ~loc ~cell ~path arg)
      | Ptr_make, [ value ] -> Eval_result.return (Value.ptr value)
      | Box_make, [ value ] -> Eval_result.return (Value.Box value)
      | (Assume_global | Opaque_identity), [ value ] -> Eval_result.return value
      | Transmute, [ _ ] ->
        runtime_error
          ~loc
          "Unsafe.transmute is not supported by Treewalk, whose values have no \
           layout"
      | Array_length, [ Array buf ] ->
        Eval_result.return
          (Value.Int (Int64.of_int (Value.Array_buf.length buf)))
      | Array_capacity, [ Array buf ] ->
        Eval_result.return
          (Value.Int (Int64.of_int (Value.Array_buf.capacity buf)))
      | Array_get, [ Array buf; Int i ] ->
        (match Value.Array_buf.get buf i with
         | Some value -> Eval_result.return value
         | None ->
           raise_exn
             ~loc
             (prim_exception (Invalid_argument "index out of bounds")))
      | Array_set, [ Array buf; Int i; value ] ->
        if Value.Array_buf.set buf i value
        then Eval_result.return Value.Unit
        else
          raise_exn
            ~loc
            (prim_exception (Invalid_argument "index out of bounds"))
      | Array_make, [ Int n; value ] ->
        let%bindl.Local_result { global = layout } =
          array_layout t ~type_subst ~ty:(`Element arg_ty)
        in
        (match Value.Array_buf.make ?layout n value with
         | Some buf -> Eval_result.return (Value.Array buf)
         | None ->
           raise_exn ~loc (prim_exception (Invalid_argument "Array.make")))
      | Array_push, [ Array buf; value ] ->
        (match Value.Array_buf.push buf value ~dummy:Value.Unit with
         | Some () -> Eval_result.return Value.Unit
         | None ->
           raise_exn
             ~loc
             (prim_exception (Invalid_argument "Array.push: capacity overflow")))
      | Array_pop, [ Array buf ] ->
        (match Value.Array_buf.pop buf with
         | None -> Eval_result.return option_none
         | Some value -> Eval_result.return (option_some value))
      | Array_clear, [ Array buf ] ->
        Value.Array_buf.clear buf;
        Eval_result.return Value.Unit
      | Array_copy, [ Array buf ] ->
        Eval_result.return
          (Value.Array (Value.Array_buf.copy buf ~dummy:Value.Unit))
      | Int_lsl, [ Int a; Int b ] ->
        if Int64.(b < 0L || b >= 64L)
        then
          runtime_error ~loc "Unsafe.Int.lsl: shift amount out of range 0..63"
        else
          Eval_result.return
            (Value.Int (Int64.shift_left a (Int64.to_int_trunc b)))
      | Int_lsr, [ Int a; Int b ] ->
        if Int64.(b < 0L || b >= 64L)
        then
          runtime_error ~loc "Unsafe.Int.lsr: shift amount out of range 0..63"
        else
          Eval_result.return
            (Value.Int (Int64.shift_right_logical a (Int64.to_int_trunc b)))
      | Int_asr, [ Int a; Int b ] ->
        if Int64.(b < 0L || b >= 64L)
        then
          runtime_error ~loc "Unsafe.Int.asr: shift amount out of range 0..63"
        else
          Eval_result.return
            (Value.Int (Int64.shift_right a (Int64.to_int_trunc b)))
      | Int_udiv, [ Int a; Int b ] ->
        if Int64.equal b 0L
        then runtime_error ~loc "Unsafe.Int.udiv: division by zero"
        else Eval_result.return (Value.Int (Stdlib.Int64.unsigned_div a b))
      | Int_urem, [ Int a; Int b ] ->
        if Int64.equal b 0L
        then runtime_error ~loc "Unsafe.Int.urem: division by zero"
        else Eval_result.return (Value.Int (Stdlib.Int64.unsigned_rem a b))
      | Int_sdiv, [ Int a; Int b ] ->
        if Int64.equal b 0L
        then runtime_error ~loc "Unsafe.Int.sdiv: division by zero"
        else if Int64.(a = min_value && b = -1L)
        then runtime_error ~loc "Unsafe.Int.sdiv: signed division overflow"
        else Eval_result.return (Value.Int (Int64.( / ) a b))
      | Int_srem, [ Int a; Int b ] ->
        if Int64.equal b 0L
        then runtime_error ~loc "Unsafe.Int.srem: division by zero"
        else if Int64.(a = min_value && b = -1L)
        then runtime_error ~loc "Unsafe.Int.srem: signed remainder overflow"
        else Eval_result.return (Value.Int (Int64.rem a b))
      | Raw_ptr_of_int, [ Int n ] -> Eval_result.return (Value.Raw_ptr n)
      | Raw_ptr_to_int, [ Raw_ptr p ] -> Eval_result.return (Value.Int p)
      | Raw_ptr_is_null, [ Raw_ptr p ] ->
        Eval_result.return (Value.Bool (Int64.equal p 0L))
      | Raw_ptr_equal, [ Raw_ptr a; Raw_ptr b ] ->
        Eval_result.return (Value.Bool (Int64.equal a b))
      | Raw_ptr_lt, [ Raw_ptr a; Raw_ptr b ] ->
        Eval_result.return
          (Value.Bool
             (Int64.compare
                (Int64.bit_xor a Int64.min_value)
                (Int64.bit_xor b Int64.min_value)
              < 0))
      | Raw_ptr_le, [ Raw_ptr a; Raw_ptr b ] ->
        Eval_result.return
          (Value.Bool
             (Int64.compare
                (Int64.bit_xor a Int64.min_value)
                (Int64.bit_xor b Int64.min_value)
              <= 0))
      | Raw_ptr_add, [ Raw_ptr p; Int off ] ->
        Eval_result.return (Value.Raw_ptr (Int64.( + ) p off))
      | Offset_compose, [ Offset outer; Offset inner ] ->
        Eval_result.return (Value.Offset (outer @ inner))
      | Raw_ptr_sub, [ Raw_ptr a; Raw_ptr b ] ->
        Eval_result.return (Value.Int (Int64.( - ) a b))
      | ( ( Raw_ptr_load_u8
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
          | Raw_ptr_static_buf )
        , _ ) ->
        runtime_error
          ~loc
          (sprintf
             "%s is only supported in native compilation"
             (Intrinsic.public_name intrinsic))
      | Erase, [ Code { expr; viewpoint; _ } ] ->
        let sealed_ty = code_inner_ty t ~type_subst arg_ty in
        let caller_vp = Option.first_some intrinsic_vp t.viewpoint in
        (match
           Erase.code
             ?seal:t.viewpoint_seal
             ~code_vp:viewpoint
             ~caller_vp
             ~sealed_ty
             expr
         with
         | Ok expr -> Eval_result.return (Syntax_value.Expr.to_value expr)
         | Error Reached_error -> reached_error ~loc
         | Error (Inexpressible error) ->
           runtime_error
             ~loc
             (sprintf
                "%s: %s"
                (Intrinsic.public_name intrinsic)
                (Error.to_string_hum error)))
      | Type_decl, [ Ref (Decl { kind = Type; name }) ] ->
        (match t.phase with
         | Compile_time { reflect; _ } -> Eval_result.of_or_error (reflect name)
         | Run_time | Expect_test _ ->
           runtime_error
             ~loc
             (sprintf
                "%s is only available at compile time"
                (Intrinsic.public_name intrinsic)))
      | _ ->
        raise_s
          [%message
            "Intrinsic applied to an ill-typed argument"
              (intrinsic : Intrinsic.t)
              (args : Value.t list)])
  | _ -> Eval_result.error_s [%message "Applied a non-function" (f : Value.t)]

and lookup_pkg_var t env (vr : Typed.Var_ref.t) ~loc
  : Value.t Eval_result.t @ local
  = exclave_
  match vr with
  | Bound binder | Persistent binder ->
    lookup t env (Typed.Binder.ident binder) ~loc
  | By_symbol ident -> lookup t env (Typed.Toplevel_ident.to_ident ident) ~loc
  | Free _ | Prim _ | Intrinsic _ ->
    Eval_result.error_s
      [%message
        "Package_exception: non-variable package" (vr : Typed.Var_ref.t)]

and eval_match t ~env ~level ~type_subst value cases ~loc : Next.t =
  match cases with
  | [] ->
    exclave_
    Next.of_local_result
      (runtime_error
         ~loc
         ("Match failure: no case matches the value "
          ^ Value.to_string_for_message value))
  | (pattern, body) :: cases ->
    (match
       match_pattern ~lookup_pkg:(lookup_pkg_var t env) env pattern value
     with
     | Error { global = error } -> exclave_ Failed error
     | Ok { global = true } ->
       exclave_ Eval { env; level; type_subst; expr = body }
     | Ok { global = false } ->
       exclave_ eval_match t ~env ~level ~type_subst value cases ~loc)

and handle t ~env ~level ~type_subst exn cases ~unhandled : Next.t =
  match cases with
  | [] -> exclave_ Failed unhandled
  | (pattern, body) :: cases ->
    (match match_pattern ~lookup_pkg:(lookup_pkg_var t env) env pattern exn with
     | Error { global = error } -> exclave_ Failed error
     | Ok { global = true } ->
       exclave_ Eval { env; level; type_subst; expr = body }
     | Ok { global = false } ->
       exclave_ handle t ~env ~level ~type_subst exn cases ~unhandled)

(* The code [expr] is in a quote built at [level], [depth] quotes in. Splices at
   [depth] 1 are evaluated now, and the values of persistent binders of [level]
   or below are embedded under fresh idents. Building allocates the code anyway,
   so it uses [Or_error.t]s, as [map_children] does. *)
and build t ~env ~level ~type_subst ~viewpoint ~embedded ~depth expr
  : Typed.Expr.t Or_error.t
  =
  Budget.step t.budget ~loc:expr.loc ~f:(fun () ->
    build_step t ~env ~level ~type_subst ~viewpoint ~embedded ~depth expr)
  [@nontail]

and build_step
  t
  ~env
  ~level
  ~type_subst
  ~viewpoint
  ~(embedded : Embedded.t)
  ~depth
  (expr : Typed.Expr.t)
  : Typed.Expr.t Or_error.t
  =
  let embed_persistent ~loc ident =
    match Hashtbl.find embedded.renames ident with
    | Some renamed -> Ok renamed
    | None ->
      (match lookup t env ident ~loc with
       | Error { global = error } -> Error error
       | Ok { global = value } ->
         let entry =
           capture_entry
             t
             ~env
             ~type_subst
             ~visiting:Typed.Ident.Set.empty
             ident
         in
         let capture_ty : Type.ty =
           match entry with
           | Plain { ty; modes = _ }
           | Polymorphic { ty; modes = _; reaches = _ } -> ty
         in
         let renamed =
           Typed.Ident.refresh
             t.stamps
             ident
             ~info:{ (ok_exn (Typed.Ident.info ident)) with ty = capture_ty }
         in
         Hashtbl.set embedded.renames ~key:ident ~data:renamed;
         Embedded.add embedded ~ident:renamed ~captured:{ value; entry };
         Ok renamed)
  in
  let map_list xs ~f =
    List.fold_result xs ~init:[] ~f:(fun acc x ->
      let%map y = f x in
      y :: acc)
    >>| List.rev
  in
  let embed_var_ref ~loc (vr : Typed.Var_ref.t) : Typed.Var_ref.t Or_error.t =
    match vr with
    | Persistent (Local ident)
      when (ok_exn (Typed.Ident.info ident)).level <= level ->
      let%map renamed = embed_persistent ~loc ident in
      Typed.Var_ref.Persistent (Local renamed)
    | _ -> Ok vr
  in
  let rec build_pat (p : Typed.Pattern.t) : Typed.Pattern.t Or_error.t =
    match p.desc with
    | Dynamic_exception { tag; arg_tys; modalities; args } ->
      let%bind tag =
        match tag with
        | Local vr ->
          let%map vr = embed_var_ref ~loc:p.loc vr in
          Typed.Exn_tag_ref.Local vr
        | Package_slot { pkg; index; slot_kinds } ->
          let%map pkg = embed_var_ref ~loc:p.loc pkg in
          Typed.Exn_tag_ref.Package_slot { pkg; index; slot_kinds }
      in
      let%map args = map_list args ~f:build_pat in
      { p with desc = Dynamic_exception { tag; arg_tys; modalities; args } }
    | Tuple ps ->
      let%map ps = map_list ps ~f:build_pat in
      { p with desc = Tuple ps }
    | Array { items; open_ } ->
      let%map items = map_list items ~f:build_pat in
      { p with desc = Array { items; open_ } }
    | Deref inner ->
      let%map inner = build_pat inner in
      { p with desc = Deref inner }
    | Construct (ctor, ps) ->
      let%map ps = map_list ps ~f:build_pat in
      { p with desc = Construct (ctor, ps) }
    | Record fields ->
      let%map fields = map_fields fields ~f:build_pat in
      { p with desc = Record fields }
    | Poly_variant (tag, Some arg) ->
      let%map arg = build_pat arg in
      { p with desc = Poly_variant (tag, Some arg) }
    | Poly_record { fields; rest } ->
      let%map fields = map_fields fields ~f:build_pat in
      { p with desc = Poly_record { fields; rest } }
    | Or (l, r) ->
      let%bind l = build_pat l in
      let%map r = build_pat r in
      { p with desc = Or (l, r) }
    | Error ps ->
      let%map ps = map_list ps ~f:build_pat in
      { p with desc = Error ps }
    | Any | Var _ | Lit _ | Poly_variant (_, None) -> Ok p
  in
  match expr.desc with
  | Var (Persistent (Local ident), views)
    when (ok_exn (Typed.Ident.info ident)).level <= level ->
    let%map renamed = embed_persistent ~loc:expr.loc ident in
    { expr with desc = Var (Persistent (Local renamed), views) }
  | Pack { slots; slot_kinds } ->
    let build_sub e =
      build t ~env ~level ~type_subst ~viewpoint ~embedded ~depth e
    in
    let%map slots =
      map_list slots ~f:(function
        | Typed.Expr.Pack_slot.Val e ->
          let%map e = build_sub e in
          Typed.Expr.Pack_slot.Val e
        | Mut (Package_slot s) ->
          let%map pkg = build_sub s.pkg in
          Typed.Expr.Pack_slot.Mut (Package_slot { s with pkg })
        | Mut (Local _ | Toplevel _) as slot -> Ok slot
        | Exn (Static _) as slot -> Ok slot
        | Exn (Local vr) ->
          let%map vr = embed_var_ref ~loc:expr.loc vr in
          Typed.Expr.Pack_slot.Exn (Local vr)
        | Exn (Package_slot s) ->
          let%map pkg = build_sub s.pkg in
          Typed.Expr.Pack_slot.Exn (Package_slot { s with pkg }))
    in
    { expr with desc = Pack { slots; slot_kinds } }
  | Dynamic_exn_construct { source; modalities; args } ->
    let build_sub e =
      build t ~env ~level ~type_subst ~viewpoint ~embedded ~depth e
    in
    let%bind source =
      match source with
      | Static _ as s -> Ok s
      | Local vr ->
        let%map vr = embed_var_ref ~loc:expr.loc vr in
        Typed.Expr.Exn_source.Local vr
      | Package_slot s ->
        let%map pkg = build_sub s.pkg in
        Typed.Expr.Exn_source.Package_slot { s with pkg }
    in
    let%map args = map_list args ~f:build_sub in
    { expr with desc = Dynamic_exn_construct { source; modalities; args } }
  | Match { scrutinee; cases; exception_cases } ->
    let build_sub e =
      build t ~env ~level ~type_subst ~viewpoint ~embedded ~depth e
    in
    let build_cases cs =
      map_list cs ~f:(fun (p, body) ->
        let%bind p = build_pat p in
        let%map body = build_sub body in
        p, body)
    in
    let%bind scrutinee = build_sub scrutinee in
    let%bind cases = build_cases cases in
    let%map exception_cases = build_cases exception_cases in
    { expr with desc = Match { scrutinee; cases; exception_cases } }
  | Splice { code; subs } when depth = 1 ->
    let%bind (code : Value.code) = eval_code t ~env ~level ~type_subst code in
    let%bind (subs : Typed.Expr.t Typed.Expr.Subs.t) =
      match subs with
      | Explicit subs ->
        let%map subs =
          map_fields
            subs
            ~f:(build t ~env ~level ~type_subst ~viewpoint ~embedded ~depth)
        in
        Typed.Expr.Subs.Explicit subs
      | Implicit _ -> Ok subs
    in
    Map.iteri code.persistent ~f:(fun ~key ~data ->
      Embedded.add embedded ~ident:key ~captured:data);
    Code_instantiate.splice_code
      (instantiate_ctx t)
      code.expr
      ~code_viewpoint:code.viewpoint
      ~splice_viewpoint:viewpoint
      ~sealed_ty:(Type_subst.apply type_subst ~fresh_id:t.fresh_type_id expr.ty)
      ~loc:expr.loc
      ~subs
      ~level:(level + 1)
  | Quote { body; viewpoint = inner_vp } ->
    let%map body =
      build
        t
        ~env
        ~level
        ~type_subst
        ~viewpoint:inner_vp
        ~embedded
        ~depth:(depth + 1)
        body
    in
    { expr with desc = Quote { body; viewpoint = inner_vp } }
  | _ ->
    map_children ~depth expr ~f:(fun ~depth ->
      build t ~env ~level ~type_subst ~viewpoint ~embedded ~depth)

and eval_code t ~env ~level ~type_subst code =
  Eval_result.to_or_error
    (let%bindl.Local_result { global = value } =
       eval t ~env ~level ~type_subst code
     in
     code_of_value value) [@nontail]
;;

let in_phase t phase ~f =
  let outer = t.phase in
  t.phase <- phase;
  Exn.protect
    ~f:(fun () -> Budget.protect_depth t.budget ~f)
    ~finally:(fun () -> t.phase <- outer)
;;

let at_compile_time t ~(reflect : Reflector.t) ~f =
  in_phase
    t
    (Compile_time
       { type_path = reflect.type_path
       ; reflect =
           (fun name ->
             let%map ({ decl; decl_type } : Reflected_decl.Reflection.t) =
               reflect.decl name
             in
             Syntax_value.reflected_decl decl ~decl_type)
       })
    ~f
;;

let splice t ~code ~owner ~level ~viewpoint ~entry ~reflect =
  at_compile_time t ~reflect ~f:(fun () ->
    let outer_vp = t.viewpoint in
    t.viewpoint <- Some viewpoint;
    Exn.protect
      ~finally:(fun () -> t.viewpoint <- outer_vp)
      ~f:(fun () ->
        Scope.index_generic_lets t.root code;
        let%bind (code : Value.code) =
          eval_code
            t
            ~env:(Env.create ~scope:t.root)
            ~level
            ~type_subst:Type_subst.empty_global
            code
        in
        Map.iteri
          code.persistent
          ~f:(fun ~key ~data:({ value; entry } : Value.captured) ->
            Env.set t.env ~ident:key ~value;
            Scope.add_embedded t.root ~ident:key ~entry);
        let%map expr =
          Code_instantiate.toplevel_splice
            (instantiate_ctx t)
            code.expr
            ~owner
            ~code_viewpoint:code.viewpoint
            ~splice_viewpoint:viewpoint
            ~entry
        in
        expr, Value.captures code.persistent))
;;

let eval_global t ~env ~level expr =
  Scope.index_generic_lets (Env.scope env) expr;
  Eval_result.to_or_error
    (eval t ~env ~level ~type_subst:Type_subst.empty_global expr) [@nontail]
;;

let apply_syntax
  (type a b)
  t
  ?viewpoint
  (fn : Value.t)
  ~(input_kind : a Generated_syntax.t)
  ~(input : a)
  ~(output_kind : b Generated_syntax.t)
  ~loc
  ~reflect
  : b Or_error.t
  =
  let%bind arg =
    Or_error.try_with (fun () -> Value.of_syntax input_kind input)
  in
  let arg_ty = Generated_syntax.ty input_kind in
  let%bind result =
    at_compile_time t ~reflect ~f:(fun () ->
      let prev_vp = t.viewpoint in
      t.viewpoint <- viewpoint;
      Exn.protect
        ~finally:(fun () -> t.viewpoint <- prev_vp)
        ~f:(fun () ->
          let%bind () = Budget.enter t.budget ~loc in
          Exn.protect
            ~finally:(fun () -> Budget.exit t.budget)
            ~f:(fun () ->
              match
                apply t fn arg ~arg_ty ~type_subst:Type_subst.empty_global ~loc
              with
              | Value value -> Ok value
              | Failed error -> Error error
              | Eval { env; level; type_subst; expr } ->
                Eval_result.to_or_error
                  (run t ~env ~level ~type_subst expr) [@nontail])))
  in
  Value.to_syntax output_kind result ~loc
;;

let run t ?viewpoint expr ~level ~reflect =
  at_compile_time t ~reflect ~f:(fun () ->
    let prev_vp = t.viewpoint in
    t.viewpoint <- viewpoint;
    Exn.protect
      ~f:(fun () -> eval_global t ~env:(Env.create ~scope:t.root) ~level expr)
      ~finally:(fun () -> t.viewpoint <- prev_vp))
;;

let run_expect_test t ({ body; _ } : Typed.Expect_test.t) ~on_expect =
  in_phase
    t
    (Expect_test { on_expect })
    ~f:(fun () ->
      eval_global t ~env:(Env.create ~scope:t.root) ~level:0 body
      |> Or_error.ignore_m)
;;

let eval_expr ?(bindings = []) t expr =
  let env = Env.create ~scope:t.root in
  List.iter bindings ~f:(fun (ident, value) -> Env.set env ~ident ~value);
  Budget.protect_depth t.budget ~f:(fun () -> eval_global t ~env ~level:0 expr)
;;

let find t ~ident = Env.lookup t.env ~ident

let eval_toplevel t ~ident =
  Budget.protect_depth t.budget ~f:(fun () ->
    Eval_result.to_or_error (force t ident) [@nontail])
;;

let collect t = Observes_modes.Memo.clean t.observes_memo
let runtime_types t = t.runtime_types
let fresh_exn_name t id = Hashtbl.find t.fresh_exn_names id
let stamps t = t.stamps

let find_slot t ~ident =
  match Env.find_slot t.env ~fallback:t.env ident with
  | This slot -> Some slot
  | Null -> None
;;

let table_sizes t =
  Scope.table_sizes t.root
  @ [ "followed_lets", Hash_set.length t.followed_lets ]
;;

let fresh_type_id t = t.fresh_type_id ()
