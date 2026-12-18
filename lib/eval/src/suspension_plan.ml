open! Import

module Block_id = struct
  include Int

  let to_int t = t
end

module Stmt = struct
  module Binding = struct
    type t =
      { ident : Typed.Ident.t
      ; args : Typed.Ident.t list
      ; generalized : bool
      ; body : Typed.Expr.t
      ; loc : Loc.t
      ; made : Typed.Expr.Made.t
      }
    [@@deriving sexp_of]
  end

  type t =
    | Declare of Typed.Ident.t
    (** A recursive value whose initialiser suspends. *)
    | Initialise of
        { ident : Typed.Ident.t
        ; value : Typed.Expr.t
        }
    | Let of
        { ident : Typed.Ident.t
        ; value : Typed.Expr.t
        }
    | Let_mut of
        { ident : Typed.Ident.t
        ; value : Typed.Expr.t
        }
    | Drop of Typed.Expr.t
    | Let_binding of Binding.t
  [@@deriving sexp_of]

  let binds = function
    | Declare ident
    | Let { ident; _ }
    | Let_mut { ident; _ }
    | Let_binding { ident; _ } -> Some ident
    | Drop _ | Initialise _ -> None
  ;;

  let exprs = function
    | Initialise { value; _ }
    | Let { value; _ }
    | Let_mut { value; _ }
    | Drop value -> [ value ]
    | Declare _ | Let_binding _ -> []
  ;;

  let binding = function
    | Let_binding binding -> Some binding
    | Declare _ | Initialise _ | Let _ | Let_mut _ | Drop _ -> None
  ;;
end

module Terminator = struct
  type t =
    | Return of Typed.Expr.t
    | Jump of
        { target : Block_id.t
        ; args : Typed.Expr.t list
        }
    | Match of
        { scrutinee : Typed.Expr.t
        ; cases : (Typed.Pattern.t * Block_id.t) list
        }
    | Suspend of
        { value : Typed.Expr.t
        ; resume : Block_id.t
        ; loc : Loc.t
        }
  [@@deriving sexp_of]

  let exprs = function
    | Return e -> [ e ]
    | Jump { args; _ } -> args
    | Match { scrutinee; _ } -> [ scrutinee ]
    | Suspend { value; _ } -> [ value ]
  ;;

  (* Each successor, with what entering it binds by pattern. *)
  let successors = function
    | Return _ -> []
    | Jump { target; _ } -> [ target, [] ]
    | Match { cases; _ } ->
      List.map cases ~f:(fun (pattern, block) ->
        block, Typed.Pattern.idents pattern)
    | Suspend { resume; _ } -> [ resume, [] ]
  ;;
end

module Handler = struct
  type t = { cases : (Typed.Pattern.t * Block_id.t) list } [@@deriving sexp_of]
end

module Block = struct
  type t =
    { id : Block_id.t
    ; params : Typed.Ident.t list
    ; stmts : Stmt.t list
    ; terminator : Terminator.t
    ; handlers : Handler.t list
    }
  [@@deriving sexp_of]
end

module Suspension = struct
  type t =
    { index : int
    ; resume : Block_id.t
    ; loc : Loc.t
    ; live : Typed.Ident.t list
    ; pending : Typed.Ident.Set.t
    ; dependent : Typed.Ident.Set.t
    }
  [@@deriving sexp_of]
end

type t =
  { coroutine_id : Coroutine_id.t
  ; unboxed_closure : bool
  ; start : Block_id.t
  ; blocks : Block.t array
  ; captures : Typed.Ident.t list
  ; suspensions : Suspension.t list
  ; shared_cells : Typed.Ident.Set.t
  ; instances : Typed.Ident.Set.t
  }
[@@deriving sexp_of]

let coroutine_id t = t.coroutine_id
let unboxed_closure t = t.unboxed_closure
let start t = t.start
let block t id = t.blocks.(id)
let blocks t = Array.to_list t.blocks
let is_shared_cell t ident = Set.mem t.shared_cells ident
let is_instance t ident = Set.mem t.instances ident

let block_exprs (block : Block.t) =
  List.concat_map block.stmts ~f:Stmt.exprs @ Terminator.exprs block.terminator
;;

let exprs t = Array.to_list t.blocks |> List.concat_map ~f:block_exprs

let bindings t =
  Array.to_list t.blocks
  |> List.concat_map ~f:(fun (block : Block.t) ->
    List.filter_map block.stmts ~f:Stmt.binding)
;;

let captures t = t.captures
let suspensions t = t.suspensions

let suspension t ~resume =
  match
    List.find t.suspensions ~f:(fun (s : Suspension.t) ->
      Block_id.equal s.resume resume)
  with
  | Some s -> s
  | None ->
    raise_s
      [%message
        "Suspension_plan.suspension: no suspension resumes at" (resume : int)]
;;

(* The blocks as they are built: [current] is where what is evaluated next goes. *)
let var (ident : Typed.Ident.t) ~loc : Typed.Expr.t =
  match Typed.Ident.find_info ident with
  | Some info ->
    { desc = Var (Bound (Local ident), [])
    ; ty = info.ty
    ; loc
    ; made = { Typed.Expr.Made.none with at = info.mode }
    }
  | None ->
    raise_s
      [%message
        "Suspension_plan: a local without an info" (ident : Typed.Ident.t)]
;;

let definition_reaches ~ident ~args body =
  Captures.run_time_free_locals
    ~bound:(Typed.Ident.Set.of_list (ident :: args))
    ~in_scope:(fun _ -> true)
    body
;;

module Definition = struct
  type t =
    | Value of Typed.Expr.t
    | Binding of Stmt.Binding.t

  (* [binding] as an expression of its value, [let ident args = body in ident],
     to make it anew where it is used. *)
  let binding_value
    ({ ident; args; generalized; body; loc; made } : Stmt.Binding.t)
    : Typed.Expr.t
    =
    { desc =
        Let
          { ident
          ; args
          ; annots = []
          ; result_annot = None
          ; mode = None
          ; generalized
          ; yielding = false
          ; body
          ; in_ = var ident ~loc
          }
    ; ty =
        (match Typed.Ident.find_info ident with
         | Some info -> info.ty
         | None -> Type.error)
    ; loc
    ; made = { made with at = None }
    }
  ;;
end

module Builder = struct
  module Open = struct
    type t =
      { id : Block_id.t
      ; params : Typed.Ident.t list
      ; handlers : Handler.t list
      ; mutable stmts : Stmt.t list (* reversed *)
      ; mutable terminator : Terminator.t option
      }
  end

  type t =
    { blocks : Open.t Queue.t
    ; mutable current : Open.t
    ; stamps : Stamp_counter.t
    ; level : int
    ; instances : Typed.Ident.Hash_set.t
    ; guards : Typed.Ident.t Typed.Ident.Table.t
    ; definitions : Definition.t Typed.Ident.Table.t
        (* What makes each immutable local the coroutine binds. *)
    ; outside : Typed.Ident.Set.t (* The locals it captures from outside. *)
    }

  let new_block t ~params ~handlers =
    let block =
      { Open.id = Queue.length t.blocks
      ; params
      ; handlers
      ; stmts = []
      ; terminator = None
      }
    in
    Queue.enqueue t.blocks block;
    block
  ;;

  let create ~stamps ~level ~outside =
    let blocks = Queue.create () in
    let start =
      { Open.id = 0; params = []; handlers = []; stmts = []; terminator = None }
    in
    Queue.enqueue blocks start;
    { blocks
    ; current = start
    ; stamps
    ; level
    ; instances = Typed.Ident.Hash_set.create ()
    ; guards = Typed.Ident.Table.create ()
    ; definitions = Typed.Ident.Table.create ()
    ; outside
    }
  ;;

  let check_open (block : Open.t) =
    if Option.is_some block.terminator
    then
      raise_s
        [%message
          "Suspension_plan: adding to a finished block" (block.id : int)]
  ;;

  let emit t (stmt : Stmt.t) =
    check_open t.current;
    (match stmt with
     | Let { ident; value } ->
       Hashtbl.set t.definitions ~key:ident ~data:(Value value)
     | Let_binding binding ->
       Hashtbl.set t.definitions ~key:binding.ident ~data:(Binding binding)
     | Declare _ | Initialise _ | Let_mut _ | Drop _ -> ());
    t.current.stmts <- stmt :: t.current.stmts
  ;;

  let terminate t terminator =
    check_open t.current;
    t.current.terminator <- Some terminator
  ;;

  let switch t block = t.current <- block

  let fresh t ~name ~ty ~mode =
    Typed.Ident.fresh
      ~info:{ Typed.Ident_info.ty; level = t.level; mode; polymorphic = false }
      t.stamps
      name
  ;;
end

let expr ~loc ty desc =
  { Typed.Expr.desc; ty; loc; made = Typed.Expr.Made.none }
;;

let step_constructor name index : Typed.Constructor_ref.t =
  { type_name = Prelude_name.step; name; index; views = [] }
;;

(* The yielding local functions in scope, and those whose inlined copy is being
   built, by the block it starts at. *)
module Ctx = struct
  module Fn = struct
    type t =
      { args : Typed.Ident.t list
      ; body : Typed.Expr.t
      }
  end

  type t =
    { handlers : Handler.t list
    ; fns : Fn.t Typed.Ident.Map.t
    ; active : Block_id.t Typed.Ident.Map.t
    ; yielding : Typed.Ident.Hash_set.t
    (** Every yielding function of the body. *)
    ; mutable_ : Typed.Ident.Hash_set.t (** Every [let mut] of the body. *)
    }
end

(* Adds every yielding function and [let mut] of [body], not within another
   function, coroutine or stage. *)
let register (ctx : Ctx.t) body =
  let rec go (e : Typed.Expr.t) =
    (match e.desc with
     | Let { yielding = true; ident; _ } -> Hash_set.add ctx.yielding ident
     | Let_mut { ident; _ } -> Hash_set.add ctx.mutable_ ident
     | _ -> ());
    match e.desc with
    | Fun _ | Coroutine _ | Quote _ -> ()
    | _ ->
      Typed.Expr.iter_children e ~f:(fun child sub ->
        if child.depth = 0 then go sub)
  in
  go body
;;

let local_var (e : Typed.Expr.t) =
  match (Typed.Expr.unwrap e).desc with
  | Var (Bound (Local ident), _) -> Some ident
  | _ -> None
;;

(* [f a1 ... an] as [f] and its arguments. *)
let spine (e : Typed.Expr.t) =
  let rec go (e : Typed.Expr.t) args =
    match e.desc with
    | App (f, x) -> go f (x :: args)
    | Annotated (inner, _) -> go inner args
    | _ -> e, args
  in
  go e []
;;

let yielding_call (ctx : Ctx.t) (e : Typed.Expr.t) =
  match e.desc with
  | App _ ->
    let head, args = spine e in
    (match local_var head with
     | Some f when Hash_set.mem ctx.yielding f -> Some (f, args)
     | Some _ | None -> None)
  | _ -> None
;;

let rec suspends (ctx : Ctx.t) (e : Typed.Expr.t) =
  match e.desc with
  | Yield _ | Yield_from _ -> true
  | Fun _ | Coroutine _ | Quote _ -> false
  | Let { yielding = true; in_; _ } -> suspends ctx in_
  | _ ->
    Option.is_some (yielding_call ctx e)
    || Typed.Expr.fold_children e ~init:false ~f:(fun acc child sub ->
      acc || (child.depth = 0 && suspends ctx sub))
;;

module Kind = struct
  type t =
    | Value
    | Place (** Of [&e] or [e <- v]: the place itself, not its value. *)
end

let child_kinds (e : Typed.Expr.t) ~(kind : Kind.t) n : Kind.t list =
  match kind, e.desc with
  | _, Addr _ -> [ Place ]
  | _, Store _ -> [ Place; Value ]
  | ( Place
    , ( Field _
      | Poly_field _
      | Annotated _
      | Marked _
      | In_viewpoint _
      | Settled_splice _ ) ) -> [ Place ]
  | Place, Index _ -> [ Place; Value ]
  | _ -> List.init n ~f:(fun _ -> Kind.Value)
;;

(* What of a place is evaluated, rather than named: its path is a local, its
   fields, and the element or pointee of what is evaluated. *)
let place_kind (e : Typed.Expr.t) : Kind.t =
  match e.desc with
  | Var _
  | Field _
  | Poly_field _
  | Index _
  | Deref _
  | Package_get_mut _
  | Annotated _
  | Marked _
  | In_viewpoint _
  | Settled_splice _ -> Place
  | _ -> Value
;;

(* A value that reads the same after a suspension as before it. *)
let is_stable (ctx : Ctx.t) (e : Typed.Expr.t) =
  match e.desc with
  | Lit _ | Var ((Prim _ | Intrinsic _), _) -> true
  | Var (Bound (Local ident), _) -> not (Hash_set.mem ctx.mutable_ ident)
  | _ -> false
;;

(* [f a1 ... ak] of a primitive or intrinsic [f] of more than [k] arguments: a
   value with no effects but its arguments', so that the frame may hold them
   rather than the closure (which has no [Copy]). *)
let partial_builtin (e : Typed.Expr.t) =
  match e.desc with
  | App _ ->
    let head, args = spine e in
    let arity =
      match (Typed.Expr.unwrap head).desc with
      | Var (Prim prim, _) -> Some (Prim.arity prim)
      | Var (Intrinsic intrinsic, _) -> Some (Intrinsic.arity intrinsic)
      | _ -> None
    in
    Option.exists arity ~f:(fun arity -> List.length args < arity)
  | _ -> false
;;

(* Whether evaluating [e] has no effects and gives the same value each time:
   reads of immutable variables, functions, and lets and packages of them. *)
let rec effect_free (ctx : Ctx.t) (e : Typed.Expr.t) =
  match e.desc with
  | Lit _ | Fun _ | Var ((Prim _ | Intrinsic _ | Bound (Toplevel _)), _) -> true
  | Var (Bound (Local ident), _) -> not (Hash_set.mem ctx.mutable_ ident)
  | Let { args = _ :: _; in_; _ } -> effect_free ctx in_
  | Let { args = []; body; in_; _ } ->
    effect_free ctx body && effect_free ctx in_
  | Pack { slots; slot_kinds = _ } ->
    List.for_all slots ~f:(function
      | Val e -> effect_free ctx e
      | Mut (Local _ | Toplevel _) | Exn (Static _ | Local _) -> true
      | Mut (Package_slot _) | Exn (Package_slot _) -> false)
  | App (f, x) -> partial_builtin e && effect_free ctx f && effect_free ctx x
  | _ -> false
;;

let bind_temp (b : Builder.t) (e : Typed.Expr.t) =
  let ident = Builder.fresh b ~name:"$t" ~ty:e.ty ~mode:e.made.at in
  Builder.emit b (Let { ident; value = e });
  var ident ~loc:e.loc
;;

(* A shallow copy shares the pending cell. Claim it only after the initialiser
   returns, so reentrant evaluation cannot overwrite a value already published
   by another resume. *)
let claim_cell guard ~loc =
  let set =
    expr
      ~loc
      Type.unit
      (Assign (Bound (Local guard), [], expr ~loc Type.bool (Lit (Bool true))))
  in
  let done_ =
    expr
      ~loc
      Type.exn
      (Dynamic_exn_construct
         { source = Static Prelude_name.coroutine_done
         ; modalities = []
         ; args = []
         })
  in
  let raise_ =
    expr ~loc (Type.arrow Type.exn Type.unit) (Var (Intrinsic Raise, []))
  in
  let pat desc : Typed.Pattern.t = { desc; ty = Type.bool; loc } in
  expr
    ~loc
    Type.unit
    (Match
       { scrutinee = var guard ~loc
       ; cases =
           [ pat (Lit (Bool false)), set
           ; pat Any, expr ~loc Type.unit (App (raise_, done_))
           ]
       ; exception_cases = []
       })
;;

(* [e] as an expression of the current block, with what of it suspends split
   into blocks before it: [None] if control does not reach its end (a tail call
   of a yielding function's own group). If [stable], it is bound to a temporary
   (a place: what it is a place of), as something after it suspends. *)
let rec split b (ctx : Ctx.t) ~(kind : Kind.t) ~stable (e : Typed.Expr.t)
  : Typed.Expr.t option
  =
  let open Option.Let_syntax in
  let kind : Kind.t =
    match kind with
    | Value -> Value
    | Place -> place_kind e
  in
  if not (suspends ctx e)
  then
    if not stable
    then Some e
    else (
      match kind with
      | Value when is_stable ctx e -> Some e
      | Value when partial_builtin e ->
        (* Its arguments made stable, not the closure. *)
        generic b ctx ~kind ~stable e
      | Value -> Some (bind_temp b e)
      | Place -> generic b ctx ~kind ~stable e)
  else (
    let rebind (e' : Typed.Expr.t) =
      match kind with
      | Value when stable && not (is_stable ctx e') -> bind_temp b e'
      | Value | Place -> e'
    in
    match yielding_call ctx e with
    | Some (f, args) ->
      let%map result = call b ctx e ~f ~args in
      rebind result
    | None ->
      (match e.desc with
       | Yield value ->
         let%map value = split b ctx ~kind:Value ~stable:false value in
         let arg = Builder.fresh b ~name:"$resumed" ~ty:e.ty ~mode:e.made.at in
         let resume =
           Builder.new_block b ~params:[ arg ] ~handlers:ctx.handlers
         in
         Builder.terminate
           b
           (Suspend { value; resume = resume.id; loc = e.loc });
         Builder.switch b resume;
         var arg ~loc:e.loc
       | Yield_from
           { child; child_is_ptr; arg; resume; local_instance; yield_ty } ->
         (* [yield_from (&place)] takes the place's address anew at each resume:
            the frame keeps the place, not a borrow of it. What the place's path
            evaluates (a pointer, an array and its index) is evaluated once,
            before the first resume. *)
         let unwrapped = Typed.Expr.unwrap child in
         let child_kind, child_sub =
           match unwrapped.desc with
           | Addr place when child_is_ptr -> Kind.Place, place
           | _ -> Kind.Value, child
         in
         let%map atoms =
           atoms_with
             b
             ctx
             [ ( child_kind
               , (match child_kind with
                  | Place -> true
                  | Value -> false)
               , child_sub )
             ; Value, false, arg
             ]
         in
         let child_atom, arg_atom =
           match atoms with
           | [ c; a ] -> c, a
           | _ -> assert false
         in
         let child_atom =
           match child_kind with
           | Place -> `Address_of { unwrapped with desc = Addr child_atom }
           | Value -> `Value child_atom
         in
         rebind
           (yield_from
              b
              ctx
              e
              ~child
              ~child_is_ptr
              ~child_atom
              ~arg_atom
              ~resume
              ~local_instance
              ~yield_ty)
       | Let { yielding = true; ident; args; body; in_; _ } ->
         split
           b
           { ctx with
             fns = Map.set ctx.fns ~key:ident ~data:{ Ctx.Fn.args; body }
           }
           ~kind
           ~stable
           in_
       | Let { ident; generalized = true; in_; _ } when ident.wildcard ->
         (* A generalised value has no effects, and a wildcard no uses. *)
         split b ctx ~kind ~stable in_
       | Let { ident; args = []; body; in_; _ }
         when suspends ctx body && Typed.Expr.refers_to_itself ~ident body ->
         (* Closures built on either side of a suspension capture the same cell. *)
         let guard =
           Builder.fresh
             b
             ~name:"$initialised"
             ~ty:Type.bool
             ~mode:(var ident ~loc:e.loc).made.at
         in
         Hashtbl.add_exn b.guards ~key:ident ~data:guard;
         Builder.emit b (Declare ident);
         Builder.emit
           b
           (Let_mut
              { ident = guard
              ; value = expr ~loc:e.loc Type.bool (Lit (Bool false))
              });
         let%bind value = split b ctx ~kind:Value ~stable:false body in
         let value = bind_temp b value in
         Builder.emit b (Drop (claim_cell guard ~loc:e.loc));
         Builder.emit b (Initialise { ident; value });
         split b ctx ~kind ~stable in_
       | Let { ident; args; body; in_; generalized; _ } ->
         let%bind stmt =
           match args with
           | []
             when ident.wildcard || not (generalized && not (suspends ctx body))
             ->
             let%map value = split b ctx ~kind:Value ~stable:false body in
             Stmt.Let { ident; value }
           | _ ->
             Some
               (Stmt.Let_binding
                  { ident; args; generalized; body; loc = e.loc; made = e.made })
         in
         Builder.emit b stmt;
         split b ctx ~kind ~stable in_
       | Let_mut { ident; body; in_; _ } ->
         let%bind value = split b ctx ~kind:Value ~stable:false body in
         Builder.emit b (Let_mut { ident; value });
         split b ctx ~kind ~stable in_
       | Seq (first, second) ->
         let%bind first = split b ctx ~kind:Value ~stable:false first in
         (match first.desc with
          | Lit _ -> ()
          | _ -> Builder.emit b (Drop first));
         split b ctx ~kind ~stable second
       | Match { scrutinee; cases; exception_cases } ->
         split_match b ctx e ~scrutinee ~cases ~exception_cases
       | Annotated (inner, annot) ->
         let%map inner = split b ctx ~kind ~stable:false inner in
         rebind { e with desc = Annotated (inner, annot) }
       | Marked (marker, inner) ->
         let%map inner = split b ctx ~kind ~stable:false inner in
         rebind { e with desc = Marked (marker, inner) }
       | Settled_splice settled ->
         (match Typed.Expr.Settled_splice.get settled with
          | `Settled inner -> split b ctx ~kind ~stable inner
          | `Unsettled _ -> generic b ctx ~kind ~stable e)
       | _ -> generic b ctx ~kind ~stable e))

(* [e] rebuilt of its children split in order: those before the last that
   suspends are made stable, as they are evaluated before it. *)
and generic b ctx ~kind ~stable (e : Typed.Expr.t) =
  let open Option.Let_syntax in
  let children =
    Typed.Expr.fold_children e ~init:[] ~f:(fun acc child sub ->
      (child, sub) :: acc)
    |> List.rev
  in
  let kinds = child_kinds e ~kind (List.length children) in
  let kinds =
    if List.length kinds = List.length children
    then kinds
    else List.map children ~f:(fun _ -> Kind.Value)
  in
  let evaluated =
    List.filter_map
      (List.zip_exn kinds children)
      ~f:(fun (kind, (child, sub)) ->
        Option.some_if (child.Typed.Expr.Child.depth = 0) (kind, sub))
  in
  let%map atoms = atoms b ctx evaluated ~stable in
  let replacements = Queue.of_list atoms in
  let rebuilt =
    Typed.Expr.map_children e ~f:(fun child sub ->
      if child.depth = 0 then Queue.dequeue_exn replacements else sub)
  in
  match kind with
  | Value when stable && suspends ctx e -> bind_temp b rebuilt
  | Value | Place -> rebuilt

and atoms b ctx (subs : (Kind.t * Typed.Expr.t) list) ~stable =
  atoms_with b ctx (List.map subs ~f:(fun (kind, sub) -> kind, stable, sub))

(* Each sub is stable if asked to be, or if a later one suspends. *)
and atoms_with b ctx (subs : (Kind.t * bool * Typed.Expr.t) list) =
  let last =
    List.foldi subs ~init:(-1) ~f:(fun i last (_, _, sub) ->
      if suspends ctx sub then i else last)
  in
  let rec go i acc = function
    | [] -> Some (List.rev acc)
    | (kind, stable, sub) :: rest ->
      (match split b ctx ~kind ~stable:(stable || i < last) sub with
       | None -> None
       | Some atom -> go (i + 1) (atom :: acc) rest)
  in
  go 0 [] subs

(* [f a1 ... an]: a jump to [f]'s entry with its [arity] first arguments, its
   result applied to the rest, which are evaluated after it returns, as an
   application evaluates its function first. Each call outside [f]'s own group
   inlines a copy of [f] with binders of its own. *)
and call b (ctx : Ctx.t) (e : Typed.Expr.t) ~f ~args =
  let open Option.Let_syntax in
  let fn =
    match Map.find ctx.fns f with
    | Some fn -> fn
    | None ->
      raise_s
        [%message
          "Suspension_plan: a yielding function out of scope"
            (f : Typed.Ident.t)]
  in
  let arity = List.length fn.args in
  let #(args, extra_args) = List.split_n args arity in
  let extra = List.length extra_args in
  let%bind args =
    atoms b ctx (List.map args ~f:(fun arg -> Kind.Value, arg)) ~stable:false
  in
  match Map.find ctx.active f with
  | Some entry ->
    (* A call within [f]'s own group: a tail call, so a jump, and never
       over-applied. *)
    Builder.terminate b (Jump { target = entry; args });
    None
  | None ->
    let fn = refresh_fn b ctx f fn in
    let entry = Builder.new_block b ~params:fn.args ~handlers:ctx.handlers in
    Builder.terminate b (Jump { target = entry.id; args });
    Builder.switch b entry;
    let%bind result =
      split
        b
        { ctx with active = Map.set ctx.active ~key:f ~data:entry.id }
        ~kind:Value
        ~stable:false
        fn.body
    in
    (* The application of [f] to its [arity] arguments, within [e]. *)
    let rec saturated (e : Typed.Expr.t) n =
      if n = 0
      then e
      else (
        match e.desc with
        | App (g, _) -> saturated g (n - 1)
        | Annotated (inner, _) -> saturated inner n
        | _ ->
          raise_s [%message "Suspension_plan: a call with too few arguments"])
    in
    let call = saturated e extra in
    let res =
      Builder.fresh b ~name:"$returned" ~ty:call.ty ~mode:call.made.at
    in
    let join = Builder.new_block b ~params:[ res ] ~handlers:ctx.handlers in
    Builder.terminate b (Jump { target = join.id; args = [ result ] });
    Builder.switch b join;
    let%map extra_atoms =
      atoms
        b
        ctx
        (List.map extra_args ~f:(fun arg -> Kind.Value, arg))
        ~stable:false
    in
    let extra_atoms = Array.of_list extra_atoms in
    let rec apply (e : Typed.Expr.t) n =
      if n = 0
      then var res ~loc:e.loc
      else (
        match e.desc with
        | App (g, _) ->
          { e with desc = App (apply g (n - 1), extra_atoms.(n - 1)) }
        | Annotated (inner, annot) ->
          { e with desc = Annotated (apply inner n, annot) }
        | _ -> assert false)
    in
    apply e extra

(* A copy of [fn] with binders of its own, so that each of its inlined copies
   binds distinct idents. *)
and refresh_fn (b : Builder.t) ctx f (fn : Ctx.Fn.t) : Ctx.Fn.t =
  match fn.args with
  | [] -> fn
  | first :: rest ->
    let copy =
      Code_instantiate.refresh
        b.stamps
        (expr
           ~loc:fn.body.loc
           (var f ~loc:fn.body.loc).ty
           (Fun { args = first :: rest; annots = []; body = fn.body }))
    in
    (match copy.desc with
     | Fun { args; body; _ } ->
       register ctx body;
       { args = Nonempty_list.to_list args; body }
     | _ -> assert false)

(* [loop a: match resume child a with Yield y -> a <- yield y; loop a | Return r -> r].
   [resume], the typechecker's, is evaluated afresh at each resume if it has no
   effects ([effect_free]): the frame then holds what it refers to, not the
   function, which (as a closure) would have no [Copy]. A local instance's
   ([local_instance]) made of what the coroutine captures from outside only is
   made once and held by reference ([is_instance]). One that may close over the
   frame's own state, which a copy must not share, is made anew at each resume
   if it has no effects, else held as any other value is. *)
and yield_from
  b
  (ctx : Ctx.t)
  (e : Typed.Expr.t)
  ~(child : Typed.Expr.t)
  ~child_is_ptr
  ~child_atom
  ~(arg_atom : Typed.Expr.t)
  ~(resume : Typed.Expr.t)
  ~local_instance
  ~yield_ty
  =
  let loc = e.loc in
  let child_ptr =
    match child_atom with
    | `Address_of addr -> addr
    | `Value child_atom ->
      let child_ident =
        Builder.fresh b ~name:"$child" ~ty:child.ty ~mode:child.made.at
      in
      Builder.emit
        b
        (if child_is_ptr
         then Let { ident = child_ident; value = child_atom }
         else Let_mut { ident = child_ident; value = child_atom });
      let child = var child_ident ~loc in
      if child_is_ptr then child else expr ~loc (Type.ptr child.ty) (Addr child)
  in
  let arg =
    Builder.fresh b ~name:"$arg" ~ty:arg_atom.ty ~mode:arg_atom.made.at
  in
  let resume =
    if local_instance
    then (
      (* Read from a local (the instance's module, or its package): that local
         is held by reference. *)
      let rec root (e : Typed.Expr.t) =
        match (Typed.Expr.unwrap e).desc with
        | Var ((Bound (Local ident) | Persistent (Local ident)), _) ->
          Some ident
        | Package_get { pkg; _ } -> root pkg
        | _ -> None
      in
      (* [e] with its root, the local [ident], made anew from [value]. *)
      let rec remake (e : Typed.Expr.t) ~ident ~value =
        match e.desc with
        | Var ((Bound (Local ident') | Persistent (Local ident')), _)
          when Typed.Ident.equal ident ident' -> value
        | Package_get get ->
          { e with
            desc = Package_get { get with pkg = remake get.pkg ~ident ~value }
          }
        | In_viewpoint view ->
          { e with
            desc =
              In_viewpoint { view with expr = remake view.expr ~ident ~value }
          }
        | _ -> e
      in
      match root resume with
      | Some ident ->
        (* Whether [ident] is of what the coroutine captures from outside only,
           through the immutable locals it binds. *)
        let rec of_outside ident ~seen =
          Set.mem b.outside ident
          || ((not (Set.mem seen ident))
              &&
              match Hashtbl.find b.definitions ident with
              | None -> false
              | Some definition ->
                let seen = Set.add seen ident in
                let refers_to =
                  match definition with
                  | Value value ->
                    Captures.run_time_free_locals
                      ~bound:Typed.Ident.Set.empty
                      ~in_scope:(fun _ -> true)
                      value
                  | Binding { ident; args; body; _ } ->
                    definition_reaches ~ident ~args body
                in
                List.for_all refers_to ~f:(of_outside ~seen))
        in
        if of_outside ident ~seen:Typed.Ident.Set.empty
        then (
          Hash_set.add b.instances ident;
          resume)
        else (
          (* It may close over the frame's own state, which a copy must not
             share: made anew at each resume from what the frame holds if it can
             be, else held as any other value. *)
          match Hashtbl.find b.definitions ident with
          | Some definition ->
            let value =
              match definition with
              | Value value -> value
              | Binding binding -> Definition.binding_value binding
            in
            let remade = remake resume ~ident ~value in
            if effect_free ctx remade then remade else resume
          | None -> resume)
      | None ->
        (match split b ctx ~kind:Value ~stable:false resume with
         | None ->
           raise_s
             [%message "Suspension_plan: [yield_from]'s instance suspends"]
         | Some atom ->
           let ident =
             Builder.fresh b ~name:"$instance" ~ty:atom.ty ~mode:atom.made.at
           in
           Builder.emit b (Let { ident; value = atom });
           Hash_set.add b.instances ident;
           var ident ~loc))
    else if effect_free ctx resume
    then resume
    else (
      match split b ctx ~kind:Value ~stable:true resume with
      | Some atom -> atom
      | None ->
        raise_s [%message "Suspension_plan: [yield_from]'s resume suspends"])
  in
  let loop = Builder.new_block b ~params:[ arg ] ~handlers:ctx.handlers in
  Builder.terminate b (Jump { target = loop.id; args = [ arg_atom ] });
  Builder.switch b loop;
  let resume_atom =
    match split b ctx ~kind:Value ~stable:false resume with
    | Some atom -> atom
    | None ->
      raise_s [%message "Suspension_plan: [yield_from]'s resume suspends"]
  in
  let step_ty = Type.TCon (Prelude_name.step, [ ATy yield_ty; ATy e.ty ]) in
  let apply (f : Typed.Expr.t) x =
    match Type.canonical_ty f.ty with
    | TArrow (_, ty, _) -> expr ~loc ty (App (f, x))
    | ty ->
      raise_s
        [%message
          "Suspension_plan: [yield_from]'s resume is not a function"
            (ty : Type.ty)]
  in
  let resume_child = apply resume_atom child_ptr in
  let scrutinee = expr ~loc step_ty (App (resume_child, var arg ~loc)) in
  let yielded = Builder.fresh b ~name:"$yielded" ~ty:yield_ty ~mode:None in
  let returned = Builder.fresh b ~name:"$returned" ~ty:e.ty ~mode:e.made.at in
  let on_yield = Builder.new_block b ~params:[] ~handlers:ctx.handlers in
  let on_return = Builder.new_block b ~params:[] ~handlers:ctx.handlers in
  let pattern name index ident ty : Typed.Pattern.t =
    { desc =
        Construct
          ( step_constructor name index
          , [ { Typed.Pattern.desc = Var ident; ty; loc } ] )
    ; ty = step_ty
    ; loc
    }
  in
  Builder.terminate
    b
    (Match
       { scrutinee
       ; cases =
           [ pattern Prelude_name.yield 0 yielded yield_ty, on_yield.id
           ; pattern Prelude_name.return_ 1 returned e.ty, on_return.id
           ]
       });
  Builder.switch b on_yield;
  Builder.terminate
    b
    (Suspend { value = var yielded ~loc; resume = loop.id; loc });
  Builder.switch b on_return;
  var returned ~loc

and split_match
  b
  (ctx : Ctx.t)
  (e : Typed.Expr.t)
  ~scrutinee
  ~cases
  ~exception_cases
  =
  let open Option.Let_syntax in
  let loc = e.loc in
  let arms = cases @ exception_cases in
  let arm_blocks =
    List.map arms ~f:(fun _ ->
      Builder.new_block b ~params:[] ~handlers:ctx.handlers)
  in
  let #(case_blocks, exception_blocks) =
    List.split_n arm_blocks (List.length cases)
  in
  let%bind scrutinee =
    match exception_cases with
    | [] -> split b ctx ~kind:Value ~stable:false scrutinee
    | _ :: _ ->
      let handler =
        { Handler.cases =
            List.map2_exn
              exception_cases
              exception_blocks
              ~f:(fun (p, _) block -> p, block.id)
        }
      in
      let handlers = handler :: ctx.handlers in
      let protected = Builder.new_block b ~params:[] ~handlers in
      Builder.terminate b (Jump { target = protected.id; args = [] });
      Builder.switch b protected;
      split b { ctx with handlers } ~kind:Value ~stable:false scrutinee
  in
  Builder.terminate
    b
    (Match
       { scrutinee
       ; cases =
           List.map2_exn cases case_blocks ~f:(fun (p, _) block -> p, block.id)
       });
  let res = Builder.fresh b ~name:"$matched" ~ty:e.ty ~mode:e.made.at in
  let join = Builder.new_block b ~params:[ res ] ~handlers:ctx.handlers in
  let reached =
    List.fold2_exn arms arm_blocks ~init:false ~f:(fun reached (_, arm) block ->
      Builder.switch b block;
      match split b ctx ~kind:Value ~stable:false arm with
      | None -> reached
      | Some value ->
        Builder.terminate b (Jump { target = join.id; args = [ value ] });
        true)
  in
  Builder.switch b join;
  if reached
  then Some (var res ~loc)
  else (
    (* Unreachable: give it an end. *)
    Builder.terminate b (Return (var res ~loc));
    None)
;;

let is_polymorphic ident =
  match Typed.Ident.find_info ident with
  | Some info -> info.polymorphic
  | None -> false
;;

(* [idents], and what the polymorphic locals among them reach, at any depth. *)
let close_over_reaches idents ~reaches =
  let seen = Typed.Ident.Hash_set.create () in
  let order = Queue.create () in
  let rec visit ident =
    if not (Hash_set.mem seen ident)
    then (
      Hash_set.add seen ident;
      Queue.enqueue order ident;
      if is_polymorphic ident
      then List.iter (Option.value (reaches ident) ~default:[]) ~f:visit)
  in
  List.iter idents ~f:visit;
  Queue.to_list order
;;

let reached ~captures ~reaches =
  let captured = Typed.Ident.Set.of_list captures in
  close_over_reaches captures ~reaches
  |> List.filter ~f:(fun ident -> not (Set.mem captured ident))
;;

(* A polymorphic local's instances are made where it is used, so a use of it
   uses what its definition refers to. *)
let uses ~reaches (e : Typed.Expr.t) =
  Captures.run_time_free_locals
    ~bound:Typed.Ident.Set.empty
    ~in_scope:(fun _ -> true)
    e
  |> close_over_reaches ~reaches
  |> Typed.Ident.Set.of_list
;;

(* The polymorphic locals [blocks] bind, by what their definitions refer to. *)
let block_reaches (blocks : Block.t array) =
  let reaches = Typed.Ident.Table.create () in
  Array.iter blocks ~f:(fun (block : Block.t) ->
    List.iter block.stmts ~f:(function
      | Stmt.Let { ident; value } when is_polymorphic ident ->
        Hashtbl.set
          reaches
          ~key:ident
          ~data:
            (Captures.run_time_free_locals
               ~bound:Typed.Ident.Set.empty
               ~in_scope:(fun _ -> true)
               value)
      | Let_binding { ident; args; body; _ } when is_polymorphic ident ->
        Hashtbl.set
          reaches
          ~key:ident
          ~data:(definition_reaches ~ident ~args body)
      | Declare _ | Initialise _ | Let _ | Let_mut _ | Drop _ | Let_binding _ ->
        ()));
  Hashtbl.find reaches
;;

(* What is live on entry to each block, but for what entering it binds. *)
let liveness (blocks : Block.t array) =
  let reaches = block_reaches blocks in
  let uses = uses ~reaches in
  let entry_binds =
    Array.map blocks ~f:(fun (block : Block.t) -> block.params)
  in
  Array.iter blocks ~f:(fun block ->
    List.iter (Terminator.successors block.terminator) ~f:(fun (succ, binds) ->
      entry_binds.(succ) <- entry_binds.(succ) @ binds);
    List.iter block.handlers ~f:(fun (handler : Handler.t) ->
      List.iter handler.cases ~f:(fun (pattern, succ) ->
        (* Many blocks share a handler: its arm is entered from each. *)
        if List.is_empty entry_binds.(succ)
        then entry_binds.(succ) <- Typed.Pattern.idents pattern)));
  let entry_binds = Array.map entry_binds ~f:Typed.Ident.Set.of_list in
  let live_in = Array.map blocks ~f:(fun _ -> Typed.Ident.Set.empty) in
  let uses_of =
    Array.map blocks ~f:(fun (block : Block.t) ->
      ( List.map block.stmts ~f:(fun stmt ->
          let used =
            Set.union_list
              (module Typed.Ident)
              (List.map (Stmt.exprs stmt) ~f:uses)
          in
          let used =
            match stmt with
            | Initialise { ident; _ } -> Set.add used ident
            | Let_binding { ident; args; body; _ } ->
              definition_reaches ~ident ~args body
              |> close_over_reaches ~reaches
              |> Typed.Ident.Set.of_list
            | _ -> used
          in
          Stmt.binds stmt, used)
      , Set.union_list
          (module Typed.Ident)
          (List.map (Terminator.exprs block.terminator) ~f:uses) ))
  in
  let changed = ref true in
  while !changed do
    changed := false;
    for i = Array.length blocks - 1 downto 0 do
      let block = blocks.(i) in
      let successors =
        List.map (Terminator.successors block.terminator) ~f:fst
        @ List.concat_map block.handlers ~f:(fun handler ->
          List.map handler.cases ~f:snd)
      in
      let out =
        Set.union_list
          (module Typed.Ident)
          (List.map successors ~f:(fun s -> live_in.(s)))
      in
      let stmts, term_uses = uses_of.(i) in
      let live =
        List.fold_right
          stmts
          ~init:(Set.union out term_uses)
          ~f:(fun (binds, uses) live ->
            let live = Set.union live uses in
            match binds with
            | Some ident -> Set.remove live ident
            | None -> live)
      in
      let live = Set.diff live entry_binds.(i) in
      if not (Set.equal live live_in.(i))
      then (
        live_in.(i) <- live;
        changed := true)
    done
  done;
  live_in, uses_of
;;

(* Follow dependencies through temporaries and block parameters. A join may
   receive a closure on only one incoming edge. Init_check.eager_uses rejects
   escapes through mutable writes before the recursive value is initialised. *)
let pending_dependents (blocks : Block.t array) uses_of =
  let edges = Typed.Ident.Table.create () in
  let add ident sources =
    Set.iter sources ~f:(fun source ->
      Hashtbl.add_multi edges ~key:source ~data:ident)
  in
  Array.iteri blocks ~f:(fun i block ->
    let stmts, term = uses_of.(i) in
    List.iter2_exn block.stmts stmts ~f:(fun stmt (binds, sources) ->
      match stmt with
      | Initialise { ident; _ } -> add ident sources
      | _ -> Option.iter binds ~f:(fun ident -> add ident sources));
    match block.terminator with
    | Jump { target; args } ->
      List.iter2_exn blocks.(target).params args ~f:(fun ident arg ->
        add ident (uses ~reaches:(Fn.const None) arg))
    | Match _ ->
      List.iter (Terminator.successors block.terminator) ~f:(fun (_, binds) ->
        List.iter binds ~f:(fun ident -> add ident term))
    | Suspend _ | Return _ -> ());
  fun pending ->
    let rec visit seen ident =
      if Set.mem seen ident
      then seen
      else
        List.fold
          (Hashtbl.find_multi edges ident)
          ~init:(Set.add seen ident)
          ~f:visit
    in
    Set.fold pending ~init:Typed.Ident.Set.empty ~f:visit
;;

(* Each binder of [blocks] by where it is bound: its block, then its place in
   it. Unlike stamps, this order is the same for every copy of a literal. *)
let binding_order (blocks : Block.t array) =
  let order = Typed.Ident.Table.create () in
  let add ident =
    if not (Hashtbl.mem order ident)
    then Hashtbl.set order ~key:ident ~data:(Hashtbl.length order)
  in
  Array.iter blocks ~f:(fun block ->
    List.iter block.params ~f:add;
    List.iter block.stmts ~f:(fun stmt -> Option.iter (Stmt.binds stmt) ~f:add);
    List.iter (Terminator.successors block.terminator) ~f:(fun (_, binds) ->
      List.iter binds ~f:add);
    List.iter block.handlers ~f:(fun (handler : Handler.t) ->
      List.iter handler.cases ~f:(fun (pattern, _) ->
        List.iter (Typed.Pattern.idents pattern) ~f:add)));
  order
;;

let shared_cells blocks =
  let shared = Typed.Ident.Hash_set.create () in
  let cells =
    Array.fold
      blocks
      ~init:Typed.Ident.Set.empty
      ~f:(fun acc (block : Block.t) ->
        List.fold block.stmts ~init:acc ~f:(fun acc -> function
          | Stmt.Declare ident ->
            Hash_set.add shared ident;
            acc
          | Let_mut { ident; _ } -> Set.add acc ident
          | Initialise _ | Let _ | Drop _ | Let_binding _ -> acc))
  in
  let nested (e : Typed.Expr.t) =
    Hash_set.iter (Typed.Expr.locals e) ~f:(fun ident ->
      if Set.mem cells ident then Hash_set.add shared ident)
  in
  let rec walk (e : Typed.Expr.t) =
    match e.desc with
    | Fun _ | Coroutine _ | Quote _ -> nested e
    | Let { args = _ :: _; body; in_; _ } ->
      nested body;
      walk in_
    | _ -> Typed.Expr.iter_children e ~f:(fun _ child -> walk child)
  in
  Array.iter blocks ~f:(fun (block : Block.t) ->
    List.iter (block_exprs block) ~f:walk;
    List.iter block.stmts ~f:(fun stmt ->
      Option.iter (Stmt.binding stmt) ~f:(fun binding ->
        match binding.args with
        | [] -> walk binding.body
        | _ :: _ -> nested binding.body)));
  Typed.Ident.Set.of_hash_set shared
;;

let create
  ~id
  ~(arg : Typed.Pattern.t)
  ~body
  ~reached
  ~instances
  ~unboxed_closure
  ~stamps
  ~level
  =
  let ctx =
    { Ctx.handlers = []
    ; fns = Typed.Ident.Map.empty
    ; active = Typed.Ident.Map.empty
    ; yielding = Typed.Ident.Hash_set.create ()
    ; mutable_ = Typed.Ident.Hash_set.create ()
    }
  in
  register ctx body;
  let outside =
    Captures.run_time_free_locals
      ~bound:(Typed.Ident.Set.of_list (Typed.Pattern.idents arg))
      ~in_scope:(fun _ -> true)
      body
    |> Typed.Ident.Set.of_list
  in
  let b = Builder.create ~stamps ~level ~outside in
  let start = b.current in
  let first = Builder.fresh b ~name:"$arg" ~ty:arg.ty ~mode:None in
  let start = { start with params = [ first ] } in
  b.current <- start;
  Queue.clear b.blocks;
  Queue.enqueue b.blocks start;
  let entry = Builder.new_block b ~params:[] ~handlers:[] in
  Builder.terminate
    b
    (Match { scrutinee = var first ~loc:arg.loc; cases = [ arg, entry.id ] });
  Builder.switch b entry;
  (match split b ctx ~kind:Value ~stable:false body with
   | None -> ()
   | Some value ->
     Builder.terminate
       b
       (if unboxed_closure
        then Suspend { value; resume = start.id; loc = body.loc }
        else Return value));
  let blocks =
    Queue.to_array b.blocks
    |> Array.map ~f:(fun (block : Builder.Open.t) ->
      { Block.id = block.id
      ; params = block.params
      ; stmts = List.rev block.stmts
      ; terminator =
          (match block.terminator with
           | Some terminator -> terminator
           | None ->
             raise_s
               [%message
                 "Suspension_plan: an unfinished block" (block.id : int)])
      ; handlers = block.handlers
      })
  in
  let captures =
    instances
    @ List.filter
        (Captures.run_time_free_locals
           ~bound:(Typed.Ident.Set.of_list (Typed.Pattern.idents arg))
           ~in_scope:(fun _ -> true)
           body
         @ reached)
        ~f:(fun ident ->
          not (List.mem instances ident ~equal:Typed.Ident.equal))
  in
  List.iter instances ~f:(Hash_set.add b.instances);
  let captured = Typed.Ident.Set.of_list captures in
  let live_in, uses_of = liveness blocks in
  let dependents = lazy (pending_dependents blocks uses_of) in
  let order = binding_order blocks in
  let suspensions =
    Array.to_list blocks
    |> List.filter_map ~f:(fun (block : Block.t) ->
      match block.terminator with
      | Suspend { resume; loc; _ } -> Some (resume, loc)
      | _ -> None)
    |> List.mapi ~f:(fun index (resume, loc) ->
      let live =
        Set.diff
          (Set.diff live_in.(resume) captured)
          (Typed.Ident.Set.of_list blocks.(resume).params)
        |> Set.to_list
        |> List.map ~f:(fun ident ->
          match Hashtbl.find order ident with
          | Some position -> position, ident
          | None ->
            raise_s
              [%message
                "Suspension_plan: a live local the plan does not bind"
                  (ident : Typed.Ident.t)])
        |> List.sort ~compare:(fun (a, _) (b, _) -> Int.compare a b)
        |> List.map ~f:snd
      in
      let pending =
        List.concat_map live ~f:(fun ident ->
          match Hashtbl.find b.guards ident with
          | Some guard when Set.mem live_in.(resume) guard -> [ ident; guard ]
          | Some _ | None -> [])
        |> Typed.Ident.Set.of_list
      in
      let dependent =
        if Set.is_empty pending
        then Typed.Ident.Set.empty
        else
          Set.inter
            (Typed.Ident.Set.of_list live)
            (Set.diff ((Lazy.force dependents) pending) pending)
      in
      { Suspension.index; resume; loc; live; pending; dependent })
  in
  { coroutine_id = id
  ; unboxed_closure
  ; start = start.id
  ; blocks
  ; captures
  ; suspensions
  ; shared_cells =
      Set.union
        (shared_cells blocks)
        (Typed.Ident.Set.of_list (Hashtbl.data b.guards))
  ; instances = Typed.Ident.Set.of_hash_set b.instances
  }
;;

let summary t =
  let name ident = Sexp.Atom (Typed.Ident.to_string ident) in
  let names idents = Sexp.List (List.map idents ~f:name) in
  let block_name id = Sexp.Atom (sprintf "b%d" id) in
  let terminator : Terminator.t -> Sexp.t = function
    | Return _ -> Atom "Return"
    | Jump { target; _ } -> List [ Atom "Jump"; block_name target ]
    | Match { cases; _ } ->
      List
        (Atom "Match"
         :: List.map cases ~f:(fun (pattern, block) ->
           Sexp.List [ names (Typed.Pattern.idents pattern); block_name block ])
        )
    | Suspend { resume; _ } -> List [ Atom "Suspend"; block_name resume ]
  in
  let stmt : Stmt.t -> Sexp.t = function
    | Declare ident -> List [ Atom "declare"; name ident ]
    | Initialise { ident; _ } -> List [ Atom "initialise"; name ident ]
    | Let { ident; _ } -> List [ Atom "let"; name ident ]
    | Let_mut { ident; _ } -> List [ Atom "let_mut"; name ident ]
    | Drop _ -> Atom "drop"
    | Let_binding { ident; _ } -> List [ Atom "let_binding"; name ident ]
  in
  let blocks =
    Array.to_list t.blocks
    |> List.map ~f:(fun (block : Block.t) ->
      Sexp.List
        ([ block_name block.id; names block.params ]
         @ List.map block.stmts ~f:stmt
         @ [ terminator block.terminator ]
         @
         match block.handlers with
         | [] -> []
         | handlers ->
           [ List
               (Atom "handlers"
                :: List.map handlers ~f:(fun (handler : Handler.t) ->
                  Sexp.List
                    (List.map handler.cases ~f:(fun (_, block) ->
                       block_name block))))
           ]))
  in
  let suspensions =
    List.map t.suspensions ~f:(fun (s : Suspension.t) ->
      Sexp.List [ block_name s.resume; names s.live ])
  in
  Sexp.List
    [ List (Atom "blocks" :: blocks)
    ; List (Atom "live" :: suspensions)
    ; List [ Atom "captures"; names t.captures ]
    ]
;;
