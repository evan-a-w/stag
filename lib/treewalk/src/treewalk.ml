open! Import
open Or_error.Let_syntax
module Env = Env
module Syntax_value = Syntax_value

module Value = struct
  include Value

  let type_id = Type_equal.Id.create ~name:"Treewalk.Value" sexp_of_t

  let to_syntax : type a. a Generated_syntax.t -> t -> loc:Loc.t -> a Or_error.t
    =
    fun syntax value ~loc ->
    match syntax with
    | Expr -> Syntax_value.Expr.of_value value ~loc
    | Type_expr -> Syntax_value.Type_expr.of_value value ~loc
    | Type_decl_kind -> Syntax_value.Type_decl.Kind.of_value value ~loc
    | Program -> Syntax_value.Program.of_value value ~loc
  ;;
end

(* The values embedded by a quote being built. [renames] are its own embeddings,
   of binders it refers to. *)
module Embedded = struct
  type t =
    { renames : Typed.Ident.t Typed.Ident.Table.t
    ; mutable values : Value.t Typed.Ident.Map.t
    ; mutable types : (Typed.Ident.t * Type.ty) list
    }

  let create () =
    { renames = Typed.Ident.Table.create ()
    ; values = Typed.Ident.Map.empty
    ; types = []
    }
  ;;

  let add t ~ident ~value = t.values <- Map.set t.values ~key:ident ~data:value
  let add_type t ~ident ~ty = t.types <- (ident, ty) :: t.types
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
            Decl_ref.t -> [ `Prelude of string list | `Program of string list ]
        }
    | Expect_test of { on_expect : string Located.t -> unit }

  let is_compile_time = function
    | Compile_time _ -> true
    | Run_time | Expect_test _ -> false
  ;;
end

type t =
  { toplevels : Toplevel_state.t Typed.Ident.Table.t
  (** Each has a slot in [env] once queued, filled once [Evaluated]. Once
      queued, only [force] and [bind_functions] change its state. *)
  ; ident_info : Typed.Ident_info.t Typed.Ident.Table.t
  ; type_decls : Signature.Type_decl.t String.Table.t
  ; closure_captures : Typed.Ident.Hash_set.t Typed.Ident.Table.t
  ; mutable env : Value.t Env.t
  ; stamps : Stamp_counter.t
  ; mutable fresh_type_id : unit -> Type.Id.t
  ; mutable budget : Budget.t
  ; mutable output : string -> unit
  ; mutable argv : string list
  ; mutable phase : Phase.t
  ; mutable check_code :
      (Run_code.t -> ty:Type.ty option -> level:int -> Typed.Expr.t Or_error.t)
        option
  ; mutable viewpoint_seal : Viewpoint_seal.t option
  ; mutable viewpoint : Module_path.t option
  ; c_functions : C_call.t
  }

let captures t ~ident ~args ~body =
  let level (ident : Typed.Ident.t) =
    (Hashtbl.find_exn t.ident_info ident).level
  in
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
        if depth = 0 then use_at ~depth ident ~level:0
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
  { toplevels = Typed.Ident.Table.create ()
  ; ident_info = Typed.Ident.Table.create ()
  ; type_decls = String.Table.create ()
  ; closure_captures = Typed.Ident.Table.create ()
  ; env = Env.create ()
  ; stamps
  ; fresh_type_id
  ; budget = Budget.create Limits.unlimited
  ; output = Out_channel.output_string stdout
  ; argv = []
  ; phase = Run_time
  ; check_code = None
  ; viewpoint_seal = None
  ; viewpoint = None
  ; c_functions = C_call.create ()
  }
;;

let set_output t output = t.output <- output
let set_argv t argv = t.argv <- argv

let with_output t output ~f =
  let previous = t.output in
  t.output <- output;
  Exn.protect ~f ~finally:(fun () -> t.output <- previous)
;;

let set_limits t limits = t.budget <- Budget.create limits
let set_check_code t check = t.check_code <- Some check
let set_viewpoint_seal t seal = t.viewpoint_seal <- Some seal
let set_fresh_type_id t fresh = t.fresh_type_id <- fresh

let add_ident_info t ~ident ~info =
  Hashtbl.set t.ident_info ~key:ident ~data:info
;;

let add_type_decl t ~name ~decl = Hashtbl.set t.type_decls ~key:name ~data:decl

let add_scc t (scc : Typed.Scc.t) ~allocations:_ =
  List.iter scc.members ~f:(fun { ident; _ } ->
    match Hashtbl.find t.toplevels ident with
    | Some (Evaluating | Evaluated) ->
      raise_s
        [%message
          "Treewalk.add_scc: toplevel already evaluated" (ident : Typed.Ident.t)]
    | Some (Component _ | Unevaluated _ | Failed _) | None -> ());
  List.iter scc.members ~f:(fun { ident; _ } ->
    if not (Env.mem t.env ident) then Env.declare t.env ~ident;
    Hashtbl.set t.toplevels ~key:ident ~data:(Component scc))
;;

let global_info t ~ident =
  if Env.mem t.env ident then Hashtbl.find t.ident_info ident else None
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

let fresh_like t (ident : Typed.Ident.t) ~info =
  let fresh = Typed.Ident.fresh t.stamps ident.name in
  Hashtbl.set t.ident_info ~key:fresh ~data:info;
  fresh
;;

(* A copy of [code] with fresh binders, so copies spliced into one program are
   distinct, and the entries of its context resolved by [entry]. *)
let instantiate t (code : Typed.Expr.t) ~code_viewpoint ~splice_viewpoint ~entry
  =
  let renames = Typed.Ident.Table.create () in
  (* An or-pattern binds each of its idents on both sides. *)
  let fresh ident =
    Hashtbl.find_or_add renames ident ~default:(fun () ->
      fresh_like t ident ~info:(Hashtbl.find_exn t.ident_info ident))
  in
  (* A persistent local the code does not bind is one embedded in it, bound
     outside it to its value; any other is bound in the code. *)
  let rename_binder ~persistent : Typed.Binder.t -> Typed.Binder.t = function
    | Local ident ->
      (match Hashtbl.find renames ident with
       | Some ident -> Local ident
       | None when persistent -> Local ident
       | None ->
         raise_s
           [%message
             "Treewalk.instantiate: a local the code does not bind"
               (ident : Typed.Ident.t)])
    | Toplevel _ as binder -> binder
  in
  let rename_annots =
    List.map ~f:(fun (ident, annot) -> Hashtbl.find_exn renames ident, annot)
  in
  let rec pattern ({ desc; _ } as node : Typed.Pattern.t) =
    let desc : Typed.Pattern.t Typed.Pattern.Desc.t =
      match desc with
      | (Any | Lit _) as desc -> desc
      | Var ident -> Var (fresh ident)
      | Tuple patterns -> Tuple (List.map patterns ~f:pattern)
      | Array { items; open_ } ->
        Array { items = List.map items ~f:pattern; open_ }
      | Deref inner -> Deref (pattern inner)
      | Error patterns -> Error (List.map patterns ~f:pattern)
      | Or (left, right) -> Or (pattern left, pattern right)
      | Construct (constructor, patterns) ->
        Construct (constructor, List.map patterns ~f:pattern)
      | Record fields ->
        Record (List.map fields ~f:(fun (field, p) -> field, pattern p))
      | Poly_variant (tag, arg) -> Poly_variant (tag, Option.map arg ~f:pattern)
      | Poly_record { fields; rest } ->
        let fields = List.map fields ~f:(fun (label, p) -> label, pattern p) in
        let rest : Typed.Pattern.Rest.t =
          match rest with
          | (Closed | Open) as rest -> rest
          | Bind ident -> Bind (fresh ident)
        in
        Poly_record { fields; rest }
    in
    { node with desc }
  in
  let rec go ~depth (expr : Typed.Expr.t) =
    Budget.step t.budget ~loc:expr.loc ~f:(fun () -> go_step ~depth expr)
    [@nontail]
  and go_step ~depth (expr : Typed.Expr.t) =
    match expr.desc with
    | Var (Free name, _) when depth = 0 ->
      (match entry name with
       | Some (var_ref, views) ->
         let replaced = { expr with desc = Var (var_ref, views) } in
         if Module_path.equal code_viewpoint splice_viewpoint
         then Ok replaced
         else
           Ok
             { expr with
               desc =
                 In_viewpoint
                   { viewpoint = splice_viewpoint
                   ; sealed_ty = None
                   ; expr = replaced
                   }
             }
       | None -> Ok expr)
    | _ ->
      let desc : Typed.Expr.t Typed.Expr.Desc.t =
        match expr.desc with
        | Assign (Free name, views, value) when depth = 0 ->
          let var_ref, views =
            Option.value (entry name) ~default:(Typed.Var_ref.Free name, views)
          in
          Assign (var_ref, views, value)
        | Var (Bound binder, views) ->
          Var (Bound (rename_binder ~persistent:false binder), views)
        | Var (Persistent binder, views) ->
          Var (Persistent (rename_binder ~persistent:true binder), views)
        | Assign (Bound binder, views, value) ->
          Assign (Bound (rename_binder ~persistent:false binder), views, value)
        | Assign (Persistent binder, views, value) ->
          Assign
            (Persistent (rename_binder ~persistent:true binder), views, value)
        | Let_mut let_ -> Let_mut { let_ with ident = fresh let_.ident }
        | Let let_ ->
          let ident = fresh let_.ident in
          let args = List.map let_.args ~f:fresh in
          Let { let_ with ident; args; annots = rename_annots let_.annots }
        | Fun fun_ ->
          let args = Nonempty_list.map fun_.args ~f:fresh in
          Fun { fun_ with args; annots = rename_annots fun_.annots }
        | Match { scrutinee; cases; exception_cases } ->
          let rename = List.map ~f:(fun (p, body) -> pattern p, body) in
          Match
            { scrutinee
            ; cases = rename cases
            ; exception_cases = rename exception_cases
            }
        | Splice { code; subs = Implicit providers } ->
          Splice
            { code
            ; subs =
                Implicit
                  (Map.map
                     providers
                     ~f:
                       (Typed.Provider.map_binder
                          ~f:(rename_binder ~persistent:false)))
            }
        | desc -> desc
      in
      map_children ~depth { expr with desc } ~f:go
  in
  go ~depth:0 code
;;

(* [code], spliced at [level] with [subs]. *)
let splice_code
  t
  (code : Typed.Expr.t)
  ~code_viewpoint
  ~splice_viewpoint
  ~sealed_ty
  ~loc
  ~(subs : Typed.Expr.t Typed.Expr.Subs.t)
  ~level
  =
  let wrap instantiated =
    if Module_path.equal code_viewpoint splice_viewpoint
    then instantiated
    else
      { Typed.Expr.desc =
          In_viewpoint
            { viewpoint = code_viewpoint
            ; sealed_ty = Some sealed_ty
            ; expr = instantiated
            }
      ; ty = sealed_ty
      ; loc
      ; made = Typed.Expr.Made.none
      }
  in
  match subs with
  | Implicit providers ->
    let%map code =
      instantiate t code ~code_viewpoint ~splice_viewpoint ~entry:(fun name ->
        Map.find providers name
        |> Option.bind ~f:Typed.Provider.binder
        |> Option.map ~f:(fun binder -> Typed.Var_ref.Bound binder, []))
    in
    wrap code
  | Explicit subs ->
    (* A variable is substituted as itself, so that the code assigns it if it is
       mutable, and reads its value when it does. *)
    let subs =
      List.map subs ~f:(fun (name, (sub : Typed.Expr.t)) ->
        match sub.desc with
        | Var (((Bound _ | Persistent _ | By_symbol _) as var_ref), views) ->
          name, First (var_ref, views)
        | _ ->
          ( name
          , Second
              ( fresh_like
                  t
                  (Typed.Ident.create ~name ~stamp:0)
                  ~info:{ Typed.Ident_info.ty = sub.ty; level }
              , sub ) ))
    in
    let entries =
      String.Map.of_alist_reduce
        (List.map subs ~f:(fun (name, sub) ->
           ( name
           , match sub with
             | First entry -> entry
             | Second ((ident : Typed.Ident.t), _) ->
               Typed.Var_ref.Bound (Local ident), [] )))
        ~f:(fun first _ -> first)
    in
    let%map code =
      instantiate
        t
        code
        ~code_viewpoint
        ~splice_viewpoint
        ~entry:(Map.find entries)
    in
    let code = wrap code in
    let subs =
      List.filter_map subs ~f:(fun (name, sub) ->
        Either.Second.to_option sub
        |> Option.map ~f:(fun (ident, sub) -> name, ident, sub))
    in
    List.fold_right subs ~init:code ~f:(fun (_, ident, sub) in_ ->
      { Typed.Expr.desc =
          Let
            { ident
            ; args = []
            ; annots = []
            ; result_annot = None
            ; mode = None
            ; generalized = false
            ; body = sub
            ; in_
            }
      ; ty = in_.ty
      ; loc = in_.loc
      ; made = Typed.Expr.Made.none
      })
;;

let runtime_error ~loc message = exclave_
  Eval_result.error (Runtime_error.to_error (Runtime_error.create ~loc message))
;;

let raise_exn ~loc exn = exclave_
  Eval_result.error (Runtime_error.to_error (Runtime_error.raise_exn ~loc exn))
;;

let prelude_exception name : Typed.Constructor_ref.t =
  Typed.Constructor_ref.exception_ (Prelude_path.canonical name)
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
let rec match_pattern env (pattern : Typed.Pattern.t) (value : Value.t)
  : bool Eval_result.t @ local
  = exclave_
  match pattern.desc, value with
  | Any, _ -> Eval_result.return true
  | Error _, _ -> reached_error ~loc:pattern.loc
  | Or (left, right), _ ->
    (match match_pattern env left value with
     | Ok { global = true } -> Eval_result.return true
     | Ok { global = false } -> match_pattern env right value
     | Error { global = error } -> Error { global = error })
  | Var ident, _ ->
    Env.set env ~ident ~value;
    Eval_result.return true
  | Lit (Int a), Int b -> Eval_result.return (Int64.equal a b)
  | Lit (Bool a), Bool b -> Eval_result.return (Bool.equal a b)
  | Lit (String a), String b -> Eval_result.return (String.equal a b)
  | Lit (Char a), Char b -> Eval_result.return (Char.equal a b)
  | Lit Unit, Unit -> Eval_result.return true
  | Tuple patterns, Tuple values -> match_all env pattern patterns values
  | Array { items; open_ }, Array buf ->
    let n = List.length items in
    if if open_ then buf.length < n else buf.length <> n
    then Eval_result.return false
    else match_all env pattern items (List.init n ~f:(fun i -> buf.data.(i)))
  | Deref inner, Ptr { cell; path } ->
    (match Value.load ~cell ~path with
     | Ok value -> match_pattern env inner value
     | Error error -> Eval_result.error error)
  | Deref inner, Box value -> match_pattern env inner value
  | Construct (constructor, patterns), Construct (constructor', values) ->
    if constructor.index = constructor'.index
       && ((not (Typed.Constructor_ref.is_exception constructor))
           || String.equal constructor.name constructor'.name)
    then match_all env pattern patterns values
    else Eval_result.return false
  | Record fields, Record (_, values) ->
    if List.exists fields ~f:(fun ((field : Typed.Field_ref.t), _) ->
         field.index >= Array.length values)
    then pattern_mismatch pattern value
    else
      match_all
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
      | Some arg -> match_pattern env arg value)
  | Poly_record { fields; rest }, Poly_record values ->
    (match
       List.map fields ~f:(fun (label, p) ->
         Map.find values label |> Option.map ~f:(fun v -> p, v))
       |> Option.all
     with
     | None -> pattern_mismatch pattern value
     | Some pairs ->
       let%mapl_fun.Local_result { global = matched } =
         match_all env pattern (List.map pairs ~f:fst) (List.map pairs ~f:snd)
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

and match_all env pattern patterns values : bool Eval_result.t @ local =
  (* [go] returns on the heap, so each pattern's result is freed by its tail
     call. *)
  let rec go ps vs : bool Or_error.t =
    match ps, vs with
    | p :: ps, v :: vs ->
      (match match_pattern env p v with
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

let code_of_value (value : Value.t)
  : (Typed.Expr.t
    * Value.t Typed.Ident.Map.t
    * (Typed.Ident.t * Type.ty) list
    * Module_path.t)
      Eval_result.t @ local
  = exclave_
  match value with
  | Code { expr; persistent; embedded_types; level = _; viewpoint } ->
    Eval_result.return (expr, persistent, embedded_types, viewpoint)
  | _ ->
    Eval_result.error_s [%message "Spliced a non-code value" (value : Value.t)]
;;

let collect_transitive_captures t (embedded : Embedded.t) (value : Value.t) =
  let seen_idents = Typed.Ident.Hash_set.create () in
  let seen_ptrs = ref [] in
  let seen_arrays = ref [] in
  let rec walk_val (v : Value.t) =
    match v with
    | Function { env; type_subst; _ } ->
      Env.iter env ~f:(fun ~ident ~value ->
        if (not (Hashtbl.mem t.toplevels ident))
           && not (Hash_set.mem seen_idents ident)
        then (
          Hash_set.add seen_idents ident;
          (match Hashtbl.find t.ident_info ident with
           | Some info ->
             let ty =
               Type_subst.apply type_subst ~fresh_id:t.fresh_type_id info.ty
             in
             Embedded.add_type embedded ~ident ~ty
           | None -> ());
          walk_val value))
    | Tuple vs
    | Construct (_, vs)
    | Prim { applied = vs; _ }
    | External { applied = vs; _ }
    | Intrinsic { applied = vs; _ } -> List.iter vs ~f:walk_val
    | Box v | Poly_variant (_, v) -> walk_val v
    | Record (_, arr) -> Array.iter arr ~f:walk_val
    | Poly_record m -> Map.iter m ~f:walk_val
    | Array buf ->
      if not (List.exists !seen_arrays ~f:(phys_equal buf))
      then (
        seen_arrays := buf :: !seen_arrays;
        for i = 0 to buf.length - 1 do
          walk_val buf.data.(i)
        done)
    | Ptr { cell; path } ->
      if not
           (List.exists !seen_ptrs ~f:(fun (c, p) ->
              Value.same_cell c cell && Value.Field_path.equal p path))
      then (
        seen_ptrs := (cell, path) :: !seen_ptrs;
        match Value.load ~cell ~path with
        | Ok target -> walk_val target
        | Error _ -> ())
    | Code { persistent; embedded_types; _ } ->
      List.iter embedded_types ~f:(fun (ident, ty) ->
        Embedded.add_type embedded ~ident ~ty);
      Map.iter persistent ~f:walk_val
    | Int _
    | Bool _
    | String _
    | Char _
    | Unit
    | Raw_ptr _
    | Offset _
    | Type _
    | Ref _
    | Sealed_expr _ -> ()
  in
  walk_val value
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
         ident.name)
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
       eval t ~env:(Env.create ()) ~level:0 ~type_subst:Type_subst.empty body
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
       Env.set t.env ~ident ~value;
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
                   ident.name
                   (Runtime_error.Raised.to_string_for_message exn)))
         | Some
             { kind = Message _ | Reached_error | Exited _ | Abstract_type _
             ; loc = _
             }
         | None -> error
       in
       Hashtbl.set t.toplevels ~key:ident ~data:(Failed { error; uncatchable });
       Eval_result.error error)

and ensure_toplevel_ready t ident ~loc : unit Eval_result.t @ local = exclave_
  match Hashtbl.find t.toplevels ident with
  | None | Some Evaluated -> Eval_result.return ()
  | Some Evaluating ->
    runtime_error
      ~loc
      (sprintf
         "%s is used before its value is defined (a value may not depend on \
          itself)"
         ident.name)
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
  let%bindl.Local_result { global = () } = ensure_toplevel_ready t ident ~loc in
  match Env.find_slot env ~fallback:t.env ident with
  | This { value = This value } -> Eval_result.return value
  | This { value = Null } ->
    runtime_error
      ~loc
      (sprintf
         "%s is used before its value is defined (a value may not depend on \
          itself)"
         ident.name)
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
          ~ident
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
      Env.set t.env ~ident ~value;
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
     | _ ->
       Eval_result.error_s
         [%message "Dereferenced a non-pointer" (pointer : Value.t)])
  | Field (inner, field) ->
    let%bindl.Local_result { global = place } =
      store_place t ~env ~level ~type_subst inner
    in
    Eval_result.return { place with path = place.path @ [ Field field.index ] }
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
          Eval_result.return
            { Store_place.cell = Element { data = buf.data; index }; path = [] })
     | _ ->
       Eval_result.error_s
         [%message "Indexed a non-array" (arr : Value.t) (idx : Value.t)])
  | Var ((Bound (Local ident) | Persistent (Local ident)), _) ->
    (match Env.find_slot env ~fallback:t.env ident with
     | This cell ->
       Eval_result.return { Store_place.cell = Slot cell; path = [] }
     | Null ->
       Eval_result.error_s
         [%message "Addressed an unbound ident" (ident : Typed.Ident.t)])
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
  | In_viewpoint { viewpoint; sealed_ty = _; expr } ->
    t.viewpoint <- Some viewpoint;
    exclave_ Eval { env; level; type_subst; expr }
  | Let { ident; args; body; in_; _ } ->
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
  | Lit lit -> Eval_result.return (Value.of_lit lit)
  | Expect expected ->
    (match t.phase with
     | Expect_test { on_expect } ->
       on_expect expected;
       Eval_result.return Value.Unit
     | Run_time | Compile_time _ ->
       Eval_result.error_s [%message "[%expect] outside a running expect test"])
  | Var
      ( ( Bound (Local ident | Toplevel ident)
        | Persistent (Local ident | Toplevel ident)
        | By_symbol ident )
      , _ ) ->
    (match lookup t env ident ~loc:expr.loc with
     | Error _ as err -> err
     | Ok { global = v } ->
       let v =
         match v with
         | Value.Function fn ->
           (match Hashtbl.find t.ident_info ident with
            | Some info ->
              let type_subst =
                Type_subst.match_scheme
                  ~aliases:t.type_decls
                  ~fresh_id:t.fresh_type_id
                  ~parent:fn.type_subst
                  ~caller:type_subst
                  ~scheme:info.ty
                  ~instance:expr.ty
              in
              if phys_equal type_subst fn.type_subst
              then v
              else Value.Function { fn with type_subst }
            | None -> v)
         | Value.Intrinsic
             ({ intrinsic = Erase; applied = []; viewpoint = None } as r) ->
           (match t.viewpoint with
            | Some ({ root = Program; _ } as vp) ->
              Value.Intrinsic { r with viewpoint = Some vp }
            | Some { root = Prelude; _ } | None -> v)
         | _ -> v
       in
       Eval_result.return v)
  | Var (Free name, _) ->
    Eval_result.error_s [%message "Free variable of code evaluated" name]
  | Var (Prim prim, _) -> Eval_result.return (Value.Prim { prim; applied = [] })
  | External { symbol; signature; at_compile_time } ->
    Eval_result.return
      (Value.External { symbol; signature; at_compile_time; applied = [] })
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
     | Bound (Local ident | Toplevel ident)
     | Persistent (Local ident | Toplevel ident)
     | By_symbol ident ->
       let%bindl.Local_result { global = () } =
         ensure_toplevel_ready t ident ~loc:expr.loc
       in
       (match Env.find_slot env ~fallback:t.env ident with
        | This { value = Null } ->
          runtime_error
            ~loc:expr.loc
            (sprintf
               "%s is used before its value is defined (a value may not depend \
                on itself)"
               ident.name)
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
    let embedded = Embedded.create () in
    (match
       build t ~env ~level ~type_subst ~viewpoint ~embedded ~depth:1 body
     with
     | Ok expr ->
       Eval_result.return
         (Value.Code
            { expr
            ; persistent = embedded.values
            ; embedded_types = List.rev embedded.types
            ; level = level + 1
            ; viewpoint
            })
     | Error error -> Eval_result.error error)
  | Tuple exprs ->
    let%mapl_fun.Local_result { global = values } =
      eval_all t ~env ~level ~type_subst exprs
    in
    { global = Value.Tuple values }
  | Array exprs ->
    let%mapl_fun.Local_result { global = values } =
      eval_all t ~env ~level ~type_subst exprs
    in
    { global = Value.Array (Value.Array_buf.create values) }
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
        steps inner (Value.Field_path.Step.Field field.index :: acc)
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

and closure t ~env ~level ~type_subst ~viewpoint ~ident ~args ~body
  : Value.t Eval_result.t @ local
  = exclave_
  let captures =
    Hashtbl.find_or_add t.closure_captures ident ~default:(fun () ->
      captures t ~ident ~args ~body)
  in
  match Env.of_captures env ~fallback:t.env ~captures with
  | Ok env ->
    Eval_result.return
      (Value.Function { args; body; env; level; type_subst; viewpoint })
  | Error error -> Eval_result.error error

and code_inner_ty t ~type_subst (arg_ty : Type.ty) =
  let rec head_expand (ty : Type.ty) =
    match Type.canonical_ty ty with
    | Type.TCon (name, args) ->
      (match
         Type_subst.expand_alias_once
           t.type_decls
           ~fresh_id:t.fresh_type_id
           name
           args
       with
       | Some expanded -> head_expand expanded
       | None -> ty)
    | other -> other
  in
  let inst = Type_subst.apply type_subst ~fresh_id:t.fresh_type_id arg_ty in
  match head_expand inst with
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
     | Code { expr; persistent; embedded_types; level; viewpoint } ->
       let checked =
         match t.check_code with
         | Some check_code when Phase.is_compile_time t.phase ->
           let run_level = Int.min (-1) (level - 1) in
           let%bind instantiated =
             instantiate
               t
               expr
               ~code_viewpoint:viewpoint
               ~splice_viewpoint:viewpoint
               ~entry:(fun _ -> None)
           in
           let wrapped : Typed.Expr.t =
             { desc =
                 In_viewpoint
                   { viewpoint; sealed_ty = None; expr = instantiated }
             ; ty = instantiated.ty
             ; loc = instantiated.loc
             ; made = Typed.Expr.Made.none
             }
           in
           let embedded =
             Map.to_alist persistent
             |> List.map ~f:(fun (ident, _) ->
               ident, (Hashtbl.find_exn t.ident_info ident).ty)
           in
           check_code
             { Run_code.expr = Typed wrapped
             ; embedded
             ; captured = embedded_types
             }
             ~ty:None
             ~level:run_level
           |> Or_error.ignore_m
         | Some _ | None -> Ok ()
       in
       (match checked with
        | Error error -> exclave_ Next.of_local_result (Eval_result.error error)
        | Ok () ->
          let env = Env.create () in
          Map.iteri persistent ~f:(fun ~key ~data ->
            Env.set env ~ident:key ~value:data);
          exclave_ Eval { env; level; type_subst = Type_subst.empty; expr })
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
           Prim.apply prim ~io:{ output = t.output; argv = t.argv } args
         with
         | Ok result -> Eval_result.return (Syntax_value.of_prim result)
         | Error exn -> raise_exn ~loc (prim_exception exn)))
  | External { symbol; signature; at_compile_time; applied } ->
    let applied = arg :: applied in
    if List.length applied < C_signature.arity signature
    then
      Eval_result.return
        (Value.External { symbol; signature; at_compile_time; applied })
    else (
      match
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
      | Error (Runtime_error message) -> runtime_error ~loc message)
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
          ( { Typed.Constructor_ref.type_name = Prelude_type.name Option
            ; name = Prelude_type.Constructor.name None_
            ; index = 0
            ; views = []
            }
          , [] )
      in
      let option_some v =
        Value.Construct
          ( { Typed.Constructor_ref.type_name = Prelude_type.name Option
            ; name = Prelude_type.Constructor.name Some_
            ; index = 1
            ; views = []
            }
          , [ v ] )
      in
      match intrinsic, args with
      | Type_expr, [ Type ty ] ->
        Eval_result.return (Syntax_value.Type_expr.to_value ty)
      | ( ( Type_ref_name
          | Constructor_ref_name
          | Field_ref_name
          | Value_ref_name )
        , [ Ref ref_ ] ) ->
        Eval_result.return (Value.String (Decl_ref.short_name ref_))
      | Type_ref_path, [ Ref ref_ ] ->
        Eval_result.return
          (Syntax_value.type_ref_path
             (match t.phase with
              | Compile_time { type_path; _ } -> type_path ref_
              | Run_time | Expect_test _ -> Decl_ref.root_path ref_))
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
      | Ptr_make, [ value ] -> Eval_result.return (Value.ptr value)
      | Box_make, [ value ] -> Eval_result.return (Value.Box value)
      | (Assume_global | Opaque_identity), [ value ] -> Eval_result.return value
      | Transmute, [ _ ] ->
        runtime_error
          ~loc
          "Unsafe.transmute is not supported by Treewalk, whose values have no \
           layout"
      | Array_length, [ Array buf ] ->
        Eval_result.return (Value.Int (Int64.of_int buf.length))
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
        if Int64.(n < 0L || n > of_int Sys.max_array_length)
        then raise_exn ~loc (prim_exception (Invalid_argument "Array.make"))
        else
          Eval_result.return
            (Value.Array (Value.Array_buf.make (Int64.to_int_trunc n) value))
      | Array_push, [ Array buf; value ] ->
        Value.Array_buf.push buf value ~dummy:Value.Unit;
        Eval_result.return Value.Unit
      | Array_pop, [ Array buf ] ->
        (match Value.Array_buf.pop buf with
         | None -> Eval_result.return option_none
         | Some value -> Eval_result.return (option_some value))
      | Array_clear, [ Array buf ] ->
        Value.Array_buf.clear buf;
        Eval_result.return Value.Unit
      | Array_copy, [ Array buf ] ->
        Eval_result.return (Value.Array (Value.Array_buf.copy buf))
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
      | ( Erase
        , [ Code
              { expr; persistent = _; embedded_types = _; level = _; viewpoint }
          ] ) ->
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
      | Type_decl, [ Ref { kind = Type; name } ] ->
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
    (match match_pattern env pattern value with
     | Error { global = error } -> exclave_ Failed error
     | Ok { global = true } ->
       exclave_ Eval { env; level; type_subst; expr = body }
     | Ok { global = false } ->
       exclave_ eval_match t ~env ~level ~type_subst value cases ~loc)

and handle t ~env ~level ~type_subst exn cases ~unhandled : Next.t =
  match cases with
  | [] -> exclave_ Failed unhandled
  | (pattern, body) :: cases ->
    (match match_pattern env pattern exn with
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
  match expr.desc with
  | Var (Persistent (Local ident), views)
    when (Hashtbl.find_exn t.ident_info ident).level <= level ->
    let%map renamed =
      match Hashtbl.find embedded.renames ident with
      | Some renamed -> Ok renamed
      | None ->
        (match lookup t env ident ~loc:expr.loc with
         | Error { global = error } -> Error error
         | Ok { global = value } ->
           let orig_info = Hashtbl.find_exn t.ident_info ident in
           let capture_ty =
             Type_subst.apply type_subst ~fresh_id:t.fresh_type_id orig_info.ty
           in
           let renamed =
             fresh_like t ident ~info:{ orig_info with ty = capture_ty }
           in
           Hashtbl.set embedded.renames ~key:ident ~data:renamed;
           Embedded.add embedded ~ident:renamed ~value;
           collect_transitive_captures t embedded value;
           Embedded.add_type embedded ~ident:renamed ~ty:capture_ty;
           Ok renamed)
    in
    { expr with desc = Var (Persistent (Local renamed), views) }
  | Splice { code; subs } when depth = 1 ->
    let%bind code_expr, values, code_embedded_types, code_viewpoint =
      eval_code t ~env ~level ~type_subst code
    in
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
    Map.iteri values ~f:(fun ~key ~data ->
      Embedded.add embedded ~ident:key ~value:data);
    List.iter code_embedded_types ~f:(fun (ident, ty) ->
      Embedded.add_type embedded ~ident ~ty);
    splice_code
      t
      code_expr
      ~code_viewpoint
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

let splice t ~code ~level ~viewpoint ~entry ~reflect =
  at_compile_time t ~reflect ~f:(fun () ->
    let outer_vp = t.viewpoint in
    t.viewpoint <- Some viewpoint;
    Exn.protect
      ~finally:(fun () -> t.viewpoint <- outer_vp)
      ~f:(fun () ->
        let%bind code_expr, embedded, embedded_types, code_viewpoint =
          eval_code
            t
            ~env:(Env.create ())
            ~level
            ~type_subst:Type_subst.empty
            code
        in
        Map.iteri embedded ~f:(fun ~key ~data ->
          Env.set t.env ~ident:key ~value:data);
        let%map instantiated =
          instantiate
            t
            code_expr
            ~code_viewpoint
            ~splice_viewpoint:viewpoint
            ~entry
        in
        let expr =
          if Module_path.equal code_viewpoint viewpoint
          then instantiated
          else
            { Typed.Expr.desc =
                In_viewpoint
                  { viewpoint = code_viewpoint
                  ; sealed_ty = None
                  ; expr = instantiated
                  }
            ; ty = instantiated.ty
            ; loc = instantiated.loc
            ; made = Typed.Expr.Made.none
            }
        in
        expr, embedded_types))
;;

let eval_global t ~env ~level expr =
  Eval_result.to_or_error
    (eval t ~env ~level ~type_subst:Type_subst.empty expr) [@nontail]
;;

let run t ?viewpoint expr ~level ~reflect =
  at_compile_time t ~reflect ~f:(fun () ->
    let prev_vp = t.viewpoint in
    t.viewpoint <- viewpoint;
    Exn.protect
      ~f:(fun () -> eval_global t ~env:(Env.create ()) ~level expr)
      ~finally:(fun () -> t.viewpoint <- prev_vp))
;;

let run_expect_test t ({ body; _ } : Typed.Expect_test.t) ~on_expect =
  in_phase
    t
    (Expect_test { on_expect })
    ~f:(fun () ->
      eval_global t ~env:(Env.create ()) ~level:0 body |> Or_error.ignore_m)
;;

let eval_expr ?(bindings = []) t expr =
  let env = Env.create () in
  List.iter bindings ~f:(fun (ident, value) -> Env.set env ~ident ~value);
  Budget.protect_depth t.budget ~f:(fun () -> eval_global t ~env ~level:0 expr)
;;

let find t ~ident = Env.lookup t.env ~ident

let eval_toplevel t ~ident =
  Budget.protect_depth t.budget ~f:(fun () ->
    Eval_result.to_or_error (force t ident) [@nontail])
;;
