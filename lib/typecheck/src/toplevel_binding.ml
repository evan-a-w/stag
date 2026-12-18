open! Import

module External = struct
  module Abi = struct
    type t =
      | C of { at_compile_time : Compile_time_c_calls.Policy.t }
      | Js
    [@@deriving sexp_of]
  end

  type t =
    { ty : Syntax.Type_expr.t
    ; symbol : string Located.t
    ; abi : Abi.t
    }
  [@@deriving sexp_of]
end

module Kind = struct
  type t =
    | Value
    | Mut
    | Function of Syntax.Binding.t Nonempty_list.t
    | External of External.t
  [@@deriving sexp_of]
end

module Runtime_only = struct
  type t =
    | Mutable of Canonical_name.t
    | Param of Module_path.t
    | Interface_stub of Module_path.t
  [@@deriving sexp_of]
end

module State = struct
  type t =
    | Unchecked
    | In_progress of
        { index : int
        ; ty : Type.ty
        ; args : Typed.Ident.t list
        ; mode : Binding.t
        ; init_mode : Mode.Var.t
        ; held : Binding.t option
        ; mutable body : Typed.Expr.t option
        ; pending_implicits : (Pending_implicits.t[@sexp.opaque])
        ; mutable partials : Typed.Allocation.Id.t list
        ; mutable recursive : bool
        ; sites : (Allocation_sites.t[@sexp.opaque])
        ; export_c_ints : (C_int.t option list * C_int.t option) option
        }
    | Done of
        { entry : Env.Entry.t
        ; typed : Typed.Toplevel.t
        ; component : (Component.t[@sexp.opaque])
        ; runtime_only : Runtime_only.t option
        ; awaiting : Awaiting.t option
        }
  [@@deriving sexp_of]
end

type t =
  { ident : Typed.Toplevel_ident.t
  ; module_ : Module_scope.t
  ; implicit_params : Syntax.Implicit_param.t list
  ; bound_implicits :
      (Syntax.Implicit_param.t list * (Module_path.t * Module_scope.t) list)
        option
  ; bound_row_scheme : Module_path.t Row_argument.t option
  ; specialises : Canonical_name.t option
  ; mutable row_implicits : (int * Canonical_name.t list) list
  ; whole_annot : bool
  ; annot : Syntax.Type_expr.t option
  ; mode : Syntax.Mode_expr.t option
  ; declared : bool
  ; loc : Loc.t
  ; name_loc : Loc.t
  ; expr : Syntax.Expr.t
  ; kind : Kind.t
  ; export : string Located.t option
  ; generated : Generated.t option
  ; of_module_code : bool
  ; declared_value : bool
  ; quoted_splice : bool Lazy.t
  ; mutable state : State.t
  ; mutable pending_uses : Quoted_use.t list
  ; mutable awaited_by : Awaiting.t list
  }
[@@deriving sexp_of]

let has_quoted_splice expr =
  let found = ref false in
  let visitor =
    Traverse.Visitor.default ~into_expansions:true ~enter:(fun depth child ->
      if depth > 0 && Option.is_some child.Traverse.Child.splice
      then found := true;
      depth + child.depth)
  in
  ignore (Traverse.Root.expr visitor 0 expr : Syntax.Expr.t);
  !found
;;

let create
  ?(implicit_params = [])
  ?bound_implicits
  ?bound_row_scheme
  ?specialises
  ?(whole_annot = false)
  ?(of_module_code = true)
  ?(declared_value = false)
  ~ident
  ~module_
  ~kind
  ~annot
  ~mode
  ~declared
  ~loc
  ~name_loc
  ~expr
  ~export
  ~generated
  ()
  =
  let t =
    { ident
    ; module_
    ; implicit_params
    ; bound_implicits
    ; bound_row_scheme
    ; specialises
    ; row_implicits = []
    ; whole_annot
    ; kind
    ; annot
    ; mode
    ; declared
    ; loc
    ; name_loc
    ; expr
    ; export
    ; generated
    ; of_module_code
    ; declared_value
    ; quoted_splice = lazy (has_quoted_splice expr)
    ; state = Unchecked
    ; pending_uses = []
    ; awaited_by = []
    }
  in
  if declared_value then Module_scope.add_unfinished_values module_ 1;
  t
;;

let is_done (state : State.t) =
  match state with
  | Done _ -> true
  | Unchecked | In_progress _ -> false
;;

let set_state t state =
  if t.declared_value
  then (
    match is_done t.state, is_done state with
    | false, true -> Module_scope.add_unfinished_values t.module_ (-1)
    | true, false -> Module_scope.add_unfinished_values t.module_ 1
    | true, true | false, false -> ());
  t.state <- state
;;

let has_quoted_splice t = force t.quoted_splice
let add_pending_use t use = t.pending_uses <- use :: t.pending_uses

let take_pending_uses t =
  let uses = t.pending_uses in
  t.pending_uses <- [];
  uses
;;

let await t awaiting =
  if not (List.mem t.awaited_by awaiting ~equal:phys_equal)
  then t.awaited_by <- awaiting :: t.awaited_by
;;

let take_awaited_by t =
  let awaiting = t.awaited_by in
  t.awaited_by <- [];
  awaiting
;;

let is_function t =
  match t.kind with
  | Function _ -> true
  | Value | Mut | External _ -> false
;;

let is_mut t =
  match t.kind with
  | Mut -> true
  | Value | Function _ | External _ -> false
;;

let has_implicit_params t = not (List.is_empty t.implicit_params)
let has_row_implicits t = not (List.is_empty t.row_implicits)
let set_row_implicits t rimps = t.row_implicits <- rimps

let is_specialization t =
  Option.is_some t.bound_implicits || Option.is_some t.bound_row_scheme
;;

let args t =
  match t.kind with
  | Function args -> Nonempty_list.to_list args
  | Value | Mut | External _ -> []
;;

let error_loc t = if t.declared then t.loc else t.expr.loc

let shown_name t =
  Canonical_name.to_string
    (Canonical_name.create
       (Module_scope.path t.module_)
       (Typed.Toplevel_ident.name t.ident).name)
;;
