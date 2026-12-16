open! Import

module Kind = struct
  type 'frame t =
    | Toplevel of Toplevel_binding.t
    | Code of { within : 'frame option }
end

type t =
  { id : int
  ; kind : t Kind.t
  ; component : Component.t
  ; mutable lowlink : int
  ; mutable pending : Toplevel_binding.t list
  ; mutable quoting : Quoted_use.t list
  ; mutable own_siblings : Quoted_use.t list
  ; mutable siblings : Quoted_use.t list
  ; mutable reopened : Local_uses.Generalized.t list
  ; mutable implicit_mode_vars : (string * Mode.Var.t) list
  ; mutable frame_checks : Frame_recursion.Pending.t list
  ; mutable deferred_instances : (unit -> unit) list
  }

let create id kind =
  { id
  ; kind
  ; component = Component.create ()
  ; lowlink = id
  ; pending = []
  ; quoting = []
  ; own_siblings = []
  ; siblings = []
  ; reopened = []
  ; implicit_mode_vars = []
  ; frame_checks = []
  ; deferred_instances = []
  }
;;

let toplevel_rank = 1

let use_rank t =
  match t.kind with
  | Toplevel _ -> toplevel_rank
  | Code _ -> 0
;;

let add_pending t toplevel = t.pending <- toplevel :: t.pending
let add_quoting t use = t.quoting <- use :: t.quoting
let add_reopened t generalized = t.reopened <- generalized :: t.reopened

let add_implicit_mode_vars t vars =
  t.implicit_mode_vars <- vars @ t.implicit_mode_vars
;;

let add_frame_check t pending = t.frame_checks <- pending :: t.frame_checks
let frame_checks t = t.frame_checks

let add_deferred_instance t fill =
  t.deferred_instances <- fill :: t.deferred_instances
;;

let take_deferred_instances t =
  let fills = List.rev t.deferred_instances in
  t.deferred_instances <- [];
  fills
;;

let take_frame_checks t =
  let checks = t.frame_checks in
  t.frame_checks <- [];
  checks
;;

let sibling_use t (sibling : Toplevel_binding.t) ~create =
  match
    List.find t.own_siblings ~f:(fun (use : Quoted_use.t) ->
      Typed.Toplevel_ident.equal use.awaited sibling.ident)
  with
  | Some use -> use.ty
  | None ->
    let use : Quoted_use.t = create () in
    t.own_siblings <- use :: t.own_siblings;
    use.ty
;;

let siblings t = List.rev_append t.own_siblings t.siblings

let clear t =
  t.pending <- [];
  t.quoting <- [];
  t.own_siblings <- [];
  t.siblings <- [];
  t.reopened <- [];
  t.implicit_mode_vars <- [];
  t.frame_checks <- [];
  t.deferred_instances <- []
;;

let depends_on t ~lowlink = t.lowlink <- Int.min t.lowlink lowlink

let absorb t ~child =
  if Component.is_open child.component
  then (
    depends_on t ~lowlink:child.lowlink;
    Component.merge child.component ~into:t.component;
    t.pending <- child.pending @ t.pending;
    t.quoting <- child.quoting @ t.quoting;
    t.siblings <- siblings child @ t.siblings;
    t.reopened <- child.reopened @ t.reopened;
    t.implicit_mode_vars <- child.implicit_mode_vars @ t.implicit_mode_vars;
    t.frame_checks <- child.frame_checks @ t.frame_checks;
    t.deferred_instances <- child.deferred_instances @ t.deferred_instances;
    clear child)
;;

let hand_over t =
  match t.kind with
  | Code { within = Some within } -> absorb within ~child:t
  | Code { within = None }
    when List.is_empty t.pending
         && List.is_empty t.quoting
         && List.is_empty t.frame_checks
         && List.is_empty t.deferred_instances -> ()
  | Code { within = None } | Toplevel _ ->
    raise_s [%message "Scc_frame.hand_over" (t.id : int)]
;;
