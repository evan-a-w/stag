open! Import

module Kind = struct
  type 'frame t =
    | Toplevel
    | Code of { within : 'frame option }
end

type t =
  { id : int
  ; kind : t Kind.t
  ; component : Component.t
  ; mutable lowlink : int
  ; mutable pending : Toplevel_binding.t list
  ; mutable quoting : Quoted_use.t list
  ; mutable reopened : Local_uses.Generalized.t list
  ; splices : Pending_splices.t
  ; mutable absorbed_into : t option
  }

let create id kind =
  { id
  ; kind
  ; component = Component.create ()
  ; lowlink = id
  ; pending = []
  ; quoting = []
  ; reopened = []
  ; splices = Pending_splices.create ()
  ; absorbed_into = None
  }
;;

let rec current t =
  match t.absorbed_into with
  | None -> t
  | Some into -> current into
;;

let toplevel_rank = 1

let use_rank t =
  match t.kind with
  | Toplevel -> toplevel_rank
  | Code _ -> 0
;;

let add_pending t toplevel = t.pending <- toplevel :: t.pending

let add_quoting t use =
  let t = current t in
  t.quoting <- use :: t.quoting
;;

let add_reopened t generalized =
  let t = current t in
  t.reopened <- generalized :: t.reopened
;;

let clear t =
  t.pending <- [];
  t.quoting <- [];
  t.reopened <- [];
  Pending_splices.clear t.splices
;;

let depends_on t ~lowlink = t.lowlink <- Int.min t.lowlink lowlink

let absorb t ~child =
  let t = current t in
  if Component.is_open child.component
  then (
    depends_on t ~lowlink:child.lowlink;
    Component.merge child.component ~into:t.component;
    t.pending <- child.pending @ t.pending;
    t.quoting <- child.quoting @ t.quoting;
    t.reopened <- child.reopened @ t.reopened;
    Pending_splices.transfer child.splices ~into:t.splices;
    clear child;
    child.absorbed_into <- Some t)
;;

let hand_over t =
  match t.kind with
  | Code { within = Some within } -> absorb within ~child:t
  | Code { within = None }
    when List.is_empty t.pending
         && List.is_empty t.quoting
         && Pending_splices.is_empty t.splices -> ()
  | Code { within = None } | Toplevel ->
    raise_s [%message "Scc_frame.hand_over" (t.id : int)]
;;
