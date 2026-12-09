open! Import

module Pending = struct
  type t =
    { resolve_known : unit -> unit
    ; generalized_above : Type.Rank.t -> bool
    ; settle : unit -> unit
    ; rewrite : Typed.Expr.t -> Typed.Expr.t
    }
end

module Added = struct
  type t =
    { splice : Typed.Expr.t Typed.Expr.Desc.t
    (** The splice node's: made once at the splice, and kept by whatever wraps
        the node until the code is rewritten, once. *)
    ; loc : Loc.t
    ; pending : Pending.t
    }
end

type t =
  { mutable added : Added.t list (** Not settled, latest first. *)
  ; mutable settled : Added.t list (** Settled, not rewritten yet. *)
  }

let create () = { added = []; settled = [] }

let add t ~(splice : Typed.Expr.t) pending =
  t.added <- { splice = splice.desc; loc = splice.loc; pending } :: t.added
;;

let transfer t ~into =
  into.added <- t.added @ into.added;
  into.settled <- t.settled @ into.settled;
  t.added <- [];
  t.settled <- []
;;

let clear t =
  t.added <- [];
  t.settled <- []
;;

let is_empty t = List.is_empty t.added && List.is_empty t.settled
let length t = List.length t.added

let resolve_known t =
  List.iter (List.rev t.added) ~f:(fun { Added.pending; _ } ->
    pending.resolve_known ())
;;

(* Settles [added], splices of [t]'s group, to be rewritten with [t]'s. *)
let settle_added t (added : Added.t list) =
  List.iter (List.rev added) ~f:(fun { pending; _ } -> pending.resolve_known ());
  List.iter (List.rev added) ~f:(fun { pending; _ } -> pending.settle ());
  t.settled <- added @ t.settled
;;

let settle t bodies =
  let added = t.added in
  t.added <- [];
  settle_added t added;
  let settled = t.settled in
  t.settled <- [];
  match settled with
  | [] -> bodies
  | _ :: _ ->
    let found = ref [] in
    let rec go (expr : Typed.Expr.t) =
      let settled =
        match expr.desc with
        | Splice _ ->
          List.find settled ~f:(fun { splice; _ } ->
            phys_equal splice expr.desc)
        | _ -> None
      in
      let expr = Typed.Expr.map_children expr ~f:(fun _ child -> go child) in
      match settled with
      | None -> expr
      | Some settled ->
        found := settled :: !found;
        settled.pending.rewrite expr
    in
    let bodies = List.map bodies ~f:go in
    (match
       List.filter settled ~f:(fun settled ->
         not (List.mem !found settled ~equal:phys_equal))
     with
     | [] -> ()
     | missing ->
       raise_s
         [%message
           "Pending_splices.settle: splices not in the bodies"
             ~missing:(List.map missing ~f:(fun { loc; _ } -> loc) : Loc.t list)]);
    bodies
;;

let settle_one t body =
  match settle t [ body ] with
  | [ body ] -> body
  | _ -> raise_s [%message "Pending_splices.settle_one: not one body"]
;;

let finish t ~enclosing ~generalized_above =
  resolve_known t;
  let own, others =
    List.partition_tf t.added ~f:(fun { pending; _ } ->
      match generalized_above with
      | Some rank -> pending.generalized_above rank
      | None -> false)
  in
  t.added <- [];
  enclosing.added <- others @ enclosing.added;
  settle_added enclosing own;
  enclosing.settled <- t.settled @ enclosing.settled;
  t.settled <- []
;;
