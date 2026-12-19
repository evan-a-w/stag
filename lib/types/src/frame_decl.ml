open! Import

module Held = struct
  module Storage = struct
    type t =
      | Value
      | Cell
      | Pending
      | Static
      | Instance
    [@@deriving sexp_of, compare, equal]
  end

  type t =
    { ty : Type.ty
    ; storage : Storage.t
    ; depends_on_pending : bool
    }
  [@@deriving sexp_of]

  let owns_value t =
    match t.storage with
    | Value | Cell -> true
    | Static | Instance | Pending -> false
  ;;

  let is_stored t =
    match t.storage with
    | Value | Cell | Pending | Instance -> true
    | Static -> false
  ;;
end

module Layout = struct
  type t =
    { captures : int list
    ; live : int list list
    }
  [@@deriving sexp_of]
end

type t =
  { args : Type.ty list
  ; held : Held.t list
  ; layout : Layout.t
  ; held_apart : string list
  }
[@@deriving sexp_of]

module Case = struct
  type t =
    | Start
    | Suspended of int
    | Done
    | Running
  [@@deriving sexp_of, compare, equal]

  let index t ~suspensions =
    match t with
    | Start -> 0
    | Suspended i -> i + 1
    | Done -> suspensions + 1
    | Running -> suspensions + 2
  ;;
end

let cases { held; layout = { captures; live }; _ } =
  let held = Array.of_list held in
  let stored = List.filter ~f:(fun index -> Held.is_stored held.(index)) in
  ((Case.Start, stored captures)
   :: List.mapi live ~f:(fun i live ->
     Case.Suspended i, stored (captures @ live)))
  @ [ Done, stored captures; Running, [] ]
;;

let stored_layout { held; layout = { captures; live }; _ } =
  let held = Array.of_list held in
  let stored = List.filter ~f:(fun index -> Held.is_stored held.(index)) in
  { Layout.captures = stored captures; live = List.map live ~f:stored }
;;

(* What a frame of each case holds, by storage: [Static] values are not in it. *)
let stored t =
  let held = Array.of_list t.held in
  List.map (cases t) ~f:(fun (case, indices) ->
    ( case
    , List.map indices ~f:(fun index ->
        held.(index).storage, held.(index).depends_on_pending) ))
;;

let same_shape a b =
  List.length a.args = List.length b.args
  && List.equal
       (Tuple2.equal
          ~eq1:Case.equal
          ~eq2:
            (List.equal (Tuple2.equal ~eq1:Held.Storage.equal ~eq2:Bool.equal)))
       (stored a)
       (stored b)
;;

module Resume = struct
  let input ~coroutine ~arg = Type.TTuple [ Type.ptr coroutine; arg ]
  let step ~yield ~ret = Type.TCon (Prelude_name.step, [ ATy yield; ATy ret ])

  let closure coroutine =
    match Type.canonical_ty coroutine with
    | TCoroutine { arg; yield; ret; _ } ->
      Some
        (Type.TArrow
           (input ~coroutine ~arg, step ~yield ~ret, Arrow_modes.default))
    | _ -> None
  ;;
end

let abstract_self_types t ~id =
  let vars = ref [] in
  let abstract ty =
    Type.rewrite_cons
      ty
      ~id
      ~needs_rewrite:(fun (name : Canonical_name.t) ->
        Module_path.is_self name.module_)
      ~rewrite_con:(fun ~expanding:_ name args ->
        if not (Module_path.is_self name.module_)
        then `Unchanged
        else (
          let app = Type.TCon (name, args) in
          match List.Assoc.find !vars app ~equal:Type.same_ty_structurally with
          | Some var -> `Replace var
          | None ->
            let var = Type.TVar (Type.Var.create (id ()) Generic) in
            vars := (app, var) :: !vars;
            `Replace var))
  in
  { t with
    args = List.map t.args ~f:abstract
  ; held =
      List.map t.held ~f:(fun (held : Held.t) ->
        { held with ty = abstract held.ty })
  }
;;
