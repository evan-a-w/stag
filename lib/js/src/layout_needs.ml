open! Import
open Or_error.Let_syntax

(* Generic type and row variables, by id. Presence variables are not walked
   alone, so a size depending on one alone has no owner. *)
module Vars = struct
  type t =
    { tys : Int.Set.t
    ; rows : Int.Set.t
    }

  let empty = { tys = Int.Set.empty; rows = Int.Set.empty }

  let union a b =
    { tys = Set.union a.tys b.tys; rows = Set.union a.rows b.rows }
  ;;

  let diff a b = { tys = Set.diff a.tys b.tys; rows = Set.diff a.rows b.rows }

  let intersects a b =
    (not (Set.are_disjoint a.tys b.tys)) || not (Set.are_disjoint a.rows b.rows)
  ;;

  let generic_of (ty : Type.ty) =
    let tys = ref Int.Set.empty in
    let rows = ref Int.Set.empty in
    let is_generic (state : _ Type.Var.state) =
      match state with
      | Generic -> true
      | Unbound _ | Link _ -> false
    in
    Type_match.walk_single_many
      { Type_match.Handlers.noop with
        ty_var =
          (fun var _ -> if is_generic var.state then tys := Set.add !tys var.id)
      ; row_var =
          (fun var _ ->
            if is_generic var.state then rows := Set.add !rows var.id)
      }
      [ ATy ty ];
    { tys = !tys; rows = !rows }
  ;;
end

module Owner = struct
  type t =
    { binder : Typed.Binder.t
    ; loc : Loc.t
    ; own : Vars.t (** The variables it generalises, of no enclosing binder. *)
    ; all : Vars.t (** Its own and its enclosing binders'. *)
    }
end

module Binder_info = struct
  type t =
    { scheme : Type.ty
    ; arity : int
    }
end

module Use = struct
  type t =
    | Size of Type.ty
    | Ref of
        { target : Typed.Binder.t
        ; instance : Type.ty
        }
end

type t =
  { runtime_types : Runtime_types.t
  ; fresh_id : unit -> Type.Id.t
  ; binders : Binder_info.t Typed.Ident.Table.t
  ; needs : Type.ty list Typed.Ident.Table.t
  }

let static_bytes t ty = Result.ok (Type_util.js_bytes t.runtime_types ty)

let same_type a b =
  Type.same_ty_structurally ~same_var:(fun _ _ -> true) ~generic:Int.equal a b
;;

let needs t binder =
  Hashtbl.find t.needs (Typed.Binder.ident binder) |> Option.value ~default:[]
;;

(* Simultaneous, as a recursive call's instance may permute the scheme's own
   variables. *)
let substitute t (m : Type_match.Matched.t) ty =
  Type.map_ty
    { keeps =
        (fun var ->
          (not (Map.mem m.ty_map var.id))
          && (not (Map.mem m.row_map var.id))
          && not (Map.mem m.pres_map var.id))
    ; ty =
        (fun var ->
          Map.find m.ty_map var.id |> Option.value ~default:(TVar var))
    ; row =
        (fun var ->
          Map.find m.row_map var.id |> Option.value ~default:(RVar var))
    ; presence =
        (fun var ->
          Map.find m.pres_map var.id |> Option.value ~default:(PVar var))
    ; mode = Fn.id
    ; id = t.fresh_id
    }
    ty
;;

let arity t binder =
  match Hashtbl.find t.binders (Typed.Binder.ident binder) with
  | Some info -> info.arity
  | None -> 0
;;

let at_instance t binder ~instance =
  match needs t binder with
  | [] -> []
  | needs ->
    let { Binder_info.scheme; arity = _ } =
      Hashtbl.find_exn t.binders (Typed.Binder.ident binder)
    in
    let resolver = Runtime_types.resolver t.runtime_types in
    let matched =
      Type_match.match_vars
        ~expand:(fun name args ->
          Alias_expansion.expand_once
            ~find:(Runtime_types.Resolver.find resolver)
            ~fresh_id:t.fresh_id
            name
            args)
        ~preserve_tail:true
        ~init:Type_match.Matched.empty
        ~scheme
        ~instance
    in
    List.map needs ~f:(substitute t matched)
;;

(* Polymorphic recursion at ever larger types needs ever more sizes: no finite
   dictionary has them. *)
let max_needs = 64

let compute runtime_types ~fresh_id (tops : Typed.Toplevel.t list) =
  let t =
    { runtime_types
    ; fresh_id
    ; binders = Typed.Ident.Table.create ()
    ; needs = Typed.Ident.Table.create ()
    }
  in
  let uses = Queue.create () in
  let owner ~enclosing binder ~scheme ~arity ~loc =
    Hashtbl.set
      t.binders
      ~key:(Typed.Binder.ident binder)
      ~data:{ Binder_info.scheme; arity };
    let outer =
      match enclosing with
      | [] -> Vars.empty
      | (o : Owner.t) :: _ -> o.all
    in
    let vars = Vars.generic_of scheme in
    { Owner.binder
    ; loc
    ; own = Vars.diff vars outer
    ; all = Vars.union vars outer
    }
  in
  let rec walk ~enclosing (e : Typed.Expr.t) =
    match e.desc with
    | Quote _ | Splice _ -> ()
    | Toplevel_splice { expansion; _ } -> walk ~enclosing expansion
    | Settled_splice s ->
      walk ~enclosing (Typed.Expr.Settled_splice.settled_exn s)
    | Type _ ->
      Option.iter (Type_util.type_value_target runtime_types e.ty) ~f:(fun ty ->
        Queue.enqueue uses (enclosing, Use.Size ty))
    | Var ((Bound target | Persistent target), _) ->
      Queue.enqueue uses (enclosing, Use.Ref { target; instance = e.ty })
    | Var (By_symbol tid, _) ->
      Queue.enqueue
        uses
        (enclosing, Use.Ref { target = Toplevel tid; instance = e.ty })
    | Let { ident; args; generalized = true; body; in_; _ } ->
      (match Typed.Ident.find_info ident with
       | Some info ->
         let o =
           owner
             ~enclosing
             (Local ident)
             ~scheme:info.ty
             ~arity:(List.length args)
             ~loc:e.loc
         in
         walk ~enclosing:(o :: enclosing) body
       | None -> walk ~enclosing body);
      walk ~enclosing in_
    | _ -> Typed.Expr.iter_children e ~f:(fun _ sub -> walk ~enclosing sub)
  in
  List.iter tops ~f:(fun top ->
    let o =
      owner
        ~enclosing:[]
        (Toplevel top.ident)
        ~scheme:top.scheme
        ~arity:
          (match top.kind with
           | Function args -> Nonempty_list.length args
           | Value | Mut -> 0)
        ~loc:top.name_loc
    in
    walk ~enclosing:[ o ] top.body);
  let uses = Queue.to_list uses in
  let add (o : Owner.t) ty =
    let key = Typed.Binder.ident o.binder in
    let current = Hashtbl.find t.needs key |> Option.value ~default:[] in
    if List.exists current ~f:(same_type ty)
    then Ok false
    else if List.length current >= max_needs
    then
      Or_error.error_s
        [%message
          "the JavaScript backend can't size the types this polymorphic code \
           is used at: it recurses at ever larger types"
            ~loc:(Loc.to_string o.loc : string)
            ~binder:(o.binder : Typed.Binder.t)]
    else (
      Hashtbl.set t.needs ~key ~data:(current @ [ ty ]);
      Ok true)
  in
  let require ~enclosing ty =
    match static_bytes t ty with
    | Some _ -> Ok false
    | None ->
      let vars = Vars.generic_of ty in
      (match
         List.find enclosing ~f:(fun (o : Owner.t) ->
           Vars.intersects o.own vars)
       with
       | Some o -> add o ty
       | None -> Ok false)
  in
  let rec fixpoint () =
    let%bind changed =
      List.fold_result uses ~init:false ~f:(fun changed (enclosing, use) ->
        let required =
          match (use : Use.t) with
          | Size ty -> [ ty ]
          | Ref { target; instance } -> at_instance t target ~instance
        in
        List.fold_result required ~init:changed ~f:(fun changed ty ->
          let%map added = require ~enclosing ty in
          changed || added))
    in
    if changed then fixpoint () else Ok t
  in
  fixpoint ()
;;
