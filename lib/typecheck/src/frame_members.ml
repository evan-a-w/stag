open! Import

type t = string list list list [@@deriving equal, sexp_of]

let every params =
  List.map params ~f:(fun (param : Instance_param.t) -> param.members)
;;

module Reached = struct
  type t = Module_path.t Queue.t

  let create () = Queue.create ()

  let rec add t (resolved : Implicit_resolve.Resolved.t) =
    match resolved with
    | Static path -> Queue.enqueue t path
    | Local { lm; _ } -> Queue.enqueue t lm.path
    | Apply_implicit { functor_path; args } ->
      Queue.enqueue t functor_path;
      List.iter args ~f:(add t)
    | Synthesized synthesized ->
      List.iter
        (Implicit_resolve.Resolved.synth_sub_resolved synthesized.plan)
        ~f:(add t)
  ;;
end

let rec is_prefix path ~prefix =
  match path, prefix with
  | _, [] -> true
  | name :: path, p :: prefix -> String.equal name p && is_prefix path ~prefix
  | [], _ :: _ -> false
;;

(* The binders [body] refers to, and the package slots it gets. *)
let refers body =
  let refs = Queue.create () in
  let gets = Queue.create () in
  let rec walk (e : Typed.Expr.t) =
    (match e.desc with
     | Package_get { pkg; index; _ } | Package_get_mut { pkg; index; _ } ->
       (match (Typed.Expr.unwrap pkg).desc with
        | Var (Bound binder, _) -> Queue.enqueue gets (binder, index)
        | _ -> ())
     | _ -> ());
    Typed.Expr.iter_own_refs e ~f:(function
      | Binder binder -> Queue.enqueue refs binder
      | Free _ -> ());
    List.iter (Typed.Expr.sub_exprs e) ~f:walk
  in
  walk body;
  refs, gets
;;

let refers_to_member program (param : Instance_param.t) (refs, gets) member =
  let refers binder = Queue.mem refs binder ~equal:Typed.Binder.equal in
  match Local_module.find_value program param.argument member with
  | Some (Local { entry; _ }) -> refers entry.binder
  | Some (Toplevel { toplevel; _ }) -> refers (Toplevel toplevel.ident)
  | Some (Package_slot { pkg_entry; index; _ }) ->
    Queue.mem
      gets
      (pkg_entry.binder, index)
      ~equal:[%equal: Typed.Binder.t * int]
  | None -> false
;;

let decide program params ~body ~reached =
  let refs = refers body in
  List.map params ~f:(fun (param : Instance_param.t) ->
    let chosen =
      Queue.to_list reached
      |> List.filter_map ~f:(fun path ->
        Module_path.chop_prefix path ~prefix:param.argument.path)
      |> List.map ~f:(List.map ~f:Module_path.Segment.name)
    in
    List.filter param.members ~f:(fun member ->
      List.exists chosen ~f:(fun prefix -> is_prefix member ~prefix)
      || refers_to_member program param refs member))
;;
