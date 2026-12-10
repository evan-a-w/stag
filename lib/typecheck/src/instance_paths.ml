open! Import

module Level = struct
  type t =
    { instance_path : Module_path.t
    ; functor_path : Module_path.t
    ; params : (string * Module_path.t) list
    }
end

(* Its segments past the longest prefix it shares with [container], which are
   kept. *)
let kept_length (path : Module_path.t) (container : Module_path.t) =
  if not (Module_path.Root.equal path.root container.root)
  then 0
  else (
    let rec length segments container =
      match segments, container with
      | segment :: segments, segment' :: container
        when Module_path.Segment.equal segment segment' ->
        1 + length segments container
      | _ -> 0
    in
    length path.segments container.segments)
;;

let parent_path (path : Module_path.t) =
  Option.value_map (Module_path.split_last path) ~default:path ~f:fst
;;

(* [path], from within the instance [level.instance_path], with the instance and
   its arguments named as the functor's body names them: by the functor and its
   parameters. Undoes [Module_path.substitute]'s instantiation, but the
   instance's own path, and the modules enclosing it, are kept whole. An
   argument is renamed only within an application ([~in_arg]): the instance
   names what is reached through a parameter by the parameter, so outside one it
   is named by the argument as the body names it. *)
let rec unsubstituted_path
  ?(in_arg = false)
  ({ Level.instance_path; functor_path; params } as level)
  (path : Module_path.t)
  =
  let in_args (segment : Module_path.segment) : Module_path.segment =
    match segment with
    | Apply (functor_, args) ->
      Apply (functor_, List.map args ~f:(unsubstituted_path ~in_arg:true level))
    | Name _ | Struct_arg _ | Sig_stub _ -> segment
  in
  let replaced prefix (replacement : Module_path.t) =
    Option.map (Module_path.chop_prefix path ~prefix) ~f:(fun rest ->
      Module_path.append replacement (List.map rest ~f:in_args))
  in
  match replaced instance_path functor_path with
  | Some path -> path
  | None ->
    List.find_map params ~f:(fun (param, arg) ->
      if in_arg
      then replaced arg (Module_path.child functor_path (Name param))
      else None)
    |> Option.value_or_thunk ~default:(fun () ->
      let n = kept_length path (parent_path instance_path) in
      { path with
        segments =
          List.take path.segments n
          @ List.map (List.drop path.segments n) ~f:in_args
      })
;;

(* Every path the body may have written for what an instance names [path]: as
   [unsubstituted_path], but an argument both as itself and as each parameter it
   is the argument of. *)
let rec unsubstituted_paths
  ({ Level.instance_path; functor_path; params } as level)
  (path : Module_path.t)
  =
  let in_args (segment : Module_path.segment) : Module_path.segment list =
    match segment with
    | Apply (functor_, args) ->
      List.map
        (List.Cartesian_product.all
           (List.map args ~f:(unsubstituted_paths level)))
        ~f:(fun args -> Module_path.Segment.Apply (functor_, args))
    | Name _ | Struct_arg _ | Sig_stub _ -> [ segment ]
  in
  let rests segments =
    List.Cartesian_product.all (List.map segments ~f:in_args)
  in
  let replaced prefix (replacement : Module_path.t) =
    match Module_path.chop_prefix path ~prefix with
    | Some rest -> List.map (rests rest) ~f:(Module_path.append replacement)
    | None -> []
  in
  let kept =
    let n = kept_length path (parent_path instance_path) in
    List.map
      (rests (List.drop path.segments n))
      ~f:(fun rest -> { path with segments = List.take path.segments n @ rest })
  in
  (match replaced instance_path functor_path with
   | _ :: _ as replaced -> replaced
   | [] ->
     List.concat_map params ~f:(fun (param, arg) ->
       replaced arg (Module_path.child functor_path (Name param)))
     @ kept)
  |> List.dedup_and_sort ~compare:Module_path.compare
;;

(* The inverse of [unsubstituted_path]. *)
let rec resubstituted_path
  ?(in_arg = false)
  ({ Level.instance_path; functor_path; params } as level)
  (path : Module_path.t)
  =
  let in_args (segment : Module_path.segment) : Module_path.segment =
    match segment with
    | Apply (functor_, args) ->
      Apply (functor_, List.map args ~f:(resubstituted_path ~in_arg:true level))
    | Name _ | Struct_arg _ | Sig_stub _ -> segment
  in
  let replaced prefix (replacement : Module_path.t) =
    Option.map (Module_path.chop_prefix path ~prefix) ~f:(fun rest ->
      Module_path.append replacement (List.map rest ~f:in_args))
  in
  Option.first_some
    (List.find_map params ~f:(fun (param, arg) ->
       if in_arg
       then replaced (Module_path.child functor_path (Name param)) arg
       else None))
    (replaced functor_path instance_path)
  |> Option.value_or_thunk ~default:(fun () ->
    { path with segments = List.map path.segments ~f:in_args })
;;

let unsubstitute levels path =
  List.fold levels ~init:path ~f:(fun path level ->
    unsubstituted_path level path)
;;

(* As a full path, whose last segment is the member's name. *)
let map_full name ~f =
  Canonical_name.path name |> f |> Canonical_name.of_path |> Option.value_exn
;;

let unsubstitute_name levels name = map_full name ~f:(unsubstitute levels)

let resubstitute_name levels name =
  map_full name ~f:(fun path ->
    List.fold (List.rev levels) ~init:path ~f:(fun path level ->
      resubstituted_path level path))
;;

let body_paths levels path =
  List.fold levels ~init:[ path ] ~f:(fun paths level ->
    List.concat_map paths ~f:(unsubstituted_paths level)
    |> List.dedup_and_sort ~compare:Module_path.compare)
  |> Module_path.Set.of_list
;;
