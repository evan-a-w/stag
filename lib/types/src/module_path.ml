open! Import

module Root = struct
  type t =
    | Prelude
    | Program
    | Self of int
    | Local of
        { id : int
        ; name : string
        ; rank : int
        }
  [@@deriving bin_io, compare, equal, hash, sexp_of]
end

module T = struct
  type t =
    { root : Root.t
    ; segments : segment list
    }

  and segment =
    | Name of string
    | Apply of segment * t list
    | Struct_arg of string * int
  [@@deriving bin_io, compare, equal, hash]

  let rec to_string { root; segments } =
    let segments = List.map segments ~f:segment_to_string in
    String.concat
      ~sep:"."
      (match root with
       | Prelude -> Prelude_path.root :: segments
       | Program -> segments
       | Self id -> sprintf "#self%d" id :: segments
       | Local { id; _ } -> sprintf "#local%d" id :: segments)

  and segment_to_string = function
    | Name name -> name
    | Apply (functor_, args) ->
      segment_to_string functor_
      ^ String.concat (List.map args ~f:(fun arg -> "(" ^ to_string arg ^ ")"))
    | Struct_arg (name, i) -> sprintf "%s#%d" name (i + 1)
  ;;

  let sexp_of_t t = Sexp.Atom (to_string t)
  let sexp_of_segment segment = Sexp.Atom (segment_to_string segment)
end

include T

module Segment = struct
  module T = struct
    type t = segment =
      | Name of string
      | Apply of segment * T.t list
      | Struct_arg of string * int
    [@@deriving compare, equal, hash]

    let sexp_of_t = T.sexp_of_segment
  end

  include T
  include Hashable.Make_plain (T)

  let rec name = function
    | Name name | Struct_arg (name, _) -> name
    | Apply (functor_, _) -> name functor_
  ;;

  let to_string = segment_to_string
end

let program segments = { root = Program; segments }
let prelude segments = { root = Prelude; segments }
let self id segments = { root = Self id; segments }

let local ~id ~name ~rank segments =
  { root = Local { id; name; rank }; segments }
;;

let is_self t =
  match t.root with
  | Self _ -> true
  | Prelude | Program | Local _ -> false
;;

let self_id t =
  match t.root with
  | Self id -> Some id
  | Prelude | Program | Local _ -> None
;;

let is_local t =
  match t.root with
  | Local _ -> true
  | Prelude | Program | Self _ -> false
;;

let local_id t =
  match t.root with
  | Local { id; _ } -> Some id
  | Prelude | Program | Self _ -> None
;;

let of_names root names =
  { root; segments = List.map names ~f:(fun name -> Name name) }
;;

let rec to_string_hum
  ?(shadowed = fun _ _ -> false)
  ?(root_modules = String.Set.empty)
  ?(kind = `Type)
  t
  =
  let { root; segments } = t in
  let segment_hum = segment_hum ~shadowed ~root_modules in
  let relative = String.concat ~sep:"." (List.map segments ~f:segment_hum) in
  match root with
  | Program -> relative
  | Self id ->
    String.concat
      ~sep:"."
      (sprintf "#self%d" id :: List.map segments ~f:segment_hum)
  | Local { name; _ } ->
    String.concat ~sep:"." (name :: List.map segments ~f:segment_hum)
  | Prelude ->
    let first_module =
      match kind, segments with
      | `Module, first :: _ | `Type, first :: _ :: _ ->
        Some (Segment.name first)
      | `Type, ([ _ ] | []) | `Module, [] -> None
    in
    let is_shadowed =
      match first_module, segments with
      | Some first, _ -> shadowed `Module first
      | None, [ Name name ] -> shadowed `Type name
      | None, _ -> false
    in
    if not is_shadowed
    then relative
    else if not (Option.exists first_module ~f:(Set.mem root_modules))
    then "." ^ relative
    else Prelude_path.root ^ "." ^ relative

and segment_hum ~shadowed ~root_modules = function
  | Name name -> name
  | Struct_arg (name, i) -> sprintf "%s#%d" name (i + 1)
  | Apply (functor_, args) ->
    segment_hum ~shadowed ~root_modules functor_
    ^ String.concat
        (List.map args ~f:(fun arg ->
           "(" ^ to_string_hum ~shadowed ~root_modules ~kind:`Module arg ^ ")"))
;;

let is_prefix t ~prefix =
  Root.equal t.root prefix.root
  && List.is_prefix t.segments ~prefix:prefix.segments ~equal:Segment.equal
;;

let chop_prefix t ~prefix =
  if is_prefix t ~prefix
  then Some (List.drop t.segments (List.length prefix.segments))
  else None
;;

let append t segments = { t with segments = t.segments @ segments }
let child t segment = append t [ segment ]

let split_last t =
  match List.rev t.segments with
  | [] -> None
  | last :: rest -> Some ({ t with segments = List.rev rest }, last)
;;

let rec substitute t substitution =
  let t =
    { t with
      segments = List.map t.segments ~f:(substitute_segment ~substitution)
    }
  in
  List.find_map substitution ~f:(fun (prefix, replacement) ->
    Option.map (chop_prefix t ~prefix) ~f:(append replacement))
  |> Option.value ~default:t

and substitute_segment ~substitution = function
  | Apply (functor_, args) ->
    Apply
      ( substitute_segment ~substitution functor_
      , List.map args ~f:(fun arg -> substitute arg substitution) )
  | (Name _ | Struct_arg _) as segment -> segment
;;

let rec substitute_root t ~self ~target =
  let segments =
    List.map t.segments ~f:(substitute_root_segment ~self ~target)
  in
  match t.root with
  | Self id when Int.equal id self -> append target segments
  | Prelude | Program | Self _ | Local _ -> { t with segments }

and substitute_root_segment ~self ~target = function
  | Apply (functor_, args) ->
    Apply
      ( substitute_root_segment ~self ~target functor_
      , List.map args ~f:(fun arg -> substitute_root arg ~self ~target) )
  | (Name _ | Struct_arg _) as segment -> segment
;;

let rec remap_self t ~f =
  let root =
    match t.root with
    | Self id -> Root.Self (f id)
    | (Prelude | Program | Local _) as r -> r
  in
  let segments = List.map t.segments ~f:(remap_self_segment ~f) in
  { root; segments }

and remap_self_segment ~f = function
  | Apply (functor_, args) ->
    Apply (remap_self_segment ~f functor_, List.map args ~f:(remap_self ~f))
  | (Name _ | Struct_arg _) as segment -> segment
;;

let rec mentions_self t =
  (match t.root with
   | Self _ -> true
   | Prelude | Program | Local _ -> false)
  || List.exists t.segments ~f:segment_mentions_self

and segment_mentions_self = function
  | Apply (functor_, args) ->
    segment_mentions_self functor_ || List.exists args ~f:mentions_self
  | Name _ | Struct_arg _ -> false
;;

let rec mentions_self_id t ~self =
  (match t.root with
   | Self id -> Int.equal id self
   | Prelude | Program | Local _ -> false)
  || List.exists t.segments ~f:(segment_mentions_self_id ~self)

and segment_mentions_self_id ~self = function
  | Apply (functor_, args) ->
    segment_mentions_self_id ~self functor_
    || List.exists args ~f:(mentions_self_id ~self)
  | Name _ | Struct_arg _ -> false
;;

let rec mentions_local_id t ~id =
  (match t.root with
   | Local { id = id'; _ } -> Int.equal id' id
   | Prelude | Program | Self _ -> false)
  || List.exists t.segments ~f:(segment_mentions_local_id ~id)

and segment_mentions_local_id ~id = function
  | Apply (functor_, args) ->
    segment_mentions_local_id ~id functor_
    || List.exists args ~f:(mentions_local_id ~id)
  | Name _ | Struct_arg _ -> false
;;

let max_opt a b =
  match a, b with
  | None, x | x, None -> x
  | Some x, Some y -> Some (Int.max x y)
;;

let rec max_local_rank t =
  let root_rank =
    match t.root with
    | Local { rank; _ } -> Some rank
    | Prelude | Program | Self _ -> None
  in
  List.fold t.segments ~init:root_rank ~f:(fun acc seg ->
    max_opt acc (segment_max_local_rank seg))

and segment_max_local_rank = function
  | Apply (functor_, args) ->
    List.fold args ~init:(segment_max_local_rank functor_) ~f:(fun acc arg ->
      max_opt acc (max_local_rank arg))
  | Name _ | Struct_arg _ -> None
;;

let rec is_source_path t =
  (match t.root with
   | Prelude | Program -> true
   | Self _ | Local _ -> false)
  && List.for_all t.segments ~f:segment_is_source_path

and segment_is_source_path = function
  | Name _ -> true
  | Apply (functor_, args) ->
    segment_is_source_path functor_ && List.for_all args ~f:is_source_path
  | Struct_arg _ -> false
;;

include Hashable.Make_plain (T)
include Comparable.Make_plain (T)

let public t =
  match t with
  | { root = Prelude; segments = Name prim :: segments }
    when String.equal prim Prelude_path.prim_module -> prelude segments
  | _ -> t
;;
