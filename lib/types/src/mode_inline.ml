open! Import

type 'base t =
  { base : 'base option
  ; exclave : bool
  ; at_most : (Mode.Axis.Any.t * int) list
  ; at_least : (Mode.Axis.Any.t * int) list
  }
[@@deriving sexp_of]

module Direction = struct
  type t =
    | Lower
    | Upper
  [@@deriving sexp_of, equal]
end

let morphisms axis =
  List.filter_map Mode.Written_morphism.all ~f:(fun written ->
    let morphism = Mode.Written_morphism.morphism written in
    Option.some_if
      (Mode.Axis.Any.equal (Mode.Morphism.src morphism) axis
       && Mode.Axis.Any.equal (Mode.Morphism.dst morphism) axis)
      morphism)
;;

let decompose ~(direction : Direction.t) axis function_ =
  let top = Array.length function_ - 1 in
  let c, combine, map =
    match direction with
    | Lower -> function_.(0), Int.max, Mode.Morphism.left
    | Upper -> function_.(top), Int.min, Mode.Morphism.right
  in
  if Array.for_all function_ ~f:(Int.equal c)
  then Some None
  else
    List.find (morphisms axis) ~f:(fun morphism ->
      Array.for_alli function_ ~f:(fun x fx -> combine c (map morphism x) = fx))
    |> Option.map ~f:Option.some
;;

(* The bounds [(at_most, at_least)] on [axis] whose function, as read back, is
   [target], fewest first. *)
let fit_axis ~has_base ~exclave ~(direction : Direction.t) ~floor axis target =
  let size = Mode.Axis.Any.size axis in
  let top = size - 1 in
  let function_ ~at_most ~at_least =
    Array.init size ~f:(fun x ->
      let start =
        match has_base, direction with
        | true, _ ->
          (match axis with
           | T Locality when exclave ->
             Mode.Morphism.left Mode.Morphism.release x
           | T (Stage | Provenance | Locality | Access | Ownership) -> x)
        | false, Lower -> 0
        | false, Upper -> top
      in
      let met = Option.value_map at_most ~default:start ~f:(Int.min start) in
      let joined = Option.value_map at_least ~default:met ~f:(Int.max met) in
      match direction with
      | Lower -> Int.max floor joined
      | Upper -> joined)
  in
  let points = List.init size ~f:Fn.id in
  let optional points = None :: List.map points ~f:Option.some in
  (* Only bounds the side's own: a covariant side's [<=] only as the meet with
     the middle point, a function of [base]'s, not a constant. *)
  let at_mosts =
    match has_base, direction with
    | _, Upper -> optional (List.take points top)
    | true, Lower ->
      let middle = size / 2 in
      if middle < top then [ None; Some middle ] else [ None ]
    | false, Lower -> [ None ]
  in
  let at_leasts =
    match direction with
    | Lower -> optional (List.filter points ~f:(fun p -> p > floor))
    | Upper -> [ None ]
  in
  let written bound = Bool.to_int (Option.is_some bound) in
  List.concat_map at_mosts ~f:(fun at_most ->
    List.map at_leasts ~f:(fun at_least -> at_most, at_least))
  |> List.stable_sort ~compare:(fun (a, b) (a', b') ->
    Int.compare (written a + written b) (written a' + written b'))
  |> List.find ~f:(fun (at_most, at_least) ->
    let function_ = function_ ~at_most ~at_least in
    Array.equal Int.equal function_ target
    && Option.is_some (decompose ~direction axis function_))
;;

let fit ~base ~direction ~floor targets =
  let has_base = Option.is_some base in
  let attempt exclave =
    List.map targets ~f:(fun (axis, target) ->
      fit_axis ~has_base ~exclave ~direction ~floor:(floor axis) axis target
      |> Option.map ~f:(fun bounds -> axis, bounds))
    |> Option.all
    |> Option.map ~f:(fun fitted ->
      let bounds pick =
        List.filter_map fitted ~f:(fun (axis, bounds) ->
          Option.map (pick bounds) ~f:(fun point -> axis, point))
      in
      { base; exclave; at_most = bounds fst; at_least = bounds snd })
  in
  List.find_map (if has_base then [ false; true ] else [ false ]) ~f:attempt
;;

let is_base t =
  Option.is_some t.base
  && (not t.exclave)
  && List.is_empty t.at_most
  && List.is_empty t.at_least
;;

let map_base t ~f = { t with base = Option.map t.base ~f }

let to_string ?(bracketed = false) t ~name =
  let bounds =
    List.filter_map
      [ "<=", t.at_most; ">=", t.at_least ]
      ~f:(fun (relation, points) ->
        match points with
        | [] -> None
        | points ->
          Some (relation ^ " " ^ String.concat ~sep:" " (Mode_node.atoms points)))
  in
  let base =
    Option.map t.base ~f:(fun base ->
      if t.exclave then sprintf "exclave(%s)" (name base) else name base)
  in
  match base, bounds with
  | Some base, [] -> base
  | base, bounds ->
    let text = String.concat ~sep:" " (Option.to_list base @ bounds) in
    if bracketed then text else "(" ^ text ^ ")"
;;
