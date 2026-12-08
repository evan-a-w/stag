open! Import

module Root = struct
  type t =
    | Prelude
    | Program
  [@@deriving compare, equal, hash, sexp_of]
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
    | Sig_stub of string * int
  [@@deriving compare, equal, hash]

  let rec to_string { root; segments } =
    let segments = List.map segments ~f:segment_to_string in
    String.concat
      ~sep:"."
      (match root with
       | Prelude -> Prelude_path.root :: segments
       | Program -> segments)

  and segment_to_string = function
    | Name name -> name
    | Apply (functor_, args) ->
      segment_to_string functor_
      ^ String.concat (List.map args ~f:(fun arg -> "(" ^ to_string arg ^ ")"))
    | Struct_arg (name, i) -> sprintf "%s#%d" name (i + 1)
    | Sig_stub (name, i) -> sprintf "%s#sig%d" name i
  ;;

  let sexp_of_t t = Sexp.Atom (to_string t)
  let sexp_of_segment segment = Sexp.Atom (segment_to_string segment)
end

include T

let rec segment_is_sig_stub = function
  | Sig_stub _ -> true
  | Apply (functor_, _) -> segment_is_sig_stub functor_
  | Name _ | Struct_arg _ -> false
;;

module Segment = struct
  module T = struct
    type t = segment =
      | Name of string
      | Apply of segment * T.t list
      | Struct_arg of string * int
      | Sig_stub of string * int
    [@@deriving compare, equal, hash]

    let sexp_of_t = T.sexp_of_segment
  end

  include T
  include Hashable.Make_plain (T)

  let rec name = function
    | Name name | Struct_arg (name, _) | Sig_stub (name, _) -> name
    | Apply (functor_, _) -> name functor_
  ;;

  let to_string = segment_to_string
  let is_sig_stub = segment_is_sig_stub
end

let program segments = { root = Program; segments }
let prelude segments = { root = Prelude; segments }

let of_names root names =
  { root; segments = List.map names ~f:(fun name -> Name name) }
;;

(* A recursive descent over [string] from [pos]: segments separated by [.], each
   a name, then [#k] or [#sigk], then parenthesized paths. A name is all up to
   one of [.()#]. *)
let of_string_opt string =
  let exception Malformed in
  let length = String.length string in
  let fail () = raise Malformed in
  let rec path pos ~closing =
    let rec segments pos acc =
      let segment, pos = segment pos in
      let acc = segment :: acc in
      if pos < length && Char.equal string.[pos] '.'
      then segments (pos + 1) acc
      else List.rev acc, pos
    in
    let segments, pos = segments pos [] in
    let path =
      match segments with
      | Name root :: segments when String.equal root Prelude_path.root ->
        prelude segments
      | [ Name "" ] when not closing -> program []
      | segments -> program segments
    in
    path, pos
  and name pos =
    let stop =
      Option.value
        (String.lfindi string ~pos ~f:(fun _ c ->
           match c with
           | '.' | '(' | ')' | '#' -> true
           | _ -> false))
        ~default:length
    in
    String.sub string ~pos ~len:(stop - pos), stop
  and number pos =
    let stop =
      Option.value
        (String.lfindi string ~pos ~f:(fun _ c -> not (Char.is_digit c)))
        ~default:length
    in
    match Int.of_string_opt (String.sub string ~pos ~len:(stop - pos)) with
    | Some i -> i, stop
    | None -> fail ()
  and segment pos =
    let base_name, pos = name pos in
    let base, pos =
      if pos < length && Char.equal string.[pos] '#'
      then
        if String.is_substring_at string ~pos:(pos + 1) ~substring:"sig"
        then (
          let i, pos = number (pos + 4) in
          Sig_stub (base_name, i), pos)
        else (
          let i, pos = number (pos + 1) in
          if i < 1 then fail ();
          Struct_arg (base_name, i - 1), pos)
      else Name base_name, pos
    in
    let rec args pos acc =
      if pos < length && Char.equal string.[pos] '('
      then (
        let arg, pos = path (pos + 1) ~closing:true in
        if pos < length && Char.equal string.[pos] ')'
        then args (pos + 1) (arg :: acc)
        else fail ())
      else List.rev acc, pos
    in
    match args pos [] with
    | [], pos -> base, pos
    | args, pos ->
      (match base with
       | Name _ | Sig_stub _ -> Apply (base, args), pos
       | Struct_arg _ | Apply _ -> fail ())
  in
  match path 0 ~closing:false with
  | t, pos when pos = length -> Some t
  | _ -> None
  | exception Malformed -> None
;;

let of_string string =
  match of_string_opt string with
  | Some t -> t
  | None -> raise_s [%message "Module_path.of_string" string]
;;

(* Within the functor a signature's functor item declares, its parameters are
   named as the signature writes them: from within it. A stub itself is named as
   the functor item. *)
let rec as_written { root; segments } =
  let root, segments =
    match
      List.findi (List.rev segments) ~f:(fun i segment ->
        i > 0
        &&
        match segment with
        | Sig_stub _ -> true
        | Name _ | Struct_arg _ | Apply _ -> false)
    with
    | Some (i, _) -> Root.Program, List.drop segments (List.length segments - i)
    | None -> root, segments
  in
  { root; segments = List.map segments ~f:segment_as_written }

and segment_as_written = function
  | Sig_stub (name, _) -> Name name
  | Apply (functor_, args) ->
    Apply (segment_as_written functor_, List.map args ~f:as_written)
  | (Name _ | Struct_arg _) as segment -> segment
;;

let rec to_string_hum
  ?(shadowed = fun _ _ -> false)
  ?(root_modules = String.Set.empty)
  ?(kind = `Type)
  t
  =
  let { root; segments } = as_written t in
  let segment_hum = segment_hum ~shadowed ~root_modules in
  let relative = String.concat ~sep:"." (List.map segments ~f:segment_hum) in
  match root with
  | Program -> relative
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
  | Sig_stub (name, _) -> name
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
    Apply (functor_, List.map args ~f:(fun arg -> substitute arg substitution))
  | (Name _ | Struct_arg _ | Sig_stub _) as segment -> segment
;;

let rec mentions_sig_stub t =
  List.exists t.segments ~f:segment_mentions_sig_stub

and segment_mentions_sig_stub = function
  | Sig_stub _ -> true
  | Apply (functor_, args) ->
    segment_mentions_sig_stub functor_ || List.exists args ~f:mentions_sig_stub
  | Name _ | Struct_arg _ -> false
;;

let rec is_source_path t = List.for_all t.segments ~f:segment_is_source_path

and segment_is_source_path = function
  | Name _ -> true
  | Apply (functor_, args) ->
    segment_is_source_path functor_ && List.for_all args ~f:is_source_path
  | Struct_arg _ | Sig_stub _ -> false
;;

include Hashable.Make_plain (T)
include Comparable.Make_plain (T)

let public t =
  match t with
  | { root = Prelude; segments = Name prim :: segments }
    when String.equal prim Prelude_path.prim_module -> prelude segments
  | _ -> t
;;
