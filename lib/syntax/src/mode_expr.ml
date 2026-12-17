open! Import

module Axis = struct
  type t =
    | Stage
    | Provenance
    | Locality
    | Access
    | Ownership
  [@@deriving sexp_of, compare, equal]

  let to_string = function
    | Stage -> "stage"
    | Provenance -> "provenance"
    | Locality -> "locality"
    | Access -> "access"
    | Ownership -> "ownership"
  ;;

  let of_string = function
    | "stage" -> Some Stage
    | "provenance" -> Some Provenance
    | "locality" -> Some Locality
    | "access" -> Some Access
    | "ownership" -> Some Ownership
    | _ -> None
  ;;
end

module Atom = struct
  type t =
    | Const
    | Portable
    | Nonportable
    | Static
    | Gc
    | External
    | Global
    | Regional
    | Local
    | Writable
    | Read_only
    | Owned
    | Borrowed
  [@@deriving sexp, compare, equal, enumerate]

  let axis : t -> Axis.t = function
    | Const | Portable | Nonportable -> Stage
    | Static | Gc | External -> Provenance
    | Global | Regional | Local -> Locality
    | Writable | Read_only -> Access
    | Owned | Borrowed -> Ownership
  ;;

  let constructor_name t = Sexp.to_string (sexp_of_t t)
  let to_string t = String.lowercase (constructor_name t)

  let of_string =
    let table =
      String.Table.of_alist_exn (List.map all ~f:(fun t -> to_string t, t))
    in
    Hashtbl.find table
  ;;

  let of_constructor_name =
    let table =
      String.Table.of_alist_exn
        (List.map all ~f:(fun t -> constructor_name t, t))
    in
    Hashtbl.find table
  ;;

  let has_duplicate_axis atoms =
    List.contains_dup (List.map atoms ~f:axis) ~compare:Axis.compare
  ;;
end

module Var_name = struct
  type t =
    | Named of string
    | Anonymous
  [@@deriving sexp_of, compare, equal, hash]

  let to_string = function
    | Named name -> "'" ^ name
    | Anonymous -> "_"
  ;;
end

let atoms_to_string atoms =
  String.concat ~sep:" " (List.map atoms ~f:Atom.to_string)
;;

module Bound = struct
  type t =
    | At_most of Atom.t list
    | At_least of Atom.t list
  [@@deriving sexp_of, compare, equal]

  let to_string = function
    | At_most atoms -> "<= " ^ atoms_to_string atoms
    | At_least atoms -> ">= " ^ atoms_to_string atoms
  ;;
end

module Var_bound = struct
  module Target = struct
    type t =
      | Atoms of Atom.t list
      | Var of Var_name.t
      | Axis of Axis.t * Var_name.t list
    [@@deriving sexp_of, compare, equal]

    let to_string = function
      | Atoms atoms -> atoms_to_string atoms
      | Var name -> Var_name.to_string name
      | Axis (axis, vars) ->
        sprintf
          "%s(%s)"
          (Axis.to_string axis)
          (String.concat ~sep:", " (List.map vars ~f:Var_name.to_string))
    ;;
  end

  type t =
    | At_most of Target.t
    | At_least of Target.t
  [@@deriving sexp_of, compare, equal]

  let to_string = function
    | At_most target -> "<= " ^ Target.to_string target
    | At_least target -> ">= " ^ Target.to_string target
  ;;
end

type desc =
  | Var of Var_name.t
  | Var_bounded of Var_name.t * Var_bound.t list
  | Atoms of Atom.t list
  | Var_at of Atom.t * Var_name.t
  | Meet_vars of Var_name.t * Var_name.t
  | Exclave of t
  | Bounded of t option * Bound.t list
[@@deriving sexp_of, compare, equal]

and t = desc Located.t [@@deriving sexp_of, compare, equal]

let rec to_string ?(bracketed = false) (t : t) =
  match t.txt with
  | Var name -> Var_name.to_string name
  | Var_bounded (name, bounds) ->
    sprintf
      "%s[%s]"
      (Var_name.to_string name)
      (String.concat ~sep:", " (List.map bounds ~f:Var_bound.to_string))
  | Atoms atoms -> atoms_to_string atoms
  | Var_at (locality, name) ->
    Atom.to_string locality ^ " " ^ Var_name.to_string name
  | Meet_vars (a, b) ->
    sprintf "meet(%s, %s)" (Var_name.to_string a) (Var_name.to_string b)
  | Exclave t -> sprintf "exclave(%s)" (to_string t)
  | Bounded (base, bounds) ->
    let text =
      String.concat
        ~sep:" "
        (Option.to_list (Option.map base ~f:(fun base -> to_string base))
         @ List.map bounds ~f:Bound.to_string)
    in
    if bracketed then text else "(" ^ text ^ ")"
;;

let inline_not_here =
  "`exclave(...)` and bounds like `('m <= global)` are only the mode of a \
   function type's argument or result, as in `t @ 'm -> u @ exclave('m)`"
;;

let var_bounded_in_constraint =
  "inline mode variable bounds like `'m[<= global]` are written on a type or \
   binding, not inside a `with` constraint"
;;

let meet_vars_not_mode_argument =
  "`meet('m, 'n)` is only a mode argument, as in `ptr[t @@ meet('m, 'n)]`"
;;

let var_at_in_constraint =
  "a constraint relates whole variables or axes, as in `'m <= 'n` or \
   `locality('m) <= locality('n)`: a locality with a variable, as in `local \
   'm`, is only the mode of a type or binding"
;;

module Term = struct
  type mode = t [@@deriving sexp_of, compare, equal]

  let mode_string = to_string

  type t =
    | Mode of mode
    | Axis of Axis.t * mode
    | Axis_join of Axis.t * mode list
    | Meet of t * Atom.t
    | Meet_terms of t * t
    | Release of t
    | Static_if_const of t
    | Const_if_static of t
  [@@deriving sexp_of, compare, equal]

  (* The arguments of a meet of terms, nested to the left. *)
  let rec meet_args = function
    | Meet_terms (a, b) -> meet_args a @ [ b ]
    | t -> [ t ]
  ;;

  let rec to_string = function
    | Mode mode -> mode_string mode
    | Axis (axis, mode) ->
      sprintf "%s(%s)" (Axis.to_string axis) (mode_string mode)
    | Axis_join (axis, modes) ->
      sprintf
        "%s(%s)"
        (Axis.to_string axis)
        (String.concat ~sep:", " (List.map modes ~f:mode_string))
    | Meet (t, atom) ->
      sprintf "meet(%s, %s)" (to_string t) (Atom.to_string atom)
    | Meet_terms _ as t ->
      sprintf
        "meet(%s)"
        (String.concat ~sep:", " (List.map (meet_args t) ~f:to_string))
    | Release t -> sprintf "release(%s)" (to_string t)
    | Static_if_const t -> sprintf "static_if_const(%s)" (to_string t)
    | Const_if_static t -> sprintf "const_if_static(%s)" (to_string t)
  ;;

  (* The axis of a term of one variable, on the side of [<=] its functions are
     on: [`Left] for [meet] and [release], [`Right] for the others. *)
  let rec axis t ~side =
    let open Result.Let_syntax in
    let inner ?(rest = "") t ~(on : Axis.t) ~name =
      let example = sprintf "`%s(%s('m)%s)`" name (Axis.to_string on) rest in
      match t with
      | Mode { txt = Var _; _ } ->
        Error
          (sprintf
             "the variable in `%s(...)` names its axis, as in %s"
             name
             example)
      | _ ->
        let%bind axis = axis t ~side in
        if Axis.equal axis on
        then Ok ()
        else
          Error
            (sprintf
               "`%s(...)` %s, but its term is on %s: as in %s"
               name
               (if String.is_empty rest
                then sprintf "is on %s" (Axis.to_string on)
                else
                  sprintf
                    "is on the axis of its mode%s, %s"
                    (String.drop_prefix rest 1)
                    (Axis.to_string on))
               (Axis.to_string axis)
               example)
    in
    let on ~(sides : [ `Left | `Right ]) ~name =
      if Poly.equal side sides
      then Ok ()
      else
        Error
          (sprintf
             "`%s(...)` is only on the %s of `<=`"
             name
             (match sides with
              | `Left -> "left"
              | `Right -> "right"))
    in
    match t with
    | Mode { txt = Exclave _ | Bounded _; _ }
    | Axis (_, { txt = Exclave _ | Bounded _; _ }) -> Error inline_not_here
    | Mode { txt = Var_bounded _; _ } | Axis (_, { txt = Var_bounded _; _ }) ->
      Error var_bounded_in_constraint
    | Mode { txt = Var_at _ | Meet_vars _; _ }
    | Axis (_, { txt = Var_at _ | Meet_vars _; _ }) ->
      Error var_at_in_constraint
    | Mode { txt = Var _; _ } ->
      Error "a mode variable here names its axis, as in `stage('m)`"
    | Mode { txt = Atoms _; _ } ->
      Error "a constraint on one axis relates two mode variables"
    | Axis (axis, { txt = Var _; _ }) -> Ok axis
    | Axis (axis, { txt = Atoms _; _ }) ->
      Error
        (sprintf
           "`%s(...)` takes a mode variable, as in `%s('m)`: a mode like \
            `portable` names its axis"
           (Axis.to_string axis)
           (Axis.to_string axis))
    | Axis_join (axis, modes) ->
      let%bind () =
        match side with
        | `Left -> Ok ()
        | `Right ->
          Error
            (sprintf
               "a projected join `%s(...)` is only on the left of `<=`"
               (Axis.to_string axis))
      in
      if List.length modes < 2
      then
        Error
          (sprintf
             "a projected join `%s(...)` takes at least two mode variables, as \
              in `%s('m, 'n)`"
             (Axis.to_string axis)
             (Axis.to_string axis))
      else (
        let%map () =
          List.fold_result modes ~init:() ~f:(fun () mode ->
            match mode.txt with
            | Var _ -> Ok ()
            | Exclave _ | Bounded _ -> Error inline_not_here
            | Var_bounded _ -> Error var_bounded_in_constraint
            | Var_at _ | Meet_vars _ -> Error var_at_in_constraint
            | Atoms _ ->
              Error
                (sprintf
                   "`%s(...)` takes mode variables, as in `%s('m, 'n)`"
                   (Axis.to_string axis)
                   (Axis.to_string axis)))
        in
        axis)
    | Meet (t, atom) ->
      let%bind () = on ~sides:`Left ~name:"meet" in
      let%map () =
        inner
          t
          ~on:(Atom.axis atom)
          ~name:"meet"
          ~rest:(", " ^ Atom.to_string atom)
      in
      Atom.axis atom
    | Meet_terms (a, b) ->
      let%bind () = on ~sides:`Left ~name:"meet" in
      (match meet_args (Meet_terms (a, b)) with
       | Axis (axis, { txt = Var _; _ }) :: rest
         when List.for_all rest ~f:(function
                | Axis (axis', { txt = Var _; _ }) -> Axis.equal axis axis'
                | _ -> false) -> Ok axis
       | _ ->
         Error
           "`meet(...)` of terms meets variables on one axis, as in \
            `meet(stage('m), stage('n))`, or on every axis, as in `meet('m, \
            'n) <= 'o`")
    | Release t ->
      let%bind () = on ~sides:`Left ~name:"release" in
      let%map () = inner t ~on:Locality ~name:"release" in
      Axis.Locality
    | Static_if_const t ->
      let%bind () = on ~sides:`Right ~name:"static_if_const" in
      let%map () = inner t ~on:Stage ~name:"static_if_const" in
      Axis.Provenance
    | Const_if_static t ->
      let%bind () = on ~sides:`Right ~name:"const_if_static" in
      let%map () = inner t ~on:Provenance ~name:"const_if_static" in
      Axis.Stage
  ;;
end

module Layout_var = struct
  type t =
    | Ty of string
    | Row of string
  [@@deriving sexp_of, compare, equal, hash]

  let to_string = function
    | Ty name -> "'" ^ name
    | Row name -> "..'" ^ name
  ;;
end

module Constraint = struct
  type t =
    | Submode of
        { lower : Term.t
        ; upper : Term.t
        }
    | Pointer_free of Layout_var.t
    | Unsized of Layout_var.t
    | Row_implicit of
        { row : string
        ; sig_path : Decl_path.t Located.t
        }
  [@@deriving sexp_of, compare, equal]

  let to_string = function
    | Pointer_free var -> Layout_var.to_string var ^ " : pointer_free"
    | Unsized var -> Layout_var.to_string var ^ " : unsized"
    | Row_implicit { row; sig_path } ->
      sprintf "..'%s : %s" row (Decl_path.to_string sig_path.txt)
    | Submode { lower; upper } ->
      Term.to_string lower ^ " <= " ^ Term.to_string upper
  ;;

  let check_submode ~(lower : Term.t) ~(upper : Term.t) =
    match lower, upper with
    | Mode { txt = Exclave _ | Bounded _; _ }, _
    | _, Mode { txt = Exclave _ | Bounded _; _ } -> Error inline_not_here
    | Mode { txt = Var_bounded _; _ }, _ | _, Mode { txt = Var_bounded _; _ } ->
      Error var_bounded_in_constraint
    | Mode { txt = Var_at _ | Meet_vars _; _ }, _
    | _, Mode { txt = Var_at _ | Meet_vars _; _ } -> Error var_at_in_constraint
    | Mode { txt = Atoms _; _ }, Mode { txt = Atoms _; _ } ->
      Error
        "a mode constraint relates a mode variable, as in `'m <= 'n` or `'m <= \
         portable`"
    | Mode _, Mode _ -> Ok ()
    | (Meet_terms _ as meet), Mode { txt = Var _; _ }
      when List.for_all (Term.meet_args meet) ~f:(function
             | Mode { txt = Var _; _ } -> true
             | _ -> false) -> Ok ()
    | Mode mode, term | term, Mode mode ->
      let side = if phys_equal term lower then `Left else `Right in
      (match Term.axis term ~side, mode.txt with
       | Error message, _ -> Error message
       | Ok _, (Exclave _ | Bounded _) -> Error inline_not_here
       | Ok _, Var_bounded _ -> Error var_bounded_in_constraint
       | Ok _, (Var_at _ | Meet_vars _) -> Error var_at_in_constraint
       | Ok axis, Var _ ->
         Error
           (sprintf
              "both sides of a constraint on one axis name it: write `%s('n)` \
               for `'n`"
              (Axis.to_string axis))
       | Ok _, Atoms _ ->
         Error
           (sprintf
              "a bound is on the whole variable, as in `%s`"
              (match side with
               | `Left -> "'m <= " ^ Term.mode_string mode
               | `Right -> Term.mode_string mode ^ " <= 'm")))
    | _ ->
      let open Result.Let_syntax in
      let%bind lower_axis = Term.axis lower ~side:`Left in
      let%bind upper_axis = Term.axis upper ~side:`Right in
      if Axis.equal lower_axis upper_axis
      then Ok ()
      else
        Error
          (sprintf
             "the sides of `<=` are on different axes, %s and %s"
             (Axis.to_string lower_axis)
             (Axis.to_string upper_axis))
  ;;

  let check = function
    | Pointer_free _ | Unsized _ | Row_implicit _ -> Ok ()
    | Submode { lower; upper } -> check_submode ~lower ~upper
  ;;
end
