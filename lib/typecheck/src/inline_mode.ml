open! Import

(* [functions.(Mode.Axis.Any.index axis)] maps the index of [base]'s point on
   [axis] to the index of the mode's: constant without [base]. *)
type t =
  { written : Syntax.Mode_expr.t
  ; base : Syntax.Mode_expr.Var_name.t option
  ; functions : int array array
  }

let index (type a) (axis : a Mode.Axis.t) (point : a) =
  let module C = (val Mode.Axis.chain axis) in
  C.index point
;;

let point (type a) (axis : a Mode.Axis.t) i : a =
  let module C = (val Mode.Axis.chain axis) in
  C.of_index_exn i
;;

let axes_of ~f = Array.of_list (List.map Mode.Axis.Any.all ~f)

let identity =
  axes_of ~f:(fun axis -> Array.init (Mode.Axis.Any.size axis) ~f:Fn.id)
;;

let of_const (const : Mode.Const.t) =
  axes_of ~f:(fun (T axis as any) ->
    Array.create
      ~len:(Mode.Axis.Any.size any)
      (index axis (Mode.Const.get const axis)))
;;

(* [functions] with [f] after each of [axis]'s. *)
let after functions (Mode.Axis.Any.T axis) ~f =
  Array.mapi functions ~f:(fun i function_ ->
    if i = Mode.Axis.Any.index (T axis)
    then Array.map function_ ~f
    else function_)
;;

let of_syntax (written : Syntax.Mode_expr.t) ~default =
  let open Result.Let_syntax in
  let rec go ({ txt; loc } : Syntax.Mode_expr.t) =
    match txt with
    | Var name -> Ok (Some name, identity)
    | Var_bounded _ ->
      Error
        (Typecheck_error.create
           ~loc
           (Invalid_mode
              "inline mode variable bounds like `'m[<= global]` cannot appear \
               inside `exclave(...)` or `(...)`"))
    | Var_at (locality, name) ->
      let locality = Mode_atoms.locality locality in
      Ok
        ( Some name
        , after identity (T Locality) ~f:(fun _ -> index Locality locality) )
    | Atoms atoms ->
      let%map const = Mode_atoms.declared ~default atoms ~loc in
      None, of_const const
    | Meet_vars _ ->
      Error
        (Typecheck_error.create
           ~loc
           (Invalid_mode Syntax.Mode_expr.meet_vars_not_mode_argument))
    | Exclave inner ->
      let%map base, functions = go inner in
      ( base
      , after
          functions
          (T Locality)
          ~f:(Mode.Morphism.left Mode.Morphism.release) )
    | Bounded (base, bounds) ->
      let%map base, functions =
        match base, bounds with
        | Some base, _ -> go base
        | None, At_most _ :: _ -> Ok (None, of_const Mode.Const.max)
        | None, (At_least _ :: _ | []) -> Ok (None, of_const Mode.Const.min)
      in
      ( base
      , List.fold bounds ~init:functions ~f:(fun functions bound ->
          let atoms, combine =
            match (bound : Syntax.Mode_expr.Bound.t) with
            | At_most atoms -> atoms, Int.min
            | At_least atoms -> atoms, Int.max
          in
          List.fold atoms ~init:functions ~f:(fun functions atom ->
            let (T (axis, p)) = Mode_atoms.point atom in
            let bound = index axis p in
            after functions (T axis) ~f:(fun x -> combine x bound))) )
  in
  let%map base, functions = go written in
  { written; base; functions }
;;

let base t = t.base

let is_identity t =
  Option.is_some t.base
  && Array.for_all2_exn t.functions identity ~f:(Array.equal Int.equal)
;;

let constrain t ~base var ~(variance : Variance.t) =
  let open Result.Let_syntax in
  let loc = t.written.loc in
  let reason =
    Mode.Reason.create
      ~loc
      (sprintf "it is annotated %s" (Syntax.Mode_expr.to_string t.written))
  in
  let checked result =
    Result.map_error result ~f:(fun error ->
      Typecheck_error.create ~loc (Mode_error error))
  in
  let lower, upper =
    match variance with
    | Covariant -> true, false
    | Contravariant -> false, true
    | Invariant | Bivariant -> true, true
  in
  List.fold_result Mode.Axis.Any.all ~init:() ~f:(fun () (T axis as any) ->
    let f = t.functions.(Mode.Axis.Any.index any) in
    let top = Array.length f - 1 in
    let related ~direction ~relate =
      match Mode_inline.decompose ~direction any f, base with
      | Some None, _ -> Ok ()
      | Some (Some morphism), Some base -> checked (relate base morphism)
      | Some (Some _), None | None, _ ->
        Error
          (Typecheck_error.create
             ~loc
             (Invalid_mode
                (sprintf
                   "`%s` can't be the mode here: it would bound a mode from \
                    above by a mode variable joined with a mode, which no \
                    constraint can say; write `>=` with a variable only in a \
                    mode a value of the type gives out, as a function's \
                    result's"
                   (Syntax.Mode_expr.to_string t.written))))
    in
    let%bind () =
      if not lower
      then Ok ()
      else (
        let c = f.(0) in
        let%bind () =
          if c > 0
          then checked (Mode.Var.at_least var axis (point axis c) reason)
          else Ok ()
        in
        related ~direction:Lower ~relate:(fun base m ->
          Mode.Var.relate base m var reason))
    in
    if not upper
    then Ok ()
    else (
      let c = f.(top) in
      let%bind () =
        if c < top
        then checked (Mode.Var.at_most var axis (point axis c) reason)
        else Ok ()
      in
      related ~direction:Upper ~relate:(fun base m ->
        Mode.Var.relate var m base reason)))
;;
