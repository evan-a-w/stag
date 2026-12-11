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
    let morphisms =
      List.filter_map Mode.Written_morphism.all ~f:(fun written ->
        let morphism = Mode.Written_morphism.morphism written in
        Option.some_if
          (Mode.Axis.Any.equal (Mode.Morphism.src morphism) any
           && Mode.Axis.Any.equal (Mode.Morphism.dst morphism) any)
          morphism)
    in
    (* [f] as [combine c (g x)], [g] one of [morphisms]' maps by [map], unless
       [f] is the constant [c]. *)
    let decompose ~c ~combine ~map =
      if Array.for_all f ~f:(Int.equal c)
      then Some None
      else
        List.find morphisms ~f:(fun morphism ->
          Array.for_alli f ~f:(fun x fx -> combine c (map morphism x) = fx))
        |> Option.map ~f:Option.some
    in
    let related ~c ~combine ~map ~relate =
      match decompose ~c ~combine ~map, base with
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
        related
          ~c
          ~combine:Int.max
          ~map:Mode.Morphism.left
          ~relate:(fun base m -> Mode.Var.relate base m var reason))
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
      related
        ~c
        ~combine:Int.min
        ~map:Mode.Morphism.right
        ~relate:(fun base m -> Mode.Var.relate var m base reason)))
;;

let side_variances ~con start =
  let sides = Int.Table.create () in
  let side (variance : Variance.t) (side : Arrow_modes.Side.t) =
    Option.iter (Arrow_modes.Side.var side) ~f:(fun var ->
      Hashtbl.update sides (Mode.Var.id var) ~f:(fun before ->
        Variance.join (Option.value before ~default:Variance.Bivariant) variance))
  in
  let visited = Int.Table.create () in
  let first_visit id variance =
    let before =
      Option.value (Hashtbl.find visited id) ~default:Variance.Bivariant
    in
    let after = Variance.join before variance in
    Hashtbl.set visited ~key:id ~data:after;
    not (Variance.equal before after)
  in
  let rec ty (variance : Variance.t) (ty' : Type.ty) =
    match ty' with
    | TVar { id; state = Link target; _ } ->
      if first_visit id variance then ty variance target
    | TVar _ -> ()
    | TCon (name, args) ->
      let declared = con name in
      List.iteri args ~f:(fun i arg ->
        let inner =
          Option.bind declared ~f:(fun declared -> List.nth declared i)
          |> Option.value ~default:Variance.Invariant
        in
        match (arg : Type.arg) with
        | ATy t -> ty (Variance.compose ~outer:variance inner) t
        | ARow r -> row r
        | AMode _ -> ())
    | TArrow (arg, res, modes) ->
      let contravariant = Variance.compose ~outer:variance Contravariant in
      side contravariant modes.arg;
      side variance modes.res;
      side contravariant modes.curry;
      ty contravariant arg;
      ty variance res
    | TTuple tys -> List.iter tys ~f:(ty variance)
    | TCode { inner; context; mode = _ } ->
      ty Invariant inner;
      row context
    | TRecord { id; row = r } | TVariant { id; row = r } ->
      if first_visit id Invariant then row r
  and row (row' : Type.row) =
    match row' with
    | REmpty -> ()
    | RExtend (_, _, _, _, t, rest) ->
      ty Invariant t;
      row rest
    | RVar { id; state = Link target; _ } ->
      if first_visit id Invariant then row target
    | RVar _ -> ()
  in
  ty Covariant start;
  sides
;;
