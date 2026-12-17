open! Import

module Site = struct
  module Position = struct
    type t =
      | Here
      | Exclaved
      | Caller
    [@@deriving sexp_of]
  end

  type t =
    { loc : Loc.t
    ; kind : Typed.Allocation.Kind.t
    ; mode : Mode.Var.t
    ; position : Position.t
    }
  [@@deriving sexp_of]
end

module Ctx = struct
  type t =
    { modes : Mode.Id_source.t
    ; rank : int
    ; holds : loc:Loc.t -> (unit, Mode.Error.t) Result.t -> bool
    ; crossing : Type.ty -> Mode.Crossing.t
    ; report : Typecheck_error.t -> unit
    ; allocated : Site.t -> Typed.Allocation.Id.t option
    ; exclaved : bool
    }

  let create ~modes ~rank ~holds ~crossing ~report ~allocated ~locks =
    let exclaved =
      List.find_map locks ~f:(fun (lock : Env.Lock.t) ->
        match lock.kind with
        | Exclave -> Some true
        | Closure _ | Region -> Some false
        | Quote _ | Splice | Frame _ -> None)
      |> Option.value ~default:false
    in
    { modes; rank; holds; crossing; report; allocated; exclaved }
  ;;

  let fresh t = Mode.Var.create t.modes ~rank:t.rank
  let add t ~loc result = ignore (t.holds ~loc result : bool)

  (* Adds [f]'s constraints with the crossing of [ty] (of none without it).
     While [ty] isn't known, what crossing leaves out is added once it is found
     to have pointers. *)
  let add_crossing ?ty t ~loc f =
    add
      t
      ~loc
      (f
         (match ty with
          | None -> Mode.Crossing.none
          | Some ty -> t.crossing ty))
  ;;
end

let reason ~loc why = Mode.Reason.create ~loc why

module Tail = struct
  type t =
    | Nontail
    | Returns of Mode.Var.t (** The function's result mode. *)
    | Ends of Mode.Var.t
    (** The [region_]'s result mode: the region ends after a call there, so it
        is not a tail call, but [exclave_] may end it early. *)
end

module Expected : sig
  type t = private
    { mode : Mode.Var.t
    ; region : Tail.t
    ; stack : bool ref option
    ; applied : bool
    (** A function a tail call gives further arguments: the result of an
        application. *)
    ; shape : Mode_shape.t option ref option
    (** Where the modes of the value's components are wanted, given by what
        makes the value from them: else they are not known. Only what is the
        same value keeps it. *)
    }

  val of_mode : Mode.Var.t -> t
  val mode : t -> Mode.Var.t
  val fresh : Ctx.t -> t
  val quoted : Ctx.t -> t * Mode.Var.t
  val is_tail : t -> bool

  (** The same value. *)

  val whole : t -> t
  val nontail : t -> t

  (** At a mode of its own, related to [t]'s by [stack_]. *)
  val stack : Ctx.t -> t -> allocates:bool ref -> t

  (** Other values. *)

  (** A part of [t]'s value, at [mode], allocated by [stack]. *)
  val part : t -> mode:Mode.Var.t -> stack:bool ref option -> t

  (** At a mode of its own, given to the caller in [region]. *)
  val annotated : Ctx.t -> t -> region:Tail.t -> t

  val body : Ctx.t -> region:Tail.t -> t
  val callee : Ctx.t -> t -> t
  val captured : t -> t

  (** Wanting the modes of its components. *)
  val wanting : t -> t * Mode_shape.t option ref

  val shape : t -> Mode_shape.t option ref -> Mode_shape.t
  val gives : t -> Mode_shape.t -> unit
end = struct
  type t =
    { mode : Mode.Var.t
    ; region : Tail.t
    ; stack : bool ref option
    ; applied : bool
    ; shape : Mode_shape.t option ref option
    }

  let of_mode mode =
    { mode; region = Nontail; stack = None; applied = false; shape = None }
  ;;

  let mode t = t.mode
  let fresh ctx = of_mode (Ctx.fresh ctx)

  let quoted ctx =
    let t = fresh ctx in
    t, t.mode
  ;;

  let is_tail t =
    match t.region with
    | Returns _ -> true
    | Ends _ | Nontail -> false
  ;;

  let whole t = { t with stack = None; applied = false }
  let nontail t = { t with region = Nontail; applied = false }

  let stack ctx t ~allocates =
    { t with mode = Ctx.fresh ctx; stack = Some allocates; applied = false }
  ;;

  (* [shape] is of [t]'s value, so another value doesn't keep it. *)
  let other t = { t with shape = None }

  let part t ~mode ~stack =
    other { t with mode; stack; region = Nontail; applied = false }
  ;;

  let annotated ctx t ~region = { (fresh ctx) with region; stack = t.stack }
  let body ctx ~region = { (fresh ctx) with region }
  let callee ctx t = { (fresh ctx) with region = t.region; applied = true }
  let captured t = other { t with region = Nontail; stack = None }

  let wanting t =
    let shape = ref None in
    { t with shape = Some shape }, shape
  ;;

  let shape t shape = Option.value !shape ~default:(Mode_shape.opaque t.mode)

  let gives t shape =
    Option.iter t.shape ~f:(fun wanted -> wanted := Some shape)
  ;;
end

(* With [ty]'s crossing, adjusted by [cross], or else the [crossing] given. *)
let joins
  ?ty
  ?(cross = Fn.id)
  ?crossing
  ?locality
  ctx
  (expected : Expected.t)
  mode
  ~loc
  ~why
  =
  let submode crossing =
    Mode.Var.submode ~crossing ?locality mode expected.mode (reason ~loc why)
  in
  match crossing with
  | Some crossing -> Ctx.add ctx ~loc (submode crossing)
  | None ->
    Ctx.add_crossing ?ty ctx ~loc (fun crossing -> submode (cross crossing))
;;

(* What the value reaches, but not what it is allocated with. *)
let held ctx expected mode ~loc ~why =
  joins ctx expected mode ~locality:Mode.Locality_map.ignore ~loc ~why
;;

let evaluated ctx expected mode ~loc ~why =
  joins
    ctx
    expected
    mode
    ~crossing:
      { Mode.Crossing.none with
        provenance = Always
      ; access = Always
      ; ownership = Always
      }
    ~locality:Mode.Locality_map.ignore
    ~loc
    ~why
;;

let evaluate_shaped ?inner ctx expected ~loc ~why f =
  let sub, shape =
    Expected.wanting (Expected.fresh (Option.value inner ~default:ctx))
  in
  let result = f sub in
  evaluated ctx expected sub.mode ~loc ~why;
  result, Expected.shape sub shape
;;

let evaluate ?inner ctx expected ~loc ~why f =
  let sub = Expected.fresh (Option.value inner ~default:ctx) in
  let result = f sub in
  evaluated ctx expected sub.mode ~loc ~why;
  result, sub.mode
;;

module Arms = struct
  type t =
    { ctx : Ctx.t
    ; expected : Expected.t
    ; arms : (Expected.t * Mode_shape.t option ref) Queue.t
    }

  let create ctx expected = { ctx; expected; arms = Queue.create () }

  let arm t =
    let arm = Expected.whole t.expected in
    match arm.shape with
    | None -> arm
    | Some _ ->
      let arm, shape = Expected.wanting arm in
      Queue.enqueue t.arms (arm, shape);
      arm
  ;;

  let finish t ~loc =
    if Option.is_some t.expected.shape
    then
      Mode_shape.join
        (Queue.to_list t.arms
         |> List.map ~f:(fun (arm, shape) -> Expected.shape arm shape))
        ~whole:t.expected.mode
        ~component:(fun modes ->
          let joined = Ctx.fresh t.ctx in
          List.iter modes ~f:(fun mode ->
            Ctx.add
              t.ctx
              ~loc
              (Mode.Var.submode mode joined (reason ~loc "it is of a case")));
          joined)
      |> Expected.gives t.expected
  ;;
end

let runs ctx (expected : Expected.t) stage ~loc ~why =
  Ctx.add
    ctx
    ~loc
    (Mode.Var.at_least expected.mode Stage stage (reason ~loc why))
;;

let stage_at_least ctx stage ~loc ~why =
  let mode = Ctx.fresh ctx in
  Mode.Error.ok_exn (Mode.Var.at_least mode Stage stage (reason ~loc why));
  mode
;;

(* A local lifted into code is copied into the code's static data:
   [global const static], preserving only [access] (e.g. a lifted
   [raw_ptr @ read_only]). *)
let lifted_const (mode : Mode.Const.t) : Mode.Const.t =
  { Mode.Const.min with access = mode.access }
;;

(* A fresh mode of a constant of the code: [global const static]. *)
let constant ctx ~loc ~why =
  let mode = Ctx.fresh ctx in
  Mode.Error.ok_exn
    (Mode.Var.at_most_const mode Mode.Const.min (reason ~loc why));
  mode
;;

let locality_at_most ~report_loc ctx mode ~ty locality ~loc ~why =
  Ctx.add_crossing ~ty ctx ~loc:report_loc (fun crossing ->
    Mode.Var.at_most ~crossing mode Locality locality (reason ~loc why))
;;

let arrow_mode = Ctx.fresh
let fresh_held ctx = Mode_arg.Var (Ctx.fresh ctx)

let annotate
  ?(exact = false)
  ?(why = sprintf "it is annotated %s")
  ctx
  mode
  (annot : Syntax.Mode_expr.t option)
  ~var
  =
  Option.iter annot ~f:(fun { txt; loc } ->
    let fix_atom atom =
      let reason = reason ~loc (why (Syntax.Mode_expr.Atom.to_string atom)) in
      let (T (axis, point)) = Mode_atoms.point atom in
      Ctx.add
        ctx
        ~loc
        (Mode.Var.at_most mode axis point reason
         |> Result.bind ~f:(fun () ->
           if exact then Mode.Var.at_least mode axis point reason else Ok ()))
    in
    match txt with
    | Var name ->
      Ctx.add
        ctx
        ~loc
        ((if exact
          then Mode.Var.equate
          else Mode.Var.submode ?crossing:None ?locality:None)
           mode
           (var name ~loc)
           (reason ~loc (why (Syntax.Mode_expr.Var_name.to_string name))))
    | Var_bounded (name, bounds) ->
      let v = var name ~loc in
      let reason =
        reason ~loc (why (Syntax.Mode_expr.to_string { txt; loc }))
      in
      Ctx.add
        ctx
        ~loc
        ((if exact
          then Mode.Var.equate
          else Mode.Var.submode ?crossing:None ?locality:None)
           mode
           v
           reason);
      (match
         Mode_var_bounds.apply
           v
           bounds
           ~resolve:(fun target ~loc -> Ok (var target ~loc))
           ~reason
           ~loc
       with
       | Ok () -> ()
       | Error err -> ctx.report err)
    | Var_at (locality, name) ->
      fix_atom locality;
      let annotated = var name ~loc in
      let reason =
        reason ~loc (why (Syntax.Mode_expr.to_string { txt; loc }))
      in
      (* Every axis but the locality it is at, as [Arrow_modes.Side.on_axis]. *)
      List.iter Mode.Axis.Any.all ~f:(fun (T axis) ->
        match axis with
        | Locality -> ()
        | Stage | Provenance | Access | Ownership ->
          Ctx.add
            ctx
            ~loc
            (Mode.Var.submode_on mode annotated axis reason
             |> Result.bind ~f:(fun () ->
               if exact
               then Mode.Var.submode_on annotated mode axis reason
               else Ok ())))
    | Atoms atoms ->
      (match Mode_atoms.invalid atoms with
       | Some why -> ctx.report (Typecheck_error.create ~loc (Invalid_mode why))
       | None -> List.iter atoms ~f:fix_atom)
    | Meet_vars _ ->
      ctx.report
        (Typecheck_error.create
           ~loc
           (Invalid_mode Syntax.Mode_expr.meet_vars_not_mode_argument))
    | Exclave _ | Bounded _ ->
      ctx.report
        (Typecheck_error.create
           ~loc
           (Invalid_mode Syntax.Mode_expr.inline_not_here)))
;;

let annotated ?why ctx annot ~var =
  let mode = Ctx.fresh ctx in
  annotate ~exact:true ?why ctx mode annot ~var;
  mode
;;

let annotate_sig
  ?(exact = false)
  ?(why = sprintf "it is annotated %s")
  ctx
  mode
  ~stage
  ~provenance
  ~access
  ~loc
  =
  let fix (type a) (axis : a Mode.Axis.t) (point : a) =
    let reason = reason ~loc (why (Mode.Axis.point_to_string axis point)) in
    Ctx.add
      ctx
      ~loc
      (Mode.Var.at_most mode axis point reason
       |> Result.bind ~f:(fun () ->
         if exact then Mode.Var.at_least mode axis point reason else Ok ()))
  in
  fix Stage stage;
  fix Provenance provenance;
  fix Locality Global;
  fix Access access
;;

let annotated_sig ?why ctx ~stage ~provenance ~access ~loc =
  let mode = Ctx.fresh ctx in
  annotate_sig ~exact:true ?why ctx mode ~stage ~provenance ~access ~loc;
  mode
;;

let annotated_use ?why ctx (expected : Expected.t) ~annot ~var ~loc f =
  match annot with
  | None -> f expected
  | Some _ ->
    (* A value given in the caller's region (by a tail call or [exclave_]) is
       related to the result by the region, not by [expected.mode]: the
       annotation bounds it there too. *)
    let given_to = Ctx.fresh ctx in
    let region : Tail.t =
      match expected.region with
      | Returns _ -> Returns given_to
      | Ends _ -> Ends given_to
      | Nontail -> Nontail
    in
    let used = Expected.annotated ctx expected ~region in
    let result = f used in
    Result.iter result ~f:(fun (used_expr : Typed.Expr.t) ->
      joins ctx expected used.mode ~ty:used_expr.ty ~loc ~why:"it is used";
      annotate ?why ctx used.mode annot ~var;
      match expected.region with
      | Returns result | Ends result ->
        annotate ?why ctx given_to annot ~var;
        Ctx.add_crossing ~ty:used_expr.ty ctx ~loc (fun crossing ->
          Mode.Var.submode
            ~crossing
            given_to
            result
            (reason ~loc "it is given to the caller"))
      | Nontail -> ());
    result
;;

let annotated_sig_use ?why ctx (expected : Expected.t) ~sig_mode ~loc f =
  match sig_mode with
  | None -> f expected
  | Some (stage, provenance, access, mode_loc) ->
    let given_to = Ctx.fresh ctx in
    let region : Tail.t =
      match expected.region with
      | Returns _ -> Returns given_to
      | Ends _ -> Ends given_to
      | Nontail -> Nontail
    in
    let used = Expected.annotated ctx expected ~region in
    let result = f used in
    Result.iter result ~f:(fun (used_expr : Typed.Expr.t) ->
      joins ctx expected used.mode ~ty:used_expr.ty ~loc ~why:"it is used";
      annotate_sig ?why ctx used.mode ~stage ~provenance ~access ~loc:mode_loc;
      match expected.region with
      | Returns result | Ends result ->
        annotate_sig ?why ctx given_to ~stage ~provenance ~access ~loc:mode_loc;
        Ctx.add_crossing ~ty:used_expr.ty ctx ~loc (fun crossing ->
          Mode.Var.submode
            ~crossing
            given_to
            result
            (reason ~loc "it is given to the caller"))
      | Nontail -> ());
    result
;;

(* [value] fits [modality]: it may be stored in a part with it. *)
let fits ?ty ctx value (modality : Modality.t) ~loc ~why =
  let reason = reason ~loc why in
  List.iter modality ~f:(fun (step : Modality.Step.t) ->
    Ctx.add_crossing ?ty ctx ~loc (fun crossing ->
      match step with
      | Meet const -> Mode.Var.at_most_const ~crossing value const reason
      | Param mode | Cell mode ->
        let on_param =
          Mode_arg.on_axes
            { f =
                (fun axis ~get ->
                  match mode with
                  | Fixed const ->
                    Mode.Var.at_most ~crossing value axis (get const) reason
                  | Var var ->
                    Mode.Var.submode_on ~crossing value var axis reason)
            }
        in
        (match step with
         | Cell _ ->
           Result.all_unit
             [ on_param
             ; Mode.Var.at_most ~crossing value Access Writable reason
             ; Mode.Var.at_most ~crossing value Ownership Owned reason
             ]
         | Meet _ | Param _ -> on_param)))
;;

(* At least what a part of a block of mode [block] is, through [step]. *)
let read_step ctx block (step : Modality.Step.t) ~loc ~why =
  let read = Ctx.fresh ctx in
  let reason =
    reason
      ~loc
      (match step with
       | Cell _ -> "it is read from a pointer's cell, which may hold it"
       | Meet _ | Param _ -> why)
  in
  let from_param (mode : Mode_arg.t) ~meet =
    Mode_arg.on_axes
      { f =
          (fun axis ~get ->
            match mode with
            | Fixed const ->
              if meet
              then Mode.Var.submode_meet_on block axis (get const) read reason
              else Mode.Var.at_least read axis (get const) reason
            | Var var -> Mode.Var.submode_on var read axis reason)
      }
  in
  (* What is read is [const] only if it is the same on every evaluation: a
     part's only if its block's is (a parameter's isn't), a cell's never, as its
     contents may change. *)
  let not_const =
    match step with
    | Meet _ | Param _ -> Mode.Var.submode_meet_on block Stage Portable read
    | Cell _ -> Mode.Var.at_least read Stage Portable
  in
  Ctx.add
    ctx
    ~loc
    (Result.all_unit
       [ (match step with
          | Meet const ->
            (* Access and ownership are deep: no modality makes a part writable
               or owned. *)
            Mode.Var.submode_meet
              block
              { const with access = Read_only; ownership = Borrowed }
              read
              reason
          | Param mode ->
            Result.all_unit
              [ from_param mode ~meet:true
              ; Mode.Var.submode_on block read Locality reason
              ; Mode.Var.submode_on block read Access reason
              ; Mode.Var.submode_on block read Ownership reason
              ]
          | Cell mode ->
            (* What is read through a [read_only] pointer is [read_only]: a cell
               holds only [writable] values, so its access is the pointer's. So
               is ownership, a cell holding only [owned] values. *)
            Result.all_unit
              [ from_param mode ~meet:false
              ; Mode.Var.submode_on block read Access reason
              ; Mode.Var.submode_on block read Ownership reason
              ])
       ; not_const reason
       ]);
  read
;;

let read ctx block (modality : Modality.t) ~loc ~why =
  List.fold modality ~init:block ~f:(fun block step ->
    read_step ctx block step ~loc ~why)
;;

(* Of its own mode, so that it is known apart from the rest of the value: what
   [stack_] allocates of it is local, whatever the rest is. Its components'
   modes are found if [want]ed. *)
let own ?ty ~want ctx (expected : Expected.t) (modality : Modality.t) f =
  let global = Modality.is_global modality in
  (* What a [global] part holds is not allocated with the block. *)
  let allocates =
    if global then None else Option.map expected.stack ~f:(fun _ -> ref false)
  in
  let sub =
    if global
    then Expected.fresh ctx
    else Expected.part expected ~mode:(Ctx.fresh ctx) ~stack:allocates
  in
  let sub, shape =
    if want
    then (
      let sub, shape = Expected.wanting sub in
      sub, Some shape)
    else sub, None
  in
  let (part : Typed.Expr.t) = f sub in
  let ty = Option.value ty ~default:part.ty in
  let loc = part.loc in
  (match allocates, expected.stack with
   | Some allocates, Some whole when !allocates ->
     whole := true;
     Ctx.add
       ctx
       ~loc
       (Mode.Var.at_least
          sub.mode
          Locality
          Local
          (reason ~loc "it is allocated by [stack_]"))
   | _ -> ());
  fits
    ~ty
    ctx
    sub.mode
    modality
    ~loc
    ~why:"it is held by a field or argument with a modality";
  if global
  then held ctx expected sub.mode ~loc ~why:"it is held"
  else joins ctx expected sub.mode ~ty ~loc ~why:"it is held";
  part, Option.map shape ~f:(Expected.shape sub)
;;

let part ?ty ctx expected modality f =
  fst (own ?ty ~want:false ctx expected modality f)
;;

module Parts = struct
  type t =
    { ctx : Ctx.t
    ; expected : Expected.t
    ; known : (Mode_shape.Step.t * Mode_shape.t) Queue.t option
    }

  let create ctx (expected : Expected.t) =
    { ctx
    ; expected
    ; known = Option.map expected.shape ~f:(fun _ -> Queue.create ())
    }
  ;;

  let part ?ty t step modality f =
    let part, shape =
      own ?ty ~want:(Option.is_some t.known) t.ctx t.expected modality f
    in
    (match t.known, shape with
     | Some known, Some shape -> Queue.enqueue known (step, shape)
     | _ -> ());
    part
  ;;

  let finish t =
    Option.iter t.known ~f:(fun known ->
      Expected.gives
        t.expected
        (Mode_shape.known ~whole:t.expected.mode (Queue.to_list known)))
  ;;
end

let project ctx expected ~loc ~why f =
  let block, shape = Expected.wanting (Expected.fresh ctx) in
  let result, (modality : Modality.t), step = f block in
  let read =
    match
      Option.bind step ~f:(Mode_shape.part (Expected.shape block shape))
    with
    | Some (component : Mode_shape.t) -> component.whole
    | None -> read ctx block.mode modality ~loc ~why
  in
  joins ctx expected read ~loc ~why;
  result
;;

let initializes
  ?ty
  ?(why = sprintf "it initializes %s")
  ctx
  ~value
  ~held
  ~name
  ~loc
  =
  Ctx.add_crossing ?ty ctx ~loc (fun crossing ->
    Mode.Var.submode ~crossing value held (reason ~loc (why name)))
;;

module Binding = struct
  type t = Binding.t [@@deriving sexp_of]

  let of_mode = Binding.of_mode

  let snapshot ids (t : t) =
    Binding.of_mode (Mode.Var.snapshot ids (t :> Mode.Var.t))
  ;;

  let value ctx mode (annot : Syntax.Mode_expr.t option) ~var =
    match annot with
    | None -> Binding.of_mode mode
    | Some { txt; loc } ->
      let bound = Ctx.fresh ctx in
      let reason = reason ~loc "it is bound by an annotated let" in
      (* Annotated first, so a value exceeding it is the one error, the binding
         keeping its annotated mode for its uses. *)
      annotate ~exact:true ctx bound annot ~var;
      Ctx.add ctx ~loc (Mode.Var.submode mode bound reason);
      let named =
        match txt with
        | Atoms atoms ->
          List.filter_map atoms ~f:(fun (atom : Syntax.Mode_expr.Atom.t) ->
            match atom with
            | Const | Portable | Nonportable -> Some (Mode.Axis.Any.T Stage)
            | Global | Regional | Local -> Some (T Locality)
            | Static | Gc | External -> Some (T Provenance)
            | Writable | Read_only -> Some (T Access)
            | Owned | Borrowed -> Some (T Ownership))
        | Var _ | Var_bounded _ | Var_at _ | Meet_vars _ | Exclave _ | Bounded _
          -> [ T Stage; T Locality; T Provenance; T Access; T Ownership ]
      in
      List.iter Mode.Axis.Any.all ~f:(fun (T axis as any) ->
        if not (List.mem named any ~equal:Mode.Axis.Any.equal)
        then Ctx.add ctx ~loc (Mode.Var.submode_on bound mode axis reason));
      Binding.of_mode bound
  ;;

  let closure = Binding.of_mode

  let defining ctx (expected : Expected.t) ~name ~loc =
    let own =
      stage_at_least
        ctx
        Nonportable
        ~loc
        ~why:(sprintf "%s is being defined" name)
    in
    Ctx.add
      ctx
      ~loc
      (Mode.Var.submode
         expected.mode
         own
         (reason ~loc (sprintf "it defines %s" name)));
    Binding.of_mode own
  ;;

  let mutable_ ?ty ctx ~value annot ~var ~name ~loc =
    let held = Ctx.fresh ctx in
    initializes ?ty ctx ~value ~held ~name ~loc;
    annotate ~exact:true ctx held annot ~var;
    let cell =
      stage_at_least ctx Nonportable ~loc ~why:(sprintf "%s is mutable" name)
    in
    Ctx.add_crossing ?ty ctx ~loc (fun crossing ->
      Mode.Var.submode_on
        ~crossing
        held
        cell
        Locality
        (reason ~loc (sprintf "%s holds it" name)));
    Binding.of_mode cell, Binding.of_mode held
  ;;

  let component ctx block (paths : Mode_shape.Path.t Nonempty_list.t) ~loc =
    let part path =
      let mode, modality, shape = Mode_shape.follow block path in
      read ctx mode modality ~loc ~why:"it is bound to a part", shape
    in
    match paths with
    | [ path ] ->
      let mode, shape = part path in
      Binding.of_mode mode, shape
    | _ :: _ :: _ ->
      let parts = Nonempty_list.to_list (Nonempty_list.map paths ~f:part) in
      let join modes =
        let joined = Ctx.fresh ctx in
        List.iter modes ~f:(fun mode ->
          Ctx.add
            ctx
            ~loc
            (Mode.Var.submode
               mode
               joined
               (reason ~loc "it is bound by an alternative of an or-pattern")));
        joined
      in
      let mode = join (List.map parts ~f:fst) in
      let shape =
        Option.all (List.map parts ~f:snd)
        |> Option.map ~f:(fun shapes ->
          Mode_shape.join shapes ~whole:mode ~component:join)
      in
      Binding.of_mode mode, shape
  ;;

  let lifted ctx const ~name ~loc =
    let mode = Ctx.fresh ctx in
    let const = lifted_const const in
    let reason = reason ~loc (sprintf "%s is lifted into the code" name) in
    Mode.Error.ok_exn (Mode.Var.at_least_const mode const reason);
    Mode.Error.ok_exn (Mode.Var.at_most_const mode const reason);
    of_mode mode
  ;;

  let being_checked ctx ~name ~loc =
    Binding.of_mode
      (stage_at_least
         ctx
         Nonportable
         ~loc
         ~why:(sprintf "%s is being checked" name))
  ;;
end

let raised ctx ~loc =
  let mode =
    stage_at_least ctx Nonportable ~loc ~why:"it is a raised exception"
  in
  Mode.Error.ok_exn
    (Mode.Var.at_least
       mode
       Provenance
       Gc
       (reason ~loc "it is a raised exception"));
  mode
;;

module Alloc = struct
  let site (expected : Expected.t) =
    Option.iter expected.stack ~f:(fun allocates -> allocates := true)
  ;;

  let allocates mode ~loc ~why =
    Mode.Var.allocated
      mode
      (reason ~loc (sprintf "%s at run time, unless it is [const]" why))
  ;;

  let allocated ctx ~loc ~why =
    let mode = Ctx.fresh ctx in
    Mode.Error.ok_exn (allocates mode ~loc ~why);
    mode
  ;;

  (* Under [exclave_], its mode is the caller's. *)
  let here (ctx : Ctx.t) : Site.Position.t =
    if ctx.exclaved then Exclaved else Here
  ;;

  let record (ctx : Ctx.t) (expected : Expected.t) ~loc ~kind mode =
    site expected;
    ctx.allocated { Site.loc; kind; mode; position = here ctx }
  ;;

  let closure ctx expected ~loc f =
    let why = "the closure is made" in
    let closure = allocated ctx ~loc ~why in
    let id = record ctx expected ~loc ~kind:Closure closure in
    let result = f closure in
    joins ctx expected closure ~locality:Mode.Locality_map.release ~loc ~why;
    result, id
  ;;

  let package ctx expected ~loc f =
    let why = "the module package is made" in
    let pkg = allocated ctx ~loc ~why in
    let id = record ctx expected ~loc ~kind:Package pkg in
    let result = f pkg in
    joins ctx expected pkg ~locality:Mode.Locality_map.release ~loc ~why;
    result, id
  ;;

  let code ctx expected ~loc =
    let why = "the code is built" in
    let code = allocated ctx ~loc ~why in
    let id = record ctx expected ~loc ~kind:Code code in
    joins ctx expected code ~locality:Mode.Locality_map.release ~loc ~why;
    code, id
  ;;

  let pointer ctx expected ~loc ~kind mode =
    let why =
      match (kind : Typed.Allocation.Kind.t) with
      | Box -> "the box is made"
      | Pointer -> "the pointer is made"
      | Array -> "the array is made"
      | Partial_application -> "the partial application is made"
      | Package -> "the module package is made"
      | Closure | Code | Cell -> "it is allocated"
    in
    joins ctx expected mode ~locality:Mode.Locality_map.release ~loc ~why;
    record ctx expected ~loc ~kind mode
  ;;

  let on_heap ?(held = []) (ctx : Ctx.t) ~loc ~kind =
    let mode = Ctx.fresh ctx in
    let why = reason ~loc "it is made by a function used as a value" in
    Mode.Error.ok_exn (Mode.Var.at_most mode Locality Global why);
    List.iter held ~f:(fun (side, ty) ->
      match Arrow_modes.Side.on_axis side Locality with
      | Var var ->
        Ctx.add_crossing ?ty ctx ~loc (fun crossing ->
          Mode.Var.at_most ~crossing var Locality Global why)
      | Point (Global, _) -> ()
      | Point (((Regional | Local) as locality), point_why) ->
        let point_why =
          Option.value
            point_why
            ~default:(reason ~loc "the function's type fixes its locality")
        in
        Ctx.add_crossing ?ty ctx ~loc (fun crossing ->
          let var = Ctx.fresh ctx in
          let%bind.Result () =
            Mode.Var.at_least var Locality locality point_why
          in
          Mode.Var.at_most ~crossing var Locality Global why));
    ctx.allocated { Site.loc; kind; mode; position = here ctx }
  ;;

  let cell (ctx : Ctx.t) ~loc mode =
    ctx.allocated { Site.loc; kind = Cell; mode; position = here ctx }
  ;;

  let stack ctx expected ~loc f =
    let allocates = ref false in
    let inner = Expected.stack ctx expected ~allocates in
    let (result : Typed.Expr.t) = f inner in
    if !allocates || Typed.Expr.has_error result
    then (
      Ctx.add
        ctx
        ~loc
        (Mode.Var.at_least
           inner.mode
           Locality
           Local
           (reason ~loc "it is allocated by [stack_]"));
      joins
        ctx
        expected
        inner.mode
        ~ty:result.ty
        ~loc
        ~why:"it is part of the value";
      Ok result)
    else Error result
  ;;
end

module Function = struct
  let partial_applications ctx ~closure ~arg_modes ~partial_modes ~loc =
    let held = reason ~loc "a partial application holds it" in
    let made = reason ~loc "the partial application is made" in
    List.filter_mapi partial_modes ~f:(fun index partial ->
      let alloc = Ctx.fresh ctx in
      let id =
        ctx.Ctx.allocated
          { Site.loc
          ; kind = Partial_application
          ; mode = alloc
          ; position = Caller
          }
      in
      Ctx.add
        ctx
        ~loc
        (Alloc.allocates alloc ~loc ~why:"the partial application is made"
         |> Result.bind ~f:(fun () ->
           Mode.Var.at_least
             alloc
             Stage
             Portable
             (Mode.Reason.create
                ~loc
                "a partial application is made at run time")));
      Ctx.add ctx ~loc (Mode.Var.submode closure alloc held);
      List.iteri arg_modes ~f:(fun index' arg ->
        if index' <= index
        then Ctx.add ctx ~loc (Mode.Var.submode arg alloc held));
      Ctx.add ctx ~loc (Curried_capture.hold ~held:alloc partial made);
      id)
  ;;

  let param ctx ~arg_mode ~name ~loc =
    (* A parameter may differ between calls, so is never [const] in the body,
       whatever its callers pass. *)
    let mode =
      stage_at_least
        ctx
        Portable
        ~loc
        ~why:(sprintf "%s is a parameter, which may differ between calls" name)
    in
    Ctx.add
      ctx
      ~loc
      (Mode.Var.submode
         ~locality:Mode.Locality_map.borrow
         arg_mode
         mode
         (reason ~loc (sprintf "%s is passed to the function" name)));
    Binding.of_mode mode
  ;;

  let result_curry ctx ~loc =
    let curry = Ctx.fresh ctx in
    Mode.Error.ok_exn
      (Mode.Var.at_most
         curry
         Locality
         Regional
         (reason
            ~loc
            "the function returns a function value, not the closure of a \
             partial application"));
    curry
  ;;

  (* Of type [ty], else its value's. *)
  let body' ?ty ctx ~res_mode ~what ~region f =
    let expected = Expected.body ctx ~region in
    let (body : Typed.Expr.t) = f expected in
    let ty = Option.value ty ~default:body.ty in
    let loc = body.loc in
    Ctx.add
      ctx
      ~loc
      (Mode.Var.at_least
         res_mode
         Stage
         Portable
         (reason
            ~loc
            "it is the result of a function, computed when it is called"));
    Ctx.add_crossing ~ty ctx ~loc (fun crossing ->
      Mode.Var.at_most
        ~crossing
        expected.mode
        Locality
        Regional
        (reason
           ~loc
           (sprintf
              "%s returns it, ending its region (return it with [exclave_] \
               instead)"
              what)));
    Ctx.add_crossing ~ty ctx ~loc (fun crossing ->
      Mode.Var.submode
        ~crossing
        ~locality:Mode.Locality_map.release
        expected.mode
        res_mode
        (reason ~loc (sprintf "%s returns it" what)));
    body
  ;;

  let body ctx ~res_mode ~ty f =
    body' ctx ~res_mode ~ty ~what:"the function" ~region:(Returns res_mode) f
  ;;
end

let region ctx expected ~loc f =
  let res_mode = Ctx.fresh ctx in
  let (body : Typed.Expr.t) =
    Function.body' ctx ~res_mode ~what:"the [region_]" ~region:(Ends res_mode) f
  in
  joins ctx expected res_mode ~loc ~why:"the [region_] gives it";
  body
;;

let exclave ctx (expected : Expected.t) ~loc f =
  let run res_mode ~why =
    let inner = Expected.fresh ctx in
    let (result : Typed.Expr.t) = f inner in
    Ctx.add_crossing ~ty:result.ty ctx ~loc (fun crossing ->
      Mode.Var.submode ~crossing inner.mode res_mode (reason ~loc why));
    held
      ctx
      expected
      inner.mode
      ~loc
      ~why:"it is returned in the caller's region";
    Some result
  in
  match expected.region with
  | Nontail -> None
  | Returns res_mode -> run res_mode ~why:"the function returns it"
  | Ends res_mode -> run res_mode ~why:"the [region_] gives it"
;;

let apply
  ctx
  (expected : Expected.t)
  ~loc
  ~curried
  ~arg_mode
  ~res_mode
  ~curry
  ~arg_ty
  ~res_ty
  ~callee
  ~arg
  =
  let tail_reason =
    "it is passed in a tail call, after the current region has ended (mark the \
     call [@nontail])"
  in
  let f_expected =
    if curried then Expected.callee ctx expected else Expected.fresh ctx
  in
  let (f : Typed.Expr.t), allocation = callee f_expected in
  let allocator = Option.is_some allocation in
  (* An allocator is no call: its region doesn't end before it runs. *)
  let tail_call = Expected.is_tail expected && not allocator in
  if tail_call && not curried
  then
    locality_at_most
      ~report_loc:loc
      ctx
      f_expected.mode
      ~ty:f.ty
      Regional
      ~loc:f.loc
      ~why:tail_reason;
  let x_expected = Expected.fresh ctx in
  let (x : Typed.Expr.t) = arg x_expected in
  Ctx.add_crossing ~ty:arg_ty ctx ~loc (fun crossing ->
    Mode.Var.submode
      ~crossing
      x_expected.mode
      arg_mode
      (reason ~loc "it is passed to a function"));
  if tail_call
  then
    locality_at_most
      ~report_loc:loc
      ctx
      x_expected.mode
      ~ty:arg_ty
      Regional
      ~loc:x.loc
      ~why:tail_reason;
  if expected.applied && Expected.is_tail expected
  then
    Ctx.add
      ctx
      ~loc
      (Mode.Var.submode_on
         res_mode
         curry
         Locality
         (reason
            ~loc
            "a tail call gives it further arguments, after the current region \
             has ended (mark the call [@nontail])"));
  (match expected.region with
   | Returns function_res when (not expected.applied) && not allocator ->
     (* A tail call ends the region before the callee runs, so what the callee
        returns is made in the caller's region, as by [exclave_]. So is the
        closure of a partial application there (a closure's partial applications
        are made in their caller's region). An allocator like [Box.make], or a
        prim given too few arguments, allocates here. *)
     Ctx.add_crossing ~ty:res_ty ctx ~loc (fun crossing ->
       Mode.Var.submode
         ~crossing
         res_mode
         function_res
         (reason ~loc "the function returns it, by a tail call"));
     held ctx expected res_mode ~loc ~why:"the function returns it"
   | Returns _ | Ends _ | Nontail ->
     joins ctx expected res_mode ~ty:res_ty ~loc ~why:"the function returns it");
  f, x, allocation
;;

let lock_chain (locks : Env.Lock.t list) : Mode.Lock_chain.Lock.t list =
  List.filter_map locks ~f:(fun (lock : Env.Lock.t) ->
    match lock.kind with
    | Closure closure -> Some (Mode.Lock_chain.Lock.Closure closure)
    | Region -> Some Region
    | Exclave -> Some Exclave
    | Quote _ | Splice | Frame _ -> None)
;;

let locality_map ?assign (locks : Env.Lock.t list) =
  Mode.Lock_chain.locality_map ?assign (lock_chain locks)
;;

(* Whether a value used inside [crossed] is used at a later stage than it is
   bound, so is copied into the code. *)
let lifted (crossed : Env.Lock.t list) =
  List.sum (module Int) crossed ~f:(fun (lock : Env.Lock.t) ->
    match lock.kind with
    | Quote _ -> 1
    | Splice -> -1
    | Closure _ | Exclave | Region | Frame _ -> 0)
  > 0
;;

let assign_mode ctx ~held ~crossed ~ty ~name ~loc value_mode =
  let held = (held : Binding.t :> Mode.Var.t) in
  Ctx.add_crossing ~ty ctx ~loc (fun crossing ->
    Mode.Lock_chain.apply
      ~ids:ctx.modes
      ~rank:ctx.rank
      ~crossing
      ~assign:true
      ~name
      ~loc
      (lock_chain crossed)
      ~outer:held
      ~inner:value_mode)
;;

let assign ctx expected ~held ~crossed ~ty ~name ~loc f =
  let value = Expected.fresh ctx in
  let result = f value in
  evaluated ctx expected value.mode ~loc ~why:"it is assigned";
  Option.iter held ~f:(fun held ->
    assign_mode ctx ~held ~crossed ~ty ~name ~loc value.mode);
  result
;;

let writable ctx mode ~loc ~why =
  Ctx.add ctx ~loc (Mode.Var.at_most mode Access Writable (reason ~loc why))
;;

let store ctx expected ~loc ~target ~value =
  let ((target : Typed.Expr.t), (modality : Modality.t)), target_mode =
    evaluate ctx expected ~loc ~why:"it is stored to" target
  in
  (* A place is at least as [read_only] as the pointers it is read through. *)
  writable
    ctx
    target_mode
    ~loc:target.loc
    ~why:"it is stored to, so the pointer it is reached through is writable";
  let sub = Expected.fresh ctx in
  let (value : Typed.Expr.t) = value sub ~ty:target.ty in
  evaluated ctx expected sub.mode ~loc ~why:"it is stored";
  locality_at_most
    ~report_loc:loc
    ctx
    sub.mode
    ~ty:target.ty
    Global
    ~loc:value.loc
    ~why:"it is stored through a pointer, which may outlive any region";
  fits
    ~ty:target.ty
    ctx
    sub.mode
    (Modality.from_last_cell modality)
    ~loc:value.loc
    ~why:"it is stored into a cell, which holds only what fits its modality";
  target, value
;;

module Coroutine = struct
  let frame ctx expected ~loc f =
    let frame = Ctx.fresh ctx in
    let result = f frame in
    joins
      ctx
      expected
      frame
      ~loc
      ~why:"the coroutine's frame holds what it captures";
    result
  ;;

  (* What leaves the coroutine is the resumer's to free: not what its frame only
     borrows. *)
  let leaves ctx mode ~ty ~loc ~why =
    Ctx.add_crossing ~ty ctx ~loc (fun crossing ->
      Mode.Var.at_most ~crossing mode Ownership Owned (reason ~loc why))
  ;;

  let body ctx ~res_mode ~ty ~loc f =
    leaves
      ctx
      res_mode
      ~ty
      ~loc
      ~why:"the coroutine returns it, for whoever resumes it to own";
    Function.body' ctx ~res_mode ~ty ~what:"the coroutine" ~region:Nontail f
  ;;

  (* As a function's result: a value handed out at a suspension, which ends the
     resume's region. *)
  let yielded ctx (expected : Expected.t) ~yield_mode ~ty ~loc f =
    runs ctx expected Portable ~loc ~why:"it suspends the coroutine";
    let inner = Expected.fresh ctx in
    let (value : Typed.Expr.t) = f inner in
    let loc = value.loc in
    Ctx.add
      ctx
      ~loc
      (Mode.Var.at_least
         yield_mode
         Stage
         Portable
         (reason ~loc "it is yielded, when the coroutine is resumed"));
    Ctx.add_crossing ~ty ctx ~loc (fun crossing ->
      Mode.Var.at_most
        ~crossing
        inner.mode
        Locality
        Regional
        (reason ~loc "it is yielded, ending the resume's region"));
    Ctx.add_crossing ~ty ctx ~loc (fun crossing ->
      Mode.Var.submode
        ~crossing
        ~locality:Mode.Locality_map.release
        inner.mode
        yield_mode
        (reason ~loc "the coroutine yields it"));
    leaves
      ctx
      inner.mode
      ~ty
      ~loc
      ~why:"the coroutine yields it, for whoever resumes it to own";
    value
  ;;

  (* As a parameter: given by whoever resumes the coroutine, differing between
     resumes. *)
  let given ctx expected ~mode ~ty ~loc ~why =
    let value =
      stage_at_least
        ctx
        Portable
        ~loc
        ~why:(sprintf "%s, which may differ between resumes" why)
    in
    Ctx.add
      ctx
      ~loc
      (Mode.Var.submode
         ~locality:Mode.Locality_map.borrow
         mode
         value
         (reason ~loc why));
    joins ctx expected value ~ty ~loc ~why
  ;;

  let resumed ctx expected ~arg_mode ~ty ~loc =
    given
      ctx
      expected
      ~mode:arg_mode
      ~ty
      ~loc
      ~why:"it is what the coroutine is resumed with"
  ;;

  let param ctx ~arg_mode ~loc =
    let mode =
      stage_at_least
        ctx
        Portable
        ~loc
        ~why:"it is a coroutine's parameter, which may differ between resumes"
    in
    Ctx.add
      ctx
      ~loc
      (Mode.Var.submode
         ~locality:Mode.Locality_map.borrow
         arg_mode
         mode
         (reason ~loc "the first resume passes it"));
    mode
  ;;

  let child ctx expected ~loc f =
    runs ctx expected Portable ~loc ~why:"it runs a coroutine";
    evaluate ctx expected ~loc ~why:"it is run by [yield_from]" f
  ;;

  let through_pointer ctx pointer_mode ~loc =
    writable
      ctx
      pointer_mode
      ~loc
      ~why:"[yield_from] resumes the coroutine it points to, changing it"
  ;;

  let forwards ctx ~child_arg ~child_yield ~arg_mode ~yield_mode ~loc =
    Ctx.add
      ctx
      ~loc
      (Mode.Var.submode
         arg_mode
         child_arg
         (reason ~loc "[yield_from] resumes the child with it"));
    Ctx.add
      ctx
      ~loc
      (Mode.Var.submode
         child_yield
         yield_mode
         (reason ~loc "[yield_from] yields what the child yields"))
  ;;

  let live_across ctx ~mode ~ty ~name ~suspension =
    Ctx.add_crossing ~ty ctx ~loc:suspension (fun crossing ->
      Mode.Var.at_most
        ~crossing
        mode
        Locality
        Global
        (reason
           ~loc:suspension
           (sprintf "%s is live across this suspension of the coroutine" name)))
  ;;

  let child_arg ctx expected ~arg_mode ~ty ~loc f =
    let value, mode =
      evaluate ctx expected ~loc ~why:"[yield_from] passes it to the child" f
    in
    Ctx.add_crossing ~ty ctx ~loc (fun crossing ->
      Mode.Var.submode
        ~crossing
        mode
        arg_mode
        (reason ~loc "it is the first argument of the coroutine run"));
    value
  ;;

  let returned ctx expected ~ret_mode ~ty ~loc =
    given
      ctx
      expected
      ~mode:ret_mode
      ~ty
      ~loc
      ~why:"it is what the coroutine run by [yield_from] returns"
  ;;
end

let array_literal ctx expected ~loc ~elem_ty ~items =
  let res = Ctx.fresh ctx in
  let made_reason = reason ~loc "the array is made" in
  Mode.Error.ok_exn
    (Result.all_unit
       [ Mode.Var.at_least res Stage Nonportable made_reason
       ; Mode.Var.at_least res Provenance Gc made_reason
       ]);
  let items =
    List.map items ~f:(fun check ->
      let sub = Expected.fresh ctx in
      let (item : Typed.Expr.t) = check sub in
      evaluated ctx expected sub.mode ~loc ~why:"it is stored in an array";
      locality_at_most
        ~report_loc:loc
        ctx
        sub.mode
        ~ty:elem_ty
        Global
        ~loc:item.loc
        ~why:"it is stored in an array, which may outlive any region";
      fits
        ~ty:elem_ty
        ctx
        sub.mode
        (Modality.of_cell Mode_arg.gc)
        ~loc:item.loc
        ~why:"it is stored in an array, which holds only gc values";
      item)
  in
  let made = Alloc.pointer ctx expected ~loc ~kind:Array res in
  items, made
;;

let array_index ctx expected ~loc ~elem_ty ~arr ~idx =
  let arr, arr_mode = evaluate ctx expected ~loc ~why:"it is indexed" arr in
  let idx, (_ : Mode.Var.t) =
    evaluate ctx expected ~loc ~why:"it indexes an array" idx
  in
  let elem_mode =
    read
      ctx
      arr_mode
      (Modality.of_cell Mode_arg.gc)
      ~loc
      ~why:"it is read from an array"
  in
  joins ~ty:elem_ty ctx expected elem_mode ~loc ~why:"it is read from an array";
  arr, idx
;;

let array_index_set ctx expected ~loc ~arr ~idx ~elem_ty ~value =
  let arr, arr_mode =
    evaluate ctx expected ~loc ~why:"it is indexed for assignment" arr
  in
  writable ctx arr_mode ~loc ~why:"it is mutated";
  let idx, (_ : Mode.Var.t) =
    evaluate ctx expected ~loc ~why:"it indexes an array" idx
  in
  let sub = Expected.fresh ctx in
  let (value : Typed.Expr.t) = value sub in
  evaluated ctx expected sub.mode ~loc ~why:"it is stored in an array";
  runs ctx expected Nonportable ~loc ~why:"it mutates an array";
  locality_at_most
    ~report_loc:loc
    ctx
    sub.mode
    ~ty:elem_ty
    Global
    ~loc:value.loc
    ~why:"it is stored in an array, which may outlive any region";
  fits
    ~ty:elem_ty
    ctx
    sub.mode
    (Modality.of_cell Mode_arg.gc)
    ~loc:value.loc
    ~why:"it is stored in an array, which holds only gc values";
  arr, idx, value
;;

(* A capture of each frame in [crossed] is used at least as [owned] as its
   ownership there ([Frame_owns]). *)
let held_by_frames ctx (crossed : Env.Lock.t list) used ~capture ~ty ~name ~loc =
  List.iter crossed ~f:(fun (lock : Env.Lock.t) ->
    match lock.kind with
    | Frame owns ->
      let owns =
        Frame_owns.of_capture owns capture ~fresh:(fun () -> Ctx.fresh ctx)
      in
      Ctx.add_crossing ~ty ctx ~loc (fun crossing ->
        Mode.Var.submode_on
          ~crossing
          owns
          used
          Ownership
          (reason
             ~loc
             (sprintf
                "freeing the coroutine's frame frees %s, which it captures"
                name)))
    | Closure _ | Quote _ | Splice | Exclave | Region -> ())
;;

let use
  ?(embedding = fun add -> add ())
  ctx
  expected
  (entry : Env.Entry.t)
  ~locks
  ~by_symbol
  ~toplevel
  ~name
  ~loc
  =
  let reason what = reason ~loc (sprintf what name) in
  let held = (entry.held :> Mode.Var.t option) in
  let mode = (entry.mode :> Mode.Var.t) in
  let mutable_ = Option.is_some held in
  let by_symbol = by_symbol || (toplevel && mutable_) in
  let ty = entry.scheme in
  (* What a mutable's own mode is checked with: its cell crosses nothing. *)
  let own_ty = if mutable_ then None else Some ty in
  let crossed = Env.Entry.crossed entry ~locks in
  (* Toplevels are referred to by global symbol, never captured by closures,
     freed by [exclave_], or lifted into a quote's payload or static data. *)
  if not toplevel
  then
    List.iteri crossed ~f:(fun index lock ->
      let outside = List.drop crossed (index + 1) in
      let already_lifted = lifted outside in
      match lock.kind with
      | Splice | Region | Frame _ -> ()
      | Exclave when already_lifted -> ()
      | Exclave ->
        (* As seen where [exclave_] ends the region: what is local to it then is
           gone. *)
        let ended ?ty ?(locality = locality_map outside) value ~why =
          Ctx.add_crossing ?ty ctx ~loc (fun crossing ->
            let ended = Ctx.fresh ctx in
            Mode.Var.submode ~crossing ~locality value ended (reason why)
            |> Result.bind ~f:(fun () ->
              Mode.Var.at_most
                ended
                Locality
                Regional
                (Mode.Reason.create ~loc "the [exclave_] has ended its region")))
        in
        ended
          ~ty
          (Option.value held ~default:mode)
          ~why:"%s is used in an [exclave_]";
        (* A mutable's cell, if any closure captures it, lives in its region, so
           using it in [exclave_] requires the cell to outlive the region: if
           made in the region that ended, it moves to the heap and can only hold
           [global] pointers. *)
        if mutable_
        then
          ended
            ~locality:
              (Mode.Locality_map.compose
                 Mode.Locality_map.release
                 (locality_map outside))
            mode
            ~why:"%s is mutable, so using it in an [exclave_] uses its cell"
      | Closure closure when already_lifted ->
        (* Already lifted into a later stage as a [global const static]
           constant: only its access (e.g. a lifted [raw_ptr @ read_only]) flows
           into inner closures. *)
        Ctx.add_crossing ?ty:own_ty ctx ~loc (fun crossing ->
          Mode.Var.submode_on
            ~crossing
            mode
            closure
            Access
            (reason "%s is captured by a closure"))
      | Closure closure ->
        Ctx.add_crossing ?ty:own_ty ctx ~loc (fun crossing ->
          Mode.Var.submode
            ~crossing
            mode
            closure
            (reason "%s is captured by a closure"));
        Option.iter held ~f:(fun held ->
          Ctx.add_crossing ~ty ctx ~loc (fun crossing ->
            Mode.Var.submode
              ~crossing
              held
              closure
              (reason "%s holds it, and is captured by a closure")));
        (* A closure capturing itself is as portable as anything else it
           captures. *)
        if entry.defining && Mode.Var.id closure <> Mode.Var.id mode
        then
          Ctx.add
            ctx
            ~loc
            (Mode.Var.at_least
               closure
               Stage
               Nonportable
               (reason "%s is captured by a closure in its own definition"))
      | Quote code when already_lifted ->
        Ctx.add_crossing ?ty:own_ty ctx ~loc (fun crossing ->
          Mode.Var.submode_on
            ~crossing
            mode
            code
            Access
            (reason "%s is embedded in a quote"))
      | Quote code ->
        embedding (fun () ->
          Ctx.add_crossing ?ty:own_ty ctx ~loc (fun crossing ->
            Mode.Var.at_most
              ~crossing
              mode
              Stage
              Portable
              (reason "%s is used in a quote")));
        Ctx.add_crossing ?ty:own_ty ctx ~loc (fun crossing ->
          Mode.Var.submode
            ~crossing
            mode
            code
            (reason "%s is embedded in a quote")));
  let locality =
    if toplevel then Mode.Locality_map.id else locality_map crossed
  in
  (match entry.binder with
   | Local capture when (not toplevel) && not mutable_ ->
     held_by_frames ctx crossed (Expected.mode expected) ~capture ~ty ~name ~loc
   | Local _ | Toplevel _ -> ());
  let why = sprintf "%s is used" name in
  match held with
  | Some held ->
    runs ctx expected Nonportable ~loc ~why:(sprintf "%s is mutable" name);
    joins ctx expected held ~ty ~locality ~loc ~why
  | None when entry.defining ->
    runs
      ctx
      expected
      Nonportable
      ~loc
      ~why:(sprintf "%s is used in its own definition" name);
    joins
      ctx
      expected
      mode
      ~ty
      ~cross:(fun crossing ->
        { crossing with stage = Always; provenance = Always })
      ~locality
      ~loc
      ~why
  | None when by_symbol ->
    runs
      ctx
      expected
      Nonportable
      ~loc
      ~why:(sprintf "%s is read where the code runs" name);
    joins ctx expected mode ~ty ~locality ~loc ~why
  | None when (not toplevel) && lifted crossed ->
    (* A constant of the code: what it holds is portable, so deeply immutable,
       and copied into the code's static data, which can't refer outside the GC
       heap. Preserve access (e.g. a lifted [raw_ptr @ read_only]), as
       [Binding.lifted] does. *)
    Ctx.add_crossing ?ty:own_ty ctx ~loc (fun crossing ->
      Mode.Var.at_most
        ~crossing
        mode
        Provenance
        Gc
        (reason "%s is lifted into the code's static data"));
    joins
      ctx
      expected
      (constant ctx ~loc ~why:(sprintf "%s is lifted into the code" name))
      ~loc
      ~why;
    Ctx.add_crossing ~ty ctx ~loc (fun crossing ->
      Mode.Var.submode_on
        ~crossing
        mode
        expected.mode
        Access
        (reason "%s is lifted into the code"))
  | None ->
    joins ctx expected mode ~ty ~locality ~loc ~why;
    Option.iter entry.shape ~f:(fun shape ->
      Mode_shape.map shape ~whole:expected.mode ~component:(fun component ->
        let used = Ctx.fresh ctx in
        Ctx.add
          ctx
          ~loc
          (Mode.Var.submode ~locality component used (reason "%s is used"));
        used)
      |> Expected.gives expected)
;;

let finish_address
  ctx
  expected
  (entry : Env.Entry.t)
  ~locks
  ~pointer
  ~on_closure
  ~runs_why
  ~ty
  ~name
  ~loc
  =
  let reason what = reason ~loc (sprintf what name) in
  let crossed = Env.Entry.crossed entry ~locks in
  List.iteri crossed ~f:(fun index (lock : Env.Lock.t) ->
    match lock.kind with
    | Exclave ->
      let ended = Ctx.fresh ctx in
      Ctx.add
        ctx
        ~loc
        (Mode.Var.submode
           ~locality:(locality_map (List.drop crossed (index + 1)))
           pointer
           ended
           (reason "the address of %s is taken in an [exclave_]")
         |> Result.bind ~f:(fun () ->
           Mode.Var.at_most
             ended
             Locality
             Regional
             (Mode.Reason.create ~loc "the [exclave_] has ended its region")))
    | Closure closure -> on_closure closure
    (* A cell a coroutine captures stays its outside's: the frame doesn't free
       it. *)
    | Region | Quote _ | Splice | Frame _ -> ());
  runs ctx expected Nonportable ~loc ~why:runs_why;
  joins
    ctx
    expected
    pointer
    ~ty
    ~locality:(locality_map crossed)
    ~loc
    ~why:(sprintf "it is the address of %s" name)
;;

(* The pointer is at least as local as the cell, which may be in the region the
   variable is bound in. *)
let address
  ?access
  ctx
  expected
  (entry : Env.Entry.t)
  ~locks
  ~ty
  ~held_ty
  ~name
  ~loc
  =
  let reason what = reason ~loc (sprintf what name) in
  let cell = (entry.mode :> Mode.Var.t) in
  let is_read_only =
    match access with
    | Some Mode.Access.Read_only -> true
    | Some Writable | None -> false
  in
  Option.iter entry.held ~f:(fun held ->
    let held = (held : Binding.t :> Mode.Var.t) in
    let why =
      reason "the address of %s is taken, so it holds what a pointer's cell may"
    in
    Ctx.add_crossing ~ty:held_ty ctx ~loc (fun crossing ->
      Result.all_unit
        (Mode.Var.at_most ~crossing held Locality Global why
         :: Mode.Var.at_most ~crossing held Ownership Owned why
         ::
         (if is_read_only
          then []
          else [ Mode.Var.at_most ~crossing held Access Writable why ]))));
  let pointer = Ctx.fresh ctx in
  Ctx.add
    ctx
    ~loc
    (Result.all_unit
       ([ Mode.Var.submode cell pointer (reason "it is the address of %s")
        ; Mode.Var.at_least
            pointer
            Locality
            Local
            (reason "it is the address of %s, which may be in its region")
        ]
        @ Option.value_map access ~default:[] ~f:(fun access ->
          [ Mode.Var.at_least
              pointer
              Access
              access
              (reason "%s is sealed with its signature's access mode")
          ])));
  finish_address
    ctx
    expected
    entry
    ~locks
    ~pointer
    ~on_closure:(fun closure ->
      Ctx.add
        ctx
        ~loc
        (Mode.Var.submode cell closure (reason "%s is captured by a closure")))
    ~runs_why:(sprintf "%s is mutable" name)
    ~ty
    ~name
    ~loc
;;

let address_immutable
  ?sealed
  ctx
  expected
  (entry : Env.Entry.t)
  ~locks
  ~held_ty
  ~name
  ~loc
  make
  =
  let reason what = reason ~loc (sprintf what name) in
  let val_mode = (entry.mode :> Mode.Var.t) in
  let why_held =
    reason "the address of %s is taken, so it holds what a pointer's cell may"
  in
  let held_arg : Mode_arg.t =
    match sealed with
    | Some const ->
      Ctx.add_crossing ~ty:held_ty ctx ~loc (fun crossing ->
        Mode.Var.at_most ~crossing val_mode Locality Global why_held);
      Fixed const
    | None ->
      let held = Ctx.fresh ctx in
      Ctx.add_crossing ~ty:held_ty ctx ~loc (fun crossing ->
        Result.all_unit
          [ Mode.Var.at_most ~crossing val_mode Locality Global why_held
          ; Mode.Var.submode_on ~crossing val_mode held Stage why_held
          ; Mode.Var.submode_on ~crossing val_mode held Provenance why_held
          ]);
      Var held
  in
  let result, ty = make held_arg in
  let pointer = Ctx.fresh ctx in
  Ctx.add
    ctx
    ~loc
    (Result.all_unit
       [ Mode.Var.at_least
           pointer
           Stage
           Nonportable
           (reason "it is the address of %s")
       ; Mode.Var.at_least
           pointer
           Locality
           Local
           (reason "it is the address of %s, which may be in its region")
       ; Mode.Var.at_least
           pointer
           Provenance
           Gc
           (reason "it is the address of %s")
       ; Mode.Var.at_least pointer Access Read_only (reason "%s is not mutable")
       ]);
  finish_address
    ctx
    expected
    entry
    ~locks
    ~pointer
    ~on_closure:(fun closure ->
      let why_cap = reason "%s is captured by a closure" in
      Ctx.add
        ctx
        ~loc
        (Result.all_unit
           [ Mode.Var.at_least closure Stage Nonportable why_cap
           ; Mode.Var.at_least closure Locality Local why_cap
           ; Mode.Var.at_least closure Provenance Gc why_cap
           ]);
      Ctx.add_crossing ~ty:held_ty ctx ~loc (fun crossing ->
        Mode.Var.submode ~crossing val_mode closure why_cap))
    ~runs_why:(sprintf "the address of %s is taken" name)
    ~ty
    ~name
    ~loc;
  result
;;

(* The meet of two cells' modes, so that what fits it fits both, and what is
   read from either is read from it. *)
let meet_cells ctx (a : Mode_arg.t) (b : Mode_arg.t) ~loc =
  let reason = reason ~loc "its address is taken, so its cell holds the part" in
  let known (mode : Mode_arg.t) : Mode_arg.t =
    match Mode_arg.known mode with
    | Some const -> Fixed const
    | None -> mode
  in
  let meet (held : Mode_arg.t) (const : Mode_arg.Const.t) : Mode_arg.t =
    match held with
    | Fixed held ->
      Fixed
        { stage = Mode.Stage.meet held.stage const.stage
        ; provenance = Mode.Provenance.meet held.provenance const.provenance
        }
    | Var var ->
      let cell = Ctx.fresh ctx in
      Ctx.add
        ctx
        ~loc
        (Mode_arg.on_axes
           { f =
               (fun axis ~get ->
                 Result.all_unit
                   [ Mode.Var.submode_on cell var axis reason
                   ; Mode.Var.at_most cell axis (get const) reason
                   ; Mode.Var.submode_meet_on var axis (get const) cell reason
                   ])
           });
      Var cell
  in
  match known a, known b with
  | Fixed top, other when Mode_arg.Const.equal top Mode_arg.Const.top -> other
  | other, Fixed top when Mode_arg.Const.equal top Mode_arg.Const.top -> other
  | a, Fixed b | Fixed b, a -> meet a b
  | Var a, Var b ->
    let cell = Ctx.fresh ctx in
    Ctx.add
      ctx
      ~loc
      (Mode_arg.on_axes
         { f =
             (fun axis ~get:_ ->
               Result.all_unit
                 [ Mode.Var.submode_on cell a axis reason
                 ; Mode.Var.submode_on cell b axis reason
                 ; Mode.Var.submode_meets_on a b cell axis reason
                 ])
         });
    Var cell
;;

let path_modality ctx (modality : Modality.t) ~loc =
  List.fold
    modality
    ~init:(Mode_arg.Fixed Mode_arg.Const.top)
    ~f:(fun cell (step : Modality.Step.t) ->
      match step with
      | Meet const ->
        meet_cells ctx cell (Fixed (Mode_arg.Const.of_mode const)) ~loc
      | Param param -> meet_cells ctx cell param ~loc
      | Cell _ -> cell)
;;

let part_cell ctx ~held modality ~loc =
  meet_cells ctx held (path_modality ctx modality ~loc) ~loc
;;

let inner_quote_locks locks =
  Env.Lock.cancel_splices locks
  |> List.take_while ~f:(fun (lock : Env.Lock.t) ->
    match lock.kind with
    | Closure _ | Exclave | Region | Frame _ -> true
    | Quote _ | Splice -> false)
;;

let row_locks locks = lock_chain (inner_quote_locks locks)

let use_free ctx expected ~locks ~loc ~why =
  inner_quote_locks locks
  |> List.iter ~f:(fun (lock : Env.Lock.t) ->
    match lock.kind with
    | Closure closure ->
      Ctx.add
        ctx
        ~loc
        (Mode.Var.at_least closure Stage Nonportable (reason ~loc why))
    | Quote _ | Splice | Exclave | Region | Frame _ -> ());
  runs ctx expected Nonportable ~loc ~why
;;

let use_free_entry ctx (expected : Expected.t) ~entry_mode ~ty ~locks ~name ~loc
  =
  let chain = row_locks locks in
  List.iter chain ~f:(function
    | Closure closure ->
      Ctx.add
        ctx
        ~loc
        (Mode.Var.at_least
           closure
           Stage
           Nonportable
           (reason ~loc (sprintf "%s is a free variable of the quote" name)))
    | Region | Exclave -> ());
  Ctx.add_crossing ~ty ctx ~loc (fun crossing ->
    Mode.Lock_chain.apply
      ~ids:ctx.modes
      ~rank:ctx.rank
      ~crossing
      ~assign:false
      ~name
      ~loc
      chain
      ~outer:entry_mode
      ~inner:expected.mode)
;;

module Splice = struct
  let code ~code f = f (Expected.of_mode code)
  let captured = Expected.captured
  let entry = Expected.of_mode

  let provide_entry ctx ~entry ~value ~ty ~loc =
    joins
      ~ty
      ctx
      (Expected.of_mode entry)
      value
      ~loc
      ~why:"it is substituted into spliced code"
  ;;

  let uses_mutable ctx expected ~name ~loc =
    runs ctx expected Nonportable ~loc ~why:(sprintf "%s is mutable" name)
  ;;

  let value ctx (expected : Expected.t) ~code ~ty ~loc =
    joins ~ty ctx expected code ~loc ~why:"it is the value of the spliced code"
  ;;

  let substitution ctx expected ~loc f =
    let (sub : Typed.Expr.t), mode =
      evaluate ctx expected ~loc ~why:"it is substituted into spliced code" f
    in
    sub, Binding.of_mode mode
  ;;
end

let const ctx mode ~loc ~why =
  ctx.Ctx.holds ~loc (Mode.Var.at_most mode Stage Const (reason ~loc why))
;;

module Toplevel = struct
  type t =
    { expected : Expected.t
    ; value : Mode.Var.t
    ; binding : Binding.t
    ; held : Binding.t option
    }

  let create ctx ~is_function ~mut annot ~var ~name ~loc =
    let expected = Expected.fresh ctx in
    let value = if is_function then Ctx.fresh ctx else expected.mode in
    let binding, held =
      if mut
      then (
        let cell, held = Binding.mutable_ ctx ~value annot ~var ~name ~loc in
        (* A toplevel cell outlives every generalization: its readers relate to
           it rather than copying its bounds. *)
        List.iter [ cell; held ] ~f:(fun binding ->
          Mode.Var.lower_rank (binding :> Mode.Var.t) ~rank:0);
        cell, Some held)
      else if is_function
      then Binding.closure value, None
      else Binding.value ctx value annot ~var, None
    in
    { expected; value; binding; held }
  ;;

  let declared ctx ~mut annot ~var ~name ~loc =
    let expected = Expected.fresh ctx in
    let value = expected.mode in
    let declared =
      Binding.closure
        (annotated
           ~why:(sprintf "the signature gives %s mode %s" name)
           ctx
           (Some annot)
           ~var)
    in
    if mut
    then (
      let cell, (_ : Binding.t) =
        Binding.mutable_ ctx ~value None ~var ~name ~loc
      in
      List.iter [ cell; declared ] ~f:(fun binding ->
        Mode.Var.lower_rank (binding :> Mode.Var.t) ~rank:0);
      { expected; value; binding = cell; held = Some declared })
    else { expected; value; binding = declared; held = None }
  ;;

  let outlives ctx t ~ty ~name ~loc =
    List.iter
      (t.value
       :: (t.binding :> Mode.Var.t)
       :: (Option.to_list t.held :> Mode.Var.t list))
      ~f:(fun mode ->
        locality_at_most
          ~report_loc:loc
          ctx
          mode
          ~ty
          Global
          ~loc
          ~why:(sprintf "%s is a toplevel" name))
  ;;
end

let ptr_make ctx =
  let arg = Ctx.fresh ctx in
  let res = Ctx.fresh ctx in
  let held = Ctx.fresh ctx in
  let reason = Mode.Reason.create "Ptr.make holds it" in
  let made = Mode.Reason.create "Ptr.make allocates it at run time" in
  Result.all_unit
    [ Mode.Var.at_most arg Locality Global reason
    ; Mode.Var.at_most
        arg
        Access
        Writable
        (Mode.Reason.create
           "Ptr.make stores it in a cell, which holds only writable values")
    ; Mode.Var.at_most
        arg
        Ownership
        Owned
        (Mode.Reason.create
           "Ptr.make stores it in a cell, which holds only owned values")
    ; Mode.Var.submode_on arg held Provenance reason
    ; Mode.Var.submode_on arg held Stage reason
    ; Mode.Var.at_least res Stage Nonportable made
    ; Mode.Var.at_least res Provenance Gc made
    ]
  |> Result.iter_error ~f:(fun error ->
    raise_s [%message "Ptr.make" (error : Mode.Error.t)]);
  arg, res, Mode_arg.Var held
;;

let box_make ctx =
  let arg = Ctx.fresh ctx in
  let res = Ctx.fresh ctx in
  let reason = Mode.Reason.create "Box.make holds it" in
  let made = Mode.Reason.create "Box.make allocates it at run time" in
  Result.all_unit
    [ Mode.Var.submode arg res reason
    ; Mode.Var.at_least res Stage Portable made
    ; Mode.Var.at_least res Provenance Gc made
    ]
  |> Result.iter_error ~f:(fun error ->
    raise_s [%message "Box.make" (error : Mode.Error.t)]);
  arg, res
;;

let array_alloc_result ctx ~why =
  let res = Ctx.fresh ctx in
  let made = Mode.Reason.create why in
  Result.all_unit
    [ Mode.Var.at_least res Stage Nonportable made
    ; Mode.Var.at_least res Provenance Gc made
    ]
  |> Result.iter_error ~f:(fun error ->
    raise_s [%message "array_alloc_result" (error : Mode.Error.t)]);
  res
;;

let array_partial ctx ~held =
  let partial = Ctx.fresh ctx in
  let made =
    Mode.Reason.create "a partial application is allocated at run time"
  in
  let held_reason = Mode.Reason.create "a partial application holds it" in
  Result.all_unit
    (Mode.Var.at_least partial Stage Portable made
     :: Mode.Var.allocated partial made
     :: List.map held ~f:(fun mode -> Mode.Var.submode mode partial held_reason)
    )
  |> Result.iter_error ~f:(fun error ->
    raise_s [%message "array_partial" (error : Mode.Error.t)]);
  partial
;;

let array_local_arg ctx = Ctx.fresh ctx

let array_mutated_arg ctx =
  let arr = Ctx.fresh ctx in
  Mode.Var.at_most arr Access Writable (Mode.Reason.create "it is mutated")
  |> Result.iter_error ~f:(fun error ->
    raise_s [%message "array_mutated_arg" (error : Mode.Error.t)]);
  arr
;;

let local_side : Arrow_modes.Side.t =
  Fixed { Arrow_modes.default_const with locality = Local }
;;

let array_arg_side ~(access : Mode.Access.t) : Arrow_modes.Side.t =
  Fixed
    { Arrow_modes.default_const with
      locality = Local
    ; provenance = External
    ; access
    ; ownership = Borrowed
    }
;;

let global_side : Arrow_modes.Side.t = Fixed Arrow_modes.default_const

let array_local_arrow ~access ~res : Arrow_modes.t =
  { arg = array_arg_side ~access; res; curry = Arrow_modes.default_curry }
;;

let array_length _ctx = array_local_arrow ~access:Read_only ~res:global_side
let array_pop _ctx = array_local_arrow ~access:Writable ~res:global_side
let array_clear _ctx = array_local_arrow ~access:Writable ~res:global_side

(* [read_only] and [borrowed] are deep: what is read out of [arr] (or a copy of
   it) is as [read_only] and as [borrowed] as it. *)
let as_read_only_as res ~arr =
  let reason = Mode.Reason.create "it is read out of an array" in
  Result.all_unit
    [ Mode.Var.submode_on arr res Access reason
    ; Mode.Var.submode_on arr res Ownership reason
    ]
  |> Result.iter_error ~f:(fun error ->
    raise_s [%message "as_read_only_as" (error : Mode.Error.t)])
;;

let array_copy ctx =
  let arr = array_local_arg ctx in
  let res = array_alloc_result ctx ~why:"Array.copy allocates it at run time" in
  as_read_only_as res ~arr;
  { Arrow_modes.arg = Var arr
  ; res = Var res
  ; curry = Arrow_modes.default_curry
  }
;;

let array_get ctx =
  let arr = array_local_arg ctx in
  let partial = array_partial ctx ~held:[ arr ] in
  let elem = array_alloc_result ctx ~why:"an array's element is gc" in
  as_read_only_as elem ~arr;
  [ { Arrow_modes.arg = Var arr
    ; res = Var partial
    ; curry = Arrow_modes.default_curry
    }
  ; { arg = local_side; res = Var elem; curry = Arrow_modes.default_curry }
  ]
;;

let coroutine_resume ctx ~(modes : Coroutine_modes.t) =
  let frame = array_mutated_arg ctx in
  let partial = array_partial ctx ~held:[ frame ] in
  let step = Ctx.fresh ctx in
  let why = Mode.Reason.create "a step holds what the coroutine gives out" in
  List.iter [ modes.yield; modes.ret ] ~f:(fun side ->
    Mode.Var.submode
      (Arrow_modes.Side.to_var ctx.Ctx.modes ~rank:ctx.rank side)
      step
      why
    |> Result.iter_error ~f:(fun error ->
      raise_s [%message "coroutine_resume" (error : Mode.Error.t)]));
  ( { Arrow_modes.arg = Var frame
    ; res = Var partial
    ; curry = Arrow_modes.default_curry
    }
  , { Arrow_modes.arg = modes.arg
    ; res = Var step
    ; curry = Arrow_modes.default_curry
    } )
;;

let array_set ctx =
  let arr = array_mutated_arg ctx in
  let p1 = array_partial ctx ~held:[ arr ] in
  let p2 = array_partial ctx ~held:[ p1 ] in
  [ { Arrow_modes.arg = Var arr
    ; res = Var p1
    ; curry = Arrow_modes.default_curry
    }
  ; { arg = local_side; res = Var p2; curry = Arrow_modes.default_curry }
  ; { arg = global_side; res = global_side; curry = Arrow_modes.default_curry }
  ]
;;

let array_push ctx =
  let arr = array_mutated_arg ctx in
  let partial = array_partial ctx ~held:[ arr ] in
  [ { Arrow_modes.arg = Var arr
    ; res = Var partial
    ; curry = Arrow_modes.default_curry
    }
  ; { arg = global_side; res = global_side; curry = Arrow_modes.default_curry }
  ]
;;

let array_make ctx =
  let partial = array_partial ctx ~held:[] in
  let res = array_alloc_result ctx ~why:"Array.make allocates it at run time" in
  [ { Arrow_modes.arg = local_side
    ; res = Var partial
    ; curry = Arrow_modes.default_curry
    }
  ; { arg = global_side; res = Var res; curry = Arrow_modes.default_curry }
  ]
;;

let prim ctx ~args =
  let made =
    Mode.Reason.create "a partial application is allocated at run time"
  in
  let held = Mode.Reason.create "a partial application holds it" in
  let last = List.length args - 1 in
  let _, arrows =
    List.fold_mapi args ~init:([], None) ~f:(fun i (taken, prev) ty ->
      let arg = Ctx.fresh ctx in
      let taken = (arg, ty) :: taken in
      let res : Arrow_modes.Side.t =
        if i = last
        then Fixed Arrow_modes.default_const
        else (
          let res = Ctx.fresh ctx in
          Result.all_unit
            (Mode.Var.at_least res Stage Portable made
             :: Mode.Var.allocated res made
             :: (Option.to_list
                   (Option.map prev ~f:(fun prev ->
                      Mode.Var.submode prev res held))
                 @ List.map taken ~f:(fun (arg, ty) ->
                   Mode.Var.submode ~crossing:(ctx.crossing ty) arg res held)))
          |> Result.iter_error ~f:(fun error ->
            raise_s [%message "prim" (error : Mode.Error.t)]);
          Var res)
      in
      let prev =
        match res with
        | Var res -> Some res
        | Fixed _ | Var_at _ -> None
      in
      ( (taken, prev)
      , ({ arg = Var arg; res; curry = Arrow_modes.default_curry }
         : Arrow_modes.t) ))
  in
  arrows
;;

let assume_global ctx =
  let arg = Ctx.fresh ctx in
  let res = Ctx.fresh ctx in
  let keeps axis =
    Mode.Var.submode_on
      arg
      res
      axis
      (Mode.Reason.create "Unsafe.assume_global keeps it")
  in
  List.map Mode.Axis.Any.all ~f:(fun (T axis) ->
    match axis with
    | Stage -> keeps Stage
    | Provenance -> keeps Provenance
    | Access -> keeps Access
    | Ownership -> keeps Ownership
    | Locality ->
      Result.all_unit
        [ Mode.Var.at_least
            arg
            Locality
            Local
            (Mode.Reason.create "Unsafe.assume_global takes it")
        ; Mode.Var.at_most
            res
            Locality
            Global
            (Mode.Reason.create "Unsafe.assume_global assumes it")
        ])
  |> Result.all_unit
  |> Result.iter_error ~f:(fun error ->
    raise_s [%message "Unsafe.assume_global" (error : Mode.Error.t)]);
  arg, res
;;

let assume_owned ctx =
  let arg = Ctx.fresh ctx in
  let res = Ctx.fresh ctx in
  let keeps axis =
    Mode.Var.submode_on
      arg
      res
      axis
      (Mode.Reason.create "Unsafe.assume_owned keeps it")
  in
  List.map Mode.Axis.Any.all ~f:(fun (T axis) ->
    match axis with
    | Stage -> keeps Stage
    | Provenance -> keeps Provenance
    | Access -> keeps Access
    | Locality -> keeps Locality
    | Ownership ->
      Result.all_unit
        [ Mode.Var.at_least
            arg
            Ownership
            Borrowed
            (Mode.Reason.create "Unsafe.assume_owned takes it")
        ; Mode.Var.at_most
            res
            Ownership
            Owned
            (Mode.Reason.create "Unsafe.assume_owned assumes it")
        ])
  |> Result.all_unit
  |> Result.iter_error ~f:(fun error ->
    raise_s [%message "Unsafe.assume_owned" (error : Mode.Error.t)]);
  arg, res
;;

let transmute ctx =
  let arg = Ctx.fresh ctx in
  let res = Ctx.fresh ctx in
  Mode.Var.submode arg res (Mode.Reason.create "Unsafe.transmute keeps it")
  |> Result.iter_error ~f:(fun error ->
    raise_s [%message "Unsafe.transmute" (error : Mode.Error.t)]);
  arg, res
;;

let opaque_identity ctx =
  let arg = Ctx.fresh ctx in
  let res = Ctx.fresh ctx in
  Mode.Var.submode arg res (Mode.Reason.create "Sys.opaque_identity returns it")
  |> Result.iter_error ~f:(fun error ->
    raise_s [%message "Sys.opaque_identity" (error : Mode.Error.t)]);
  arg, res
;;

let default_mode_arg var (position : Mode_arg_position.t option) ~name =
  if not (Mode.Var.is_generic var)
  then (
    let fix (type a) (axis : a Mode.Axis.t) ~(default : a) reason =
      let module C = (val Mode.Axis.chain axis) in
      let lower = Mode.Const.get (Mode.Var.lower var) axis
      and upper = Mode.Const.get (Mode.Var.upper var) axis in
      let held =
        match position with
        | Some Mode_arg_position.Covariant -> lower
        | Some Contravariant -> upper
        | Some Held | None ->
          if C.le default upper then C.join lower default else lower
      in
      let%bind.Result () = Mode.Var.at_least var axis held reason in
      Mode.Var.at_most var axis held reason
    in
    let default = Mode_arg.Const.default in
    let reason =
      Mode.Reason.create
        (match position with
         | Some Held | None ->
           sprintf
             "%s is not generalized, so what its cells hold is fixed by its \
              definition (nonportable gc by default)"
             (Canonical_name.to_string name)
         | Some (Covariant | Contravariant) ->
           sprintf
             "%s is not generalized, so its type's mode arguments are fixed by \
              its definition"
             (Canonical_name.to_string name))
    in
    (let%bind.Result () = fix Stage ~default:default.stage reason in
     fix Provenance ~default:default.provenance reason)
    |> Mode.Error.ok_exn)
;;

let placement (site : Site.t) : Typed.Allocation.Placement.t =
  match site.position, (Mode.Var.upper site.mode).locality with
  | Here, Local -> Region
  | (Exclaved | Caller), Local -> Caller_region
  | (Here | Exclaved | Caller), Regional | _, Global -> Heap
;;

module Package = struct
  let use_pkg ?embedding ctx expected ~pkg_entry ~locks ~name ~loc =
    let pkg_at = Expected.fresh ctx in
    use
      ?embedding
      ctx
      pkg_at
      pkg_entry
      ~locks
      ~by_symbol:false
      ~toplevel:false
      ~name
      ~loc;
    evaluated ctx expected pkg_at.mode ~loc ~why:(sprintf "%s is accessed" name);
    pkg_at.mode
  ;;

  let pack_val
    ctx
    expected
    ~pkg_mode
    ~ty
    ~stage
    ~provenance
    ~access
    ~name
    ~loc
    f
    =
    let slot_at = Expected.fresh ctx in
    let res = f slot_at in
    evaluated
      ctx
      expected
      slot_at.mode
      ~loc
      ~why:(sprintf "%s is stored in the module package" name);
    let why_sig =
      reason
        ~loc
        (sprintf "the package signature requires %s to fit its modality" name)
    in
    let why_pkg =
      reason ~loc (sprintf "%s is stored in the module package" name)
    in
    Ctx.add_crossing ~ty ctx ~loc (fun crossing ->
      Result.all_unit
        [ Mode.Var.at_most ~crossing slot_at.mode Stage stage why_sig
        ; Mode.Var.at_most ~crossing slot_at.mode Provenance provenance why_sig
        ; Mode.Var.at_most ~crossing slot_at.mode Access access why_sig
        ; Mode.Var.submode ~crossing slot_at.mode pkg_mode why_pkg
        ]);
    res
  ;;

  let check_val_modality ctx ~ty ~stage ~provenance ~access ~name ~loc f =
    let val_at = Expected.fresh ctx in
    let res = f val_at in
    let why_sig =
      reason ~loc (sprintf "the signature requires %s to fit its modality" name)
    in
    Ctx.add_crossing ~ty ctx ~loc (fun crossing ->
      Result.all_unit
        [ Mode.Var.at_most ~crossing val_at.mode Stage stage why_sig
        ; Mode.Var.at_most ~crossing val_at.mode Provenance provenance why_sig
        ; Mode.Var.at_most ~crossing val_at.mode Access access why_sig
        ]);
    res
  ;;

  let check_mut_modality ctx ~held ~ty ~stage ~provenance ~access ~name ~loc =
    let why_sig =
      reason
        ~loc
        (sprintf "the signature requires mutable %s to fit its modality" name)
    in
    let why_write =
      reason
        ~loc
        (sprintf
           "the signature lets mutable %s be assigned values of its mode"
           name)
    in
    let sig_var =
      match (access : Mode.Access.t) with
      | Writable ->
        let v = Ctx.fresh ctx in
        Mode.Error.ok_exn
          (Result.all_unit
             [ Mode.Var.at_least v Stage stage why_write
             ; Mode.Var.at_least v Provenance provenance why_write
             ]);
        Some v
      | Read_only -> None
    in
    (* Access on a mutable cell governs whether the cell itself may be written
       to, so it must NOT cross even for immediate types like [int]. *)
    Ctx.add ctx ~loc (Mode.Var.at_most held Access access why_sig);
    Ctx.add_crossing ~ty ctx ~loc (fun crossing ->
      let write_checks =
        match sig_var with
        | Some v -> [ Mode.Var.submode ~crossing v held why_write ]
        | None -> []
      in
      Result.all_unit
        ([ Mode.Var.at_most ~crossing held Stage stage why_sig
         ; Mode.Var.at_most ~crossing held Provenance provenance why_sig
         ]
         @ write_checks))
  ;;

  let seal_val_use ctx expected ~ty ~stage ~provenance ~access ~name ~loc f =
    let inner_at = Expected.fresh ctx in
    let res = f inner_at in
    evaluated ctx expected inner_at.mode ~loc ~why:(sprintf "%s is used" name);
    let sealed_mode = Ctx.fresh ctx in
    let why =
      reason ~loc (sprintf "%s is sealed with its signature's mode" name)
    in
    Ctx.add
      ctx
      ~loc
      (Result.all_unit
         [ Mode.Var.at_least sealed_mode Stage stage why
         ; Mode.Var.at_least sealed_mode Provenance provenance why
         ; Mode.Var.at_least sealed_mode Access access why
         ; Mode.Var.submode_on inner_at.mode sealed_mode Locality why
         ]);
    joins ctx expected sealed_mode ~ty ~loc ~why:(sprintf "%s is used" name);
    res
  ;;

  let pack_mut_pkg_mode ctx ~pkg_mode ~name ~loc =
    let why_pkg =
      reason ~loc (sprintf "mutable %s is stored in the module package" name)
    in
    Ctx.add
      ctx
      ~loc
      (Result.all_unit
         [ Mode.Var.at_least pkg_mode Stage Nonportable why_pkg
         ; Mode.Var.at_least pkg_mode Provenance Gc why_pkg
         ])
  ;;

  let pack_mut
    ?cell_mode
    ctx
    ~pkg_mode
    ~held
    ~ty
    ~stage
    ~provenance
    ~access
    ~name
    ~loc
    =
    let why_pkg =
      reason ~loc (sprintf "mutable %s is stored in the module package" name)
    in
    pack_mut_pkg_mode ctx ~pkg_mode ~name ~loc;
    check_mut_modality ctx ~held ~ty ~stage ~provenance ~access ~name ~loc;
    Ctx.add_crossing ~ty ctx ~loc (fun crossing ->
      Mode.Var.at_most ~crossing held Locality Global why_pkg);
    Option.iter cell_mode ~f:(fun cell ->
      Ctx.add ctx ~loc (Mode.Var.submode cell pkg_mode why_pkg))
  ;;

  let pack_local_mut
    ctx
    expected
    ~pkg_mode
    ~(entry : Env.Entry.t)
    ~held
    ~locks
    ~ty
    ~stage
    ~provenance
    ~access
    ~name
    ~loc
    =
    let why_pkg =
      reason ~loc (sprintf "mutable %s is stored in the module package" name)
    in
    let (), _ =
      evaluate
        ctx
        expected
        ~loc
        ~why:(sprintf "mutable %s is packed into a module package" name)
        (fun cell_at ->
           use
             ctx
             cell_at
             entry
             ~locks
             ~by_symbol:false
             ~toplevel:false
             ~name
             ~loc)
    in
    let cell = (entry.mode :> Mode.Var.t) in
    let crossed = Env.Entry.crossed entry ~locks in
    let cell_at_pack = Ctx.fresh ctx in
    Ctx.add
      ctx
      ~loc
      (Mode.Var.submode
         ~locality:(locality_map crossed)
         cell
         cell_at_pack
         why_pkg);
    List.iteri crossed ~f:(fun index (lock : Env.Lock.t) ->
      match lock.kind with
      | Exclave ->
        let ended = Ctx.fresh ctx in
        Ctx.add
          ctx
          ~loc
          (Mode.Var.submode
             ~locality:(locality_map (List.drop crossed (index + 1)))
             cell
             ended
             (reason
                ~loc
                (sprintf
                   "mutable %s is packed into a package in an [exclave_]"
                   name))
           |> Result.bind ~f:(fun () ->
             Mode.Var.at_most
               ended
               Locality
               Regional
               (Mode.Reason.create ~loc "the [exclave_] has ended its region"))
          )
      | Closure _ | Region | Quote _ | Splice | Frame _ -> ());
    pack_mut
      ~cell_mode:cell_at_pack
      ctx
      ~pkg_mode
      ~held
      ~ty
      ~stage
      ~provenance
      ~access
      ~name
      ~loc
  ;;

  let get_of_mode
    ctx
    expected
    ~pkg_mode
    ~ty
    ~stage
    ~provenance
    ~access
    ~name
    ~loc
    =
    let read_mode = Ctx.fresh ctx in
    let why = reason ~loc (sprintf "%s is read from the module package" name) in
    Ctx.add
      ctx
      ~loc
      (Result.all_unit
         [ Mode.Var.at_least read_mode Stage stage why
         ; Mode.Var.at_least read_mode Provenance provenance why
         ; Mode.Var.at_least read_mode Access access why
         ; Mode.Var.submode_on pkg_mode read_mode Locality why
         ; Mode.Var.submode_on pkg_mode read_mode Access why
         ]);
    joins ctx expected read_mode ~ty ~loc ~why:(sprintf "%s is used" name)
  ;;

  let get
    ?embedding
    ctx
    expected
    ~pkg_entry
    ~locks
    ~ty
    ~stage
    ~provenance
    ~access
    ~name
    ~loc
    =
    let pkg_mode =
      use_pkg ?embedding ctx expected ~pkg_entry ~locks ~name ~loc
    in
    get_of_mode ctx expected ~pkg_mode ~ty ~stage ~provenance ~access ~name ~loc
  ;;

  let get_mut_of_mode
    ctx
    expected
    ~pkg_mode
    ~ty
    ~stage
    ~provenance
    ~access
    ~name
    ~loc
    =
    runs ctx expected Nonportable ~loc ~why:(sprintf "%s is mutable" name);
    let read_mode = Ctx.fresh ctx in
    let why =
      reason ~loc (sprintf "%s is read from the mutable package slot" name)
    in
    Ctx.add
      ctx
      ~loc
      (Result.all_unit
         [ Mode.Var.at_least read_mode Stage stage why
         ; Mode.Var.at_least read_mode Provenance provenance why
         ; Mode.Var.at_least read_mode Access access why
         ; Mode.Var.submode_on pkg_mode read_mode Access why
         ]);
    joins ctx expected read_mode ~ty ~loc ~why:(sprintf "%s is used" name)
  ;;

  let get_mut
    ?embedding
    ctx
    expected
    ~pkg_entry
    ~locks
    ~ty
    ~stage
    ~provenance
    ~access
    ~name
    ~loc
    =
    let pkg_mode =
      use_pkg ?embedding ctx expected ~pkg_entry ~locks ~name ~loc
    in
    get_mut_of_mode
      ctx
      expected
      ~pkg_mode
      ~ty
      ~stage
      ~provenance
      ~access
      ~name
      ~loc
  ;;

  let set_mut_of_mode
    ctx
    expected
    ~pkg_mode
    ~ty
    ~stage
    ~provenance
    ~access
    ~name
    ~loc
    f
    =
    runs ctx expected Nonportable ~loc ~why:(sprintf "%s is assigned" name);
    writable
      ctx
      pkg_mode
      ~loc
      ~why:
        (sprintf "%s is assigned, so its module package must be writable" name);
    let slot_access = Ctx.fresh ctx in
    let why_ro =
      reason ~loc (sprintf "%s is declared read_only in its signature" name)
    in
    Ctx.add
      ctx
      ~loc
      (Result.bind
         (Mode.Var.at_least slot_access Access access why_ro)
         ~f:(fun () ->
           Mode.Var.at_most
             slot_access
             Access
             Writable
             (reason
                ~loc
                (sprintf "%s is assigned, so it must be writable" name))));
    let val_at = Expected.fresh ctx in
    let res = f val_at in
    evaluated
      ctx
      expected
      val_at.mode
      ~loc
      ~why:(sprintf "it is assigned to %s" name);
    let why_val =
      reason ~loc (sprintf "it is assigned to mutable package field %s" name)
    in
    Ctx.add_crossing ~ty ctx ~loc (fun crossing ->
      Result.all_unit
        [ Mode.Var.at_most
            ~crossing
            val_at.mode
            Locality
            Global
            (reason
               ~loc
               (sprintf
                  "it is assigned to %s, which may outlive the current region"
                  name))
        ; Mode.Var.at_most ~crossing val_at.mode Stage stage why_val
        ; Mode.Var.at_most ~crossing val_at.mode Provenance provenance why_val
        ; Mode.Var.at_most ~crossing val_at.mode Access Writable why_val
        ]);
    res
  ;;

  let set_mut
    ?embedding
    ctx
    expected
    ~pkg_entry
    ~locks
    ~ty
    ~stage
    ~provenance
    ~access
    ~name
    ~loc
    f
    =
    let pkg_mode =
      use_pkg ?embedding ctx expected ~pkg_entry ~locks ~name ~loc
    in
    set_mut_of_mode
      ctx
      expected
      ~pkg_mode
      ~ty
      ~stage
      ~provenance
      ~access
      ~name
      ~loc
      f
  ;;

  let addr_of_mode
    ctx
    expected
    ~pkg_mode
    ~slot_is_mut
    ~content_ty
    ~ptr_ty
    ~name
    ~loc
    =
    if slot_is_mut
    then
      runs
        ctx
        expected
        Nonportable
        ~loc
        ~why:(sprintf "the address of %s is taken" name);
    let ptr_mode = Ctx.fresh ctx in
    let why =
      reason ~loc (sprintf "it is the address of package field %s" name)
    in
    Ctx.add
      ctx
      ~loc
      (Result.all_unit
         ([ Mode.Var.submode pkg_mode ptr_mode why
          ; Mode.Var.at_least ptr_mode Access Read_only why
          ]
          @
          if slot_is_mut
          then
            [ Mode.Var.at_least ptr_mode Stage Nonportable why
            ; Mode.Var.at_least ptr_mode Provenance Gc why
            ]
          else []));
    if not slot_is_mut
    then
      Ctx.add_crossing ~ty:content_ty ctx ~loc (fun crossing ->
        Mode.Var.at_most
          ~crossing
          pkg_mode
          Locality
          Global
          (reason
             ~loc
             (sprintf
                "the address of immutable package field %s yields a pointer \
                 whose cell is global"
                name)));
    joins
      ctx
      expected
      ptr_mode
      ~ty:ptr_ty
      ~loc
      ~why:(sprintf "it is the address of %s" name)
  ;;

  let addr
    ?embedding
    ctx
    expected
    ~pkg_entry
    ~locks
    ~slot_is_mut
    ~content_ty
    ~ptr_ty
    ~name
    ~loc
    =
    let pkg_mode =
      use_pkg ?embedding ctx expected ~pkg_entry ~locks ~name ~loc
    in
    addr_of_mode
      ctx
      expected
      ~pkg_mode
      ~slot_is_mut
      ~content_ty
      ~ptr_ty
      ~name
      ~loc
  ;;

  let addr_mut_of_mode ctx expected ~pkg_mode ~ptr_ty ~access ~name ~loc =
    runs
      ctx
      expected
      Nonportable
      ~loc
      ~why:(sprintf "the address of %s is taken" name);
    let ptr_mode = Ctx.fresh ctx in
    let why =
      reason ~loc (sprintf "it is the address of mutable package field %s" name)
    in
    Ctx.add
      ctx
      ~loc
      (Result.all_unit
         [ Mode.Var.submode pkg_mode ptr_mode why
         ; Mode.Var.at_least ptr_mode Stage Nonportable why
         ; Mode.Var.at_least ptr_mode Provenance Gc why
         ; Mode.Var.at_least ptr_mode Access access why
         ]);
    joins
      ctx
      expected
      ptr_mode
      ~ty:ptr_ty
      ~loc
      ~why:(sprintf "it is the address of %s" name)
  ;;

  let addr_mut
    ?embedding
    ctx
    expected
    ~pkg_entry
    ~locks
    ~ptr_ty
    ~access
    ~name
    ~loc
    =
    let pkg_mode =
      use_pkg ?embedding ctx expected ~pkg_entry ~locks ~name ~loc
    in
    addr_mut_of_mode ctx expected ~pkg_mode ~ptr_ty ~access ~name ~loc
  ;;
end
