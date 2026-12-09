open! Import
module Type_mode_arg = Mode_arg

module Mode_side = struct
  type t =
    | Fixed of Mode.Const.t
    | Var of int
    | Var_at of int * Mode.Locality.t
  [@@deriving compare, equal, sexp_of]
end

module Mode_arg = struct
  type t =
    | Fixed of Mode.Stage.t * Mode.Provenance.t
    | Var of int
  [@@deriving compare, equal, sexp_of]
end

module Arg = struct
  type t =
    | Ty of int
    | Row of int
    | Mode of Mode_arg.t
  [@@deriving compare, equal, sexp_of]
end

module Entry = struct
  module T = struct
    type t =
      | Con of Canonical_name.t * Arg.t list
      | Arrow of
          { arg : int
          ; res : int
          ; arg_mode : Mode_side.t
          ; res_mode : Mode_side.t
          ; curry : Mode_side.t
          }
      | Tuple of int list
      | Code of
          { inner : int
          ; context : int
          ; mode : Mode_side.t
          }
      | Record of int
      | Variant of int
      | Ty_var of int
      | Row_empty
      | Row_extend of
          { label : string
          ; presence : int
          ; assigned : int
          ; modes : (Mode_side.t * Mode_side.t) option
          ; ty : int
          ; rest : int
          }
      | Row_var of int
      | Present
      | Absent
      | Presence_var of int
    [@@deriving compare, equal, sexp_of]
  end

  include T
  include Comparator.Make (T)
end

type t = { entries : Entry.t array } [@@deriving equal, sexp_of]

let entries t = t.entries

module Builder = struct
  module Numbering = struct
    type t =
      { numbers : int Int.Table.t
      ; mutable next : int
      }

    let create () = { numbers = Int.Table.create (); next = 0 }

    let number t id =
      Hashtbl.find_or_add t.numbers id ~default:(fun () ->
        let n = t.next in
        t.next <- n + 1;
        n)
    ;;
  end

  type t =
    { entries : Entry.t option Queue.t
    ; mutable consed : (Entry.t, int, Entry.comparator_witness) Map.t
    ; records : int Int.Table.t (** By id, as unification identifies them. *)
    ; following : Int.Hash_set.t (** Linked variables being written. *)
    ; ty_vars : Numbering.t
    ; row_vars : Numbering.t
    ; presence_vars : Numbering.t
    ; mode_vars : Numbering.t
    ; modes : Mode.Var.t Queue.t (** By number. *)
    }

  let create () =
    { entries = Queue.create ()
    ; consed = Map.empty (module Entry)
    ; records = Int.Table.create ()
    ; following = Int.Hash_set.create ()
    ; ty_vars = Numbering.create ()
    ; row_vars = Numbering.create ()
    ; presence_vars = Numbering.create ()
    ; mode_vars = Numbering.create ()
    ; modes = Queue.create ()
    }
  ;;

  let add t entry =
    match Map.find t.consed entry with
    | Some index -> index
    | None ->
      let index = Queue.length t.entries in
      Queue.enqueue t.entries (Some entry);
      t.consed <- Map.set t.consed ~key:entry ~data:index;
      index
  ;;

  let mode_var t var =
    let before = t.mode_vars.next in
    let n = Numbering.number t.mode_vars (Mode.Var.id var) in
    if n = before then Queue.enqueue t.modes var;
    n
  ;;

  let side t : Arrow_modes.Side.t -> Mode_side.t = function
    | Fixed const -> Fixed const
    | Var var -> Var (mode_var t var)
    | Var_at { var; locality; why = _ } -> Var_at (mode_var t var, locality)
  ;;

  let mode_arg t : Type_mode_arg.t -> Mode_arg.t = function
    | Fixed { stage; provenance } -> Fixed (stage, provenance)
    | Var var -> Var (mode_var t var)
  ;;

  let following t (var : _ Type.Var.t) target ~f =
    if Hash_set.mem t.following var.id
    then Or_error.error_s [%message "Type_table: a cyclic type"]
    else (
      Hash_set.add t.following var.id;
      let result = f target in
      Hash_set.remove t.following var.id;
      result)
  ;;

  let rec ty t (ty' : Type.ty) : int Or_error.t =
    let open Or_error.Let_syntax in
    match ty' with
    | TVar ({ state = Link target; _ } as var) ->
      following t var target ~f:(ty t)
    | TVar ({ state = Unbound _ | Generic; _ } as var) ->
      Ok (add t (Ty_var (Numbering.number t.ty_vars var.id)))
    | TCon (name, args) ->
      let%map args = List.map args ~f:(arg t) |> Or_error.all in
      add t (Con (name, args))
    | TArrow (a, r, modes) ->
      let%bind arg = ty t a in
      let%map res = ty t r in
      add
        t
        (Arrow
           { arg
           ; res
           ; arg_mode = side t modes.arg
           ; res_mode = side t modes.res
           ; curry = side t modes.curry
           })
    | TTuple tys ->
      let%map tys = List.map tys ~f:(ty t) |> Or_error.all in
      add t (Tuple tys)
    | TCode { inner; context; mode } ->
      let%bind inner = ty t inner in
      let%map context = row t context in
      add t (Code { inner; context; mode = side t mode })
    | TRecord { id; row = r } ->
      record t id r ~make:(fun row -> Entry.Record row)
    | TVariant { id; row = r } ->
      record t id r ~make:(fun row -> Entry.Variant row)

  and record t id r ~make =
    match Hashtbl.find t.records id with
    | Some index -> Ok index
    | None ->
      let index = Queue.length t.entries in
      Queue.enqueue t.entries None;
      Hashtbl.set t.records ~key:id ~data:index;
      let%map.Or_error row = row t r in
      Queue.set t.entries index (Some (make row));
      index

  and row t (row' : Type.row) : int Or_error.t =
    let open Or_error.Let_syntax in
    match row' with
    | REmpty -> Ok (add t Row_empty)
    | RVar ({ state = Link target; _ } as var) ->
      following t var target ~f:(row t)
    | RVar ({ state = Unbound _ | Generic; _ } as var) ->
      Ok (add t (Row_var (Numbering.number t.row_vars var.id)))
    | RExtend (label, presence', assigned', modes, ty', rest) ->
      let%bind assigned = presence t assigned' in
      let%bind presence = presence t presence' in
      let%bind ty = ty t ty' in
      let%map rest = row t rest in
      let modes =
        Option.map modes ~f:(fun ({ read; write } : Entry_modes.t) ->
          side t read, side t write)
      in
      add t (Row_extend { label; presence; assigned; modes; ty; rest })

  and presence t (presence' : Type.presence) : int Or_error.t =
    match presence' with
    | Present -> Ok (add t Present)
    | Absent -> Ok (add t Absent)
    | PVar ({ state = Link target; _ } as var) ->
      following t var target ~f:(presence t)
    | PVar ({ state = Unbound _ | Generic; _ } as var) ->
      Ok (add t (Presence_var (Numbering.number t.presence_vars var.id)))

  and arg t : Type.arg -> Arg.t Or_error.t = function
    | ATy ty' -> Or_error.map (ty t ty') ~f:(fun i -> Arg.Ty i)
    | ARow row' -> Or_error.map (row t row') ~f:(fun i -> Arg.Row i)
    | AMode mode -> Ok (Mode (mode_arg t mode))
  ;;

  let finish t ~fix =
    let modes = Queue.to_array t.modes in
    let fixed = fix (Array.to_list modes) in
    let point n = Map.find fixed (Mode.Var.id modes.(n)) in
    let side : Mode_side.t -> Mode_side.t = function
      | Fixed _ as side -> side
      | Var n as side ->
        (match point n with
         | Some const -> Fixed const
         | None -> side)
      | Var_at (n, locality) as side ->
        (match point n with
         | Some const -> Fixed { const with locality }
         | None -> side)
    in
    let mode_arg : Mode_arg.t -> Mode_arg.t = function
      | Fixed _ as arg -> arg
      | Var n as arg ->
        (match point n with
         | Some { stage; provenance; _ } -> Fixed (stage, provenance)
         | None -> arg)
    in
    let entry : Entry.t -> Entry.t = function
      | Con (name, args) ->
        Con
          ( name
          , List.map args ~f:(function
              | Mode arg -> Arg.Mode (mode_arg arg)
              | (Ty _ | Row _) as arg -> arg) )
      | Arrow { arg; res; arg_mode; res_mode; curry } ->
        Arrow
          { arg
          ; res
          ; arg_mode = side arg_mode
          ; res_mode = side res_mode
          ; curry = side curry
          }
      | Code { inner; context; mode } ->
        Code { inner; context; mode = side mode }
      | Row_extend { label; presence; assigned; modes; ty; rest } ->
        Row_extend
          { label
          ; presence
          ; assigned
          ; modes =
              Option.map modes ~f:(fun (read, write) -> side read, side write)
          ; ty
          ; rest
          }
      | ( Tuple _
        | Record _
        | Variant _
        | Ty_var _
        | Row_empty
        | Row_var _
        | Present
        | Absent
        | Presence_var _ ) as entry -> entry
    in
    { entries =
        Queue.to_array t.entries
        |> Array.map ~f:(fun e -> entry (Option.value_exn e))
    }
  ;;
end

module Materialiser = struct
  module Made = struct
    type t =
      | Ty of Type.ty
      | Row of Type.row
      | Presence of Type.presence
  end

  type table = t

  type t =
    { table : table
    ; fresh : Fresh.t
    ; made : Made.t Int.Table.t
    ; making : Int.Hash_set.t
    ; ty_vars : Type.ty Int.Table.t
    ; row_vars : Type.row Int.Table.t
    ; presence_vars : Type.presence Int.Table.t
    ; mode_vars : Mode.Var.t Int.Table.t
    }

  let create table fresh =
    { table
    ; fresh
    ; made = Int.Table.create ()
    ; making = Int.Hash_set.create ()
    ; ty_vars = Int.Table.create ()
    ; row_vars = Int.Table.create ()
    ; presence_vars = Int.Table.create ()
    ; mode_vars = Int.Table.create ()
    }
  ;;

  let why = Mode.Reason.create "the code's recorded type"

  let mode_var t n ~rank =
    Hashtbl.find_or_add t.mode_vars n ~default:(fun () ->
      Mode.Var.create (Fresh.modes t.fresh) ~rank)
  ;;

  let side t ~rank : Mode_side.t -> Arrow_modes.Side.t = function
    | Fixed const -> Fixed const
    | Var n -> Var (mode_var t n ~rank)
    | Var_at (n, locality) -> Var_at { var = mode_var t n ~rank; locality; why }
  ;;

  let wrong_kind index ~expected =
    Or_error.error_s
      [%message "Type_table: an entry of another kind" (index : int) expected]
  ;;

  (* Entry [index], made by [make] once. Only records and variants may be
     reached again while they are made. *)
  let memo t index ~make =
    match Hashtbl.find t.made index with
    | Some made -> Ok made
    | None ->
      if index < 0 || index >= Array.length t.table.entries
      then Or_error.error_s [%message "Type_table: no such entry" (index : int)]
      else if Hash_set.mem t.making index
      then
        Or_error.error_s [%message "Type_table: a cyclic entry" (index : int)]
      else (
        Hash_set.add t.making index;
        let made = make t.table.entries.(index) in
        Hash_set.remove t.making index;
        Result.iter made ~f:(fun made ->
          Hashtbl.set t.made ~key:index ~data:made);
        made)
  ;;

  let rec ty_or_error t index ~rank : Type.ty Or_error.t =
    let open Or_error.Let_syntax in
    let%bind made =
      memo t index ~make:(fun entry ->
        let ty index = ty_or_error t index ~rank in
        let row index = row t index ~rank in
        let side = side t ~rank in
        match entry with
        | Con (name, args) ->
          let%map args =
            List.map args ~f:(function
              | Ty i -> ty i >>| fun ty -> Type.ATy ty
              | Row i -> row i >>| fun row -> Type.ARow row
              | Mode (Fixed (stage, provenance)) ->
                Ok (Type.AMode (Fixed { stage; provenance }))
              | Mode (Var n) -> Ok (Type.AMode (Var (mode_var t n ~rank))))
            |> Or_error.all
          in
          Made.Ty (TCon (name, args))
        | Arrow { arg; res; arg_mode; res_mode; curry } ->
          let%bind arg = ty arg in
          let%map res = ty res in
          Made.Ty
            (TArrow
               ( arg
               , res
               , { arg = side arg_mode
                 ; res = side res_mode
                 ; curry = side curry
                 } ))
        | Tuple tys ->
          let%map tys = List.map tys ~f:ty |> Or_error.all in
          Made.Ty (TTuple tys)
        | Code { inner; context; mode } ->
          let%bind inner = ty inner in
          let%map context = row context in
          Made.Ty (TCode { inner; context; mode = side mode })
        | Record r -> record t index r ~rank ~make:Fresh.record
        | Variant r -> record t index r ~rank ~make:Fresh.variant
        | Ty_var n ->
          Ok
            (Made.Ty
               (Hashtbl.find_or_add t.ty_vars n ~default:(fun () ->
                  Type.TVar (Fresh.var t.fresh ~rank))))
        | Row_empty
        | Row_extend _
        | Row_var _
        | Present
        | Absent
        | Presence_var _ -> wrong_kind index ~expected:"type")
    in
    match made with
    | Ty ty -> Ok ty
    | Row _ | Presence _ -> wrong_kind index ~expected:"type"

  (* Made with a row variable to link once its row is made, so that the row can
     refer to it. *)
  and record t index r ~rank ~make =
    let placeholder = Fresh.var t.fresh ~rank in
    let record = make t.fresh (Type.RVar placeholder) in
    Hashtbl.set t.made ~key:index ~data:(Ty record);
    let%bind.Or_error row = row t r ~rank in
    let%map.Or_error () =
      Unify.unify_row t.fresh ~row1:(RVar placeholder) ~row2:row
      |> Result.map_error ~f:(fun error ->
        Error.create_s
          [%message "Type_table: a record's row" (error : Unification_error.t)])
    in
    Made.Ty record

  and row t index ~rank : Type.row Or_error.t =
    let open Or_error.Let_syntax in
    let%bind made =
      memo t index ~make:(fun entry ->
        match entry with
        | Row_empty -> Ok (Made.Row REmpty)
        | Row_var n ->
          Ok
            (Made.Row
               (Hashtbl.find_or_add t.row_vars n ~default:(fun () ->
                  Type.RVar (Fresh.var t.fresh ~rank))))
        | Row_extend { label; presence = p; assigned; modes; ty = ty'; rest } ->
          let%bind p = presence t p ~rank in
          let%bind assigned = presence t assigned ~rank in
          let%bind ty' = ty_or_error t ty' ~rank in
          let%map rest = row t rest ~rank in
          let modes =
            Option.map modes ~f:(fun (read, write) ->
              Entry_modes.create
                ~read:(side t ~rank read)
                ~write:(side t ~rank write))
          in
          Made.Row (RExtend (label, p, assigned, modes, ty', rest))
        | Con _
        | Arrow _
        | Tuple _
        | Code _
        | Record _
        | Variant _
        | Ty_var _
        | Present
        | Absent
        | Presence_var _ -> wrong_kind index ~expected:"row")
    in
    match made with
    | Row row -> Ok row
    | Ty _ | Presence _ -> wrong_kind index ~expected:"row"

  and presence t index ~rank : Type.presence Or_error.t =
    let open Or_error.Let_syntax in
    let%bind made =
      memo t index ~make:(fun entry ->
        match entry with
        | Present -> Ok (Made.Presence Present)
        | Absent -> Ok (Made.Presence Absent)
        | Presence_var n ->
          Ok
            (Made.Presence
               (Hashtbl.find_or_add t.presence_vars n ~default:(fun () ->
                  Type.PVar (Fresh.var t.fresh ~rank))))
        | Con _
        | Arrow _
        | Tuple _
        | Code _
        | Record _
        | Variant _
        | Ty_var _
        | Row_empty
        | Row_extend _
        | Row_var _ -> wrong_kind index ~expected:"presence")
    in
    match made with
    | Presence presence -> Ok presence
    | Ty _ | Row _ -> wrong_kind index ~expected:"presence"
  ;;

  let ty t index ~rank =
    match ty_or_error t index ~rank with
    | Ok ty -> ty
    | Error error ->
      raise_s
        [%message
          "Type_table.Materialiser.ty: of an entry [of_entries] did not check"
            (index : int)
            (error : Error.t)]
  ;;
end

let of_entries entries =
  let t = { entries } in
  let materialiser = Materialiser.create t (Fresh.create ()) in
  let rank = 0 in
  let%map.Or_error () =
    Array.to_list entries
    |> List.mapi ~f:(fun index (entry : Entry.t) ->
      match entry with
      | Con _ | Arrow _ | Tuple _ | Code _ | Record _ | Variant _ | Ty_var _ ->
        Materialiser.ty_or_error materialiser index ~rank |> Or_error.ignore_m
      | Row_empty | Row_extend _ | Row_var _ ->
        Materialiser.row materialiser index ~rank |> Or_error.ignore_m
      | Present | Absent | Presence_var _ ->
        Materialiser.presence materialiser index ~rank |> Or_error.ignore_m)
    |> Or_error.all_unit
  in
  t
;;

let is_ty t index =
  index >= 0
  && index < Array.length t.entries
  &&
  match t.entries.(index) with
  | Con _ | Arrow _ | Tuple _ | Code _ | Record _ | Variant _ | Ty_var _ -> true
  | Row_empty | Row_extend _ | Row_var _ | Present | Absent | Presence_var _ ->
    false
;;
