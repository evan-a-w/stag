open! Import

module Counterexample = struct
  type t = Syntax.Pattern.t

  let to_string t = Printer.pattern t
  let sexp_of_t t = Sexp.Atom (to_string t)
  let make desc : t = Located.create desc
  let any = make Any
  let name name = Located.create (Syntax.Decl_path.Path (Syntax.Path.name name))

  let is_any (t : t) =
    match t.txt with
    | Any -> true
    | _ -> false
  ;;
end

module Result = struct
  type t =
    { missing : Counterexample.t option
    ; unused : int list
    }
  [@@deriving sexp_of]
end

(* The tags a polymorphic variant may have, each once, and whether it may have
   others. *)
module Variant_row = struct
  type t =
    { tags : (string * Type.ty) list
    ; open_ : bool
    }

  let of_ty ty =
    match Type.canonical_ty ty with
    | TVariant { row; _ } ->
      let rec loop row ~seen ~tags ~open_ =
        match Type.canonical_row row with
        | Type.REmpty -> { tags = List.rev tags; open_ }
        | RVar _ -> { tags = List.rev tags; open_ = true }
        | RExtend (tag, presence, _, _, ty, rest) ->
          let shadowed = Set.mem seen tag in
          let seen = Set.add seen tag in
          (match shadowed, Type.canonical_presence presence with
           | _, Absent -> loop rest ~seen ~tags ~open_
           | true, (Present | PVar _) -> loop rest ~seen ~tags ~open_:true
           | false, (Present | PVar _) ->
             loop rest ~seen ~tags:((tag, ty) :: tags) ~open_)
      in
      loop row ~seen:String.Set.empty ~tags:[] ~open_:false
    | _ -> { tags = []; open_ = true }
  ;;

  let has_unit_arg t tag =
    match List.Assoc.find t.tags tag ~equal:String.equal with
    | Some ty -> Type.same_ty ty Type.unit
    | None -> false
  ;;
end

(* What a pattern requires of the outermost constructor of a value. *)
module Head = struct
  type t =
    | Constructor of
        { constructor : Typed.Constructor_ref.t
        ; arity : int
        }
    | Lit of Syntax.Lit.t
    | Tuple of int
    | Deref
    | Record of Typed.Record_type.t
    | Poly_variant of
        { tag : string
        ; ty : Type.ty
        }
    | Poly_record of string list
    (** The labels of every pattern of the column. *)
    | Array_exact of int
    | Array_at_least of int
    | Dynamic_exception of
        { tag : Typed.Exn_tag_ref.t
        ; arity : int
        }

  let equal_var_ref (a : Typed.Var_ref.t) (b : Typed.Var_ref.t) =
    match a, b with
    | Bound b1, Bound b2 -> Typed.Binder.equal b1 b2
    | Persistent b1, Persistent b2 -> Typed.Binder.equal b1 b2
    | By_symbol t1, By_symbol t2 -> Typed.Toplevel_ident.equal t1 t2
    | Free s1, Free s2 -> String.equal s1 s2
    | (Bound _ | Persistent _ | By_symbol _ | Free _ | Prim _ | Intrinsic _), _
      -> false
  ;;

  let equal_exn_tag_ref (a : Typed.Exn_tag_ref.t) (b : Typed.Exn_tag_ref.t) =
    match a, b with
    | Local vr1, Local vr2 -> equal_var_ref vr1 vr2
    | Package_slot p1, Package_slot p2 ->
      equal_var_ref p1.pkg p2.pkg && Int.equal p1.index p2.index
    | (Local _ | Package_slot _), _ -> false
  ;;

  let equal a b =
    match a, b with
    | Constructor a, Constructor b ->
      Canonical_name.equal a.constructor.name b.constructor.name
    | Lit a, Lit b -> Syntax.Lit.equal a b
    | Poly_variant a, Poly_variant b -> String.equal a.tag b.tag
    | Array_exact a, Array_exact b -> Int.equal a b
    | Array_at_least a, Array_at_least b -> Int.equal a b
    | Dynamic_exception a, Dynamic_exception b ->
      equal_exn_tag_ref a.tag b.tag && Int.equal a.arity b.arity
    | Tuple _, Tuple _
    | Deref, Deref
    | Record _, Record _
    | Poly_record _, Poly_record _ -> true
    | ( ( Constructor _
        | Lit _
        | Tuple _
        | Deref
        | Record _
        | Poly_variant _
        | Poly_record _
        | Array_exact _
        | Array_at_least _
        | Dynamic_exception _ )
      , _ ) -> false
  ;;

  let arity = function
    | Constructor { arity; _ } -> arity
    | Lit _ -> 0
    | Tuple arity -> arity
    | Deref | Poly_variant _ -> 1
    | Record record -> Array.length record.fields
    | Poly_record labels -> List.length labels
    | Array_exact n | Array_at_least n -> n
    | Dynamic_exception { arity; _ } -> arity
  ;;

  let counterexample t (args : Counterexample.t list) ~name : Counterexample.t =
    let short = name in
    let relevant fields =
      List.filter fields ~f:(fun (_, arg) -> not (Counterexample.is_any arg))
    in
    match t, args with
    | Constructor { constructor; _ }, args ->
      Counterexample.make
        (Construct (Counterexample.name (short constructor.name), args))
    | Lit lit, _ -> Counterexample.make (Lit lit)
    | Tuple _, args -> Counterexample.make (Tuple args)
    | (Array_exact _ | Array_at_least _), args ->
      Counterexample.make (Array { items = args; open_ = false })
    | Deref, [ arg ] -> Counterexample.make (Deref arg)
    | Poly_variant { tag; ty }, [ arg ] ->
      let arg =
        match arg.txt with
        | Lit Unit -> None
        | Any when Variant_row.has_unit_arg (Variant_row.of_ty ty) tag -> None
        | _ -> Some arg
      in
      Counterexample.make (Poly_variant (Located.create tag, arg))
    | Record record, args ->
      (match
         relevant
           (List.zip_exn
              (Array.to_list record.fields |> List.map ~f:short)
              args)
       with
       | [] -> Counterexample.any
       | fields ->
         Counterexample.make
           (Record
              (List.map fields ~f:(fun (field, arg) ->
                 Counterexample.name field, arg))))
    | Poly_record labels, args ->
      (match relevant (List.zip_exn labels args) with
       | [] -> Counterexample.any
       | fields ->
         Counterexample.make
           (Poly_record
              { fields =
                  List.map fields ~f:(fun (label, arg) ->
                    Located.create label, arg)
              ; rest = Open
              }))
    | Dynamic_exception _, _ -> Counterexample.any
    | (Deref | Poly_variant _), _ ->
      raise_s [%message "Exhaustiveness: arity mismatch"]
  ;;
end

module Pattern = struct
  type t =
    | Wild
    | Or of t * t
    | Con of Head.t * t list
    | Poly_record of (string * t) list
    | Array of
        { items : t list
        ; open_ : bool
        }

  let rec of_typed ({ desc; ty; _ } : Typed.Pattern.t) =
    match desc with
    | Any | Var _ | Error _ -> Wild
    | Or (a, b) -> Or (of_typed a, of_typed b)
    | Lit lit -> Con (Lit lit, [])
    | Tuple ps -> Con (Tuple (List.length ps), List.map ps ~f:of_typed)
    | Array { items = []; open_ = true } -> Wild
    | Array { items; open_ } ->
      Array { items = List.map items ~f:of_typed; open_ }
    | Deref p -> Con (Deref, [ of_typed p ])
    | Construct (constructor, args) ->
      Con
        ( Constructor { constructor; arity = List.length args }
        , List.map args ~f:of_typed )
    | Record [] -> Wild
    | Record (((field : Typed.Field_ref.t), _) :: _ as fields) ->
      let args = Array.create ~len:(Array.length field.record.fields) Wild in
      List.iter fields ~f:(fun ((field : Typed.Field_ref.t), p) ->
        args.(field.index) <- of_typed p);
      Con (Record field.record, Array.to_list args)
    | Poly_variant (tag, arg) ->
      Con
        ( Poly_variant { tag; ty }
        , [ Option.value_map arg ~default:(Con (Lit Unit, [])) ~f:of_typed ] )
    | Poly_record { fields; rest = _ } ->
      Poly_record (List.map fields ~f:(fun (label, p) -> label, of_typed p))
    | Dynamic_exception { tag; arg_tys = _; modalities = _; args } ->
      Con
        ( Dynamic_exception { tag; arity = List.length args }
        , List.map args ~f:of_typed )
  ;;

  let wilds n = List.init n ~f:(fun _ -> Wild)
end

module Matrix = struct
  type t = Pattern.t list list

  let array_bound (column : Pattern.t list) =
    let rec add bound : Pattern.t -> _ = function
      | Wild | Con _ | Poly_record _ -> bound
      | Or (a, b) -> add (add bound a) b
      | Array { items; open_ } ->
        let needed =
          let len = List.length items in
          if open_ then len else len + 1
        in
        Some (Option.value_map bound ~default:needed ~f:(Int.max needed))
    in
    List.fold column ~init:None ~f:add
  ;;

  (* The distinct heads of the first column, in order. *)
  let heads (column : Pattern.t list) =
    let rec add (heads, labels) : Pattern.t -> _ = function
      | Wild | Array _ -> heads, labels
      | Or (a, b) -> add (add (heads, labels) a) b
      | Con (head, _) ->
        if List.mem heads head ~equal:Head.equal
        then heads, labels
        else head :: heads, labels
      | Poly_record fields ->
        heads, Some (List.map fields ~f:fst @ Option.value labels ~default:[])
    in
    let heads, labels = List.fold column ~init:([], None) ~f:add in
    let heads = List.rev heads in
    let heads =
      match labels with
      | None -> heads
      | Some labels ->
        heads
        @ [ Head.Poly_record
              (List.dedup_and_sort labels ~compare:String.compare)
          ]
    in
    match array_bound column with
    | None -> heads
    | Some bound ->
      heads
      @ List.init bound ~f:(fun n -> Head.Array_exact n)
      @ [ Head.Array_at_least bound ]
  ;;

  (* The arguments of each alternative of [p] matching [head]. *)
  let rec args head (p : Pattern.t) =
    let arity = Head.arity head in
    match p, head with
    | Wild, _ -> [ Pattern.wilds arity ]
    | Or (a, b), _ -> args head a @ args head b
    | Con (head', args), _ when Head.equal head head' ->
      if List.length args = arity then [ args ] else [ Pattern.wilds arity ]
    | Poly_record fields, Poly_record labels ->
      [ List.map labels ~f:(fun label ->
          List.Assoc.find fields label ~equal:String.equal
          |> Option.value ~default:Pattern.Wild)
      ]
    | Array { items; open_ }, Array_exact n ->
      let k = List.length items in
      if open_
      then if k <= n then [ items @ Pattern.wilds (n - k) ] else []
      else if k = n
      then [ items ]
      else []
    | Array { items; open_ }, Array_at_least bound ->
      let k = List.length items in
      if open_ && k <= bound then [ items @ Pattern.wilds (bound - k) ] else []
    | (Con _ | Poly_record _ | Array _), _ -> []
  ;;

  let specialize head (t : t) : t =
    List.concat_map t ~f:(function
      | [] -> []
      | p :: rest -> List.map (args head p) ~f:(fun args -> args @ rest))
  ;;

  let default (t : t) : t =
    let rec rows (p : Pattern.t) rest =
      match p with
      | Wild -> [ rest ]
      | Or (a, b) -> rows a rest @ rows b rest
      | Con _ | Poly_record _ | Array _ -> []
    in
    List.concat_map t ~f:(function
      | [] -> []
      | p :: rest -> rows p rest)
  ;;
end

module Type_info = struct
  type t =
    { variant_constructors :
        Canonical_name.t
        -> Type.arg list
        -> (Typed.Constructor_ref.t * Type.ty list) list option
    ; record_fields : Canonical_name.t -> Type.arg list -> Type.ty list option
    ; expand_alias : Canonical_name.t -> Type.arg list -> Type.ty option
    }
end

let expand_aliases (type_info : Type_info.t) ty =
  let rec go ~fuel ty =
    if fuel <= 0
    then ty
    else (
      match Type.canonical_ty ty with
      | TCon (name, args) ->
        (match type_info.expand_alias name args with
         | Some body -> go ~fuel:(fuel - 1) body
         | None -> ty)
      | _ -> ty)
  in
  go ~fuel:64 ty
;;

module Nominal_key = struct
  module T = struct
    type t = Canonical_name.t * Type_key.arg list
    [@@deriving compare, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)

  let of_con name args =
    ( name
    , List.map args ~f:(function
        | Type.ATy ty -> Type_key.Ty (Type_key.of_ty ty)
        | ARow row -> Type_key.Row (Type_key.of_row row)
        | AMode _ -> Type_key.Mode (Var 0)) )
  ;;
end

(* Uninhabitedness check for exhaustiveness: builtins, arrows, code, packages,
   arrays, type variables, and opaque/cyclic types are inhabited; [box[T]] and
   [ptr[T]] are uninhabited iff [T] is (aligned with [Deref] pattern
   specialization); products are uninhabited if any component is; closed
   variants are uninhabited if every constructor/tag has an uninhabited payload.
   Uses active-set cycle detection and per-call memoization so finite DAGs run
   in linear time and cyclic structural/nominal types terminate. *)
let is_uninhabited (type_info : Type_info.t) ty =
  let active_nominal = Nominal_key.Hash_set.create () in
  let memo_nominal = Nominal_key.Table.create () in
  let active_struct = Int.Hash_set.create () in
  let memo_struct = Int.Table.create () in
  let active_links = Int.Hash_set.create () in
  let memo_links = Int.Table.create () in
  let hit_cycle = ref false in
  let with_memo ~active ~memo key f =
    match Hashtbl.find memo key with
    | Some res -> res
    | None ->
      if Hash_set.mem active key
      then (
        hit_cycle := true;
        false)
      else (
        Hash_set.add active key;
        let outer_hit = !hit_cycle in
        hit_cycle := false;
        let res = f () in
        let cycled = !hit_cycle in
        Hash_set.remove active key;
        hit_cycle := outer_hit || cycled;
        if res || not cycled then Hashtbl.set memo ~key ~data:res;
        res)
  in
  let rec check ~depth ty =
    if depth > 256
    then (
      hit_cycle := true;
      false)
    else (
      match ty with
      | Type.TVar { id; state = Link target; _ } ->
        with_memo ~active:active_links ~memo:memo_links id (fun () ->
          check ~depth target)
      | TVar _
      | TArrow _
      | TCode _
      | TPackage _
      | TImplicit _
      | TCoroutine _
      | TFrame _ -> false
      | TTuple tys -> List.exists tys ~f:(check ~depth)
      | TRecord { id; row } ->
        with_memo ~active:active_struct ~memo:memo_struct id (fun () ->
          let rec check_row seen row =
            match Type.canonical_row row with
            | Type.REmpty | RVar _ -> false
            | RExtend (label, presence, _, _, field_ty, rest) ->
              let shadowed = Set.mem seen label in
              let seen = Set.add seen label in
              (match shadowed, Type.canonical_presence presence with
               | false, Present -> check ~depth field_ty || check_row seen rest
               | true, _ | false, (Absent | PVar _) -> check_row seen rest)
          in
          check_row String.Set.empty row)
      | TVariant { id; _ } ->
        with_memo ~active:active_struct ~memo:memo_struct id (fun () ->
          let row = Variant_row.of_ty ty in
          (not row.open_)
          && List.for_all row.tags ~f:(fun (_, payload_ty) ->
            check ~depth payload_ty))
      | TCon (name, args) ->
        (match Type.of_ptr ty with
         | Some (inner, _) -> check ~depth inner
         | None ->
           (match Type.of_box ty with
            | Some inner -> check ~depth inner
            | None ->
              let key = Nominal_key.of_con name args in
              with_memo ~active:active_nominal ~memo:memo_nominal key (fun () ->
                match type_info.expand_alias name args with
                | Some body -> check ~depth:(depth + 1) body
                | None ->
                  (match type_info.record_fields name args with
                   | Some fields ->
                     List.exists fields ~f:(check ~depth:(depth + 1))
                   | None ->
                     (match type_info.variant_constructors name args with
                      | Some constructors ->
                        List.for_all constructors ~f:(fun (_, arg_tys) ->
                          List.exists arg_tys ~f:(check ~depth:(depth + 1)))
                      | None -> false))))))
  in
  check ~depth:0 ty
;;

let record_row_field_ty row label =
  let rec go seen row =
    match Type.canonical_row row with
    | Type.REmpty | RVar _ -> None
    | RExtend (name, presence, _, _, ty, rest) ->
      if Set.mem seen name
      then go seen rest
      else if String.equal name label
      then (
        match Type.canonical_presence presence with
        | Absent -> None
        | Present | PVar _ -> Some ty)
      else go (Set.add seen name) rest
  in
  go String.Set.empty row
;;

let head_arg_tys (type_info : Type_info.t) (head : Head.t) (ty : Type.ty)
  : Type.ty list
  =
  let ty = expand_aliases type_info ty in
  let unknown n = List.init n ~f:(fun _ -> Type.error) in
  match head with
  | Lit _ -> []
  | Tuple arity ->
    (match Type.canonical_ty ty with
     | TTuple tys when List.length tys = arity -> tys
     | _ -> unknown arity)
  | Deref ->
    (match Type.of_ptr ty with
     | Some (inner, _) -> [ inner ]
     | None ->
       (match Type.of_box ty with
        | Some inner -> [ inner ]
        | None -> [ Type.error ]))
  | Constructor { constructor; arity } ->
    if Typed.Constructor_ref.is_exception constructor
    then unknown arity
    else (
      let type_args =
        match Type.canonical_ty ty with
        | TCon (tn, args) when Canonical_name.equal tn constructor.type_name ->
          args
        | _ -> []
      in
      match type_info.variant_constructors constructor.type_name type_args with
      | Some ctors ->
        (match
           List.find ctors ~f:(fun (c, _) ->
             Canonical_name.equal c.name constructor.name)
         with
         | Some (_, arg_tys) when List.length arg_tys = arity -> arg_tys
         | _ -> unknown arity)
      | None -> unknown arity)
  | Record record ->
    let arity = Array.length record.fields in
    (match Type.canonical_ty ty with
     | TCon (tn, args) when Canonical_name.equal tn record.name ->
       (match type_info.record_fields tn args with
        | Some fields when List.length fields = arity -> fields
        | _ -> unknown arity)
     | _ -> unknown arity)
  | Poly_variant { tag; ty = pat_ty } ->
    let row =
      match Type.canonical_ty ty with
      | TVariant _ -> Variant_row.of_ty ty
      | _ -> Variant_row.of_ty pat_ty
    in
    (match List.Assoc.find row.tags tag ~equal:String.equal with
     | Some payload_ty -> [ payload_ty ]
     | None -> [ Type.error ])
  | Poly_record labels ->
    (match Type.canonical_ty ty with
     | TRecord { row; _ } ->
       List.map labels ~f:(fun label ->
         record_row_field_ty row label |> Option.value ~default:Type.error)
     | _ -> unknown (List.length labels))
  | Array_exact n | Array_at_least n ->
    let elem = Type.of_array ty |> Option.value ~default:Type.error in
    List.init n ~f:(fun _ -> elem)
  | Dynamic_exception { arity; _ } -> unknown arity
;;

module Signature = struct
  let missing_lit (lits : Syntax.Lit.t list) (sample : Syntax.Lit.t)
    : Syntax.Lit.t option
    =
    let absent lit = not (List.mem lits lit ~equal:Syntax.Lit.equal) in
    let first candidates = Sequence.find_exn candidates ~f:absent in
    match sample with
    | Unit -> None
    | Bool _ -> List.find [ Syntax.Lit.Bool true; Bool false ] ~f:absent
    | Int _ ->
      Some
        (first
           (Sequence.map (Sequence.range 0 Int.max_value) ~f:(fun n ->
              Syntax.Lit.Int (Int64.of_int n))))
    | Char _ ->
      Sequence.append
        (Sequence.range (Char.to_int 'a') (Char.to_int 'z' + 1))
        (Sequence.range 0 256)
      |> Sequence.map ~f:(fun c -> Syntax.Lit.Char (Char.of_int_exn c))
      |> Sequence.find ~f:absent
    | String _ ->
      Some
        (first
           (Sequence.map (Sequence.range 0 Int.max_value) ~f:(fun n ->
              Syntax.Lit.String (String.make n 'a'))))
  ;;

  (* [None] if [heads], those of a column, has every inhabited constructor of
     its type, else a value of the type none of them match. *)
  let missing ~(type_info : Type_info.t) ~name ~ty (heads : Head.t list)
    : Counterexample.t option
    =
    let ty = expand_aliases type_info ty in
    let mem head = List.mem heads head ~equal:Head.equal in
    match heads with
    | [] -> Some Counterexample.any
    | ( Tuple _
      | Deref
      | Record _
      | Poly_record _
      | Array_exact _
      | Array_at_least _ )
      :: _ -> None
    | Lit sample :: _ ->
      let lits =
        List.filter_map heads ~f:(function
          | Lit lit -> Some lit
          | _ -> None)
      in
      missing_lit lits sample
      |> Option.map ~f:(fun lit -> Counterexample.make (Lit lit))
    | Dynamic_exception _ :: _ -> Some Counterexample.any
    | Constructor { constructor; _ } :: _ ->
      if Typed.Constructor_ref.is_exception constructor
      then Some Counterexample.any
      else (
        let type_args =
          match Type.canonical_ty ty with
          | TCon (tn, args) when Canonical_name.equal tn constructor.type_name
            -> args
          | _ -> []
        in
        match
          type_info.variant_constructors constructor.type_name type_args
        with
        | None -> Some Counterexample.any
        | Some constructors ->
          List.find_map constructors ~f:(fun (constructor, arg_tys) ->
            if List.exists arg_tys ~f:(is_uninhabited type_info)
            then None
            else (
              let arity = List.length arg_tys in
              let head = Head.Constructor { constructor; arity } in
              if mem head
              then None
              else
                Some
                  (Head.counterexample
                     ~name
                     head
                     (List.init arity ~f:(fun _ -> Counterexample.any))))))
    | Poly_variant { ty = pat_ty; _ } :: _ ->
      let eff_ty =
        match Type.canonical_ty ty with
        | TVariant _ -> ty
        | _ -> pat_ty
      in
      let row = Variant_row.of_ty eff_ty in
      (match
         List.find row.tags ~f:(fun (tag, payload_ty) ->
           (not (is_uninhabited type_info payload_ty))
           && not (mem (Poly_variant { tag; ty = eff_ty })))
       with
       | Some (tag, _) ->
         Some
           (Head.counterexample
              ~name
              (Poly_variant { tag; ty = eff_ty })
              [ Counterexample.any ])
       | None -> Option.some_if row.open_ Counterexample.any)
  ;;
end

module Context = struct
  type t =
    { type_info : Type_info.t
    ; name : Canonical_name.t -> string
    }

  let column (rows : Matrix.t) = List.filter_map rows ~f:List.hd

  (* Whether a value matches [q] but no row of [rows]. *)
  let rec useful t (rows : Matrix.t) (q : Pattern.t list) (tys : Type.ty list) =
    if List.exists tys ~f:(is_uninhabited t.type_info)
    then false
    else (
      match q, tys with
      | [], [] -> List.is_empty rows
      | [], _ :: _ | _ :: _, [] -> false
      | Or (a, b) :: rest, _ ->
        useful t rows (a :: rest) tys || useful t rows (b :: rest) tys
      | ((Con _ | Poly_record _) as p) :: rest, ty :: rest_tys ->
        let head =
          match p with
          | Con (head, _) -> head
          | _ -> List.last_exn (Matrix.heads (p :: column rows))
        in
        let rows = Matrix.specialize head rows in
        let arg_tys = head_arg_tys t.type_info head ty in
        List.exists (Matrix.args head p) ~f:(fun args ->
          useful t rows (args @ rest) (arg_tys @ rest_tys))
      | Array { items; open_ = false } :: rest, ty :: rest_tys ->
        let head = Head.Array_exact (List.length items) in
        let arg_tys = head_arg_tys t.type_info head ty in
        useful
          t
          (Matrix.specialize head rows)
          (items @ rest)
          (arg_tys @ rest_tys)
      | (Array { items; open_ = true } as p) :: rest, ty :: rest_tys ->
        let k = List.length items in
        let bound = Matrix.array_bound (p :: column rows) |> Option.value_exn in
        let buckets =
          List.init (bound - k) ~f:(fun i -> Head.Array_exact (k + i))
          @ [ Head.Array_at_least bound ]
        in
        List.exists buckets ~f:(fun head ->
          let rows = Matrix.specialize head rows in
          let arg_tys = head_arg_tys t.type_info head ty in
          useful
            t
            rows
            (items @ Pattern.wilds (Head.arity head - k) @ rest)
            (arg_tys @ rest_tys))
      | Wild :: rest, ty :: rest_tys ->
        let heads = Matrix.heads (column rows) in
        (match
           Signature.missing ~type_info:t.type_info ~name:t.name ~ty heads
         with
         | None ->
           List.exists heads ~f:(fun head ->
             let arg_tys = head_arg_tys t.type_info head ty in
             useful
               t
               (Matrix.specialize head rows)
               (Pattern.wilds (Head.arity head) @ rest)
               (arg_tys @ rest_tys))
         | Some _ -> useful t (Matrix.default rows) rest rest_tys))
  ;;

  (* Patterns, one per column of [tys], of a value no row of [rows] matches. *)
  let rec counterexample t (rows : Matrix.t) (tys : Type.ty list) =
    if List.exists tys ~f:(is_uninhabited t.type_info)
    then None
    else if List.is_empty rows
    then Some (List.map tys ~f:(fun _ -> Counterexample.any))
    else (
      match tys with
      | [] -> None
      | ty :: rest_tys ->
        let heads = Matrix.heads (column rows) in
        (match
           Signature.missing ~type_info:t.type_info ~name:t.name ~ty heads
         with
         | None ->
           List.find_map heads ~f:(fun head ->
             let arity = Head.arity head in
             let arg_tys = head_arg_tys t.type_info head ty in
             counterexample t (Matrix.specialize head rows) (arg_tys @ rest_tys)
             |> Option.map ~f:(fun patterns ->
               let #(args, rest) = List.split_n patterns arity in
               Head.counterexample head args ~name:t.name :: rest))
         | Some missing ->
           counterexample t (Matrix.default rows) rest_tys
           |> Option.map ~f:(fun rest -> missing :: rest)))
  ;;

  let unused t ~scrutinee patterns =
    List.foldi patterns ~init:([], []) ~f:(fun i (rows, unused) p ->
      let row = [ Pattern.of_typed p ] in
      ( row :: rows
      , if useful t rows row [ scrutinee ] then unused else i :: unused ))
    |> snd
    |> List.rev
  ;;
end

let check_match ~type_info ~name ~scrutinee patterns =
  let t = { Context.type_info; name } in
  let missing =
    Context.counterexample
      t
      (List.map patterns ~f:(fun p -> [ Pattern.of_typed p ]))
      [ scrutinee ]
    |> Option.map ~f:List.hd_exn
  in
  { Result.missing; unused = Context.unused t ~scrutinee patterns }
;;

let check_exception_arms ~type_info patterns =
  Context.unused
    { type_info; name = Canonical_name.to_string }
    ~scrutinee:Type.exn
    patterns
;;
