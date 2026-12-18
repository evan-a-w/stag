open! Import

(* While a value is converted, its types are left as placeholders, rendered in
   reading order once it is done, so variables are named as they are read. *)
module Hum = struct
  let pending : Type.ty Queue.t option ref = ref None

  (* Compared physically, so no other sexp is mistaken for a placeholder. *)
  let marker = String.make 1 '\000'

  let sexp_of_ty ty =
    match !pending with
    | Some pending ->
      let index = Queue.length pending in
      Queue.enqueue pending ty;
      Sexp.List [ Atom marker; Atom (Int.to_string index) ]
    | None -> Sexp.Atom (Type.to_string_hum ty)
  ;;

  let rec render printer types (sexp : Sexp.t) : Sexp.t =
    match sexp with
    | List [ Atom atom; Atom index ] when phys_equal atom marker ->
      Atom (Type.Printer.ty printer (Queue.get types (Int.of_string index)))
    | Atom _ -> sexp
    | List sexps -> List (List.map sexps ~f:(render printer types))
  ;;

  let scoped f =
    match !pending with
    | Some _ -> f ()
    | None ->
      let types = Queue.create () in
      pending := Some types;
      let sexp = Exn.protect ~f ~finally:(fun () -> pending := None) in
      let printer = Type.Printer.create () in
      let sexp = render printer types sexp in
      (match Type.Printer.where printer with
       | "" -> sexp
       | where ->
         let where =
           Sexp.List
             [ Atom "where"
             ; Atom (String.chop_prefix_exn where ~prefix:" where ")
             ]
         in
         (match sexp with
          | List items -> List (items @ [ where ])
          | Atom _ -> List [ sexp; where ]))
  ;;

  module Ty = struct
    type t = Type.ty

    let sexp_of_t = sexp_of_ty
  end

  module Package_slot = struct
    type t = Type.Package_slot.t

    let sexp_of_t ({ path; kind } : Type.Package_slot.t) =
      let kind =
        match kind with
        | Val ty -> [%sexp Val (sexp_of_ty ty : Sexp.t)]
        | Unsized_val ty -> [%sexp Unsized_val (sexp_of_ty ty : Sexp.t)]
        | Mut ty -> [%sexp Mut (sexp_of_ty ty : Sexp.t)]
        | Unsized_mut ty -> [%sexp Unsized_mut (sexp_of_ty ty : Sexp.t)]
        | Exn -> Sexp.Atom "Exn"
      in
      [%sexp { path : string list; kind : Sexp.t }]
    ;;
  end

  let typed desc ty =
    let ty = [ Sexp.Atom ":"; sexp_of_ty ty ] in
    match (desc : Sexp.t) with
    | List (Atom _ :: _ as items) -> Sexp.List (items @ ty)
    | Atom _ | List _ -> List (desc :: ty)
  ;;
end

module Ident_info = struct
  type t =
    { ty : Hum.Ty.t
    ; level : int
    ; mode : Mode.Var.t option [@sexp.option]
    ; polymorphic : bool [@sexp.bool]
    }
  [@@deriving sexp_of]
end

module Ident = struct
  module Owner = struct
    type t = unit ref

    let create () = ref ()
    let sexp_of_t (_ : t) = Sexp.Atom "<owner>"
  end

  type t =
    { name : Value_name.t
    ; stamp : int
    ; wildcard : bool [@compare.ignore]
    ; owner : Owner.t option [@compare.ignore]
    ; mutable info : Ident_info.t option [@compare.ignore]
    }
  [@@deriving compare]

  (* Stamps are rarely shared, and hashing names is costly. *)
  let hash_fold_t state t = Int.hash_fold_t state t.stamp
  let hash t = Int.hash t.stamp

  (* Weak, so that those of checks dropped are freed. *)
  module Prelude_toplevels = Stdlib.Weak.Make (struct
      type nonrec t = t

      let equal a b = compare a b = 0
      let hash = hash
    end)

  let prelude_toplevels = Prelude_toplevels.create 1024
  let mark_prelude_toplevel t = Prelude_toplevels.add prelude_toplevels t

  (* The prelude's toplevels are unique by name within a check, and their stamps
     depend on how the prelude is split into units. *)
  let to_string t = Value_name.to_string t.name

  let sexp_of_t t =
    match t.name with
    | Toplevel { module_ = { root = Prelude; _ }; _ }
      when Prelude_toplevels.mem prelude_toplevels t -> Sexp.Atom (to_string t)
    | Local _ | Toplevel _ ->
      Sexp.Atom [%string "%{to_string t}/%{t.stamp#Int}"]
  ;;

  include functor Comparable.Make_plain
  include functor Hashable.Make_plain

  let create ?owner ?info ~name ~stamp () =
    { name = Local name; stamp; wildcard = false; owner; info }
  ;;

  let create_toplevel ?owner ?info ~name ~stamp () =
    { name = Toplevel name; stamp; wildcard = false; owner; info }
  ;;

  let fresh ?owner ?info stamps name =
    create ?owner ?info ~name ~stamp:(Stamp_counter.next stamps) ()
  ;;

  let refresh ?owner ?info stamps t =
    { name = t.name
    ; stamp = Stamp_counter.next stamps
    ; wildcard = t.wildcard
    ; owner
    ; info
    }
  ;;

  let fresh_wildcard ?owner stamps =
    { name = Local "_"
    ; stamp = Stamp_counter.next stamps
    ; wildcard = true
    ; owner
    ; info = None
    }
  ;;

  let find_info t = t.info

  let info t =
    match t.info with
    | Some info -> Ok info
    | None ->
      Or_error.error_s
        [%message "Typed.Ident.info: a binder with no info" (t : t)]
  ;;

  let mode t =
    match t.info with
    | Some { mode = Some mode; _ } -> Ok mode
    | Some { mode = None; _ } | None ->
      Or_error.error_s
        [%message "Typed.Ident.mode: a binder with no mode" (t : t)]
  ;;

  let check_owner t ~owner ~what =
    match t.owner with
    | Some owner' when phys_equal owner owner' -> ()
    | Some _ | None ->
      raise_s
        [%message
          (sprintf "Typed.Ident.%s: a binder another check made" what) (t : t)]
  ;;

  let set_info t ~owner info =
    check_owner t ~owner ~what:"set_info";
    match t.info with
    | None -> t.info <- Some info
    | Some _ ->
      raise_s [%message "Typed.Ident.set_info: its info is set" (t : t)]
  ;;

  let set_mode t ~owner mode =
    check_owner t ~owner ~what:"set_mode";
    match t.info with
    | Some ({ mode = None; _ } as info) ->
      t.info <- Some { info with mode = Some mode }
    | Some { mode = Some _; _ } ->
      raise_s [%message "Typed.Ident.set_mode: its mode is set" (t : t)]
    | None -> raise_s [%message "Typed.Ident.set_mode: it has no info" (t : t)]
  ;;

  let map_info t ~owner ~f =
    check_owner t ~owner ~what:"map_info";
    match t.info with
    | Some info -> t.info <- Some (f info)
    | None -> ()
  ;;
end

module Toplevel_ident = struct
  (* An ident of a toplevel's name, as [of_ident] and [create] make them. *)
  type t = Ident.t

  let compare = Ident.compare
  let hash_fold_t = Ident.hash_fold_t
  let hash = Ident.hash
  let to_ident t = t
  let sexp_of_t = Ident.sexp_of_t
  let mark_prelude_toplevel = Ident.mark_prelude_toplevel

  include functor Comparable.Make_plain
  include functor Hashable.Make_plain

  let name (t : t) =
    match t.name with
    | Toplevel name -> name
    | Local _ ->
      raise_s [%message "Typed.Toplevel_ident: a local's ident" (t : Ident.t)]
  ;;

  let stamp (t : t) = t.stamp

  let of_ident (ident : Ident.t) =
    match ident.name with
    | Toplevel _ -> Some ident
    | Local _ -> None
  ;;

  let create = Ident.create_toplevel

  let fresh ?owner ?info stamps name =
    create ?owner ?info ~name ~stamp:(Stamp_counter.next stamps) ()
  ;;

  let to_string t = Canonical_name.to_string (name t)
end

module Binder = struct
  type t =
    | Local of Ident.t
    | Toplevel of Toplevel_ident.t
  [@@deriving sexp_of, equal]

  let ident = function
    | Local ident -> ident
    | Toplevel ident -> Toplevel_ident.to_ident ident
  ;;
end

module Static_resolution = struct
  type t =
    | Local
    | Embedded
    | By_symbol
    | Outside_quote
  [@@deriving sexp_of, equal]
end

module Provider = struct
  type t =
    | Local of Binder.t
    | Outside_quote
    | Sealed
  [@@deriving sexp_of, equal]

  let binder = function
    | Local binder -> Some binder
    | Outside_quote | Sealed -> None
  ;;

  let map_binder t ~f =
    match t with
    | Local binder -> Local (f binder)
    | Outside_quote -> Outside_quote
    | Sealed -> Sealed
  ;;
end

module Var_ref = struct
  type t =
    | Bound of Binder.t
    | Persistent of Binder.t
    | By_symbol of Toplevel_ident.t
    | Free of string
    | Prim of Prim.t
    | Intrinsic of Intrinsic.t
  [@@deriving sexp_of]

  let static_resolution = function
    | Bound _ -> Some Static_resolution.Local
    | Persistent _ -> Some Embedded
    | By_symbol _ -> Some By_symbol
    | Free _ -> Some Outside_quote
    | Prim _ | Intrinsic _ -> None
  ;;
end

module Constructor_ref = struct
  type t =
    { type_name : Canonical_name.t
    ; name : Canonical_name.t
    ; index : int
    ; views : Syntax.Decl_name.View.t list [@sexp.list]
    }
  [@@deriving sexp_of]

  let exception_index = -1

  let exception_ name =
    { type_name = Type.exn_name; name; index = exception_index; views = [] }
  ;;

  let is_exception t = t.index = exception_index
end

module Record_type = struct
  type t =
    { name : Canonical_name.t
    ; fields : Canonical_name.t array
    }

  let sexp_of_t t = Canonical_name.sexp_of_t t.name
end

module Field_ref = struct
  type t =
    { record : Record_type.t
    ; index : int
    }

  let name t = t.record.fields.(t.index)

  let sexp_of_t t =
    [%sexp
      { type_name : Canonical_name.t = t.record.name
      ; name : Canonical_name.t = name t
      ; index : int = t.index
      }]
  ;;
end

module Exn_tag_ref = struct
  type t =
    | Local of Var_ref.t
    | Package_slot of
        { pkg : Var_ref.t
        ; index : int
        ; slot_kinds : Hum.Package_slot.t list
        }
  [@@deriving sexp_of]
end

module Pattern = struct
  module Rest = struct
    type t =
      | Closed
      | Open
      | Bind of Ident.t
    [@@deriving sexp_of]
  end

  module Desc = struct
    type 'p t =
      | Any
      | Var of Ident.t
      | Lit of Syntax.Lit.t
      | Tuple of 'p list
      | Array of
          { items : 'p list
          ; open_ : bool
          }
      | Deref of 'p
      | Construct of Constructor_ref.t * 'p list
      | Record of (Field_ref.t * 'p) list
      | Poly_variant of string * 'p option
      | Poly_record of
          { fields : (string * 'p) list
          ; rest : Rest.t
          }
      | Dynamic_exception of
          { tag : Exn_tag_ref.t
          ; arg_tys : Hum.Ty.t list
          ; modalities : Member_modality.t list
          ; args : 'p list
          }
      | Or of 'p * 'p
      | Error of 'p list
    [@@deriving sexp_of]
  end

  type t =
    { desc : t Desc.t
    ; ty : Type.ty
    ; loc : Loc.t
    }

  let rec sexp_of_t' t = Hum.typed (Desc.sexp_of_t sexp_of_t' t.desc) t.ty
  let sexp_of_t t = Hum.scoped (fun () -> sexp_of_t' t)

  let rec idents t =
    match t.desc with
    | Any | Lit _ | Poly_variant (_, None) -> []
    | Var ident -> [ ident ]
    | Tuple ps
    | Array { items = ps; open_ = _ }
    | Construct (_, ps)
    | Dynamic_exception { args = ps; _ }
    | Error ps -> List.concat_map ps ~f:idents
    | Record fields -> List.concat_map fields ~f:(fun (_, p) -> idents p)
    | Poly_record { fields; rest } ->
      (match rest with
       | Closed | Open -> []
       | Bind ident -> [ ident ])
      @ List.concat_map fields ~f:(fun (_, p) -> idents p)
    | Deref p | Poly_variant (_, Some p) -> idents p
    | Or (p, q) ->
      let left = idents p in
      left
      @ List.filter (idents q) ~f:(fun ident ->
        not (List.mem left ident ~equal:Ident.equal))
  ;;

  let error patterns ~loc = { desc = Error patterns; ty = Type.error; loc }

  let rec has_error t =
    match t.desc with
    | Error _ -> true
    | Any | Var _ | Lit _ | Poly_variant (_, None) -> false
    | Tuple ps
    | Array { items = ps; open_ = _ }
    | Construct (_, ps)
    | Dynamic_exception { args = ps; _ } -> List.exists ps ~f:has_error
    | Deref p | Poly_variant (_, Some p) -> has_error p
    | Or (p, q) -> has_error p || has_error q
    | Record fields -> List.exists fields ~f:(fun (_, p) -> has_error p)
    | Poly_record { fields; rest = _ } ->
      List.exists fields ~f:(fun (_, p) -> has_error p)
  ;;

  let rec is_irrefutable t =
    match t.desc with
    | Any | Var _ -> true
    | Lit _
    | Construct _
    | Record _
    | Poly_variant _
    | Dynamic_exception _
    | Error _ -> false
    | Tuple patterns -> List.for_all patterns ~f:is_irrefutable
    | Array { items = []; open_ = true } -> true
    | Array _ -> false
    | Deref pattern -> is_irrefutable pattern
    | Or (p, q) -> is_irrefutable p || is_irrefutable q
    | Poly_record { fields; rest = _ } ->
      List.for_all fields ~f:(fun (_, pattern) -> is_irrefutable pattern)
  ;;

  let rec map_types t ~owner ~f =
    let map_ident ident =
      Ident.map_info ident ~owner ~f:(fun info -> { info with ty = f info.ty })
    in
    let sub p = map_types p ~owner ~f in
    let desc : t Desc.t =
      match t.desc with
      | Any | Lit _ | Poly_variant (_, None) -> t.desc
      | Var ident ->
        map_ident ident;
        Var ident
      | Tuple ps -> Tuple (List.map ps ~f:sub)
      | Array { items; open_ } -> Array { items = List.map items ~f:sub; open_ }
      | Construct (c, ps) -> Construct (c, List.map ps ~f:sub)
      | Dynamic_exception ({ args; arg_tys; _ } as de) ->
        Dynamic_exception
          { de with args = List.map args ~f:sub; arg_tys = List.map arg_tys ~f }
      | Record fields -> Record (List.map fields ~f:(fun (k, p) -> k, sub p))
      | Poly_record { fields; rest } ->
        (match rest with
         | Bind ident -> map_ident ident
         | Closed | Open -> ());
        Poly_record
          { fields = List.map fields ~f:(fun (k, p) -> k, sub p); rest }
      | Deref p -> Deref (sub p)
      | Poly_variant (tag, Some p) -> Poly_variant (tag, Some (sub p))
      | Or (p, q) -> Or (sub p, sub q)
      | Error ps -> Error (List.map ps ~f:sub)
    in
    { t with desc; ty = f t.ty }
  ;;
end

module Frame_op = struct
  type t =
    | Copy
    | Free
  [@@deriving sexp_of]
end

module Marker = struct
  type t =
    | Stack
    | Exclave
    | Region
    | Nontail
  [@@deriving sexp_of, equal]
end

module Allocation = struct
  module Id = struct
    include Int

    let of_int = Fn.id
  end

  module Kind = struct
    type t =
      | Closure
      | Partial_application
      | Code
      | Pointer
      | Box
      | Array
      | Cell
      | Package
    [@@deriving sexp_of, compare, equal]
  end

  module Placement = struct
    type t =
      | Heap
      | Region
      | Caller_region
    [@@deriving sexp_of, compare, equal]
  end

  module Side = struct
    module Step = struct
      type t =
        | Arg
        | Res
        | Component of int
        | Type_arg of int
        | Field of string
        | Code
      [@@deriving sexp_of, compare, equal, hash]
    end

    type t =
      { steps : Step.t list
      ; side : [ `Arg | `Res ]
      }
    [@@deriving sexp_of, compare, equal, hash]

    let to_string { steps; side } =
      let step : Step.t -> string = function
        | Arg -> "arg"
        | Res -> "res"
        | Component i -> sprintf "component %d" i
        | Type_arg i -> sprintf "type arg %d" i
        | Field name -> name
        | Code -> "code"
      in
      String.concat
        ~sep:"."
        (List.map steps ~f:step
         @ [ (match side with
              | `Arg -> "arg"
              | `Res -> "res")
           ])
    ;;
  end

  module Owner = struct
    module Let = struct
      type t =
        { id : Id.t
        ; name : string
        ; loc : Loc.t
        }
      [@@deriving sexp_of]
    end

    type t =
      { toplevel : Toplevel_ident.t
      ; lets : Let.t list
      }
    [@@deriving sexp_of]

    let equal a b =
      Toplevel_ident.equal a.toplevel b.toplevel
      && List.equal
           (fun (a : Let.t) (b : Let.t) -> Id.equal a.id b.id)
           a.lets
           b.lets
    ;;

    let to_string { toplevel; lets } =
      String.concat
        ~sep:"."
        (Toplevel_ident.to_string toplevel
         :: List.map lets ~f:(fun (l : Let.t) -> l.name))
    ;;
  end

  module Follows = struct
    type t =
      { owner : Owner.t
      ; side : Side.t
      ; if_local : Placement.t
      }
    [@@deriving sexp_of]
  end

  type t =
    { id : Id.t
    ; owner : Owner.t
    ; loc : Loc.t
    ; kind : Kind.t
    ; placement : Placement.t
    ; follows : Follows.t option
    }
  [@@deriving sexp_of]
end

module Expr = struct
  module Mut_target = struct
    type 'e t =
      | Local of Ident.t
      | Toplevel of Toplevel_ident.t
      | Package_slot of
          { pkg : 'e
          ; index : int
          ; slot_kinds : Hum.Package_slot.t list
          ; content_ty : Hum.Ty.t
          }
    [@@deriving sexp_of]
  end

  module Exn_source = struct
    type 'e t =
      | Static of Canonical_name.t
      | Local of Var_ref.t
      | Package_slot of
          { pkg : 'e
          ; index : int
          ; slot_kinds : Hum.Package_slot.t list
          }
    [@@deriving sexp_of]
  end

  module Pack_slot = struct
    type 'e t =
      | Val of 'e
      | Mut of 'e Mut_target.t
      | Exn of 'e Exn_source.t
    [@@deriving sexp_of]
  end

  module Subs = struct
    type 'e t =
      | Explicit of (string * 'e) list
      | Implicit of Provider.t String.Map.t
    [@@deriving sexp_of]
  end

  module Settled_splice = struct
    type 'e state =
      | Unsettled of 'e
      | Settled of 'e
    [@@deriving sexp_of]

    type 'e t = { mutable state : 'e state } [@@deriving sexp_of]

    let create ~code = { state = Unsettled code }
    let of_settled e = { state = Settled e }

    let settle t e =
      match t.state with
      | Unsettled _ -> t.state <- Settled e
      | Settled _ -> raise_s [%message "Settled_splice.settle: already settled"]
    ;;

    let get t =
      match t.state with
      | Unsettled code -> `Unsettled code
      | Settled e -> `Settled e
    ;;

    let settled_exn t =
      match t.state with
      | Settled e -> e
      | Unsettled _ -> raise_s [%message "Settled_splice: not settled"]
    ;;
  end

  module Instance_slot = struct
    type 'e t =
      { member : Held_members.Member.t
      ; ident : Ident.t
      ; value : 'e option
      }
    [@@deriving sexp_of]

    let may_hold slots held =
      List.filter slots ~f:(fun slot -> Held_instances.may_hold held slot.member)
    ;;

    let held_exn slots held =
      List.filter slots ~f:(fun slot ->
        Held_instances.holds_exn held slot.member)
    ;;

    let held_idents_exn slots held =
      List.map (held_exn slots held) ~f:(fun slot -> slot.ident)
    ;;

    let bound slots =
      List.filter_map slots ~f:(fun slot ->
        Option.map slot.value ~f:(fun _ -> slot.ident))
    ;;
  end

  module Desc = struct
    type 'e t =
      | Lit of Syntax.Lit.t
      | Var of Var_ref.t * Syntax.Decl_name.View.t list
      | App of 'e * 'e
      | Let of
          { ident : Ident.t
          ; args : Ident.t list
          ; annots : (Ident.t * Syntax.Annot.t) list [@sexp.list]
          ; result_annot : Syntax.Type_expr.t option [@sexp.option]
          ; mode : Syntax.Mode_expr.t option [@sexp.option]
          ; generalized : bool
          ; yielding : bool [@sexp.bool]
          ; body : 'e
          ; in_ : 'e
          }
      | Seq of 'e * 'e
      | Let_mut of
          { ident : Ident.t
          ; annot : Syntax.Type_expr.t option [@sexp.option]
          ; mode : Syntax.Mode_expr.t option [@sexp.option]
          ; body : 'e
          ; in_ : 'e
          }
      | Assign of Var_ref.t * Syntax.Decl_name.View.t list * 'e
      | Fun of
          { args : Ident.t Nonempty_list.t
          ; annots : (Ident.t * Syntax.Annot.t) list [@sexp.list]
          ; body : 'e
          }
      | Annotated of 'e * Syntax.Annot.t
      | Marked of Marker.t * 'e
      | Splice of
          { code : 'e
          ; subs : 'e Subs.t
          }
      | Settled_splice of 'e Settled_splice.t
      | Toplevel_splice of
          { code : 'e
          ; expansion : 'e
          }
      | Quote of
          { body : 'e
          ; viewpoint : Module_path.t
          }
      | In_viewpoint of
          { viewpoint : Module_path.t
          ; sealed_ty : Hum.Ty.t option [@sexp.option]
          ; expr : 'e
          }
      | Tuple of 'e list
      | Array of 'e list
      | Index of 'e * 'e
      | Index_set of 'e * 'e * 'e
      | Deref of 'e
      | Addr of 'e
      | Offset_base
      | Offset of 'e
      | At_offset of 'e * 'e
      | Construct of Constructor_ref.t * 'e list
      | Record of
          { record : Record_type.t
          ; fields : (Field_ref.t * 'e) list
          }
      | Field of 'e * Field_ref.t
      | Record_update of
          { record : Record_type.t
          ; expr : 'e
          ; fields : (Field_ref.t * 'e) list
          }
      | Store of 'e * 'e
      | Match of
          { scrutinee : 'e
          ; cases : (Pattern.t * 'e) list
          ; exception_cases : (Pattern.t * 'e) list [@sexp.list]
          }
      | Poly_record of (string * 'e) list
      | Poly_field of 'e * string
      | Poly_extend of (string * 'e) list * 'e
      | Poly_restrict of 'e * string
      | Poly_update of 'e * (string * 'e) list
      | Poly_variant of string * 'e option
      | Pack of
          { slots : 'e Pack_slot.t list
          ; slot_kinds : Hum.Package_slot.t list
          }
      | Package_get of
          { pkg : 'e
          ; index : int
          ; slot_kinds : Hum.Package_slot.t list
          }
      | Package_get_mut of
          { pkg : 'e
          ; index : int
          ; slot_kinds : Hum.Package_slot.t list
          ; content_ty : Hum.Ty.t
          }
      | Package_set_mut of
          { pkg : 'e
          ; index : int
          ; slot_kinds : Hum.Package_slot.t list
          ; content_ty : Hum.Ty.t
          ; value : 'e
          }
      | Package_addr of
          { pkg : 'e
          ; index : int
          ; slot_kinds : Hum.Package_slot.t list
          ; content_ty : Hum.Ty.t
          }
      | Package_addr_mut of
          { pkg : 'e
          ; index : int
          ; slot_kinds : Hum.Package_slot.t list
          ; content_ty : Hum.Ty.t
          }
      | Fresh_exn of { name : Canonical_name.t }
      | Dynamic_exn_construct of
          { source : 'e Exn_source.t
          ; modalities : Member_modality.t list
          ; args : 'e list
          }
      | Coroutine of
          { id : Coroutine_id.t
          ; arg : Pattern.t
          ; arg_annot : Syntax.Annot.t
          ; ret_annot : Syntax.Type_expr.t option [@sexp.option]
          ; unboxed_closure : bool [@sexp.bool]
          ; body : 'e
          ; reached : Ident.t list [@sexp.list]
          ; instances : 'e Instance_slot.t list [@sexp.list]
          ; held : Held_instances.t
          }
      | Yield of 'e
      | Coroutine_frame of
          { op : Frame_op.t
          ; frame : 'e
          ; captures : 'e option list
          ; live : 'e option list list
          }
      | Yield_from of
          { child : 'e
          ; child_is_ptr : bool [@sexp.bool]
          ; arg : 'e
          ; resume : 'e
          ; local_instance : bool [@sexp.bool]
          ; yield_ty : Type.ty
          }
      | Expect of string Located.t
      | External of
          { symbol : string
          ; kind : External_kind.t
          }
      | Type of Syntax.Type_expr.t
      (** [type t], its types named by canonical names ([Resolved]). *)
      | Error of 'e list
      (** In place of what did not parse or check, with the parts of it that
          did. *)
    [@@deriving sexp_of]

    let sexp_of_t sexp_of_e = function
      | Var (ref_, []) -> Sexp.List [ Atom "Var"; Var_ref.sexp_of_t ref_ ]
      | Assign (target, [], value) ->
        Sexp.List [ Atom "Assign"; Var_ref.sexp_of_t target; sexp_of_e value ]
      | Quote { body; viewpoint = _ } ->
        Sexp.List [ Atom "Quote"; sexp_of_e body ]
      | desc -> sexp_of_t sexp_of_e desc
    ;;
  end

  module Made = struct
    type t =
      { made : Allocation.Id.t option
      ; partials : Allocation.Id.t list
      ; owns : Allocation.Id.t option
      ; static_buf : Allocation.Id.t option [@sexp.option]
      ; at : Mode.Var.t option [@sexp.option]
      }
    [@@deriving sexp_of]

    let none =
      { made = None; partials = []; owns = None; static_buf = None; at = None }
    ;;
  end

  type t =
    { desc : t Desc.t
    ; ty : Type.ty
    ; loc : Loc.t
    ; made : Made.t
    }

  let rec sexp_of_t' t =
    match t.desc with
    | Settled_splice settled ->
      (match Settled_splice.get settled with
       | `Settled e -> sexp_of_t' e
       | `Unsettled code ->
         Sexp.List [ Atom "Unsettled_splice"; sexp_of_t' code ])
    | _ -> Hum.typed (Desc.sexp_of_t sexp_of_t' t.desc) t.ty
  ;;

  let sexp_of_t t = Hum.scoped (fun () -> sexp_of_t' t)

  module Child = struct
    type t =
      { depth : int
      ; binds : Ident.t list
      }
    [@@deriving sexp_of]

    let same = { depth = 0; binds = [] }
    let binding binds = { same with binds }
  end

  module Traverse (M : Local_monad.S) = struct
    module Let_syntax = struct
      let bind = M.bind
    end

    let rec all list ~(f @ local) =
      match list with
      | [] -> M.return []
      | x :: rest ->
        let%bindl_fun y = f x in
        let%bindl_fun rest = all rest ~f in
        M.return (y :: rest)
    ;;

    let map_children t ~(f @ local) =
      let same e = f Child.same e in
      let snds child fields =
        all fields ~f:(fun (key, e) ->
          let%bindl_fun e = f child e in
          M.return (key, e))
        [@nontail]
      in
      let cases cases =
        all cases ~f:(fun (pattern, body) ->
          let%bindl_fun body =
            f (Child.binding (Pattern.idents pattern)) body
          in
          M.return (pattern, body))
        [@nontail]
      in
      let%bindl_fun (desc : t Desc.t) =
        match t.desc with
        | ( Lit _ | Var _
          | Poly_variant (_, None)
          | Expect _ | External _ | Type _ | Offset_base ) as desc ->
          M.return desc
        | App (a, b) ->
          let%bindl_fun a = same a in
          let%bindl_fun b = same b in
          M.return (Desc.App (a, b))
        | Let let_ ->
          let%bindl_fun body =
            f (Child.binding (let_.ident :: let_.args)) let_.body
          in
          let%bindl_fun in_ = f (Child.binding [ let_.ident ]) let_.in_ in
          M.return (Desc.Let { let_ with body; in_ })
        | Let_mut let_ ->
          let%bindl_fun body = same let_.body in
          let%bindl_fun in_ = f (Child.binding [ let_.ident ]) let_.in_ in
          M.return (Desc.Let_mut { let_ with body; in_ })
        | Seq (first, second) ->
          let%bindl_fun first = same first in
          let%bindl_fun second = same second in
          M.return (Desc.Seq (first, second))
        | Assign (var_ref, views, value) ->
          let%bindl_fun value = same value in
          M.return (Desc.Assign (var_ref, views, value))
        | Store (target, value) ->
          let%bindl_fun target = same target in
          let%bindl_fun value = same value in
          M.return (Desc.Store (target, value))
        | Fun fun_ ->
          let%bindl_fun body =
            f (Child.binding (Nonempty_list.to_list fun_.args)) fun_.body
          in
          M.return (Desc.Fun { fun_ with body })
        | Coroutine coroutine ->
          let held = Instance_slot.may_hold coroutine.instances coroutine.held in
          let%bindl_fun instances =
            all coroutine.instances ~f:(fun (slot : _ Instance_slot.t) ->
              match slot.value with
              | Some value
                when Held_instances.may_hold coroutine.held slot.member ->
                let%bindl_fun value = same value in
                M.return { slot with value = Some value }
              | Some _ | None -> M.return slot)
          in
          let%bindl_fun body =
            f
              (Child.binding
                 (Pattern.idents coroutine.arg @ Instance_slot.bound held))
              coroutine.body
          in
          M.return (Desc.Coroutine { coroutine with instances; body })
        | Yield e ->
          let%bindl_fun e = same e in
          M.return (Desc.Yield e)
        | Coroutine_frame { op; frame; captures; live } ->
          let%bindl_fun frame = same frame in
          let instance = function
            | None -> M.return None
            | Some e ->
              let%bindl_fun e = same e in
              M.return (Some e)
          in
          let%bindl_fun captures = all captures ~f:instance in
          let%bindl_fun live =
            all live ~f:(fun slots -> all slots ~f:instance)
          in
          M.return (Desc.Coroutine_frame { op; frame; captures; live })
        | Yield_from
            { child; child_is_ptr; arg; resume; local_instance; yield_ty } ->
          let%bindl_fun child = same child in
          let%bindl_fun arg = same arg in
          let%bindl_fun resume = same resume in
          M.return
            (Desc.Yield_from
               { child; child_is_ptr; arg; resume; local_instance; yield_ty })
        | Annotated (e, annot) ->
          let%bindl_fun e = same e in
          M.return (Desc.Annotated (e, annot))
        | Marked (marker, e) ->
          let%bindl_fun e = same e in
          M.return (Desc.Marked (marker, e))
        | Settled_splice settled ->
          let%bindl_fun e = same (Settled_splice.settled_exn settled) in
          M.return (Desc.Settled_splice (Settled_splice.of_settled e))
        | Splice { code; subs } ->
          let%bindl_fun code = f { Child.same with depth = -1 } code in
          let%bindl_fun (subs : t Subs.t) =
            match subs with
            | Explicit subs ->
              let%bindl_fun subs = snds Child.same subs in
              M.return (Subs.Explicit subs)
            | Implicit _ -> M.return subs
          in
          M.return (Desc.Splice { code; subs })
        | Toplevel_splice { code; expansion } ->
          let%bindl_fun expansion = same expansion in
          M.return (Desc.Toplevel_splice { code; expansion })
        | Quote { body; viewpoint } ->
          let%bindl_fun body = f { Child.same with depth = 1 } body in
          M.return (Desc.Quote { body; viewpoint })
        | In_viewpoint { viewpoint; sealed_ty; expr } ->
          let%bindl_fun expr = same expr in
          M.return (Desc.In_viewpoint { viewpoint; sealed_ty; expr })
        | Tuple es ->
          let%bindl_fun es = all es ~f:same in
          M.return (Desc.Tuple es)
        | Array es ->
          let%bindl_fun es = all es ~f:same in
          M.return (Desc.Array es)
        | Index (arr, idx) ->
          let%bindl_fun arr = same arr in
          let%bindl_fun idx = same idx in
          M.return (Desc.Index (arr, idx))
        | Index_set (arr, idx, value) ->
          let%bindl_fun arr = same arr in
          let%bindl_fun idx = same idx in
          let%bindl_fun value = same value in
          M.return (Desc.Index_set (arr, idx, value))
        | Deref e ->
          let%bindl_fun e = same e in
          M.return (Desc.Deref e)
        | Addr e ->
          let%bindl_fun e = same e in
          M.return (Desc.Addr e)
        | Offset e ->
          let%bindl_fun e = same e in
          M.return (Desc.Offset e)
        | At_offset (ptr, offset) ->
          let%bindl_fun ptr = same ptr in
          let%bindl_fun offset = same offset in
          M.return (Desc.At_offset (ptr, offset))
        | Construct (c, es) ->
          let%bindl_fun es = all es ~f:same in
          M.return (Desc.Construct (c, es))
        | Error es ->
          let%bindl_fun es = all es ~f:same in
          M.return (Desc.Error es)
        | Record { record; fields } ->
          let%bindl_fun fields = snds Child.same fields in
          M.return (Desc.Record { record; fields })
        | Field (e, field) ->
          let%bindl_fun e = same e in
          M.return (Desc.Field (e, field))
        | Record_update { record; expr; fields } ->
          let%bindl_fun expr = same expr in
          let%bindl_fun fields = snds Child.same fields in
          M.return (Desc.Record_update { record; expr; fields })
        | Match { scrutinee; cases = cases'; exception_cases } ->
          let%bindl_fun scrutinee = same scrutinee in
          let%bindl_fun cases' = cases cases' in
          let%bindl_fun exception_cases = cases exception_cases in
          M.return (Desc.Match { scrutinee; cases = cases'; exception_cases })
        | Poly_record fields ->
          let%bindl_fun fields = snds Child.same fields in
          M.return (Desc.Poly_record fields)
        | Poly_field (e, label) ->
          let%bindl_fun e = same e in
          M.return (Desc.Poly_field (e, label))
        | Poly_extend (fields, e) ->
          let%bindl_fun fields = snds Child.same fields in
          let%bindl_fun e = same e in
          M.return (Desc.Poly_extend (fields, e))
        | Poly_restrict (e, label) ->
          let%bindl_fun e = same e in
          M.return (Desc.Poly_restrict (e, label))
        | Poly_update (e, fields) ->
          let%bindl_fun e = same e in
          let%bindl_fun fields = snds Child.same fields in
          M.return (Desc.Poly_update (e, fields))
        | Poly_variant (tag, Some e) ->
          let%bindl_fun e = same e in
          M.return (Desc.Poly_variant (tag, Some e))
        | Pack { slots; slot_kinds } ->
          let%bindl_fun slots =
            all slots ~f:(function
              | Pack_slot.Val e ->
                let%bindl_fun e = same e in
                M.return (Pack_slot.Val e)
              | Mut (Package_slot ({ pkg; _ } as s)) ->
                let%bindl_fun pkg = same pkg in
                M.return (Pack_slot.Mut (Package_slot { s with pkg }))
              | Mut ((Local _ | Toplevel _) as target) ->
                M.return (Pack_slot.Mut target)
              | Exn (Package_slot ({ pkg; _ } as s)) ->
                let%bindl_fun pkg = same pkg in
                M.return (Pack_slot.Exn (Package_slot { s with pkg }))
              | Exn ((Static _ | Local _) as src) ->
                M.return (Pack_slot.Exn src))
          in
          M.return (Desc.Pack { slots; slot_kinds })
        | Package_get { pkg; index; slot_kinds } ->
          let%bindl_fun pkg = same pkg in
          M.return (Desc.Package_get { pkg; index; slot_kinds })
        | Package_get_mut { pkg; index; slot_kinds; content_ty } ->
          let%bindl_fun pkg = same pkg in
          M.return (Desc.Package_get_mut { pkg; index; slot_kinds; content_ty })
        | Package_set_mut { pkg; index; slot_kinds; content_ty; value } ->
          let%bindl_fun pkg = same pkg in
          let%bindl_fun value = same value in
          M.return
            (Desc.Package_set_mut { pkg; index; slot_kinds; content_ty; value })
        | Package_addr { pkg; index; slot_kinds; content_ty } ->
          let%bindl_fun pkg = same pkg in
          M.return (Desc.Package_addr { pkg; index; slot_kinds; content_ty })
        | Package_addr_mut { pkg; index; slot_kinds; content_ty } ->
          let%bindl_fun pkg = same pkg in
          M.return
            (Desc.Package_addr_mut { pkg; index; slot_kinds; content_ty })
        | Fresh_exn _ as desc -> M.return desc
        | Dynamic_exn_construct { source; modalities; args } ->
          let%bindl_fun source =
            match source with
            | Exn_source.Package_slot ({ pkg; _ } as s) ->
              let%bindl_fun pkg = same pkg in
              M.return (Exn_source.Package_slot { s with pkg })
            | (Static _ | Local _) as src -> M.return src
          in
          let%bindl_fun args = all args ~f:same in
          M.return (Desc.Dynamic_exn_construct { source; modalities; args })
      in
      M.return { t with desc }
    ;;
  end

  module Traverse_identity = Traverse (struct
      type 'a t = 'a

      let return x = x
      let bind x ~(f @ local) = f x [@nontail]
    end)

  let map_children = Traverse_identity.map_children

  let map_slot_kinds ~f (slot_kinds : Type.Package_slot.t list) =
    List.map slot_kinds ~f:(fun (s : Type.Package_slot.t) ->
      let kind : Type.Package_slot.kind =
        match s.kind with
        | Val ty -> Val (f ty)
        | Mut ty -> Mut (f ty)
        | Unsized_val ty -> Unsized_val (f ty)
        | Unsized_mut ty -> Unsized_mut (f ty)
        | Exn -> Exn
      in
      { s with kind })
  ;;

  let rec map_types t ~owner ~f =
    let map_ident ident =
      Ident.map_info ident ~owner ~f:(fun info -> { info with ty = f info.ty })
    in
    let sub e = map_types e ~owner ~f in
    let desc : t Desc.t =
      match t.desc with
      | Lit _
      | Var _
      | Offset_base
      | Expect _
      | External _
      | Type _
      | Fresh_exn _
      | Poly_variant (_, None) -> t.desc
      | App (e1, e2) -> App (sub e1, sub e2)
      | Let let_ ->
        map_ident let_.ident;
        List.iter let_.args ~f:map_ident;
        Let { let_ with body = sub let_.body; in_ = sub let_.in_ }
      | Let_mut let_ ->
        map_ident let_.ident;
        Let_mut { let_ with body = sub let_.body; in_ = sub let_.in_ }
      | Seq (e1, e2) -> Seq (sub e1, sub e2)
      | Assign (vr, views, e) -> Assign (vr, views, sub e)
      | Store (e1, e2) -> Store (sub e1, sub e2)
      | Fun fun_ ->
        Nonempty_list.iter fun_.args ~f:map_ident;
        Fun { fun_ with body = sub fun_.body }
      | Coroutine coroutine ->
        Coroutine
          { coroutine with
            arg = Pattern.map_types coroutine.arg ~owner ~f
          ; instances =
              List.map coroutine.instances ~f:(fun slot ->
                match slot.value with
                | None -> slot
                | Some value ->
                  map_ident slot.ident;
                  { slot with value = Some (sub value) })
          ; body = sub coroutine.body
          }
      | Yield e -> Yield (sub e)
      | Coroutine_frame { op; frame; captures; live } ->
        let instance = Option.map ~f:sub in
        Coroutine_frame
          { op
          ; frame = sub frame
          ; captures = List.map captures ~f:instance
          ; live = List.map live ~f:(List.map ~f:instance)
          }
      | Yield_from
          { child; child_is_ptr; arg; resume; local_instance; yield_ty } ->
        Yield_from
          { child = sub child
          ; child_is_ptr
          ; arg = sub arg
          ; resume = sub resume
          ; local_instance
          ; yield_ty = f yield_ty
          }
      | Annotated (e, annot) -> Annotated (sub e, annot)
      | Marked (m, e) -> Marked (m, sub e)
      | Settled_splice settled ->
        (match Settled_splice.get settled with
         | `Settled e -> Settled_splice (Settled_splice.of_settled (sub e))
         | `Unsettled code ->
           Settled_splice (Settled_splice.create ~code:(sub code)))
      | Splice { code; subs } ->
        let subs =
          match subs with
          | Explicit subs ->
            Subs.Explicit (List.map subs ~f:(fun (k, e) -> k, sub e))
          | Implicit _ -> subs
        in
        Splice { code = sub code; subs }
      | Toplevel_splice { code; expansion } ->
        Toplevel_splice { code = sub code; expansion = sub expansion }
      | Quote { body; viewpoint } -> Quote { body = sub body; viewpoint }
      | In_viewpoint { viewpoint; sealed_ty; expr } ->
        In_viewpoint
          { viewpoint; sealed_ty = Option.map sealed_ty ~f; expr = sub expr }
      | Tuple es -> Tuple (List.map es ~f:sub)
      | Array es -> Array (List.map es ~f:sub)
      | Index (e1, e2) -> Index (sub e1, sub e2)
      | Index_set (e1, e2, e3) -> Index_set (sub e1, sub e2, sub e3)
      | Deref e -> Deref (sub e)
      | Addr e -> Addr (sub e)
      | Offset e -> Offset (sub e)
      | At_offset (e1, e2) -> At_offset (sub e1, sub e2)
      | Construct (c, es) -> Construct (c, List.map es ~f:sub)
      | Record { record; fields } ->
        Record { record; fields = List.map fields ~f:(fun (k, e) -> k, sub e) }
      | Field (e, fld) -> Field (sub e, fld)
      | Record_update { record; expr; fields } ->
        Record_update
          { record
          ; expr = sub expr
          ; fields = List.map fields ~f:(fun (k, e) -> k, sub e)
          }
      | Match { scrutinee; cases; exception_cases } ->
        let map_cases =
          List.map ~f:(fun (p, e) -> Pattern.map_types p ~owner ~f, sub e)
        in
        Match
          { scrutinee = sub scrutinee
          ; cases = map_cases cases
          ; exception_cases = map_cases exception_cases
          }
      | Poly_record fields ->
        Poly_record (List.map fields ~f:(fun (k, e) -> k, sub e))
      | Poly_field (e, lbl) -> Poly_field (sub e, lbl)
      | Poly_extend (fields, e) ->
        Poly_extend (List.map fields ~f:(fun (k, e) -> k, sub e), sub e)
      | Poly_restrict (e, lbl) -> Poly_restrict (sub e, lbl)
      | Poly_update (e, fields) ->
        Poly_update (sub e, List.map fields ~f:(fun (k, e) -> k, sub e))
      | Poly_variant (tag, Some e) -> Poly_variant (tag, Some (sub e))
      | Pack { slots; slot_kinds } ->
        let slots =
          List.map slots ~f:(function
            | Pack_slot.Val e -> Pack_slot.Val (sub e)
            | Mut (Package_slot s) ->
              Mut
                (Package_slot
                   { s with
                     pkg = sub s.pkg
                   ; slot_kinds = map_slot_kinds ~f s.slot_kinds
                   })
            | Mut ((Local _ | Toplevel _) as target) -> Mut target
            | Exn (Package_slot s) ->
              Exn
                (Package_slot
                   { s with
                     pkg = sub s.pkg
                   ; slot_kinds = map_slot_kinds ~f s.slot_kinds
                   })
            | Exn ((Static _ | Local _) as src) -> Exn src)
        in
        Pack { slots; slot_kinds = map_slot_kinds ~f slot_kinds }
      | Package_get { pkg; index; slot_kinds } ->
        Package_get
          { pkg = sub pkg; index; slot_kinds = map_slot_kinds ~f slot_kinds }
      | Package_get_mut { pkg; index; slot_kinds; content_ty } ->
        Package_get_mut
          { pkg = sub pkg
          ; index
          ; slot_kinds = map_slot_kinds ~f slot_kinds
          ; content_ty = f content_ty
          }
      | Package_set_mut { pkg; index; slot_kinds; content_ty; value } ->
        Package_set_mut
          { pkg = sub pkg
          ; index
          ; slot_kinds = map_slot_kinds ~f slot_kinds
          ; content_ty = f content_ty
          ; value = sub value
          }
      | Package_addr { pkg; index; slot_kinds; content_ty } ->
        Package_addr
          { pkg = sub pkg
          ; index
          ; slot_kinds = map_slot_kinds ~f slot_kinds
          ; content_ty = f content_ty
          }
      | Package_addr_mut { pkg; index; slot_kinds; content_ty } ->
        Package_addr_mut
          { pkg = sub pkg
          ; index
          ; slot_kinds = map_slot_kinds ~f slot_kinds
          ; content_ty = f content_ty
          }
      | Dynamic_exn_construct { source; modalities; args } ->
        let source =
          match source with
          | Exn_source.Package_slot s ->
            Exn_source.Package_slot
              { s with
                pkg = sub s.pkg
              ; slot_kinds = map_slot_kinds ~f s.slot_kinds
              }
          | (Static _ | Local _) as src -> src
        in
        Dynamic_exn_construct
          { source; modalities; args = List.map args ~f:sub }
      | Error es -> Error (List.map es ~f:sub)
    in
    { t with desc; ty = f t.ty }
  ;;

  let iter_children t ~(f @ local) =
    match t.desc with
    | Settled_splice settled ->
      (match Settled_splice.get settled with
       | `Settled e -> f Child.same e
       | `Unsettled code -> f { Child.same with depth = -1 } code)
    | _ ->
      ignore
        (map_children t ~f:(fun child e ->
           f child e;
           e)
         : t)
  ;;

  let fold_children t ~init ~(f @ local) =
    let acc = ref init in
    iter_children t ~f:(fun child e -> acc := f !acc child e);
    !acc
  ;;

  let rec unwrap t =
    match t.desc with
    | Annotated (inner, _)
    | Marked (_, inner)
    | In_viewpoint { expr = inner; _ } -> unwrap inner
    | Settled_splice settled ->
      (match Settled_splice.get settled with
       | `Settled inner -> unwrap inner
       | `Unsettled _ -> t)
    | _ -> t
  ;;

  let bind_held_instances t =
    match t.desc with
    | Coroutine coroutine
      when List.exists coroutine.instances ~f:(fun slot ->
             Option.is_some slot.value) ->
      let held = Instance_slot.held_exn coroutine.instances coroutine.held in
      let literal =
        { t with
          desc =
            Coroutine
              { coroutine with
                instances =
                  List.map held ~f:(fun slot -> { slot with value = None })
              }
        }
      in
      Some
        (List.fold_right held ~init:literal ~f:(fun slot in_ ->
           match slot.value with
           | None -> in_
           | Some body ->
             { in_ with
               desc =
                 Let
                   { ident = slot.ident
                   ; args = []
                   ; annots = []
                   ; result_annot = None
                   ; mode = None
                   ; generalized = false
                   ; yielding = false
                   ; body
                   ; in_
                   }
             ; made = Made.none
             }))
    | _ -> None
  ;;

  let sub_exprs t =
    List.rev (fold_children t ~init:[] ~f:(fun acc _ e -> e :: acc))
  ;;

  let rec has_error t =
    match t.desc with
    | Error _ -> true
    | Match { cases; exception_cases; scrutinee = _ }
      when List.exists (cases @ exception_cases) ~f:(fun (pattern, _) ->
             Pattern.has_error pattern) -> true
    | Coroutine { arg; _ } when Pattern.has_error arg -> true
    | _ -> List.exists (sub_exprs t) ~f:has_error
  ;;

  module Ref = struct
    type t =
      | Binder of Binder.t
      | Free of string
  end

  let iter_own_refs t ~(f @ local) =
    let var : Var_ref.t -> unit = function
      | Bound binder | Persistent binder -> f (Ref.Binder binder)
      | By_symbol ident -> f (Ref.Binder (Toplevel ident))
      | Free name -> f (Free name)
      | Prim _ | Intrinsic _ -> ()
    in
    let rec pattern (p : Pattern.t) =
      match p.desc with
      | Dynamic_exception { tag; arg_tys = _; modalities = _; args } ->
        (match tag with
         | Local tag_ref -> var tag_ref
         | Package_slot { pkg; _ } -> var pkg);
        patterns args
      | Any | Var _ | Lit _ | Poly_variant (_, None) -> ()
      | Tuple ps
      | Array { items = ps; open_ = _ }
      | Construct (_, ps)
      | Error ps -> patterns ps
      | Deref p | Poly_variant (_, Some p) -> pattern p
      | Or (p, q) ->
        pattern p;
        pattern q
      | Record fields -> field_patterns fields
      | Poly_record { fields; rest = _ } -> poly_field_patterns fields
    and patterns = function
      | [] -> ()
      | p :: rest ->
        pattern p;
        patterns rest
    and field_patterns = function
      | [] -> ()
      | (_, p) :: rest ->
        pattern p;
        field_patterns rest
    and poly_field_patterns = function
      | [] -> ()
      | (_, p) :: rest ->
        pattern p;
        poly_field_patterns rest
    in
    let rec case_patterns = function
      | [] -> ()
      | (p, _) :: rest ->
        pattern p;
        case_patterns rest
    in
    let rec pack_slots = function
      | [] -> ()
      | slot :: rest ->
        (match slot with
         | Pack_slot.Mut (Local ident) -> f (Ref.Binder (Local ident))
         | Pack_slot.Mut (Toplevel ident) -> f (Ref.Binder (Toplevel ident))
         | Pack_slot.Exn (Local tag_ref) -> var tag_ref
         | Pack_slot.Val _
         | Pack_slot.Mut (Package_slot _)
         | Pack_slot.Exn (Static _ | Package_slot _) -> ());
        pack_slots rest
    in
    match t.desc with
    | Var (var_ref, _) | Assign (var_ref, _, _) -> var var_ref [@nontail]
    | Splice { subs = Implicit providers; _ } ->
      Map.iter providers ~f:(fun provider ->
        match provider with
        | Local binder -> f (Binder binder)
        | Outside_quote | Sealed -> ())
      [@nontail]
    | Pack { slots; _ } -> pack_slots slots [@nontail]
    | Dynamic_exn_construct { source = Local tag_ref; modalities = _; args = _ }
      -> var tag_ref [@nontail]
    | Match { cases; exception_cases; scrutinee = _ } ->
      case_patterns cases;
      case_patterns exception_cases [@nontail]
    | Coroutine { arg; reached; instances; held; _ } ->
      List.iter reached ~f:(fun ident -> f (Ref.Binder (Local ident)));
      List.iter
        (Instance_slot.may_hold instances held)
        ~f:(fun (slot : _ Instance_slot.t) ->
          match slot.value with
          | None -> f (Ref.Binder (Local slot.ident))
          | Some _ -> ());
      pattern arg [@nontail]
    | _ -> ()
  ;;

  let locals t =
    let found = Ident.Hash_set.create () in
    let rec go t =
      iter_own_refs t ~f:(function
        | Binder (Local ident) -> Hash_set.add found ident
        | Binder (Toplevel _) | Free _ -> ());
      iter_children t ~f:(fun child t ->
        List.iter child.binds ~f:(Hash_set.add found);
        go t)
    in
    go t;
    found
  ;;

  let rec refers_to t ~(local_ f) =
    let found = ref false in
    iter_own_refs t ~f:(function
      | Binder binder -> if f binder then found := true
      | Free _ -> ());
    !found || (List.exists (sub_exprs t) ~f:(refers_to ~f) [@nontail])
  ;;

  let refers_to_itself ~ident body =
    refers_to body ~f:(function
      | Local id -> Ident.equal id ident
      | Toplevel _ -> false)
  ;;
end

module Toplevel = struct
  module Kind = struct
    type t =
      | Value
      | Mut
      | Function of Ident.t Nonempty_list.t
    [@@deriving sexp_of]
  end

  type t =
    { ident : Toplevel_ident.t
    ; kind : Kind.t
    ; scheme : Hum.Ty.t
    ; body : Expr.t
    ; partials : Allocation.Id.t list [@sexp.list]
    ; export : (string * C_signature.t) option [@sexp.option]
    ; viewpoint : Module_path.t [@sexp_drop_if fun _ -> true]
    ; name_loc : Loc.t [@sexp_drop_if fun _ -> true]
    }
  [@@deriving sexp_of]

  let sexp_of_t t = Hum.scoped (fun () -> sexp_of_t t)
end

module Scc = struct
  type t = { members : Toplevel.t list } [@@deriving sexp_of]
end

module Expect_test = struct
  type t =
    { name : string Located.t
    ; body : Expr.t
    ; loc : Loc.t
    ; generated : bool [@sexp.bool]
    }
  [@@deriving sexp_of]
end

module Bench = struct
  type t =
    { name : string Located.t
    ; param : (Ident.t * Expr.t list) option
    ; body : Expr.t
    ; loc : Loc.t
    ; generated : bool [@sexp.bool]
    }
  [@@deriving sexp_of]
end

module Program = struct
  module Item = struct
    type t =
      | Toplevel of Toplevel_ident.t
      | Module of string * t list
    [@@deriving sexp_of]

    let rec toplevels = function
      | Toplevel ident -> [ ident ]
      | Module (_, items) -> List.concat_map items ~f:toplevels
    ;;
  end

  type t =
    { sccs : Scc.t list
    ; implicit_templates : Toplevel.t list
    ; items : Item.t list
    ; expect_tests : Expect_test.t list
    ; benches : Bench.t list
    ; declaration_splices : Expr.t list
    ; allocations : Allocation.t list
    }
  [@@deriving sexp_of]

  let exprs
    { sccs
    ; implicit_templates
    ; items = _
    ; expect_tests
    ; benches
    ; declaration_splices
    ; allocations = _
    }
    =
    List.concat_map sccs ~f:(fun (scc : Scc.t) ->
      List.map scc.members ~f:(fun (member : Toplevel.t) -> member.body))
    @ List.map implicit_templates ~f:(fun (member : Toplevel.t) -> member.body)
    @ List.map expect_tests ~f:(fun (test : Expect_test.t) -> test.body)
    @ List.concat_map benches ~f:(fun (bench : Bench.t) ->
      bench.body
      :: Option.value_map bench.param ~default:[] ~f:(fun (_, args) -> args))
    @ declaration_splices
  ;;

  let has_error t = List.exists (exprs t) ~f:Expr.has_error
end
