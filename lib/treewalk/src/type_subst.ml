open! Import

type t =
  { ty_map : Type.ty Int.Map.t
  ; row_map : Type.row Int.Map.t
  ; pres_map : Type.presence Int.Map.t
  ; modes : Mode_instance.t
  }

let empty =
  { ty_map = Int.Map.empty
  ; row_map = Int.Map.empty
  ; pres_map = Int.Map.empty
  ; modes = Mode_instance.empty
  }
;;

let modes t = t.modes
let empty_global = { empty with modes = Mode_instance.empty_global }
let global t = { t with modes = Mode_instance.to_lower_unpinned t.modes }

let is_empty t =
  Map.is_empty t.ty_map && Map.is_empty t.row_map && Map.is_empty t.pres_map
;;

let rec apply_ty t ~fresh_id ~resolving ty =
  if is_empty t then ty else Type.map_ty (mapper t ~fresh_id ~resolving) ty

and apply_row t ~fresh_id ~resolving row =
  if is_empty t then row else Type.map_row (mapper t ~fresh_id ~resolving) row

and apply_pres t ~resolving pres =
  match Type.canonical_presence pres with
  | (Present | Absent) as p -> p
  | PVar var ->
    (match Map.find t.pres_map var.id with
     | Some bound when not (Set.mem resolving var.id) ->
       apply_pres t ~resolving:(Set.add resolving var.id) bound
     | Some _ | None -> PVar var)

and mapper t ~fresh_id ~resolving : Type.Mapper.t =
  { keeps =
      (fun var ->
        (not (Map.mem t.ty_map var.id))
        && (not (Map.mem t.row_map var.id))
        && not (Map.mem t.pres_map var.id))
  ; ty =
      (fun var ->
        match Map.find t.ty_map var.id with
        | Some bound when not (Set.mem resolving var.id) ->
          apply_ty t ~fresh_id ~resolving:(Set.add resolving var.id) bound
        | Some _ | None -> TVar var)
  ; row =
      (fun var ->
        match Map.find t.row_map var.id with
        | Some bound when not (Set.mem resolving var.id) ->
          apply_row t ~fresh_id ~resolving:(Set.add resolving var.id) bound
        | Some _ | None -> RVar var)
  ; presence =
      (fun var ->
        match Map.find t.pres_map var.id with
        | Some bound when not (Set.mem resolving var.id) ->
          apply_pres t ~resolving:(Set.add resolving var.id) bound
        | Some _ | None -> PVar var)
  ; mode = Fn.id
  ; id = fresh_id
  }
;;

let apply t ~fresh_id ty = apply_ty t ~fresh_id ~resolving:Int.Set.empty ty

module Int_pair = struct
  module T = struct
    type t = int * int [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

let expand_alias_once aliases ~fresh_id name args =
  match Hashtbl.find aliases name with
  | Some ({ params; kind = Alias body; _ } : Signature.Type_decl.t)
    when List.length params = List.length args ->
    let ty_bindings = ref Int.Map.empty in
    let row_bindings = ref Int.Map.empty in
    List.iter2_exn params args ~f:(fun (param : Type.arg) (arg : Type.arg) ->
      match param, arg with
      | ATy param_ty, ATy arg_ty ->
        (match Type.canonical_ty param_ty with
         | TVar { id; _ } ->
           ty_bindings := Map.set !ty_bindings ~key:id ~data:arg_ty
         | _ -> ())
      | ATy param_ty, ARow arg_row ->
        (match Type.canonical_ty param_ty with
         | TVar { id; _ } ->
           ty_bindings
           := Map.set
                !ty_bindings
                ~key:id
                ~data:(Type.TRecord { id = fresh_id (); row = arg_row })
         | _ -> ())
      | ARow param_row, ARow arg_row ->
        (match Type.canonical_row param_row with
         | RVar { id; _ } ->
           row_bindings := Map.set !row_bindings ~key:id ~data:arg_row
         | _ -> ())
      | _, AMode _ | AMode _, _ | ARow _, ATy _ -> ());
    let subst =
      { ty_map = !ty_bindings
      ; row_map = !row_bindings
      ; pres_map = Int.Map.empty
      ; modes = Mode_instance.empty
      }
    in
    Some (apply subst ~fresh_id body)
  | Some _ | None -> None
;;

let match_scheme ~aliases ~fresh_id ~parent ~caller ~observed ~scheme ~instance =
  let inst = apply caller ~fresh_id instance in
  let ty_map = ref parent.ty_map in
  let row_map = ref parent.row_map in
  let pres_map = ref parent.pres_map in
  let seen_pairs = Int_pair.Hash_set.create () in
  let rec match_ty (s : Type.ty) (i : Type.ty) =
    match Type.canonical_ty s, Type.canonical_ty i with
    | TVar { id; state = Generic; _ }, i ->
      ty_map := Map.set !ty_map ~key:id ~data:i
    | TVar _, _ -> ()
    | TArrow (sa, sr, _), TArrow (ia, ir, _) ->
      match_ty sa ia;
      match_ty sr ir
    | TTuple ss, TTuple is when List.length ss = List.length is ->
      List.iter2_exn ss is ~f:match_ty
    | TCon (sn, sargs), TCon (in_, iargs)
      when Canonical_name.equal sn in_ && List.length sargs = List.length iargs
      ->
      List.iter2_exn sargs iargs ~f:(fun sa ia ->
        match sa, ia with
        | ATy st, ATy it -> match_ty st it
        | ARow sr, ARow ir -> match_row sr ir
        | AMode _, AMode _ -> ()
        | _ -> ())
    | TCon (sn, sargs), i ->
      (match expand_alias_once aliases ~fresh_id sn sargs with
       | Some expanded -> match_ty expanded i
       | None ->
         (match i with
          | TCon (in_, iargs) ->
            (match expand_alias_once aliases ~fresh_id in_ iargs with
             | Some expanded' -> match_ty s expanded'
             | None -> ())
          | _ -> ()))
    | s, TCon (in_, iargs) ->
      (match expand_alias_once aliases ~fresh_id in_ iargs with
       | Some expanded' -> match_ty s expanded'
       | None -> ())
    | TCode { inner = si; context = sc }, TCode { inner = ii; context = ic } ->
      match_ty si ii;
      match_row sc ic
    | TRecord { id = id1; row = sr }, TRecord { id = id2; row = ir }
    | TVariant { id = id1; row = sr }, TVariant { id = id2; row = ir } ->
      if not (Hash_set.mem seen_pairs (id1, id2))
      then (
        Hash_set.add seen_pairs (id1, id2);
        match_row sr ir)
    | _ -> ()
  and match_row (s_row : Type.row) (i_row : Type.row) =
    let rec collect_inst seen acc (row : Type.row) =
      match Type.canonical_row row with
      | REmpty -> acc, Type.REmpty
      | RVar _ as tail -> acc, tail
      | RExtend (label, pres, _assigned, _mode, ty, rest) ->
        if Set.mem seen label
        then collect_inst seen acc rest
        else (
          let seen = Set.add seen label in
          let pres = Type.canonical_presence pres in
          collect_inst seen (Map.set acc ~key:label ~data:(pres, ty)) rest)
    in
    let inst_entries, tail_row =
      collect_inst String.Set.empty String.Map.empty i_row
    in
    let rec walk_scheme consumed (row : Type.row) =
      match Type.canonical_row row with
      | REmpty -> ()
      | RVar { id; state = Generic; _ } ->
        let residual =
          Map.fold_right
            inst_entries
            ~init:tail_row
            ~f:(fun ~key:label ~data:(pres, ty) acc ->
              if Set.mem consumed label
              then acc
              else Type.RExtend (label, pres, Type.Absent, None, ty, acc))
        in
        row_map := Map.set !row_map ~key:id ~data:residual
      | RVar _ -> ()
      | RExtend (label, s_pres, _assigned, _mode, s_ty, s_rest) ->
        if Set.mem consumed label
        then walk_scheme consumed s_rest
        else (
          let consumed = Set.add consumed label in
          (match Map.find inst_entries label with
           | Some (i_pres, i_ty) ->
             (match Type.canonical_presence s_pres with
              | PVar { id; state = Generic; _ } ->
                pres_map := Map.set !pres_map ~key:id ~data:i_pres
              | Present | Absent | PVar _ -> ());
             (match i_pres with
              | Present | PVar _ -> match_ty s_ty i_ty
              | Absent -> ())
           | None ->
             (match Type.canonical_presence s_pres, tail_row with
              | PVar { id; state = Generic; _ }, REmpty ->
                pres_map := Map.set !pres_map ~key:id ~data:Type.Absent
              | _ -> ()));
          walk_scheme consumed s_rest)
    in
    walk_scheme String.Set.empty s_row
  in
  match_ty scheme inst;
  let same_maps =
    phys_equal !ty_map parent.ty_map
    && phys_equal !row_map parent.row_map
    && phys_equal !pres_map parent.pres_map
  in
  let modes =
    if observed
    then
      Mode_instance.match_
        ~expand:(expand_alias_once aliases ~fresh_id)
        ~parent:parent.modes
        ~caller:caller.modes
        ~nested:true
        ~observed:true
        ~scheme
        ~instance:inst
    else parent.modes
  in
  if same_maps && Mode_instance.equal modes parent.modes
  then parent
  else
    { ty_map = !ty_map
    ; row_map = !row_map
    ; pres_map = !pres_map
    ; modes = (if observed then modes else Mode_instance.empty)
    }
;;

(* The mode variables of the types substituted are those of the trees the
   instances were made from: what the instance fixes of them is in [modes]. *)
let same a b =
  let same_var _ _ = true in
  phys_equal a b
  || (Map.equal (Type.same_ty_structurally ~same_var) a.ty_map b.ty_map
      && Map.equal (Type.same_row ~same_var) a.row_map b.row_map
      && Map.equal Type.same_presence a.pres_map b.pres_map
      && Mode_instance.equal a.modes b.modes)
;;
