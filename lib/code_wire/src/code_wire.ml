open! Import
module Tags = Stag_code_wire_tags.Code_wire_tags
module Decoded = Run_code.Decoded

module Capture = struct
  (* The wire uses the canonical representation: an empty bitmap for scalars,
     otherwise ending with the word containing the last pointer. *)
  let check_box ({ bytes; ptr_bitmap } : Run_code.Capture_box.t) =
    let n = Array.length ptr_bitmap in
    if bytes < 0 || bytes > 0xffff_ffff
    then Or_error.error_string "capture size does not fit in u32"
    else if n = 0
    then Ok ()
    else if bytes mod 8 <> 0
    then Or_error.error_string "unaligned pointer-bearing capture"
    else (
      let size_words = bytes / 8 in
      let last = ptr_bitmap.(n - 1) in
      if Int64.equal last 0L
      then Or_error.error_string "trailing zero capture bitmap word"
      else if n > (size_words + 63) / 64
              || (n * 64) - Int64.to_int_trunc (Int64.clz last) > size_words
      then Or_error.error_string "pointer bitmap exceeds capture size"
      else Ok ())
  ;;

  module Kind = struct
    type 'ty t =
      | Plain of
          { ty : 'ty
          ; binding : Mode.Const.t
          ; box : Run_code.Capture_box.t
          }
      | Poly of
          { poly_id : int
          ; sub_captures : int list
          }
    [@@deriving sexp_of]
  end

  type ('ident, 'ty) t =
    { ident : 'ident
    ; direct : bool
    ; kind : 'ty Kind.t
    }
  [@@deriving sexp_of]
end

(* An intrinsic by its position in [Intrinsic.all], as the C runtime's names of
   them ([stag_intrinsic_names]) are. *)
module Intrinsic_index = struct
  let all = Array.of_list Intrinsic.all

  let of_intrinsic =
    let table = Hashtbl.create (module Intrinsic) in
    Array.iteri all ~f:(fun i intrinsic ->
      Hashtbl.set table ~key:intrinsic ~data:i);
    Hashtbl.find_exn table
  ;;

  let to_intrinsic i =
    if i >= 0 && i < Array.length all then Some all.(i) else None
  ;;
end

module Out = struct
  type t = Buffer.t

  let u8 t n = Buffer.add_char t (Char.of_int_exn (n land 0xff))

  let u16 t n =
    u8 t n;
    u8 t (n lsr 8)
  ;;

  let u32 t n =
    u16 t n;
    u16 t (n lsr 16)
  ;;

  let i32 = u32

  let i64 t (n : int64) =
    for i = 0 to 7 do
      u8
        t
        (Int64.shift_right_logical n (i * 8)
         |> Int64.bit_and 0xffL
         |> Int64.to_int_exn)
    done
  ;;

  let string t s =
    u32 t (String.length s);
    Buffer.add_string t s
  ;;

  let bool t b = u8 t (if b then 1 else 0)
  let count t l = u32 t (List.length l)

  let loc t (loc : Loc.t) =
    string t (Loc.file_name loc);
    let pos (pos : Loc.Pos.t) =
      u32 t pos.#line;
      u32 t pos.#col;
      u32 t pos.#offset
    in
    pos loc.start;
    pos loc.stop
  ;;
end

module In = struct
  type t =
    { data : string
    ; mutable pos : int
    }

  let fail t msg = raise_s [%message "Code_wire.Reader" msg ~pos:(t.pos : int)]

  let fail_error t error =
    raise_s
      [%message "Code_wire.Reader" ~_:(error : Error.t) ~pos:(t.pos : int)]
  ;;

  let ensure t n =
    if n < 0 || t.pos + n > String.length t.data
    then fail t "unexpected end of code"
  ;;

  let u8 t =
    ensure t 1;
    let b = Char.to_int t.data.[t.pos] in
    t.pos <- t.pos + 1;
    b
  ;;

  let u16 t =
    let b0 = u8 t in
    b0 lor (u8 t lsl 8)
  ;;

  let u32 t =
    let lo = u16 t in
    lo lor (u16 t lsl 16)
  ;;

  let i32 t =
    let u = u32 t in
    if u >= 0x8000_0000 then u - 0x1_0000_0000 else u
  ;;

  let i64 t =
    ensure t 8;
    let acc = ref 0L in
    for i = 7 downto 0 do
      acc
      := Int64.bit_or
           (Int64.shift_left !acc 8)
           (Int64.of_int (Char.to_int t.data.[t.pos + i]))
    done;
    t.pos <- t.pos + 8;
    !acc
  ;;

  let string t =
    let n = u32 t in
    ensure t n;
    let s = String.sub t.data ~pos:t.pos ~len:n in
    t.pos <- t.pos + n;
    s
  ;;

  let bool t =
    match u8 t with
    | 0 -> false
    | 1 -> true
    | _ -> fail t "invalid boolean"
  ;;

  let loc t =
    let file = string t in
    let pos () : Loc.Pos.t =
      let line = u32 t in
      let col = u32 t in
      let offset = u32 t in
      #{ line; col; offset }
    in
    let start = pos () in
    let stop = pos () in
    Loc.create ~file ~start ~stop
  ;;

  let tag (type a) t (module E : Tags.Enum with type t = a) what : a =
    match E.of_int (u8 t) with
    | Some tag -> tag
    | None -> fail t ("invalid " ^ what ^ " tag")
  ;;

  (* Counts are bounded by the bytes left, as every element takes one. *)
  let list t f =
    let n = u32 t in
    if n > String.length t.data - t.pos then fail t "count past the end";
    (* In order: [List.init] doesn't call [f] first to last. *)
    let rec go acc n =
      if n = 0 then List.rev acc else go (f () :: acc) (n - 1)
    in
    go [] n
  ;;
end

module Header = struct
  let write out =
    Buffer.add_string out Tags.magic;
    Out.u16 out Tags.version;
    Out.u16 out 0
  ;;

  let read (r : In.t) =
    In.ensure r (String.length Tags.magic);
    if not
         (String.equal
            (String.sub r.data ~pos:0 ~len:(String.length Tags.magic))
            Tags.magic)
    then In.fail r "not code (bad magic)";
    r.pos <- String.length Tags.magic;
    let version = In.u16 r in
    if version <> Tags.version
    then
      raise_s
        [%message
          "Code_wire.Reader: unsupported version"
            (version : int)
            ~expected:(Tags.version : int)];
    if In.u16 r <> 0 then In.fail r "unknown flags"
  ;;
end

(* Type tables ([Type_table]), as [Tags.Ty_entry] describes. *)
module Ty_wire = struct
  module Entry = Type_table.Entry

  let write_const
    out
    ({ stage; provenance; locality; access; ownership } : Mode.Const.t)
    =
    List.iter
      [ Mode.Stage.index stage
      ; Mode.Provenance.index provenance
      ; Mode.Locality.index locality
      ; Mode.Access.index access
      ; Mode.Ownership.index ownership
      ]
      ~f:(Out.u8 out)
  ;;

  let read_axis r all =
    match List.nth all (In.u8 r) with
    | Some point -> point
    | None -> In.fail r "invalid mode point"
  ;;

  let read_const r : Mode.Const.t =
    let stage = read_axis r Mode.Stage.all in
    let provenance = read_axis r Mode.Provenance.all in
    let locality = read_axis r Mode.Locality.all in
    let access = read_axis r Mode.Access.all in
    let ownership = read_axis r Mode.Ownership.all in
    { stage; provenance; locality; access; ownership }
  ;;

  let write_side out (side : Type_table.Mode_side.t) =
    let tag t = Out.u8 out (Tags.Mode_side.to_int t) in
    match side with
    | Fixed const ->
      tag Fixed;
      write_const out const
    | Var n ->
      tag Var;
      Out.u32 out n
    | Var_at (n, locality) ->
      tag Var_at;
      Out.u32 out n;
      Out.u8 out (Mode.Locality.index locality)
  ;;

  let read_side r : Type_table.Mode_side.t =
    match In.tag r (module Tags.Mode_side) "mode side" with
    | Fixed -> Fixed (read_const r)
    | Var -> Var (In.u32 r)
    | Var_at ->
      let n = In.u32 r in
      Var_at (n, read_axis r Mode.Locality.all)
  ;;

  let rec write_path out ({ root; segments } : Module_path.t) =
    let root_tag t = Out.u8 out (Tags.Path_root.to_int t) in
    (match root with
     | Prelude -> root_tag Prelude
     | Program -> root_tag Program
     | Self id ->
       root_tag Self;
       Out.i32 out id
     | Local { id; name; rank } ->
       root_tag Local;
       Out.i32 out id;
       Out.string out name;
       Out.i32 out rank);
    Out.count out segments;
    List.iter segments ~f:(write_segment out)

  and write_segment out (segment : Module_path.Segment.t) =
    let tag t = Out.u8 out (Tags.Path_segment.to_int t) in
    match segment with
    | Name name ->
      tag Name;
      Out.string out name
    | Apply (segment, args) ->
      tag Apply;
      write_segment out segment;
      Out.count out args;
      List.iter args ~f:(write_path out)
    | Struct_arg (name, i) ->
      tag Struct_arg;
      Out.string out name;
      Out.u32 out i
  ;;

  let rec read_path r : Module_path.t =
    let root : Module_path.Root.t =
      match In.tag r (module Tags.Path_root) "module path root" with
      | Prelude -> Prelude
      | Program -> Program
      | Self -> Self (In.i32 r)
      | Local ->
        let id = In.i32 r in
        let name = In.string r in
        let rank = In.i32 r in
        Local { id; name; rank }
    in
    { root; segments = In.list r (fun () -> read_segment r) }

  and read_segment r : Module_path.Segment.t =
    match In.tag r (module Tags.Path_segment) "module path segment" with
    | Name -> Name (In.string r)
    | Apply ->
      let segment = read_segment r in
      Apply (segment, In.list r (fun () -> read_path r))
    | Struct_arg ->
      let name = In.string r in
      Struct_arg (name, In.u32 r)
  ;;

  let write_arg out (arg : Type_table.Arg.t) =
    let tag t = Out.u8 out (Tags.Ty_arg.to_int t) in
    match arg with
    | Ty i ->
      tag Ty;
      Out.u32 out i
    | Row i ->
      tag Row;
      Out.u32 out i
    | Mode (Fixed (stage, provenance)) ->
      tag Mode_fixed;
      Out.u8 out (Mode.Stage.index stage);
      Out.u8 out (Mode.Provenance.index provenance)
    | Mode (Var n) ->
      tag Mode_var;
      Out.u32 out n
  ;;

  let read_arg r : Type_table.Arg.t =
    match In.tag r (module Tags.Ty_arg) "type argument" with
    | Ty -> Ty (In.u32 r)
    | Row -> Row (In.u32 r)
    | Mode_fixed ->
      let stage = read_axis r Mode.Stage.all in
      Mode (Fixed (stage, read_axis r Mode.Provenance.all))
    | Mode_var -> Mode (Var (In.u32 r))
  ;;

  let write_modality out (m : Member_modality.t) =
    let tag t = Out.u8 out (Tags.Member_modality.to_int t) in
    match m with
    | Id -> tag Id
    | Meet c ->
      tag Meet;
      write_const out c
    | Param i ->
      tag Param;
      Out.u32 out i
  ;;

  let read_modality r : Member_modality.t =
    match In.tag r (module Tags.Member_modality) "member modality" with
    | Id -> Id
    | Meet -> Meet (read_const r)
    | Param -> Param (In.u32 r)
  ;;

  let rec write_package_sig
    out
    ({ self; items; name } : Type_table.Package_sig.t)
    =
    write_path out self;
    (match name with
     | None -> Out.bool out false
     | Some { module_; name } ->
       Out.bool out true;
       write_path out module_;
       Out.string out name);
    Out.count out items;
    List.iter items ~f:(write_package_item out)

  and write_package_item out (item : Type_table.Package_sig.item) =
    let tag t = Out.u8 out (Tags.Package_item.to_int t) in
    match item with
    | Type { name; params; kind } ->
      tag Type;
      Out.string out name;
      Out.count out params;
      List.iter params ~f:(write_arg out);
      let kind_tag t = Out.u8 out (Tags.Package_type_kind.to_int t) in
      (match kind with
       | Abstract -> kind_tag Abstract
       | Alias i ->
         kind_tag Alias;
         Out.u32 out i
       | Variant ctors ->
         kind_tag Variant;
         Out.count out ctors;
         List.iter ctors ~f:(fun (cname, args, mods) ->
           Out.string out cname;
           Out.count out args;
           List.iter args ~f:(Out.u32 out);
           Out.count out mods;
           List.iter mods ~f:(write_modality out))
       | Record fields ->
         kind_tag Record;
         Out.count out fields;
         List.iter fields ~f:(fun (fname, ty, m) ->
           Out.string out fname;
           Out.u32 out ty;
           write_modality out m))
    | Val { name; mut_; unsized; ty; stage; provenance; access } ->
      tag Val;
      Out.string out name;
      Out.bool out mut_;
      Out.bool out unsized;
      Out.u32 out ty;
      Out.u8 out (Mode.Stage.index stage);
      Out.u8 out (Mode.Provenance.index provenance);
      Out.u8 out (Mode.Access.index access)
    | Exception { name; args; modalities } ->
      tag Exception;
      Out.string out name;
      Out.count out args;
      List.iter args ~f:(Out.u32 out);
      Out.count out modalities;
      List.iter modalities ~f:(write_modality out)
    | Module { name; sig_ } ->
      tag Module;
      Out.string out name;
      write_package_sig out sig_
    | Module_alias { name; target } ->
      tag Module_alias;
      Out.string out name;
      write_path out target
    | Module_type { name; sig_ } ->
      tag Module_type;
      Out.string out name;
      write_package_sig out sig_
  ;;

  let rec read_package_sig r : Type_table.Package_sig.t =
    let self = read_path r in
    let name : Canonical_name.t option =
      if In.bool r
      then (
        let module_ = read_path r in
        let name = In.string r in
        Some { module_; name })
      else None
    in
    let items = In.list r (fun () -> read_package_item r) in
    { self; items; name }

  and read_package_item r : Type_table.Package_sig.item =
    match In.tag r (module Tags.Package_item) "package item" with
    | Type ->
      let name = In.string r in
      let params = In.list r (fun () -> read_arg r) in
      let kind : Type_table.Package_type_kind.t =
        match In.tag r (module Tags.Package_type_kind) "package type kind" with
        | Abstract -> Abstract
        | Alias -> Alias (In.u32 r)
        | Variant ->
          Variant
            (In.list r (fun () ->
               let cname = In.string r in
               let args = In.list r (fun () -> In.u32 r) in
               let mods = In.list r (fun () -> read_modality r) in
               cname, args, mods))
        | Record ->
          Record
            (In.list r (fun () ->
               let fname = In.string r in
               let ty = In.u32 r in
               let m = read_modality r in
               fname, ty, m))
      in
      Type { name; params; kind }
    | Val ->
      let name = In.string r in
      let mut_ = In.bool r in
      let unsized = In.bool r in
      let ty = In.u32 r in
      let stage = read_axis r Mode.Stage.all in
      let provenance = read_axis r Mode.Provenance.all in
      let access = read_axis r Mode.Access.all in
      Val { name; mut_; unsized; ty; stage; provenance; access }
    | Exception ->
      let name = In.string r in
      let args = In.list r (fun () -> In.u32 r) in
      let modalities = In.list r (fun () -> read_modality r) in
      Exception { name; args; modalities }
    | Module ->
      let name = In.string r in
      let sig_ = read_package_sig r in
      Module { name; sig_ }
    | Module_alias ->
      let name = In.string r in
      let target = read_path r in
      Module_alias { name; target }
    | Module_type ->
      let name = In.string r in
      let sig_ = read_package_sig r in
      Module_type { name; sig_ }
  ;;

  let write_entry out (entry : Entry.t) =
    let tag t = Out.u8 out (Tags.Ty_entry.to_int t) in
    let indices l =
      Out.count out l;
      List.iter l ~f:(Out.u32 out)
    in
    match entry with
    | Con ({ module_; name }, args) ->
      tag Con;
      write_path out module_;
      Out.string out name;
      Out.count out args;
      List.iter args ~f:(write_arg out)
    | Arrow { arg; res; arg_mode; res_mode; curry } ->
      tag Arrow;
      Out.u32 out arg;
      Out.u32 out res;
      List.iter [ arg_mode; res_mode; curry ] ~f:(write_side out)
    | Tuple tys ->
      tag Tuple;
      indices tys
    | Coroutine { arg; yield; ret; frame; arg_mode; yield_mode; ret_mode } ->
      tag Coroutine;
      List.iter [ arg; yield; ret; frame ] ~f:(Out.u32 out);
      List.iter [ arg_mode; yield_mode; ret_mode ] ~f:(write_side out)
    | Frame (frame_id, args) ->
      tag Frame;
      (match frame_id with
       | Literal { id; loc } ->
         Out.bool out false;
         Out.i64 out (Int64.of_int id);
         Out.loc out loc
       | Sealed { value; index; ability } ->
         Out.bool out true;
         write_path out value.module_;
         Out.string out value.name;
         Out.u32 out index;
         Out.u8
           out
           (match ability with
            | Opaque -> 0
            | Free -> 1
            | Copy -> 2));
      indices args
    | Code { inner; context; mode } ->
      tag Code;
      Out.u32 out inner;
      Out.u32 out context;
      write_side out mode
    | Record row ->
      tag Record;
      Out.u32 out row
    | Variant row ->
      tag Variant;
      Out.u32 out row
    | Package psig ->
      tag Package;
      write_package_sig out psig
    | Ty_var n ->
      tag Ty_var;
      Out.u32 out n
    | Row_empty -> tag Row_empty
    | Row_extend { label; presence; assigned; modes; ty; rest } ->
      tag Row_extend;
      Out.string out label;
      Out.u32 out presence;
      Out.u32 out assigned;
      (match modes with
       | None -> Out.bool out false
       | Some (read, write) ->
         Out.bool out true;
         write_side out read;
         write_side out write);
      Out.u32 out ty;
      Out.u32 out rest
    | Row_var n ->
      tag Row_var;
      Out.u32 out n
    | Present -> tag Present
    | Absent -> tag Absent
    | Presence_var n ->
      tag Presence_var;
      Out.u32 out n
  ;;

  let read_entry r : Entry.t =
    match In.tag r (module Tags.Ty_entry) "type entry" with
    | Con ->
      let module_ = read_path r in
      let name = In.string r in
      let args = In.list r (fun () -> read_arg r) in
      Con ({ module_; name }, args)
    | Arrow ->
      let arg = In.u32 r in
      let res = In.u32 r in
      let arg_mode = read_side r in
      let res_mode = read_side r in
      let curry = read_side r in
      Arrow { arg; res; arg_mode; res_mode; curry }
    | Tuple -> Tuple (In.list r (fun () -> In.u32 r))
    | Coroutine ->
      let arg = In.u32 r in
      let yield = In.u32 r in
      let ret = In.u32 r in
      let frame = In.u32 r in
      let arg_mode = read_side r in
      let yield_mode = read_side r in
      let ret_mode = read_side r in
      Coroutine { arg; yield; ret; frame; arg_mode; yield_mode; ret_mode }
    | Frame ->
      let frame_id : Frame_id.t =
        if In.bool r
        then (
          let module_ = read_path r in
          let name = In.string r in
          let index = In.u32 r in
          let ability : Frame_ability.t =
            match In.u8 r with
            | 0 -> Opaque
            | 1 -> Free
            | 2 -> Copy
            | n -> In.fail r (sprintf "frame ability %d" n)
          in
          Sealed { value = Canonical_name.create module_ name; index; ability })
        else (
          let id = Int64.to_int_exn (In.i64 r) in
          let loc = In.loc r in
          Literal { id; loc })
      in
      Frame (frame_id, In.list r (fun () -> In.u32 r))
    | Code ->
      let inner = In.u32 r in
      let context = In.u32 r in
      Code { inner; context; mode = read_side r }
    | Record -> Record (In.u32 r)
    | Variant -> Variant (In.u32 r)
    | Package -> Package (read_package_sig r)
    | Ty_var -> Ty_var (In.u32 r)
    | Row_empty -> Row_empty
    | Row_extend ->
      let label = In.string r in
      let presence = In.u32 r in
      let assigned = In.u32 r in
      let modes =
        if In.bool r
        then (
          let read = read_side r in
          Some (read, read_side r))
        else None
      in
      let ty = In.u32 r in
      Row_extend { label; presence; assigned; modes; ty; rest = In.u32 r }
    | Row_var -> Row_var (In.u32 r)
    | Present -> Present
    | Absent -> Absent
    | Presence_var -> Presence_var (In.u32 r)
  ;;

  (* [u32 byte length], then [u32 n, entry*]: the C runtime skips it by its
     length. *)
  let write out table =
    let body = Buffer.create 64 in
    let entries = Type_table.entries table in
    Out.u32 body (Array.length entries);
    Array.iter entries ~f:(write_entry body);
    Out.u32 out (Buffer.length body);
    Buffer.add_buffer out body
  ;;

  let read (r : In.t) =
    let length = In.u32 r in
    let end_ = r.pos + length in
    In.ensure r length;
    let entries = In.list r (fun () -> read_entry r) |> Array.of_list in
    if r.pos <> end_ then In.fail r "a type table of another length";
    match Type_table.of_entries entries with
    | Ok table -> table
    | Error error -> In.fail_error r error
  ;;
end

module Writer = struct
  module Statics = struct
    type t =
      { decl_ref : Decl_ref.t -> int
      ; annot : Syntax.Annot.t -> int
      ; type_expr : Syntax.Type_expr.t -> int
      ; viewpoint : Module_path.t -> int
      ; sealed_ty : Type.ty -> int
      }
  end

  module Holes = struct
    type t =
      | None_
      | Of_quote of { sealed_ty : index:int -> Typed.Expr.t -> Type.ty }
  end

  module Types = Stag_eval.Instance_types

  module Written = struct
    type t =
      { bytes : string
      ; holes : int
      }
  end

  let write
    ~(statics : Statics.t)
    ~(holes : Holes.t)
    ~(types : Types.t)
    ~(captures :
        (Typed.Ident.t, Type.ty * Mode.Const.t Int.Map.t) Capture.t list)
    ~viewpoint
    (root : Typed.Expr.t)
    =
    let open Or_error.Let_syntax in
    let w = Buffer.create 256 in
    let builder = Type_table.Builder.create () in
    (* A template is one instance of its types. *)
    let ty_ref entry =
      Out.u32 w 0;
      Out.u32 w entry
    in
    let node_entry ty = Type_table.Builder.ty builder (types.instantiate ty) in
    let stamps = Typed.Ident.Table.create () in
    let stamp ident =
      let stamp =
        Hashtbl.find_or_add stamps ident ~default:(fun () ->
          Hashtbl.length stamps + 1)
      in
      if stamp < Tags.initial_quote_stamp
      then Ok stamp
      else
        Or_error.error_s
          [%message
            "Code_wire.Writer: more binders than templates number"
              (ident : Typed.Ident.t)]
    in
    let ident (ident : Typed.Ident.t) =
      let%bind info = Typed.Ident.info ident in
      let%map stamp = stamp ident in
      Out.i64 w (Int64.of_int stamp);
      Out.string w (Typed.Ident.to_string ident);
      Out.i32 w info.level
    in
    let idents l =
      Out.count w l;
      List.fold_result l ~init:() ~f:(fun () i -> ident i)
    in
    let sealed ty =
      Out.u32
        w
        (match ty with
         | None -> Tags.no_sealed_ty
         | Some ty -> statics.sealed_ty ty)
    in
    let capture_index =
      List.filter_mapi captures ~f:(fun index (capture : _ Capture.t) ->
        if capture.direct then Some (capture.ident, index) else None)
      |> Typed.Ident.Map.of_alist_reduce ~f:Int.min
    in
    let expr_tag tag = Out.u8 w (Tags.Expr.to_int tag) in
    let pat_tag tag = Out.u8 w (Tags.Pat.to_int tag) in
    let annot (annot : Syntax.Annot.t) =
      Out.u32
        w
        (if Syntax.Annot.is_none annot then Tags.no_ref else statics.annot annot)
    in
    let lit (lit : Syntax.Lit.t) =
      let tag t = Out.u8 w (Tags.Lit.to_int t) in
      match lit with
      | Int n ->
        tag Int;
        Out.i64 w n
      | Bool b ->
        tag Bool;
        Out.bool w b
      | String s ->
        tag String;
        Out.string w s
      | Char c ->
        tag Char;
        Out.u8 w (Char.to_int c)
      | Unit -> tag Unit
    in
    let decl ?(views = []) kind name =
      Out.u32 w (statics.decl_ref (Decl { kind; name = { name; views } }))
    in
    let root_depth =
      match holes with
      | Of_quote _ -> 1
      | None_ -> 0
    in
    let var_ref ~views (vr : Typed.Var_ref.t) =
      let tag t = Out.u8 w (Tags.Var_ref.to_int t) in
      match vr with
      | Bound (Local i) ->
        tag Bound_local;
        ident i
      | Persistent (Local i) ->
        (match Map.find capture_index i with
         | Some index ->
           tag Capture;
           Out.u32 w index;
           Ok ()
         | None ->
           tag Persistent_local;
           ident i)
      | Bound (Toplevel i) | Persistent (Toplevel i) | By_symbol i ->
        tag Toplevel;
        decl ~views Value (Typed.Toplevel_ident.name i);
        Ok ()
      | Free name ->
        tag Free;
        Out.string w name;
        Ok ()
      | Prim prim ->
        tag Prim;
        decl Value (Prim.canonical_name prim);
        Ok ()
      | Intrinsic intrinsic ->
        (match Intrinsic.erasable_name intrinsic with
         | Some name ->
           tag Resolved;
           decl Value name
         | None ->
           tag Inexpressible_intrinsic;
           Out.u32 w (Intrinsic_index.of_intrinsic intrinsic));
        Ok ()
    in
    let each l f =
      Out.count w l;
      List.fold_result l ~init:() ~f:(fun () x -> f x)
    in
    let package_slot_kinds (slots : Type.Package_slot.t list) =
      Out.count w slots;
      List.iter slots ~f:(fun { path; kind } ->
        Out.count w path;
        List.iter path ~f:(Out.string w);
        let tag t = Out.u8 w (Tags.Package_slot_kind.to_int t) in
        match kind with
        | Val ty ->
          tag Val;
          ty_ref (node_entry ty)
        | Unsized_val ty ->
          tag Unsized_val;
          ty_ref (node_entry ty)
        | Mut ty ->
          tag Mut;
          ty_ref (node_entry ty)
        | Unsized_mut ty ->
          tag Unsized_mut;
          ty_ref (node_entry ty)
        | Exn -> tag Exn)
    in
    let rec pat (p : Typed.Pattern.t) : unit Or_error.t =
      let entry = node_entry p.ty in
      let pat_tag tag =
        pat_tag tag;
        ty_ref entry
      in
      match p.desc with
      | Any ->
        pat_tag Any;
        Ok ()
      | Var i ->
        pat_tag Var;
        ident i
      | Lit l ->
        pat_tag Lit;
        lit l;
        Ok ()
      | Tuple ps ->
        pat_tag Tuple;
        each ps pat
      | Array { items; open_ } ->
        pat_tag Array;
        Out.bool w open_;
        each items pat
      | Deref inner ->
        pat_tag Deref;
        pat inner
      | Construct (ctor, ps) ->
        pat_tag Construct;
        decl ~views:ctor.views Constructor ctor.name;
        each ps pat
      | Record fields ->
        pat_tag Record;
        each fields (fun (field, p) ->
          decl Field (Typed.Field_ref.name field);
          pat p)
      | Poly_variant (tag, arg) ->
        pat_tag Poly_variant;
        Out.string w tag;
        Out.bool w (Option.is_some arg);
        Option.value_map arg ~default:(Ok ()) ~f:pat
      | Poly_record { fields; rest } ->
        pat_tag Poly_record;
        let%bind () =
          each fields (fun (label, p) ->
            Out.string w label;
            pat p)
        in
        let rest_tag t = Out.u8 w (Tags.Pat_rest.to_int t) in
        (match rest with
         | Closed ->
           rest_tag Closed;
           Ok ()
         | Open ->
           rest_tag Open;
           Ok ()
         | Bind i ->
           rest_tag Bind;
           ident i)
      | Dynamic_exception { tag; arg_tys; modalities; args } ->
        pat_tag Dynamic_exception;
        let%bind () =
          match tag with
          | Typed.Exn_tag_ref.Local vr ->
            Out.u8 w (Tags.Exn_tag_ref.to_int Local);
            var_ref ~views:[] vr
          | Package_slot { pkg; index; slot_kinds } ->
            Out.u8 w (Tags.Exn_tag_ref.to_int Package_slot);
            let%map () = var_ref ~views:[] pkg in
            Out.u32 w index;
            package_slot_kinds slot_kinds
        in
        Out.u32 w (List.length arg_tys);
        List.iter arg_tys ~f:(fun ty -> ty_ref (node_entry ty));
        Out.u32 w (List.length modalities);
        List.iter modalities ~f:(Ty_wire.write_modality w);
        each args pat
      | Or (left, right) ->
        pat_tag Or;
        let%bind () = pat left in
        pat right
      | Error ps ->
        pat_tag Error;
        each ps pat
    in
    let next_hole = ref 0 in
    let rec subs ~depth (subs : Typed.Expr.t Typed.Expr.Subs.t) =
      let subs_tag t = Out.u8 w (Tags.Subs.to_int t) in
      match subs with
      | Explicit entries ->
        subs_tag Explicit;
        each entries (fun (name, sub) ->
          Out.string w name;
          expr ~depth sub)
      | Implicit providers ->
        subs_tag Implicit;
        each (Map.to_alist providers) (fun (key, provider) ->
          Out.string w key;
          let tag t = Out.u8 w (Tags.Provider.to_int t) in
          match provider with
          | Typed.Provider.Local (Local i) ->
            tag Local;
            ident i
          | Local (Toplevel i) ->
            tag Toplevel;
            decl Value (Typed.Toplevel_ident.name i);
            Ok ()
          | Outside_quote ->
            tag Outside_quote;
            Ok ()
          | Sealed ->
            tag Sealed;
            Ok ())
    and each_expr ~depth es = each es (expr ~depth)
    and fields ~depth fs =
      each fs (fun (field, e) ->
        decl Field (Typed.Field_ref.name field);
        expr ~depth e)
    and labelled ~depth fs =
      each fs (fun (label, e) ->
        Out.string w label;
        expr ~depth e)
    and expr ~depth (e : Typed.Expr.t) : unit Or_error.t =
      let entry = node_entry e.ty in
      let tag tag =
        expr_tag tag;
        ty_ref entry
      in
      match e.desc with
      | Toplevel_splice { expansion; code = _ } -> expr ~depth expansion
      | Settled_splice settled ->
        expr ~depth (Typed.Expr.Settled_splice.settled_exn settled)
      | Lit l ->
        tag Lit;
        lit l;
        Ok ()
      | Var (vr, views) ->
        tag Var;
        var_ref ~views vr
      | App (fn, arg) ->
        tag App;
        let%bind () = expr ~depth fn in
        expr ~depth arg
      | Let
          { ident = i
          ; args
          ; annots
          ; result_annot
          ; mode
          ; body
          ; in_
          ; generalized = _
          } ->
        tag Let;
        let%bind () = ident i in
        let%bind () = idents args in
        let%bind () =
          each annots (fun (arg, a) ->
            let%map () = ident arg in
            annot a)
        in
        annot { Syntax.Annot.ty = result_annot; mode };
        let%bind () = expr ~depth body in
        expr ~depth in_
      | Seq (first, second) ->
        tag Seq;
        let%bind () = expr ~depth first in
        expr ~depth second
      | Let_mut { ident = i; annot = ty; mode; body; in_ } ->
        tag Let_mut;
        let%bind () = ident i in
        annot { Syntax.Annot.ty; mode };
        let%bind () = expr ~depth body in
        expr ~depth in_
      | Assign (vr, views, value) ->
        tag Assign;
        let%bind () = var_ref ~views vr in
        expr ~depth value
      | Fun { args; annots; body } ->
        tag Fun;
        let%bind () = idents (Nonempty_list.to_list args) in
        let%bind () =
          each annots (fun (arg, a) ->
            let%map () = ident arg in
            annot a)
        in
        expr ~depth body
      | Annotated (inner, a) ->
        tag Annotated;
        let%map () = expr ~depth inner in
        annot a
      | Marked (marker, inner) ->
        tag Marked;
        Out.u8
          w
          (Tags.Marker.to_int
             (match marker with
              | Stack -> Stack
              | Exclave -> Exclave
              | Region -> Region
              | Nontail -> Nontail));
        expr ~depth inner
      | Splice { code; subs = s } ->
        tag Splice;
        (match holes with
         | Of_quote { sealed_ty } when depth = 1 ->
           let index = !next_hole in
           incr next_hole;
           Out.bool w false;
           Out.u32 w index;
           Out.u32 w (statics.sealed_ty (sealed_ty ~index e));
           subs ~depth s
         | Of_quote _ | None_ ->
           Out.bool w true;
           let%bind () = expr ~depth:(depth - 1) code in
           subs ~depth s)
      | Quote { body; viewpoint } ->
        tag Quote;
        Out.u32 w (statics.viewpoint viewpoint);
        expr ~depth:(depth + 1) body
      | In_viewpoint { viewpoint; sealed_ty; expr = inner } ->
        tag Viewpoint;
        Out.u32 w (statics.viewpoint viewpoint);
        sealed sealed_ty;
        expr ~depth inner
      | Tuple es ->
        tag Tuple;
        each_expr ~depth es
      | Array es ->
        tag Array;
        each_expr ~depth es
      | Index (arr, idx) ->
        tag Index;
        let%bind () = expr ~depth arr in
        expr ~depth idx
      | Index_set (arr, idx, value) ->
        tag Index_set;
        let%bind () = expr ~depth arr in
        let%bind () = expr ~depth idx in
        expr ~depth value
      | Deref inner ->
        tag Deref;
        expr ~depth inner
      | Addr inner ->
        tag Addr;
        expr ~depth inner
      | Offset path ->
        let rec steps (e : Typed.Expr.t) acc =
          match e.desc with
          | Field (inner, field) -> steps inner (`Field field :: acc)
          | Poly_field (inner, label) -> steps inner (`Poly_field label :: acc)
          | _ -> acc
        in
        tag Offset;
        each (steps path []) (fun step ->
          let step_tag t = Out.u8 w (Tags.Offset_step.to_int t) in
          (match step with
           | `Field field ->
             step_tag Field;
             decl Field (Typed.Field_ref.name field)
           | `Poly_field label ->
             step_tag Poly_field;
             Out.string w label);
          Ok ())
      | Offset_base ->
        Or_error.error_s
          [%message "Code_wire.Writer: a bare offset base" ~loc:(e.loc : Loc.t)]
      | At_offset (pointer, offset) ->
        tag At_offset;
        let%bind () = expr ~depth pointer in
        expr ~depth offset
      | Construct (ctor, es) ->
        tag Construct;
        decl ~views:ctor.views Constructor ctor.name;
        each_expr ~depth es
      | Record { fields = fs; record = _ } ->
        tag Record;
        fields ~depth fs
      | Field (inner, field) ->
        tag Field;
        let%map () = expr ~depth inner in
        decl Field (Typed.Field_ref.name field)
      | Record_update { expr = inner; fields = fs; record = _ } ->
        tag Record_update;
        let%bind () = expr ~depth inner in
        fields ~depth fs
      | Store (target, value) ->
        tag Store;
        let%bind () = expr ~depth target in
        expr ~depth value
      | Match { scrutinee; cases; exception_cases } ->
        tag Match;
        let case (p, body) =
          let%bind () = pat p in
          expr ~depth body
        in
        let%bind () = expr ~depth scrutinee in
        let%bind () = each cases case in
        each exception_cases case
      | Poly_record fs ->
        tag Poly_record;
        labelled ~depth fs
      | Poly_field (inner, label) ->
        tag Poly_field;
        let%map () = expr ~depth inner in
        Out.string w label
      | Poly_extend (fs, base) ->
        tag Poly_extend;
        let%bind () = labelled ~depth fs in
        expr ~depth base
      | Poly_restrict (inner, label) ->
        tag Poly_restrict;
        let%map () = expr ~depth inner in
        Out.string w label
      | Poly_update (inner, fs) ->
        tag Poly_update;
        let%bind () = expr ~depth inner in
        labelled ~depth fs
      | Poly_variant (label, arg) ->
        tag Poly_variant;
        Out.string w label;
        Out.bool w (Option.is_some arg);
        Option.value_map arg ~default:(Ok ()) ~f:(expr ~depth)
      | Pack { slots; slot_kinds } ->
        tag Pack;
        let%map () =
          each slots (fun slot ->
            let slot_tag t = Out.u8 w (Tags.Pack_slot.to_int t) in
            match slot with
            | Val e ->
              slot_tag Val;
              expr ~depth e
            | Mut (Local i) ->
              slot_tag Mut_local;
              ident i
            | Mut (Toplevel tid) ->
              slot_tag Mut_toplevel;
              decl Value (Typed.Toplevel_ident.name tid);
              Ok ()
            | Mut (Package_slot { pkg; index; slot_kinds; content_ty }) ->
              slot_tag Mut_package_slot;
              let%map () = expr ~depth pkg in
              Out.u32 w index;
              package_slot_kinds slot_kinds;
              ty_ref (node_entry content_ty)
            | Exn (Static cn) ->
              slot_tag Exn_static;
              decl Constructor cn;
              Ok ()
            | Exn (Local vr) ->
              slot_tag Exn_local;
              var_ref ~views:[] vr
            | Exn (Package_slot { pkg; index; slot_kinds }) ->
              slot_tag Exn_package_slot;
              let%map () = expr ~depth pkg in
              Out.u32 w index;
              package_slot_kinds slot_kinds)
        in
        package_slot_kinds slot_kinds
      | Package_get { pkg; index; slot_kinds } ->
        tag Package_get;
        let%map () = expr ~depth pkg in
        Out.u32 w index;
        package_slot_kinds slot_kinds
      | Package_get_mut { pkg; index; slot_kinds; content_ty } ->
        tag Package_get_mut;
        let%map () = expr ~depth pkg in
        Out.u32 w index;
        package_slot_kinds slot_kinds;
        ty_ref (node_entry content_ty)
      | Package_set_mut { pkg; index; slot_kinds; content_ty; value } ->
        tag Package_set_mut;
        let%bind () = expr ~depth pkg in
        Out.u32 w index;
        package_slot_kinds slot_kinds;
        ty_ref (node_entry content_ty);
        expr ~depth value
      | Package_addr { pkg; index; slot_kinds; content_ty } ->
        tag Package_addr;
        let%map () = expr ~depth pkg in
        Out.u32 w index;
        package_slot_kinds slot_kinds;
        ty_ref (node_entry content_ty)
      | Package_addr_mut { pkg; index; slot_kinds; content_ty } ->
        tag Package_addr_mut;
        let%map () = expr ~depth pkg in
        Out.u32 w index;
        package_slot_kinds slot_kinds;
        ty_ref (node_entry content_ty)
      | Fresh_exn { name } ->
        tag Fresh_exn;
        decl Constructor name;
        Ok ()
      | Dynamic_exn_construct { source; modalities; args } ->
        tag Dynamic_exn_construct;
        let%bind () =
          match source with
          | Static cn ->
            Out.u8 w (Tags.Exn_source.to_int Static);
            decl Constructor cn;
            Ok ()
          | Local vr ->
            Out.u8 w (Tags.Exn_source.to_int Local);
            var_ref ~views:[] vr
          | Package_slot { pkg; index; slot_kinds } ->
            Out.u8 w (Tags.Exn_source.to_int Package_slot);
            let%map () = expr ~depth pkg in
            Out.u32 w index;
            package_slot_kinds slot_kinds
        in
        Out.u32 w (List.length modalities);
        List.iter modalities ~f:(Ty_wire.write_modality w);
        each_expr ~depth args
      | Expect expected ->
        tag Expect;
        Out.string w expected.txt;
        Ok ()
      | External { symbol; signature = _; at_compile_time = _ } ->
        tag External;
        Out.string w symbol;
        Ok ()
      | Type ty_expr ->
        tag Type;
        Out.u32 w (statics.type_expr ty_expr);
        Ok ()
      | Coroutine
          { id; arg; arg_annot; ret_annot; unboxed_closure; body; reached = _ }
        ->
        tag Coroutine;
        Out.i64 w (Int64.of_int id.id);
        Out.loc w id.loc;
        let%bind () = pat arg in
        annot arg_annot;
        Out.bool w (Option.is_some ret_annot);
        Option.iter ret_annot ~f:(fun ty -> Out.u32 w (statics.type_expr ty));
        Out.bool w unboxed_closure;
        expr ~depth body
      | Yield value ->
        tag Yield;
        expr ~depth value
      | Yield_from
          { child
          ; child_is_ptr = _
          ; arg
          ; local_instance = _
          ; resume = _
          ; yield_ty = _
          } ->
        tag Yield_from;
        let%bind () = expr ~depth child in
        expr ~depth arg
      | Coroutine_frame { op; _ } ->
        Or_error.error_s
          [%message
            "Code_wire: a frame's synthesised operation is not code"
              (op : Typed.Frame_op.t)
              (e.loc : Loc.t)]
      | Error es ->
        tag Error;
        each_expr ~depth es
    in
    (* Each plain capture's modes are as the instance making it fixed them
       ([Mode_instance.fixed]). Fix each plain capture's type using only its own
       map before adding it to the type table: captures and the quote body may
       come from different mode-id sources (or leave variables open that another
       fixes), so merging fixed maps by integer [Mode.Var.id] would clobber
       unrelated mode variables. *)
    let next_local_type_id = ref 0 in
    let fresh_local_type_id () =
      decr next_local_type_id;
      !next_local_type_id
    in
    let%bind () =
      each captures (fun { Capture.ident = i; direct = _; kind } ->
        let%bind info = Typed.Ident.info i in
        match kind with
        | Plain { ty = ty, fixed; binding; box } ->
          let%map () = Capture.check_box box in
          Out.u8 w (Tags.Capture_kind.to_int Plain);
          Out.string w (Typed.Ident.to_string i);
          Out.i32 w info.level;
          let ty =
            if Map.is_empty fixed
            then ty
            else
              Type.fix_modes ty ~id:fresh_local_type_id ~fix:(fun var ->
                Map.find fixed (Mode.Var.id var))
          in
          ty_ref (Type_table.Builder.ty builder ty);
          Ty_wire.write_const w binding;
          Out.u32 w box.bytes;
          Out.u32 w (Array.length box.ptr_bitmap);
          Array.iter box.ptr_bitmap ~f:(Out.i64 w)
        | Poly { poly_id; sub_captures } ->
          Out.u8 w (Tags.Capture_kind.to_int Poly);
          Out.string w (Typed.Ident.to_string i);
          Out.i32 w info.level;
          Out.u32 w poly_id;
          Out.count w sub_captures;
          List.iter sub_captures ~f:(Out.u32 w);
          Ok ())
    in
    Out.u32
      w
      (Option.value_map
         viewpoint
         ~default:Tags.no_viewpoint
         ~f:statics.viewpoint);
    Out.loc w root.loc;
    let%map () = expr ~depth:root_depth root in
    let out = Buffer.create (Buffer.length w + 256) in
    Header.write out;
    Out.u32 out 1;
    Ty_wire.write
      out
      (Type_table.Builder.finish builder ~fix:(fun _ -> Int.Map.empty));
    Buffer.add_buffer out w;
    { Written.bytes = Buffer.contents out; holes = !next_hole }
  ;;
end

module Reader = struct
  module Statics = struct
    type t =
      { decl_ref : int -> Decl_ref.t option
      ; annot : int -> Syntax.Annot.t option
      ; type_expr : int -> Syntax.Type_expr.t option
      ; viewpoint : int -> Module_path.t option
      ; sealed_ty : int -> Type.ty option
      }
  end

  module Raw_ident = struct
    module T = struct
      type t =
        { stamp : int64
        ; name : string
        }
      [@@deriving compare, equal, hash, sexp_of]
    end

    include T
    include Hashable.Make_plain (T)
  end

  let read_prefix r ~f =
    let fail = In.fail r in
    Header.read r;
    let list f = In.list r f in
    let instances = Array.of_list (list (fun () -> Ty_wire.read r)) in
    let ty_ref () : Decoded.Recorded.t =
      let instance = In.u32 r in
      let entry = In.u32 r in
      if instance >= Array.length instances
      then fail "a type of no instance"
      else if not (Type_table.is_ty instances.(instance) entry)
      then fail "a type of an entry that is no type"
      else { instance; entry }
    in
    let capture_index = ref 0 in
    let captures =
      Array.of_list
        (list (fun () ->
           let index = !capture_index in
           incr capture_index;
           let kind_tag = In.tag r (module Tags.Capture_kind) "capture kind" in
           let name = In.string r in
           let (_level : int) = In.i32 r in
           let kind : Decoded.Capture.Kind.t =
             match kind_tag with
             | Plain ->
               let ty = ty_ref () in
               let binding = Ty_wire.read_const r in
               let bytes = In.u32 r in
               let bitmap_len = In.u32 r in
               if bitmap_len > (String.length r.data - r.pos) / 8
               then In.fail r "bitmap word count past the end";
               let ptr_bitmap = Array.init bitmap_len ~f:(fun _ -> In.i64 r) in
               let box : Run_code.Capture_box.t = { bytes; ptr_bitmap } in
               (match Capture.check_box box with
                | Ok () -> Plain { ty; binding; box }
                | Error err -> In.fail_error r err)
             | Poly ->
               let poly_id = In.u32 r in
               let sub_captures =
                 list (fun () ->
                   let sub = In.u32 r in
                   if sub >= index
                   then fail "a polymorphic capture referring forward"
                   else sub)
               in
               Poly { poly_id; sub_captures }
           in
           f name kind))
    in
    instances, ty_ref, captures
  ;;

  let capture_widths bytes =
    Or_error.try_with (fun () ->
      let r = { In.data = bytes; pos = 0 } in
      let _, _, widths =
        read_prefix r ~f:(fun _ -> function
          | Plain { box; _ } -> box.bytes
          | Poly _ -> 8)
      in
      widths)
  ;;

  let read ~(statics : Statics.t) ~stamps ~owner bytes =
    Or_error.try_with (fun () ->
      let r = { In.data = bytes; pos = 0 } in
      let fail = In.fail r in
      let instances, ty_ref, captures =
        read_prefix r ~f:(fun name kind ->
          let ident = Typed.Ident.fresh ~owner stamps name in
          { Decoded.Capture.ident; direct = false; kind })
      in
      let idents = Raw_ident.Table.create () in
      let ident () =
        let stamp = In.i64 r in
        let name = In.string r in
        let (_level : int) = In.i32 r in
        Hashtbl.find_or_add idents { Raw_ident.stamp; name } ~default:(fun () ->
          Typed.Ident.fresh ~owner stamps name)
      in
      let static what find =
        let index = In.u32 r in
        match find index with
        | Some x -> x
        | None -> fail ("unknown " ^ what)
      in
      let decl_name () : Syntax.Decl_name.t =
        match static "reference" statics.decl_ref with
        | Decl { name; kind = _ } -> name
        | Module _ -> fail "a module's reference where a declaration's is"
      in
      let annot () =
        let index = In.u32 r in
        if index = Tags.no_ref
        then Syntax.Annot.none
        else (
          match statics.annot index with
          | Some a -> a
          | None -> fail "unknown annotation")
      in
      let viewpoint () = static "viewpoint" statics.viewpoint in
      let sealed_ty () =
        let id = In.u32 r in
        if id = Tags.no_sealed_ty
        then None
        else (
          match statics.sealed_ty id with
          | Some ty -> Some ty
          | None -> fail "unknown sealed type")
      in
      let direct = Array.create ~len:(Array.length captures) false in
      let lit () : Syntax.Lit.t =
        match In.tag r (module Tags.Lit) "literal" with
        | Int -> Int (In.i64 r)
        | Bool -> Bool (In.bool r)
        | String -> String (In.string r)
        | Char -> Char (Char.of_int_exn (In.u8 r))
        | Unit -> Unit
      in
      let var_ref () : Decoded.Var_ref.t =
        match In.tag r (module Tags.Var_ref) "var_ref" with
        | Bound_local -> Local (ident ())
        | Persistent_local -> Persistent_local (ident ())
        | Capture ->
          let index = In.u32 r in
          if index < Array.length captures
          then (
            direct.(index) <- true;
            Persistent_local captures.(index).Decoded.Capture.ident)
          else fail "a capture of no index"
        | Toplevel -> Toplevel (decl_name ())
        | Free -> Free (In.string r)
        | Prim ->
          (match Prim.of_canonical_name (decl_name ()).name with
           | Some prim -> Prim prim
           | None -> fail "a prim of no name")
        | Resolved -> Toplevel (decl_name ())
        | Inexpressible_intrinsic ->
          (match Intrinsic_index.to_intrinsic (In.u32 r) with
           | Some intrinsic -> Intrinsic intrinsic
           | None -> fail "an intrinsic of no index")
      in
      let list f = In.list r f in
      let package_slot_kinds () : Decoded.Package_slot.t list =
        list (fun () ->
          let path = list (fun () -> In.string r) in
          let kind : Decoded.Package_slot.kind =
            match
              In.tag r (module Tags.Package_slot_kind) "package slot kind"
            with
            | Val -> Val (ty_ref ())
            | Unsized_val -> Unsized_val (ty_ref ())
            | Mut -> Mut (ty_ref ())
            | Unsized_mut -> Unsized_mut (ty_ref ())
            | Exn -> Exn
          in
          { Decoded.Package_slot.path; kind })
      in
      let rec pat () : Decoded.Pattern.t =
        let tag = In.tag r (module Tags.Pat) "pattern" in
        let ty = ty_ref () in
        let desc : Decoded.Pattern.desc =
          match tag with
          | Any -> Any
          | Var -> Var (ident ())
          | Lit -> Lit (lit ())
          | Tuple -> Tuple (list pat)
          | Array ->
            let open_ = In.bool r in
            Array { items = list pat; open_ }
          | Deref -> Deref (pat ())
          | Construct ->
            let ctor = decl_name () in
            Construct (ctor, list pat)
          | Record ->
            Record
              (list (fun () ->
                 let field = decl_name () in
                 field, pat ()))
          | Poly_variant ->
            let tag = In.string r in
            let arg = if In.bool r then Some (pat ()) else None in
            Poly_variant (tag, arg)
          | Poly_record ->
            let fields =
              list (fun () ->
                let label = In.string r in
                label, pat ())
            in
            let rest : Typed.Pattern.Rest.t =
              match In.tag r (module Tags.Pat_rest) "pattern rest" with
              | Closed -> Closed
              | Open -> Open
              | Bind -> Bind (ident ())
            in
            Poly_record { fields; rest }
          | Dynamic_exception ->
            let tag : Decoded.Exn_tag_ref.t =
              match In.tag r (module Tags.Exn_tag_ref) "exn tag ref" with
              | Local -> Local (var_ref ())
              | Package_slot ->
                let pkg = var_ref () in
                let index = In.u32 r in
                let slot_kinds = package_slot_kinds () in
                Package_slot { pkg; index; slot_kinds }
            in
            let arg_tys = list ty_ref in
            let modalities = list (fun () -> Ty_wire.read_modality r) in
            let args = list pat in
            Dynamic_exception { tag; arg_tys; modalities; args }
          | Or ->
            let left = pat () in
            let right = pat () in
            Or (left, right)
          | Error -> fail "an erroneous pattern"
        in
        { desc; ty }
      in
      let rec subs () : Decoded.Expr.t Decoded.Subs.t =
        match In.tag r (module Tags.Subs) "substitution" with
        | Explicit ->
          Explicit
            (list (fun () ->
               let name = In.string r in
               name, expr ()))
        | Implicit ->
          let entries =
            list (fun () ->
              let key = In.string r in
              let provider : Decoded.Provider.t =
                match In.tag r (module Tags.Provider) "provider" with
                | Toplevel -> Toplevel (decl_name ()).name
                | Local -> Local (ident ())
                | Outside_quote -> Outside_quote
                | Sealed -> Sealed
              in
              key, provider)
          in
          (match String.Map.of_alist entries with
           | `Ok map -> Implicit map
           | `Duplicate_key key -> fail ("duplicate provider " ^ key))
      and labelled () =
        list (fun () ->
          let label = In.string r in
          label, expr ())
      and fields () =
        list (fun () ->
          let field = decl_name () in
          field, expr ())
      and case () =
        let p = pat () in
        p, expr ()
      and expr () : Decoded.Expr.t =
        let tag = In.tag r (module Tags.Expr) "expression" in
        let ty = ty_ref () in
        let desc : Decoded.Expr.desc =
          match tag with
          | Lit -> Lit (lit ())
          | Var -> Var (var_ref ())
          | App ->
            let fn = expr () in
            let arg = expr () in
            App (fn, arg)
          | Let ->
            let binder = ident () in
            let args = list ident in
            let annots =
              list (fun () ->
                let a = ident () in
                a, annot ())
            in
            let result = annot () in
            let body = expr () in
            let in_ = expr () in
            Let
              { ident = binder
              ; args
              ; annots
              ; result_annot = result.ty
              ; mode = result.mode
              ; body
              ; in_
              }
          | Seq ->
            let a = expr () in
            let b = expr () in
            Seq (a, b)
          | Let_mut ->
            let binder = ident () in
            let a = annot () in
            let body = expr () in
            let in_ = expr () in
            Let_mut { ident = binder; annot = a.ty; mode = a.mode; body; in_ }
          | Assign ->
            let vr = var_ref () in
            Assign (vr, expr ())
          | Fun ->
            let args = list ident in
            let annots =
              list (fun () ->
                let a = ident () in
                a, annot ())
            in
            let body = expr () in
            (match Nonempty_list.of_list args with
             | Some args -> Fun { args; annots; body }
             | None -> fail "a function of no arguments")
          | Annotated ->
            let inner = expr () in
            Annotated (inner, annot ())
          | Marked ->
            let marker : Typed.Marker.t =
              match In.tag r (module Tags.Marker) "marker" with
              | Stack -> Stack
              | Exclave -> Exclave
              | Region -> Region
              | Nontail -> Nontail
            in
            Marked (marker, expr ())
          | Splice ->
            if not (In.bool r) then fail "a splice hole in built code";
            let code = expr () in
            Splice { code; subs = subs () }
          | Quote ->
            let viewpoint = viewpoint () in
            Quote { body = expr (); viewpoint }
          | Tuple -> Tuple (list expr)
          | Array -> Array (list expr)
          | Index ->
            let a = expr () in
            Index (a, expr ())
          | Index_set ->
            let a = expr () in
            let b = expr () in
            Index_set (a, b, expr ())
          | Deref -> Deref (expr ())
          | Construct ->
            let ctor = decl_name () in
            Construct (ctor, list expr)
          | Record -> Record (fields ())
          | Field ->
            let inner = expr () in
            Field (inner, decl_name ())
          | Record_update ->
            let inner = expr () in
            Record_update { expr = inner; fields = fields () }
          | Store ->
            let target = expr () in
            Store (target, expr ())
          | Match ->
            let scrutinee = expr () in
            let cases = list case in
            Match { scrutinee; cases; exception_cases = list case }
          | Poly_record -> Poly_record (labelled ())
          | Poly_field ->
            let inner = expr () in
            Poly_field (inner, In.string r)
          | Poly_extend ->
            let fields = labelled () in
            Poly_extend (fields, expr ())
          | Poly_restrict ->
            let inner = expr () in
            Poly_restrict (inner, In.string r)
          | Poly_update ->
            let inner = expr () in
            Poly_update (inner, labelled ())
          | Poly_variant ->
            let tag = In.string r in
            Poly_variant (tag, if In.bool r then Some (expr ()) else None)
          | Expect -> Expect (Located.create ~loc:Loc.none (In.string r))
          | External -> fail "an external in code"
          | Type -> Type (static "type expression" statics.type_expr)
          | Error -> fail "an erroneous expression"
          | Addr -> Addr (expr ())
          | Offset ->
            Offset
              (list (fun () ->
                 match In.tag r (module Tags.Offset_step) "offset step" with
                 | Field -> Decoded.Offset_step.Field (decl_name ())
                 | Poly_field -> Poly_field (In.string r)))
          | Viewpoint ->
            let viewpoint = viewpoint () in
            let sealed_ty = sealed_ty () in
            In_viewpoint { viewpoint; sealed_ty; expr = expr () }
          | At_offset ->
            let pointer = expr () in
            At_offset (pointer, expr ())
          | Pack ->
            let slots =
              list (fun () : Decoded.Expr.t Decoded.Pack_slot.t ->
                match In.tag r (module Tags.Pack_slot) "pack slot" with
                | Val -> Val (expr ())
                | Mut_local -> Mut (Local (ident ()))
                | Mut_toplevel -> Mut (Toplevel (decl_name ()))
                | Mut_package_slot ->
                  let pkg = expr () in
                  let index = In.u32 r in
                  let slot_kinds = package_slot_kinds () in
                  let content_ty = ty_ref () in
                  Mut (Package_slot { pkg; index; slot_kinds; content_ty })
                | Exn_static -> Exn (Static (decl_name ()).name)
                | Exn_local -> Exn (Local (var_ref ()))
                | Exn_package_slot ->
                  let pkg = expr () in
                  let index = In.u32 r in
                  let slot_kinds = package_slot_kinds () in
                  Exn (Package_slot { pkg; index; slot_kinds }))
            in
            let slot_kinds = package_slot_kinds () in
            Pack { slots; slot_kinds }
          | Package_get ->
            let pkg = expr () in
            let index = In.u32 r in
            let slot_kinds = package_slot_kinds () in
            Package_get { pkg; index; slot_kinds }
          | Package_get_mut ->
            let pkg = expr () in
            let index = In.u32 r in
            let slot_kinds = package_slot_kinds () in
            let content_ty = ty_ref () in
            Package_get_mut { pkg; index; slot_kinds; content_ty }
          | Package_set_mut ->
            let pkg = expr () in
            let index = In.u32 r in
            let slot_kinds = package_slot_kinds () in
            let content_ty = ty_ref () in
            let value = expr () in
            Package_set_mut { pkg; index; slot_kinds; content_ty; value }
          | Package_addr ->
            let pkg = expr () in
            let index = In.u32 r in
            let slot_kinds = package_slot_kinds () in
            let content_ty = ty_ref () in
            Package_addr { pkg; index; slot_kinds; content_ty }
          | Package_addr_mut ->
            let pkg = expr () in
            let index = In.u32 r in
            let slot_kinds = package_slot_kinds () in
            let content_ty = ty_ref () in
            Package_addr_mut { pkg; index; slot_kinds; content_ty }
          | Fresh_exn -> Fresh_exn { name = (decl_name ()).name }
          | Dynamic_exn_construct ->
            let source : Decoded.Expr.t Decoded.Exn_source.t =
              match In.tag r (module Tags.Exn_source) "exn source" with
              | Static -> Static (decl_name ()).name
              | Local -> Local (var_ref ())
              | Package_slot ->
                let pkg = expr () in
                let index = In.u32 r in
                let slot_kinds = package_slot_kinds () in
                Package_slot { pkg; index; slot_kinds }
            in
            let modalities = list (fun () -> Ty_wire.read_modality r) in
            let args = list expr in
            Dynamic_exn_construct { source; modalities; args }
          | Coroutine ->
            let literal : Coroutine_id.t =
              let id = Int64.to_int_exn (In.i64 r) in
              { id; loc = In.loc r }
            in
            let arg = pat () in
            let arg_annot = annot () in
            let ret_annot =
              if In.bool r
              then Some (static "type expression" statics.type_expr)
              else None
            in
            let unboxed_closure = In.bool r in
            let body = expr () in
            Coroutine
              { literal; arg; arg_annot; ret_annot; unboxed_closure; body }
          | Yield -> Yield (expr ())
          | Yield_from ->
            let child = expr () in
            Yield_from (child, expr ())
        in
        { desc; ty }
      in
      let viewpoint =
        let id = In.u32 r in
        if id = Tags.no_viewpoint
        then None
        else (
          match statics.viewpoint id with
          | Some viewpoint -> Some viewpoint
          | None -> fail "unknown viewpoint")
      in
      let loc = In.loc r in
      let expr = expr () in
      if r.pos <> String.length bytes then fail "trailing bytes";
      let captures =
        Array.to_list
          (Array.mapi captures ~f:(fun i cap ->
             { cap with direct = direct.(i) }))
      in
      { Decoded.Code.expr; viewpoint; loc; instances; captures })
  ;;
end
