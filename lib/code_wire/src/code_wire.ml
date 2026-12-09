open! Import
module Tags = Stag_code_wire_tags.Code_wire_tags
module Decoded = Run_code.Decoded

module Capture = struct
  type 'ident t =
    { ident : 'ident
    ; type_id : int
    ; scalar_bytes : int
    ; ptr_words : int
    }
  [@@deriving sexp_of]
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
end

module In = struct
  type t =
    { data : string
    ; mutable pos : int
    }

  let fail t msg = raise_s [%message "Code_wire.Reader" msg ~pos:(t.pos : int)]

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

module Writer = struct
  module Statics = struct
    type t =
      { decl_ref : Decl_ref.t -> int
      ; annot : Syntax.Annot.t -> int
      ; type_expr : Syntax.Type_expr.t -> int
      ; viewpoint : Module_path.t -> int
      ; sealed_ty : Type.ty option -> int
      }
  end

  module Holes = struct
    type t =
      | None_
      | Of_quote of { sealed_ty : index:int -> Typed.Expr.t -> int }
  end

  module Written = struct
    type t =
      { bytes : string
      ; stamps : int Typed.Ident.Map.t
      ; holes : int
      }
  end

  let write
    ~(statics : Statics.t)
    ~(holes : Holes.t)
    ~(captures : Typed.Ident.t Capture.t list)
    ~viewpoint
    (root : Typed.Expr.t)
    =
    let open Or_error.Let_syntax in
    let w = Buffer.create 256 in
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
    let expr_tag tag = Out.u8 w (Tags.Expr.to_int tag) in
    let pat_tag tag = Out.u8 w (Tags.Pat.to_int tag) in
    let annot (annot : Syntax.Annot.t) =
      if Syntax.Annot.is_none annot
      then (
        Out.u32 w Tags.no_ref;
        Out.bool w true)
      else (
        Out.u32 w (statics.annot annot);
        Out.bool w false)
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
    let var_ref ~views (vr : Typed.Var_ref.t) =
      let tag t = Out.u8 w (Tags.Var_ref.to_int t) in
      match vr with
      | Bound (Local i) ->
        tag Bound_local;
        ident i
      | Persistent (Local i) ->
        tag Persistent_local;
        ident i
      | Bound (Toplevel i) | Persistent (Toplevel i) | By_symbol i ->
        tag Toplevel;
        decl ~views Value (Typed.Toplevel_ident.name i);
        Ok ()
      | Free name ->
        tag Free;
        Out.string w name;
        Ok ()
      | Prim prim ->
        tag Resolved;
        decl Value (Prim.canonical_name prim);
        Ok ()
      | Intrinsic intrinsic ->
        (match Intrinsic.erasable_name intrinsic with
         | Some name ->
           tag Resolved;
           decl Value name
         | None ->
           tag Inexpressible_intrinsic;
           Out.string w (Sexp.to_string_mach (Intrinsic.sexp_of_t intrinsic)));
        Ok ()
    in
    let each l f =
      Out.count w l;
      List.fold_result l ~init:() ~f:(fun () x -> f x)
    in
    let rec pat (p : Typed.Pattern.t) : unit Or_error.t =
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
      let tag = expr_tag in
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
           Out.u32 w (sealed_ty ~index e);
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
        Out.u32 w (statics.sealed_ty sealed_ty);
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
      | Error es ->
        tag Error;
        each_expr ~depth es
    in
    Header.write w;
    let%bind () =
      each
        captures
        (fun { Capture.ident = i; type_id; scalar_bytes; ptr_words } ->
           let%map () = ident i in
           Out.u32 w type_id;
           Out.u32 w scalar_bytes;
           Out.u32 w ptr_words)
    in
    let depth =
      match holes with
      | Of_quote _ -> 1
      | None_ -> 0
    in
    let%map () =
      match viewpoint with
      | Some vp ->
        expr_tag Viewpoint;
        Out.u32 w (statics.viewpoint vp);
        Out.u32 w (statics.sealed_ty None);
        expr ~depth root
      | None -> expr ~depth root
    in
    { Written.bytes = Buffer.contents w
    ; stamps = Hashtbl.to_alist stamps |> Typed.Ident.Map.of_alist_exn
    ; holes = !next_hole
    }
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

  module Read = struct
    type t =
      { expr : Decoded.Expr.t
      ; captures : Typed.Ident.t Capture.t list
      }
    [@@deriving sexp_of]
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

  let read ~(statics : Statics.t) ~stamps ~owner ~capture_info bytes =
    Or_error.try_with (fun () ->
      let r = { In.data = bytes; pos = 0 } in
      let fail = In.fail r in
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
        if In.bool r
        then (
          if index <> Tags.no_ref then fail "an annotation that is none and not";
          Syntax.Annot.none)
        else (
          match statics.annot index with
          | Some a -> a
          | None -> fail "unknown annotation")
      in
      let viewpoint () = static "viewpoint" statics.viewpoint in
      let sealed_ty () =
        match In.u32 r with
        | 0 -> None
        | id ->
          (match statics.sealed_ty id with
           | Some ty -> Some ty
           | None -> fail "unknown sealed type")
      in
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
        | Toplevel -> Toplevel (decl_name ())
        | Free -> Free (In.string r)
        | Resolved ->
          let decl_name = decl_name () in
          (match Prim.of_canonical_name decl_name.name with
           | Some prim -> Prim prim
           | None -> Toplevel decl_name)
        | Inexpressible_intrinsic ->
          Intrinsic (Intrinsic.t_of_sexp (Sexp.of_string (In.string r)))
      in
      let list f = In.list r f in
      let rec pat () : Decoded.Pattern.t =
        match In.tag r (module Tags.Pat) "pattern" with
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
        | Or ->
          let left = pat () in
          let right = pat () in
          Or (left, right)
        | Error -> fail "an erroneous pattern"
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
        match In.tag r (module Tags.Expr) "expression" with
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
        | Place_at_offset ->
          let place = expr () in
          Deref (At_offset (Addr place, expr ()))
        | Viewpoint ->
          let viewpoint = viewpoint () in
          let sealed_ty = sealed_ty () in
          In_viewpoint { viewpoint; sealed_ty; expr = expr () }
        | At_offset ->
          let pointer = expr () in
          At_offset (pointer, expr ())
      in
      Header.read r;
      let captures =
        list (fun () ->
          let stamp = In.i64 r in
          let name = In.string r in
          let (_level : int) = In.i32 r in
          let type_id = In.u32 r in
          let capture =
            Typed.Ident.fresh
              ~owner
              ~info:(ok_exn (capture_info ~type_id))
              stamps
              name
          in
          (match
             Hashtbl.add idents ~key:{ Raw_ident.stamp; name } ~data:capture
           with
           | `Ok -> ()
           | `Duplicate -> fail "a capture listed twice");
          let scalar_bytes = In.u32 r in
          let ptr_words = In.u32 r in
          { Capture.ident = capture; type_id; scalar_bytes; ptr_words })
      in
      let expr = expr () in
      if r.pos <> String.length bytes then fail "trailing bytes";
      { Read.expr; captures })
  ;;
end
