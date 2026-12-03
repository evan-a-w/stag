open! Import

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

module Reader = struct
  type t =
    { data : string
    ; len : int
    ; mutable pos : int
    }

  let create data = { data; len = String.length data; pos = 0 }

  let ensure t n =
    if t.pos + n > t.len
    then
      raise_s
        [%message
          "Ast_decode: unexpected end of serialized AST"
            ~pos:(t.pos : int)
            ~need:(n : int)
            ~len:(t.len : int)]
  ;;

  let peek_u8_at t offset =
    if t.pos + offset < t.len
    then Some (Char.to_int (String.get t.data (t.pos + offset)))
    else None
  ;;

  let read_u8 t =
    ensure t 1;
    let b = Char.to_int (String.get t.data t.pos) in
    t.pos <- t.pos + 1;
    b
  ;;

  let read_u32 t =
    ensure t 4;
    let b0 = Char.to_int (String.get t.data t.pos) in
    let b1 = Char.to_int (String.get t.data (t.pos + 1)) in
    let b2 = Char.to_int (String.get t.data (t.pos + 2)) in
    let b3 = Char.to_int (String.get t.data (t.pos + 3)) in
    t.pos <- t.pos + 4;
    b0 lor (b1 lsl 8) lor (b2 lsl 16) lor (b3 lsl 24)
  ;;

  let read_i32 t =
    let u = read_u32 t in
    if u >= 0x8000_0000 then u - 0x1_0000_0000 else u
  ;;

  let read_u64 t =
    ensure t 8;
    let acc = ref 0L in
    for i = 7 downto 0 do
      let b = Int64.of_int (Char.to_int (String.get t.data (t.pos + i))) in
      acc := Int64.bit_or (Int64.shift_left !acc 8) b
    done;
    t.pos <- t.pos + 8;
    !acc
  ;;

  let read_ptr t = Int64.to_nativeint_trunc (read_u64 t)

  let read_string t =
    let n = read_u32 t in
    ensure t n;
    let s = String.sub t.data ~pos:t.pos ~len:n in
    t.pos <- t.pos + n;
    s
  ;;
end

let mk_expr desc : Typed.Expr.t =
  { desc; ty = Type.unit; loc = Loc.none; made = Typed.Expr.Made.none }
;;

let mk_pat desc : Typed.Pattern.t = { desc; ty = Type.unit; loc = Loc.none }

let field_ref_of_decl_ref (decl_ref : Decl_ref.t) : Typed.Field_ref.t =
  let name = Canonical_name.to_string decl_ref.name.name in
  { record = { name = ""; fields = [| name |] }; index = 0 }
;;

let ctor_ref_of_decl_ref (decl_ref : Decl_ref.t) : Typed.Constructor_ref.t =
  { type_name = ""
  ; name = Canonical_name.to_string decl_ref.name.name
  ; index = 0
  ; views = decl_ref.name.views
  }
;;

let decode
  ~stamps
  ~add_ident_info
  ~refs
  ~annots
  ~type_vals
  ~viewpoint
  ~captures
  bytes
  =
  Or_error.try_with (fun () ->
    let r = Reader.create bytes in
    let idents = Raw_ident.Table.create () in
    let read_ident () =
      let stamp = Reader.read_u64 r in
      let name = Reader.read_string r in
      let level = Reader.read_i32 r in
      Hashtbl.find_or_add idents { Raw_ident.stamp; name } ~default:(fun () ->
        let ident = Typed.Ident.fresh stamps name in
        add_ident_info ~ident ~info:{ Typed.Ident_info.ty = Type.unit; level };
        ident)
    in
    let find_ref addr : Decl_ref.t =
      match Map.find refs addr with
      | Some d -> d
      | None ->
        raise_s
          [%message "Ast_decode: unknown static Decl_ref" (addr : Nativeint.t)]
    in
    let read_annot () =
      let is_none = Reader.read_u8 r <> 0 in
      if is_none
      then Syntax.Annot.none
      else (
        let addr = Reader.read_ptr r in
        match Map.find annots addr with
        | Some a -> a
        | None ->
          raise_s
            [%message "Ast_decode: unknown static Annot" (addr : Nativeint.t)])
    in
    let read_type_val () =
      let addr = Reader.read_ptr r in
      match Map.find type_vals addr with
      | Some ty -> ty
      | None ->
        raise_s
          [%message "Ast_decode: unknown static Type_expr" (addr : Nativeint.t)]
    in
    let find_viewpoint vp_id : Core_ir.Lower.Jit.Viewpoint_entry.t =
      match viewpoint vp_id with
      | Some vp -> vp
      | None ->
        raise_s [%message "Ast_decode: unknown viewpoint id" (vp_id : int)]
    in
    let read_lit () : Syntax.Lit.t =
      match Reader.read_u8 r with
      | 0 -> Int (Int64.to_int_trunc (Reader.read_u64 r))
      | 1 -> Bool (Reader.read_u8 r <> 0)
      | 2 -> String (Reader.read_string r)
      | 3 -> Char (Char.of_int_exn (Reader.read_u8 r))
      | 4 -> Unit
      | tag -> raise_s [%message "Ast_decode: invalid lit tag" (tag : int)]
    in
    let read_var_ref () : Typed.Var_ref.t * Syntax.Decl_name.View.t list =
      match Reader.read_u8 r with
      | 0 -> Bound (Local (read_ident ())), []
      | 1 ->
        let has_cap = Reader.read_u8 r <> 0 in
        if has_cap
        then (
          let idx = Reader.read_u32 r in
          if idx < 0 || idx >= Array.length captures
          then
            raise_s
              [%message
                "Ast_decode: capture index out of bounds"
                  (idx : int)
                  ~count:(Array.length captures : int)];
          Persistent (Local captures.(idx)), [])
        else Persistent (Local (read_ident ())), []
      | 2 ->
        let decl_ref = find_ref (Reader.read_ptr r) in
        let name = Canonical_name.to_string decl_ref.name.name in
        Bound (Toplevel { name; stamp = 0 }), decl_ref.name.views
      | 3 -> Free (Reader.read_string r), []
      | 4 ->
        let decl_ref = find_ref (Reader.read_ptr r) in
        let name = Canonical_name.to_string decl_ref.name.name in
        let vr : Typed.Var_ref.t =
          match Prim.of_canonical_name name with
          | Some prim -> Prim prim
          | None -> Bound (Toplevel { name; stamp = 0 })
        in
        vr, decl_ref.name.views
      | 5 ->
        let s = Reader.read_string r in
        Intrinsic (Intrinsic.t_of_sexp (Sexp.of_string s)), []
      | tag -> raise_s [%message "Ast_decode: invalid var_ref tag" (tag : int)]
    in
    let read_list count f =
      let rec loop i acc =
        if i = count then List.rev acc else loop (i + 1) (f () :: acc)
      in
      loop 0 []
    in
    let rec read_pat () : Typed.Pattern.t =
      match Reader.read_u8 r with
      | 0 -> mk_pat Any
      | 1 -> mk_pat (Var (read_ident ()))
      | 2 -> mk_pat (Lit (read_lit ()))
      | 3 ->
        let count = Reader.read_u32 r in
        mk_pat (Tuple (read_list count read_pat))
      | 4 ->
        let open_ = Reader.read_u8 r <> 0 in
        let count = Reader.read_u32 r in
        mk_pat (Array { items = read_list count read_pat; open_ })
      | 5 -> mk_pat (Deref (read_pat ()))
      | 6 ->
        let ctor = ctor_ref_of_decl_ref (find_ref (Reader.read_ptr r)) in
        let count = Reader.read_u32 r in
        mk_pat (Construct (ctor, read_list count read_pat))
      | 7 ->
        let count = Reader.read_u32 r in
        let fields =
          read_list count (fun () ->
            let field = field_ref_of_decl_ref (find_ref (Reader.read_ptr r)) in
            field, read_pat ())
        in
        mk_pat (Record fields)
      | 8 ->
        let tag = Reader.read_string r in
        let arg = if Reader.read_u8 r <> 0 then Some (read_pat ()) else None in
        mk_pat (Poly_variant (tag, arg))
      | 9 ->
        let count = Reader.read_u32 r in
        let fields =
          read_list count (fun () ->
            let label = Reader.read_string r in
            label, read_pat ())
        in
        let rest : Typed.Pattern.Rest.t =
          match Reader.read_u8 r with
          | 0 -> Closed
          | 1 -> Open
          | 2 -> Bind (read_ident ())
          | tag ->
            raise_s [%message "Ast_decode: invalid pat_rest tag" (tag : int)]
        in
        mk_pat (Poly_record { fields; rest })
      | 10 ->
        let left = read_pat () in
        let right = read_pat () in
        mk_pat (Or (left, right))
      | tag -> raise_s [%message "Ast_decode: invalid pat tag" (tag : int)]
    in
    let rec read_subs () : Typed.Expr.t Typed.Expr.Subs.t =
      match Reader.read_u8 r with
      | 0 ->
        let count = Reader.read_u32 r in
        Explicit
          (read_list count (fun () ->
             let name = Reader.read_string r in
             name, read_expr ()))
      | 1 ->
        let count = Reader.read_u32 r in
        let entries =
          read_list count (fun () ->
            let key = Reader.read_string r in
            let is_local = Reader.read_u8 r <> 0 in
            let binder : Typed.Binder.t =
              if is_local
              then Local (read_ident ())
              else (
                let decl_ref = find_ref (Reader.read_ptr r) in
                Toplevel
                  { name = Canonical_name.to_string decl_ref.name.name
                  ; stamp = 0
                  })
            in
            key, binder)
        in
        Implicit (String.Map.of_alist_reduce entries ~f:(fun first _ -> first))
      | tag -> raise_s [%message "Ast_decode: invalid subs tag" (tag : int)]
    and read_expr () : Typed.Expr.t =
      match Reader.read_u8 r with
      | 0 -> mk_expr (Lit (read_lit ()))
      | 1 ->
        let vr, views = read_var_ref () in
        mk_expr (Var (vr, views))
      | 2 ->
        let fn = read_expr () in
        let arg = read_expr () in
        mk_expr (App (fn, arg))
      | 3 ->
        let ident = read_ident () in
        let nargs = Reader.read_u32 r in
        let args = read_list nargs read_ident in
        let nannots = Reader.read_u32 r in
        let annots =
          read_list nannots (fun () ->
            let a = read_ident () in
            a, read_annot ())
        in
        let result = read_annot () in
        let body = read_expr () in
        let in_ = read_expr () in
        mk_expr
          (Let
             { ident
             ; args
             ; annots
             ; result_annot = result.ty
             ; mode = result.mode
             ; generalized = false
             ; body
             ; in_
             })
      | 4 ->
        let a = read_expr () in
        let b = read_expr () in
        mk_expr (Seq (a, b))
      | 5 ->
        let ident = read_ident () in
        let a = read_annot () in
        let body = read_expr () in
        let in_ = read_expr () in
        mk_expr (Let_mut { ident; annot = a.ty; mode = a.mode; body; in_ })
      | 6 ->
        let vr, views = read_var_ref () in
        let value = read_expr () in
        mk_expr (Assign (vr, views, value))
      | 7 ->
        let nargs = Reader.read_u32 r in
        let args = read_list nargs read_ident in
        let nannots = Reader.read_u32 r in
        let annots =
          read_list nannots (fun () ->
            let a = read_ident () in
            a, read_annot ())
        in
        let body = read_expr () in
        let args =
          match Nonempty_list.of_list args with
          | Some args -> args
          | None -> raise_s [%message "Ast_decode: Fun with no args"]
        in
        mk_expr (Fun { args; annots; body })
      | 8 ->
        let inner = read_expr () in
        let annot = read_annot () in
        mk_expr (Annotated (inner, annot))
      | 9 ->
        let marker : Typed.Marker.t =
          match Reader.read_u8 r with
          | 0 -> Stack
          | 1 -> Exclave
          | 2 -> Region
          | 3 -> Nontail
          | tag ->
            raise_s [%message "Ast_decode: invalid marker tag" (tag : int)]
        in
        let inner = read_expr () in
        mk_expr (Marked (marker, inner))
      | 10 ->
        let code = read_expr () in
        let subs = read_subs () in
        mk_expr (Splice { code; subs })
      | 11 ->
        let vp_id = Reader.read_u32 r in
        let vp = find_viewpoint vp_id in
        let viewpoint =
          Option.value vp.viewpoint ~default:(Module_path.program [])
        in
        let body = read_expr () in
        mk_expr (Quote { body; viewpoint })
      | 12 ->
        let count = Reader.read_u32 r in
        mk_expr (Tuple (read_list count read_expr))
      | 13 ->
        let count = Reader.read_u32 r in
        mk_expr (Array (read_list count read_expr))
      | 14 ->
        let a = read_expr () in
        let b = read_expr () in
        mk_expr (Index (a, b))
      | 15 ->
        let a = read_expr () in
        let b = read_expr () in
        let c = read_expr () in
        mk_expr (Index_set (a, b, c))
      | 16 -> mk_expr (Deref (read_expr ()))
      | 17 ->
        let ctor = ctor_ref_of_decl_ref (find_ref (Reader.read_ptr r)) in
        let count = Reader.read_u32 r in
        mk_expr (Construct (ctor, read_list count read_expr))
      | 18 ->
        let count = Reader.read_u32 r in
        let fields =
          read_list count (fun () ->
            let field = field_ref_of_decl_ref (find_ref (Reader.read_ptr r)) in
            field, read_expr ())
        in
        mk_expr (Record { record = { name = ""; fields = [||] }; fields })
      | 19 ->
        let inner = read_expr () in
        let field = field_ref_of_decl_ref (find_ref (Reader.read_ptr r)) in
        mk_expr (Field (inner, field))
      | 20 ->
        let inner = read_expr () in
        let count = Reader.read_u32 r in
        let fields =
          read_list count (fun () ->
            let field = field_ref_of_decl_ref (find_ref (Reader.read_ptr r)) in
            field, read_expr ())
        in
        mk_expr
          (Record_update
             { expr = inner; record = { name = ""; fields = [||] }; fields })
      | 21 ->
        let target = read_expr () in
        let value = read_expr () in
        mk_expr (Store (target, value))
      | 22 ->
        let scrutinee = read_expr () in
        let ncases = Reader.read_u32 r in
        let cases =
          read_list ncases (fun () ->
            let pat = read_pat () in
            pat, read_expr ())
        in
        let nexn = Reader.read_u32 r in
        let exception_cases =
          read_list nexn (fun () ->
            let pat = read_pat () in
            pat, read_expr ())
        in
        mk_expr (Match { scrutinee; cases; exception_cases })
      | 23 ->
        let count = Reader.read_u32 r in
        let fields =
          read_list count (fun () ->
            let label = Reader.read_string r in
            label, read_expr ())
        in
        mk_expr (Poly_record fields)
      | 24 ->
        let inner = read_expr () in
        let label = Reader.read_string r in
        mk_expr (Poly_field (inner, label))
      | 25 ->
        let count = Reader.read_u32 r in
        let fields =
          read_list count (fun () ->
            let label = Reader.read_string r in
            label, read_expr ())
        in
        let base = read_expr () in
        mk_expr (Poly_extend (fields, base))
      | 26 ->
        let inner = read_expr () in
        let label = Reader.read_string r in
        mk_expr (Poly_restrict (inner, label))
      | 27 ->
        let inner = read_expr () in
        let count = Reader.read_u32 r in
        let fields =
          read_list count (fun () ->
            let label = Reader.read_string r in
            label, read_expr ())
        in
        mk_expr (Poly_update (inner, fields))
      | 28 ->
        let tag = Reader.read_string r in
        let arg = if Reader.read_u8 r <> 0 then Some (read_expr ()) else None in
        mk_expr (Poly_variant (tag, arg))
      | 29 ->
        let expected = Reader.read_string r in
        mk_expr (Expect (Located.create ~loc:Loc.none expected))
      | 30 ->
        let symbol = Reader.read_string r in
        raise_s
          [%message "Ast_decode: unexpected external in code" (symbol : string)]
      | 31 -> mk_expr (Type (read_type_val ()))
      | 33 ->
        (* [Static_lift] emits [At_offset (p, o)] as
           [Addr (At_offset (Deref p, o))]. *)
        (match Reader.peek_u8_at r 0, Reader.peek_u8_at r 1 with
         | Some 35, Some 16 ->
           ignore (Reader.read_u8 r : int);
           ignore (Reader.read_u8 r : int);
           let pointer = read_expr () in
           let offset = read_expr () in
           mk_expr (At_offset (pointer, offset))
         | _ -> mk_expr (Addr (read_expr ())))
      | 34 ->
        let count = Reader.read_u32 r in
        let path =
          List.fold
            (read_list count (fun () ->
               match Reader.read_u8 r with
               | 0 ->
                 `Field (field_ref_of_decl_ref (find_ref (Reader.read_ptr r)))
               | 1 -> `Poly_field (Reader.read_string r)
               | kind ->
                 raise_s
                   [%message "Ast_decode: invalid offset step" (kind : int)]))
            ~init:(mk_expr Offset_base)
            ~f:(fun acc step ->
              match step with
              | `Field field -> mk_expr (Field (acc, field))
              | `Poly_field label -> mk_expr (Poly_field (acc, label)))
        in
        mk_expr (Offset path)
      | 35 ->
        let place = read_expr () in
        let offset = read_expr () in
        mk_expr (Deref (mk_expr (At_offset (mk_expr (Addr place), offset))))
      | 36 ->
        let vp_id = Reader.read_u32 r in
        let vp = find_viewpoint vp_id in
        let body = read_expr () in
        (match vp.viewpoint with
         | Some viewpoint ->
           mk_expr
             (In_viewpoint
                { viewpoint
                ; views = vp.views
                ; sealed_ty = vp.sealed_ty
                ; expr = body
                })
         | None ->
           (match body.desc with
            | In_viewpoint
                { viewpoint
                ; views = inner_views
                ; sealed_ty = inner_sealed
                ; expr
                } ->
              { body with
                desc =
                  In_viewpoint
                    { viewpoint
                    ; views = vp.views @ inner_views
                    ; sealed_ty = Option.first_some vp.sealed_ty inner_sealed
                    ; expr
                    }
              }
            | _ ->
              mk_expr
                (In_viewpoint
                   { viewpoint = Module_path.program []
                   ; views = vp.views
                   ; sealed_ty = vp.sealed_ty
                   ; expr = body
                   })))
      | tag -> raise_s [%message "Ast_decode: invalid expr tag" (tag : int)]
    in
    let expr = read_expr () in
    if r.pos <> r.len
    then
      raise_s
        [%message
          "Ast_decode: trailing bytes in serialized AST"
            ~pos:(r.pos : int)
            ~len:(r.len : int)];
    expr)
;;
