open! Import
open Ir_builder_intf

type ty = string
type value = string

type const =
  { ty : ty
  ; repr : string
  }

type phi =
  { name : string
  ; ty : ty
  ; mutable incoming : (string * string) list
  }

type block =
  { label : string
  ; phis : phi Queue.t
  ; instrs : string Queue.t
  ; mutable term : string option
  }

type global =
  { sym : string
  ; linkage : Linkage.t
  ; constant : bool
  ; ty : ty
  ; align : int
  ; mutable init : const option
  }

type fn =
  { sym : string
  ; linkage : Linkage.t
  ; call_conv : Call_conv.t
  ; params : (ty * Param_attr.t option) list
  ; ret : ty * Param_attr.t option
  ; mutable attrs : Fn_attr.t list
  ; mutable defined : bool
  ; mutable param_names : string list
  ; blocks : block Queue.t
  ; mutable next_id : int
  ; mutable next_bb_id : int
  }

type t =
  { globals : global Queue.t
  ; fns : fn Queue.t
  ; mutable cur_fn : fn option
  ; mutable cur_block : block option
  ; mutable needs_memmove : bool
  ; mutable needs_memset : bool
  }

type result = string

let is_bare_ident_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '.' | '$' -> true
  | _ -> false
;;

let escape_quoted_ident s =
  let buf = Buffer.create (String.length s + 2) in
  Buffer.add_char buf '"';
  String.iter s ~f:(fun c ->
    let code = Char.to_int c in
    if code >= 0x20 && code <= 0x7E && Char.(c <> '"') && Char.(c <> '\\')
    then Buffer.add_char buf c
    else Buffer.add_string buf (sprintf "\\%02X" code));
  Buffer.add_char buf '"';
  Buffer.contents buf
;;

let format_global_sym name =
  let bare =
    (not (String.is_empty name))
    && (not (Char.is_digit name.[0]))
    && String.for_all name ~f:is_bare_ident_char
  in
  if bare then "@" ^ name else "@" ^ escape_quoted_ident name
;;

let escape_bytes s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter s ~f:(fun c ->
    let code = Char.to_int c in
    if code >= 0x20 && code <= 0x7E && Char.(c <> '"') && Char.(c <> '\\')
    then Buffer.add_char buf c
    else Buffer.add_string buf (sprintf "\\%02X" code));
  Buffer.contents buf
;;

let sanitize_local hint =
  if String.is_empty hint
  then "t"
  else (
    let s =
      String.map hint ~f:(fun c ->
        if Char.is_alphanum c || Char.(c = '_') then c else '_')
    in
    if Char.is_digit s.[0] then "t_" ^ s else s)
;;

let ptr_ty_of_as addr_space =
  if addr_space = 0 then "ptr" else sprintf "ptr addrspace(%d)" addr_space
;;

let param_attr_to_string = function
  | Param_attr.Signext -> "signext"
  | Zeroext -> "zeroext"
;;

let fn_attr_to_string = function
  | Fn_attr.Noreturn -> "noreturn"
  | Returns_twice -> "returns_twice"
  | Cold -> "cold"
;;

let call_conv_prefix = function
  | Call_conv.C -> ""
  | Tail -> "tailcc "
;;

let call_kw ~must_tail = if must_tail then "musttail call" else "call"

let linkage_prefix = function
  | Linkage.External -> ""
  | Internal -> "internal "
  | Private -> "private "
  | Extern_decl -> "external "
;;

let binop_to_string = function
  | Binop.Add -> "add"
  | Sub -> "sub"
  | Mul -> "mul"
  | Sdiv -> "sdiv"
  | Srem -> "srem"
  | Udiv -> "udiv"
  | Urem -> "urem"
  | And -> "and"
  | Or -> "or"
  | Xor -> "xor"
  | Shl -> "shl"
  | Lshr -> "lshr"
  | Ashr -> "ashr"
;;

let icmp_to_string = function
  | Icmp_pred.Eq -> "eq"
  | Ne -> "ne"
  | Slt -> "slt"
  | Sle -> "sle"
  | Sgt -> "sgt"
  | Sge -> "sge"
  | Ult -> "ult"
  | Ule -> "ule"
  | Ugt -> "ugt"
  | Uge -> "uge"
;;

let format_ret_with_attr (ty, attr) =
  match attr with
  | None -> ty
  | Some a -> sprintf "%s %s" (param_attr_to_string a) ty
;;

let format_attrs attrs =
  match attrs with
  | [] -> ""
  | _ -> " " ^ String.concat ~sep:" " (List.map attrs ~f:fn_attr_to_string)
;;

let create () =
  { globals = Queue.create ()
  ; fns = Queue.create ()
  ; cur_fn = None
  ; cur_block = None
  ; needs_memmove = false
  ; needs_memset = false
  }
;;

(* Types *)
let void _ = "void"
let i1 _ = "i1"
let i8 _ = "i8"
let i16 _ = "i16"
let i32 _ = "i32"
let i64 _ = "i64"
let f64 _ = "double"
let ptr _ ~addr_space = ptr_ty_of_as addr_space
let array_ty _ elem n = sprintf "[%d x %s]" n elem

let struct_ty _ ~packed fields =
  let inner = String.concat ~sep:", " fields in
  if packed then sprintf "<{ %s }>" inner else sprintf "{ %s }" inner
;;

(* Constants *)
let const_int _ ty n = { ty; repr = Int64.to_string n }

let const_f64 _ f =
  { ty = "double"; repr = sprintf "0x%016LX" (Int64.bits_of_float f) }
;;

let const_null _ ty = { ty; repr = "null" }
let const_zero _ ty = { ty; repr = "zeroinitializer" }

let const_bytes _ s =
  { ty = sprintf "[%d x i8]" (String.length s)
  ; repr = sprintf "c\"%s\"" (escape_bytes s)
  }
;;

let const_array _ elem_ty (elems : const list) =
  let ty = sprintf "[%d x %s]" (List.length elems) elem_ty in
  match elems with
  | [] -> { ty; repr = "zeroinitializer" }
  | _ ->
    let body =
      List.map elems ~f:(fun (c : const) -> sprintf "%s %s" c.ty c.repr)
      |> String.concat ~sep:", "
    in
    { ty; repr = sprintf "[ %s ]" body }
;;

let const_struct _ ~packed (fields : const list) =
  let field_tys = List.map fields ~f:(fun (c : const) -> c.ty) in
  let ty =
    let inner = String.concat ~sep:", " field_tys in
    if packed then sprintf "<{ %s }>" inner else sprintf "{ %s }" inner
  in
  let body =
    List.map fields ~f:(fun (c : const) -> sprintf "%s %s" c.ty c.repr)
    |> String.concat ~sep:", "
  in
  let repr =
    if packed then sprintf "<{ %s }>" body else sprintf "{ %s }" body
  in
  { ty; repr }
;;

let const_fn_ptr _ (fn : fn) = { ty = "ptr"; repr = fn.sym }
let const_global_ptr _ (g : global) = { ty = "ptr"; repr = g.sym }

let const_gep_bytes _ (base : const) offset =
  { ty = "ptr"
  ; repr =
      sprintf "getelementptr inbounds (i8, ptr %s, i64 %d)" base.repr offset
  }
;;

let const_addrspace_cast _ (c : const) ~from_ty ~to_ty =
  { ty = to_ty
  ; repr = sprintf "addrspacecast (%s %s to %s)" from_ty c.repr to_ty
  }
;;

let const_value (c : const) = c.repr

(* Globals *)
let declare_global t ~name ~linkage ~constant ~ty ~align =
  let g =
    { sym = format_global_sym name; linkage; constant; ty; align; init = None }
  in
  Queue.enqueue t.globals g;
  g
;;

let set_initializer _ (g : global) (c : const) = g.init <- Some c
let global_value _ (g : global) = g.sym

(* Functions *)
let declare_fn t ~call_conv ~name ~linkage ~params ~ret ~attrs =
  let fn =
    { sym = format_global_sym name
    ; linkage
    ; call_conv
    ; params
    ; ret
    ; attrs
    ; defined = false
    ; param_names = []
    ; blocks = Queue.create ()
    ; next_id = 0
    ; next_bb_id = 0
    }
  in
  Queue.enqueue t.fns fn;
  fn
;;

let fresh_local (fn : fn) hint =
  let id = fn.next_id in
  fn.next_id <- id + 1;
  sprintf "%%%s_%d" (sanitize_local hint) id
;;

let define_fn t (fn : fn) ~param_names =
  fn.defined <- true;
  t.cur_fn <- Some fn;
  t.cur_block <- None;
  let names = List.map param_names ~f:(fun hint -> fresh_local fn hint) in
  fn.param_names <- names;
  names
;;

let add_fn_attr _ (fn : fn) attr =
  if not (List.mem fn.attrs attr ~equal:Fn_attr.equal)
  then fn.attrs <- fn.attrs @ [ attr ]
;;

let fn_value _ (fn : fn) = fn.sym

let append_block _ (fn : fn) ~name =
  let id = fn.next_bb_id in
  fn.next_bb_id <- id + 1;
  let label = sprintf "%s_%d" (sanitize_local name) id in
  let bb =
    { label; phis = Queue.create (); instrs = Queue.create (); term = None }
  in
  Queue.enqueue fn.blocks bb;
  bb
;;

let position_at_end t bb = t.cur_block <- Some bb

let cur_fn_exn t =
  match t.cur_fn with
  | Some fn -> fn
  | None -> raise_s [%message "Text_builder: no active function"]
;;

let cur_block_exn t =
  match t.cur_block with
  | Some bb -> bb
  | None -> raise_s [%message "Text_builder: no active basic block"]
;;

let emit_instr t line = Queue.enqueue (cur_block_exn t).instrs line

let set_term t line =
  let bb = cur_block_exn t in
  bb.term <- Some line
;;

let emit_val t name rhs =
  let dst = fresh_local (cur_fn_exn t) name in
  emit_instr t (sprintf "  %s = %s" dst rhs);
  dst
;;

let build_alloca t ty ~align ~name =
  emit_val t name (sprintf "alloca %s, align %d" ty align)
;;

let build_phi t ty ~name =
  let bb = cur_block_exn t in
  let dst = fresh_local (cur_fn_exn t) name in
  let phi = { name = dst; ty; incoming = [] } in
  Queue.enqueue bb.phis phi;
  phi
;;

let add_incoming _ (phi : phi) pairs =
  let extra = List.map pairs ~f:(fun (v, (bb : block)) -> v, bb.label) in
  phi.incoming <- phi.incoming @ extra
;;

let phi_value (phi : phi) = phi.name

let build_binop t op ty lhs rhs ~name =
  emit_val t name (sprintf "%s %s %s, %s" (binop_to_string op) ty lhs rhs)
;;

let build_icmp t pred ty lhs rhs ~name =
  emit_val t name (sprintf "icmp %s %s %s, %s" (icmp_to_string pred) ty lhs rhs)
;;

let build_trunc t v ~from_ty ~to_ty ~name =
  emit_val t name (sprintf "trunc %s %s to %s" from_ty v to_ty)
;;

let build_zext t v ~from_ty ~to_ty ~name =
  emit_val t name (sprintf "zext %s %s to %s" from_ty v to_ty)
;;

let build_sext t v ~from_ty ~to_ty ~name =
  emit_val t name (sprintf "sext %s %s to %s" from_ty v to_ty)
;;

let build_ptr_to_int t v ~from_ty ~to_ty ~name =
  emit_val t name (sprintf "ptrtoint %s %s to %s" from_ty v to_ty)
;;

let build_int_to_ptr t v ~from_ty ~to_ty ~name =
  emit_val t name (sprintf "inttoptr %s %s to %s" from_ty v to_ty)
;;

let build_addrspace_cast t v ~from_ty ~to_ty ~name =
  emit_val t name (sprintf "addrspacecast %s %s to %s" from_ty v to_ty)
;;

let build_gep_bytes t ~addr_space ptr offset ~name =
  emit_val
    t
    name
    (sprintf
       "getelementptr i8, %s %s, i64 %s"
       (ptr_ty_of_as addr_space)
       ptr
       offset)
;;

let build_gep_bytes_const t ~addr_space ptr offset ~name =
  emit_val
    t
    name
    (sprintf
       "getelementptr i8, %s %s, i64 %d"
       (ptr_ty_of_as addr_space)
       ptr
       offset)
;;

let build_gep_ptr t ptr index ~name =
  emit_val
    t
    name
    (sprintf "getelementptr inbounds ptr, ptr %s, i64 %d" ptr index)
;;

let build_load t ~volatile ~addr_space ty ptr ~name =
  let vol = if volatile then "volatile " else "" in
  emit_val
    t
    name
    (sprintf "load %s%s, %s %s" vol ty (ptr_ty_of_as addr_space) ptr)
;;

let build_store t ~volatile ~addr_space ty ~value ~ptr =
  let vol = if volatile then "volatile " else "" in
  emit_instr
    t
    (sprintf
       "  store %s%s %s, %s %s"
       vol
       ty
       value
       (ptr_ty_of_as addr_space)
       ptr)
;;

let build_memcpy t ~volatile ~dst ~src ~bytes =
  t.needs_memmove <- true;
  let vol = if volatile then "true" else "false" in
  emit_instr
    t
    (sprintf
       "  call void @llvm.memmove.p0.p0.i64(ptr %s, ptr %s, i64 %s, i1 %s)"
       dst
       src
       bytes
       vol)
;;

let build_memset t ~volatile ~dst ~byte ~bytes =
  t.needs_memset <- true;
  let vol = if volatile then "true" else "false" in
  emit_instr
    t
    (sprintf
       "  call void @llvm.memset.p0.i64(ptr %s, i8 %d, i64 %s, i1 %s)"
       dst
       byte
       bytes
       vol)
;;

let build_memset_zero t ~volatile ~dst ~bytes =
  build_memset t ~volatile ~dst ~byte:0 ~bytes
;;

let build_opaque t ty v =
  emit_instr
    t
    (sprintf "  call void asm sideeffect \"\", \"r,~{memory}\"(%s %s)" ty v)
;;

let format_call_args args =
  List.map args ~f:(fun (ty, attr, v) ->
    match attr with
    | None -> sprintf "%s %s" ty v
    | Some a -> sprintf "%s %s %s" ty (param_attr_to_string a) v)
  |> String.concat ~sep:", "
;;

let build_call t ~must_tail ~(callee : fn) ~args ~ret ~attrs ~name =
  if must_tail && not (Call_conv.equal callee.call_conv Tail)
  then
    raise_s
      [%message
        "Text_builder: musttail call of a non-tailcc function" callee.sym];
  let ret_str = format_ret_with_attr ret in
  let args_str = format_call_args args in
  let attrs_str = format_attrs attrs in
  let call_expr =
    sprintf
      "%s %s%s %s(%s)%s"
      (call_kw ~must_tail)
      (call_conv_prefix callee.call_conv)
      ret_str
      callee.sym
      args_str
      attrs_str
  in
  if String.equal (fst ret) "void"
  then (
    emit_instr t ("  " ^ call_expr);
    None)
  else Some (emit_val t name call_expr)
;;

let build_indirect_call t ~must_tail ~call_conv ~fn_ptr ~args ~ret ~name =
  if must_tail && not (Call_conv.equal call_conv Tail)
  then raise_s [%message "Text_builder: musttail call of a non-tailcc function"];
  let args_str =
    List.map args ~f:(fun (ty, v) -> sprintf "%s %s" ty v)
    |> String.concat ~sep:", "
  in
  let call_expr =
    sprintf
      "%s %s%s %s(%s)"
      (call_kw ~must_tail)
      (call_conv_prefix call_conv)
      ret
      fn_ptr
      args_str
  in
  if String.equal ret "void"
  then (
    emit_instr t ("  " ^ call_expr);
    None)
  else Some (emit_val t name call_expr)
;;

let build_br t (target : block) =
  set_term t (sprintf "  br label %%%s" target.label)
;;

let build_cond_br t ~cond ~(then_ : block) ~(else_ : block) =
  set_term
    t
    (sprintf "  br i1 %s, label %%%s, label %%%s" cond then_.label else_.label)
;;

let build_switch t ~ty scrutinee ~(default : block) ~cases =
  let buf = Buffer.create 128 in
  bprintf buf "  switch %s %s, label %%%s [" ty scrutinee default.label;
  List.iter cases ~f:(fun (k, (target : block)) ->
    bprintf buf "\n    %s %Ld, label %%%s" ty k target.label);
  if not (List.is_empty cases) then Buffer.add_string buf "\n  ";
  Buffer.add_char buf ']';
  set_term t (Buffer.contents buf)
;;

let build_ret t = function
  | None -> set_term t "  ret void"
  | Some (ty, v) -> set_term t (sprintf "  ret %s %s" ty v)
;;

let build_unreachable t = set_term t "  unreachable"

let finish t =
  let buf = Buffer.create 4096 in
  (* Intrinsics *)
  if t.needs_memmove
  then
    Buffer.add_string
      buf
      "declare void @llvm.memmove.p0.p0.i64(ptr, ptr, i64, i1)\n";
  if t.needs_memset
  then
    Buffer.add_string buf "declare void @llvm.memset.p0.i64(ptr, i8, i64, i1)\n";
  if t.needs_memmove || t.needs_memset then Buffer.add_char buf '\n';
  (* Globals *)
  Queue.iter t.globals ~f:(fun g ->
    let kind = if g.constant then "constant" else "global" in
    let init =
      match g.linkage, g.init with
      | Extern_decl, _ -> g.ty
      | _, Some c -> sprintf "%s %s" c.ty c.repr
      | _, None -> sprintf "%s zeroinitializer" g.ty
    in
    bprintf
      buf
      "%s = %s%s %s, align %d\n"
      g.sym
      (linkage_prefix g.linkage)
      kind
      init
      g.align);
  if not (Queue.is_empty t.globals) then Buffer.add_char buf '\n';
  (* External function declarations *)
  let has_decls = ref false in
  Queue.iter t.fns ~f:(fun fn ->
    if not fn.defined
    then (
      has_decls := true;
      let params_str =
        List.map fn.params ~f:(fun (ty, attr) ->
          match attr with
          | None -> ty
          | Some a -> sprintf "%s %s" ty (param_attr_to_string a))
        |> String.concat ~sep:", "
      in
      bprintf
        buf
        "declare %s%s %s(%s)%s\n"
        (call_conv_prefix fn.call_conv)
        (format_ret_with_attr fn.ret)
        fn.sym
        params_str
        (format_attrs fn.attrs)));
  if !has_decls then Buffer.add_char buf '\n';
  (* Defined functions *)
  Queue.iter t.fns ~f:(fun fn ->
    if fn.defined
    then (
      let params_str =
        List.map2_exn fn.params fn.param_names ~f:(fun (ty, attr) name ->
          match attr with
          | None -> sprintf "%s %s" ty name
          | Some a -> sprintf "%s %s %s" ty (param_attr_to_string a) name)
        |> String.concat ~sep:", "
      in
      bprintf
        buf
        "define %s%s%s %s(%s)%s {\n"
        (linkage_prefix fn.linkage)
        (call_conv_prefix fn.call_conv)
        (format_ret_with_attr fn.ret)
        fn.sym
        params_str
        (format_attrs fn.attrs);
      Queue.iter fn.blocks ~f:(fun bb ->
        bprintf buf "%s:\n" bb.label;
        Queue.iter bb.phis ~f:(fun phi ->
          let incoming =
            List.map phi.incoming ~f:(fun (v, pred) ->
              sprintf "[ %s, %%%s ]" v pred)
            |> String.concat ~sep:", "
          in
          bprintf buf "  %s = phi %s %s\n" phi.name phi.ty incoming);
        Queue.iter bb.instrs ~f:(fun line ->
          Buffer.add_string buf line;
          Buffer.add_char buf '\n');
        match bb.term with
        | Some term ->
          Buffer.add_string buf term;
          Buffer.add_char buf '\n'
        | None -> Buffer.add_string buf "  unreachable\n");
      Buffer.add_string buf "}\n\n"));
  Buffer.contents buf
;;
