open! Import
open Syntax
open Doc

let case_bar = "| "
let module_open ~name = "module " ^ name ^ " = struct"
let module_close = "end"
let path p = text (Path.to_string p)

(* What printing depends on beyond the syntax. Declarations in struct quotes are
   printed as those of a module. *)
module Env = struct
  type t =
    { root_modules : String.Set.t
    ; width : int
    ; blank_between : Loc.t -> Loc.t -> bool
    }

  let create ?(width = 80) ?(root_modules = String.Set.empty) () =
    { root_modules; width; blank_between = (fun _ _ -> false) }
  ;;
end

let decl_path_txt ~root_modules : Decl_path.t -> string = function
  | Path p -> Path.to_string p
  | Root p -> "." ^ Path.to_string p
  | Resolved name ->
    Decl_path.resolved_source
      ~root_modules
      (Option.value (Decl_name.through_view name) ~default:name.name)
  | Resolved_module _ as path -> Decl_path.to_string path
;;

let decl_path (roots : Env.t) (p : Decl_path.t Located.t) =
  text (decl_path_txt ~root_modules:roots.root_modules p.txt)
;;

let parens t = text "(" ^^ align t ^^ text ")"
let paren_if b t = if b then parens t else t
let space_separated ts = separate (text " ") ts

(* The commonest escapes, or [\ddd] for the other control characters, and for
   all non-ASCII bytes unless [s] is valid UTF-8. *)
let string_literal s =
  let utf_8 = Stdlib.String.is_valid_utf_8 s in
  let buf = Buffer.create (String.length s + 2) in
  Buffer.add_char buf '"';
  String.iter s ~f:(fun c ->
    match c with
    | '"' -> Buffer.add_string buf "\\\""
    | '\\' -> Buffer.add_string buf "\\\\"
    | '\n' -> Buffer.add_string buf "\\n"
    | '\t' -> Buffer.add_string buf "\\t"
    | '\r' -> Buffer.add_string buf "\\r"
    | '\b' -> Buffer.add_string buf "\\b"
    | c
      when Char.to_int c < 32
           || Char.to_int c = 127
           || (Char.to_int c > 127 && not utf_8) ->
      Buffer.add_string buf (sprintf "\\%03d" (Char.to_int c))
    | c -> Buffer.add_char buf c);
  Buffer.add_char buf '"';
  Buffer.contents buf
;;

let quoted_string s =
  let id =
    Sequence.unfold ~init:0 ~f:(fun n -> Some (String.make n 'x', n + 1))
    |> Sequence.find_exn ~f:(fun id ->
      not (String.is_substring s ~substring:("|" ^ id ^ "}")))
  in
  sprintf "{%s|%s|%s}" id s id
;;

let lit : Lit.t -> Doc.t = function
  | Int n -> text (Int64.to_string n)
  | Bool b -> text (Bool.to_string b)
  | String s -> text (string_literal s)
  | Char c -> text (sprintf "'%s'" (Char.escaped c))
  | Unit -> text "()"
;;

let attribute position (a : Attribute.t) =
  text
    (sprintf
       "[%s%s%s]"
       (Attribute.Position.ats position)
       a.name.txt
       (match a.payload with
        | None -> ""
        | Some payload -> " " ^ string_literal payload.txt))
;;

(* [{a; b}], or broken with each item on its own line, followed by a [;] unless
   [~trailing:false], then the [tail]. *)
let braces ?(opener = "{") ?(closer = "}") ?(trailing = true) ?tail items =
  match items, tail with
  | [], None -> text (opener ^ closer)
  | _ ->
    let tail =
      match tail with
      | None -> empty
      | Some tail -> tail
    in
    text opener
    ^^ group
         (nest
            2
            (cut
             ^^ separate (text ";" ^^ line) items
             ^^ (if trailing then if_break ";" else empty)
             ^^ tail)
          ^^ cut
          ^^ text closer)
;;

let list_literal items = braces ~opener:"[" ~closer:"]" items

let array_literal ?trailing items =
  braces ~opener:"[|" ~closer:"|]" ?trailing items
;;

(* [lhs = rhs ending], with [rhs] on the next line if it does not fit, or a
   [record] docked, breaking within its braces if it does not fit on the next
   line either. *)
let definition ?(record = false) ?(sep = " =") ?ending lhs rhs =
  let ending space =
    match ending with
    | None -> empty
    | Some ending -> space ^^ text ending
  in
  let next_line = nest 2 (line ^^ rhs) ^^ ending line in
  group
    (lhs
     ^^ text sep
     ^^
     if record
     then alt next_line (text " " ^^ rhs ^^ ending (text " "))
     else next_line)
;;

let tyvar name = text ("'" ^ name)

(** How tightly an expression binds, loosest first: the expressions that may be
    written at each, without parentheses. *)
module Level = struct
  type t =
    | Seq
    | Assign
    | Item
    (** A tuple's item, or a value in [{...}]: also [let], [match], [fun] and
        negative literals. *)
    | Construct
    | App
    | Splice
    | Postfix
    | Atom
  [@@deriving compare]
end

(** What follows an expression, which a [let], [match] or [fun] ending it would
    take as its own. *)
module After = struct
  type t =
    | Nothing
    | Comma
    | Semi
    | Bar
end

module Ctx = struct
  type t =
    { level : Level.t
    ; seq : bool
    (** Whether the bodies of [let]s, [match]es and [fun]s are [Seq]s. *)
    ; after : After.t
    ; flat : bool
    (** Whether [let]s and sequences may stay on one line, as in parentheses,
        rather than always breaking. *)
    }

  let top = { level = Seq; seq = true; after = Nothing; flat = false }
  let at level = { top with level }
  let item ?(seq = true) after = { level = Item; seq; after; flat = true }

  (* The level of the bodies of [let]s, [match]es and [fun]s. *)
  let body t = if t.seq then Level.Seq else Item
end

let rec unwrap (e : Expr.t) =
  match e.txt with
  | Tuple [ e ] | Fun ([], [], e) -> unwrap e
  | _ -> e
;;

let is_list_literal e = Option.is_some (List_literal.expr_items e)

let is_construct (e : Expr.t) =
  match e.txt with
  | Construct (_, _ :: _) -> not (is_list_literal e)
  | Poly_variant (_, Some _) -> true
  | _ -> false
;;

let level (e : Expr.t) : Level.t =
  let e = unwrap e in
  match e.txt with
  | Seq _ -> Seq
  | Let _
  | Let_nonrec _
  | Let_mut _
  | Let_module _
  | Apply_macro _
  | Match _
  | Fun _
  | Coroutine _
  | Stack _
  | Exclave _
  | Region _
  | Forget _
  | Yield _ -> Item
  | Assign _ | Store _ | Index_set _ -> Assign
  | Nontail _ | Attributed _ | Yield_from _ -> Construct
  | Lit (Int n) when Int64.(n < 0L) -> Item
  | _ when is_construct e -> Construct
  | App _ | Implicit_app _ -> App
  | Splice _ -> Splice
  | Addr _ -> Splice
  | Type _ -> Construct
  | Deref _ | Index _ | Field _ | Poly_field _ | Poly_restrict _ | At_offset _
    -> Postfix
  | Offset _
  | Lit _
  | Var _
  | Tuple _
  | Array _
  | Construct _
  | Poly_variant _
  | Quote _
  | Struct_quote _
  | Record _
  | Poly_record _
  | Poly_extend _
  | Poly_update _
  | Record_update _
  | Expect _
  | Annotated _
  | Pack _
  | In_viewpoint _
  | Antiquote _
  | Error -> Atom
;;

let bare_at at e = Level.compare (level e) at >= 0

let rec extends_right e =
  match (unwrap e).txt with
  | Let _
  | Let_nonrec _
  | Seq _
  | Let_mut _
  | Let_module _
  | Apply_macro _
  | Match _
  | Fun _
  | Coroutine _
  | Forget _ -> true
  | Stack body | Exclave body | Region body | Yield body -> extends_right body
  | Assign (_, value) | Store (_, value) | Index_set (_, _, value) ->
    extends_right value
  | _ -> false
;;

(* For [e] written without parentheses: whether it ends with a [match], which
   takes a following [|]. *)
let rec ends_with_match ~seq:in_seq e =
  let e = unwrap e in
  match e.txt with
  | Match _ -> true
  | Seq (_, second) -> ends_with_match ~seq:true second
  | Let (_, _, _, _, _, body)
  | Let_nonrec (_, _, _, _, _, body)
  | Let_mut (_, _, _, body)
  | Let_module { body; _ }
  | Fun (_, _, body)
  | Coroutine { body; _ }
  | Forget (_, body) ->
    bare_at (Ctx.body { Ctx.top with seq = in_seq }) body
    && ends_with_match ~seq:in_seq body
  | Apply_macro (_, inner) -> ends_with_match ~seq:in_seq inner
  | Stack body | Exclave body | Region body | Yield body ->
    bare_at Item body && ends_with_match ~seq:in_seq body
  | Assign (_, value) | Store (_, value) | Index_set (_, _, value) ->
    bare_at Assign value && ends_with_match ~seq:in_seq value
  | _ -> false
;;

let takes_after (ctx : Ctx.t) e =
  match ctx.after with
  | Nothing -> false
  | Comma | Semi -> extends_right e
  | Bar -> ends_with_match ~seq:ctx.seq e
;;

(* Postfix operators would extend these to paths, or just look wrong. *)
let needs_parens_before_postfix e =
  let e = unwrap e in
  match e.txt with
  | Construct (_, []) -> not (is_list_literal e)
  | Poly_variant (_, None) | Quote _ | Poly_restrict _ -> true
  | _ -> false
;;

(* Whether [e] is written in braces or brackets, which [definition] docks. *)
let is_bracketed e =
  let e = unwrap e in
  match e.txt with
  | Array _
  | Record _
  | Record_update _
  | Poly_record _
  | Poly_extend _
  | Poly_update _ -> true
  | _ -> is_list_literal e
;;

let type_param (param : Type_decl.Param.t Located.t) =
  match param.txt with
  | Ty name -> tyvar name
  | Unsized_ty name -> tyvar name ^^ text " : unsized"
  | Row name -> text ("{..'" ^ name ^ "}")
  | Mode name -> tyvar name ^^ text " : mode"
;;

module Kind = struct
  type t =
    | Let
    | Type
    | Module_splice
    | Include
    | Other
  [@@deriving equal]

  let rec of_toplevel (t : Toplevel.t) =
    match t.txt with
    | Let _ | Let_nonrec _ | Let_mut _ -> Let
    | Type _ | Exception _ | External _ | Malformed_exception _ -> Type
    | Module_splice _ -> Module_splice
    | Include _ -> Include
    | Attributed (t, _) -> of_toplevel t
    | Apply (_, t) -> of_toplevel t
    | Include_apply _ -> Include
    | Default_apply _ | Apply_rest _ -> Other
    | Module_alias _
    | Module _
    | Sealed_module _
    | Functor _
    | Module_apply _
    | Implicit_module _
    | Module_type _
    | Expect_test _
    | Bench _
    | Attribute _ -> Other
  ;;
end

let rec type_expr roots ~prec (t : Type_expr.t) =
  match t.txt with
  | Var name -> tyvar name
  | Wildcard -> text "_"
  | Con (p, []) -> decl_path roots p
  | Con (p, args) ->
    decl_path roots p
    ^^ text "["
    ^^ align
         (group
            (separate (text "," ^^ line) (List.map args ~f:(type_arg roots))))
    ^^ text "]"
  | Arrow _ | Curried_arrow _ | Implicit_arrow _ ->
    let rec arrows (t : Type_expr.t) =
      match t.txt with
      | Arrow (domain, codomain) ->
        let rest, last = arrows codomain in
        `Arrow (domain, None) :: rest, last
      | Curried_arrow (domain, mode, codomain) ->
        let rest, last = arrows codomain in
        `Arrow (domain, Some mode) :: rest, last
      | Implicit_arrow (name, mty, codomain) ->
        let rest, last = arrows codomain in
        `Implicit (name, mty) :: rest, last
      | _ -> [], t
    in
    let args, last = arrows t in
    let body =
      List.fold_right
        args
        ~init:(type_expr roots ~prec:0 last)
        ~f:(fun arg acc ->
          match arg with
          | `Arrow (domain, mode) ->
            let arrow =
              match mode with
              | None -> text " ->"
              | Some mode ->
                text (" -> @(" ^ Mode_expr.to_string ~bracketed:true mode ^ ")")
            in
            type_expr roots ~prec:1 domain ^^ arrow ^^ line ^^ acc
          | `Implicit (name, mty) ->
            implicit_param_doc roots ~indent:0 (name, mty)
            ^^ text " ->"
            ^^ line
            ^^ acc)
    in
    paren_if (prec > 0) (group body)
  | Tuple [] -> text "()"
  | Tuple [ t ] -> type_expr roots ~prec t
  | Tuple tys ->
    paren_if
      (prec > 1)
      (group
         (separate
            (text " *" ^^ line)
            (List.map tys ~f:(type_expr roots ~prec:2))))
  | Code { inner; context } ->
    text "<"
    ^^ type_expr roots ~prec:0 inner
    ^^ text ">"
    ^^ row roots ~label:Fn.id context
  | Record r -> row roots ~label:(fun name -> "`" ^ name) r
  | Variant r -> variant roots r
  | Mut t -> paren_if (prec > 0) (text "mut " ^^ type_expr roots ~prec:0 t)
  | Immut t -> paren_if (prec > 0) (text "immut " ^^ type_expr roots ~prec:0 t)
  | Maybe_mut (presence, t) ->
    paren_if
      (prec > 0)
      (text ("mut?'" ^ presence.txt ^ " ") ^^ type_expr roots ~prec:0 t)
  | Maybe_present (presence, t) ->
    (* Only as a row's entry, where [row] prints it after the label. *)
    text ("?'" ^ presence.txt ^ " : ") ^^ type_expr roots ~prec:0 t
  | Splice e -> spliced roots e
  | Moded (t, mode) ->
    paren_if (prec > 1) (type_expr roots ~prec:1 t ^^ mode_doc mode)
  | Write_mode (t, mode) ->
    paren_if
      (prec > 1)
      (type_expr roots ~prec:1 t ^^ text (" <- " ^ Mode_expr.to_string mode))
  | Constrained (t, constraints) ->
    paren_if
      (prec > 0)
      (type_expr roots ~prec:0 t ^^ constraints_doc roots constraints)
  | Recursive (t, var) ->
    text "(" ^^ type_expr roots ~prec:0 t ^^ text (" as '" ^ var.txt ^ ")")
  | Bounded (t, bounds) ->
    paren_if (prec > 0) (type_expr roots ~prec:0 t ^^ bounds_doc roots bounds)
  | Modality (t, mode) ->
    (* Only where [maybe_modality] or a type argument parses it. *)
    type_expr roots ~prec:(Int.max prec 1) t
    ^^ text (" @@ " ^ Mode_expr.to_string mode)
  | Package mty ->
    text "(module " ^^ align (module_type roots ~indent:0 mty) ^^ text ")"
  | Coroutine { arg; yield; ret; frame } ->
    let body =
      group
        (type_expr roots ~prec:1 arg
         ^^ text " =["
         ^^ type_expr roots ~prec:0 yield
         ^^ text "]=>"
         ^^ line
         ^^ type_expr roots ~prec:0 ret)
    in
    (match frame with
     | None -> paren_if (prec > 0) body
     | Some f -> parens body ^^ text "[" ^^ frame_doc roots f ^^ text "]")
  | Unboxed_arrow { arg; ret; frame } ->
    let body =
      group
        (type_expr roots ~prec:1 arg
         ^^ text " =>"
         ^^ line
         ^^ type_expr roots ~prec:0 ret)
    in
    (match frame with
     | None -> paren_if (prec > 0) body
     | Some f -> parens body ^^ text "[" ^^ frame_doc roots f ^^ text "]")

and frame_doc roots : Type_expr.Frame.t -> Doc.t = function
  | Wildcard ability ->
    text
      (match Frame_ability.to_string ability with
       | None -> "_"
       | Some ability -> "_ : " ^ ability)
  | Type ty -> type_expr roots ~prec:0 ty

and mode_doc mode = text (" @ " ^ Mode_expr.to_string mode)

and bounds_doc roots bounds =
  group
    (nest
       2
       (line
        ^^ text "where "
        ^^ group
             (separate (text "," ^^ line) (List.map bounds ~f:(bound roots)))))

and bound roots (b : Type_expr.Bound.t) =
  let guarded guard doc =
    match guard with
    | None -> doc
    | Some (guard : Name.t) -> text ("'" ^ guard.txt ^ " => ") ^^ doc
  in
  match b.txt with
  | Row_bound { lower; upper; except; locks } ->
    (match lower.txt with
     | Var name -> text ("..'" ^ name.txt)
     | _ -> row roots ~label:Fn.id lower)
    ^^ text " <= "
    ^^ row roots ~label:Fn.id upper
    ^^ (match except with
        | [] -> empty
        | except ->
          text
            (" except ["
             ^ String.concat
                 ~sep:"; "
                 (List.map except ~f:(fun (name : Name.t) -> name.txt))
             ^ "]"))
    ^^ locks_doc locks
  | Presence_bound { lower; upper } ->
    text ("'" ^ lower.txt ^ " <= '" ^ upper.txt)
  | Equal { guard; left; right } ->
    let left_doc =
      let doc = type_expr roots ~prec:0 left in
      match guard, left.txt with
      | None, Unboxed_arrow { arg = { txt = Var _; _ }; frame = None; _ } ->
        parens doc
      | _ -> doc
    in
    guarded guard (left_doc ^^ text " = " ^^ type_expr roots ~prec:0 right)
  | Assign { guard; name; ty; inner; outer; locks } ->
    guarded
      guard
      (text ("assign(" ^ name.txt ^ " : ")
       ^^ type_expr roots ~prec:1 ty
       ^^ mode_doc inner
       ^^ text (" <= " ^ Mode_expr.to_string outer)
       ^^ locks_doc locks
       ^^ text ")")

and locks_doc locks =
  match locks with
  | [] -> empty
  | locks ->
    text
      (" under ["
       ^ String.concat
           ~sep:"; "
           (List.map locks ~f:(fun (lock : Type_expr.Bound.Lock.t Located.t) ->
              match lock.txt with
              | Closure None -> "closure"
              | Closure (Some mode) -> "closure " ^ Mode_expr.to_string mode
              | Region -> "region"
              | Exclave -> "exclave"))
       ^ "]")

and constraints_doc roots constraints =
  group
    (nest
       2
       (line
        ^^ text "with "
        ^^ group
             (separate
                (line ^^ text "and ")
                (List.map constraints ~f:(fun (c : Mode_expr.Constraint.t) ->
                   match c with
                   | Row_implicit { row; sig_path } ->
                     text ("..'" ^ row ^ " : ") ^^ decl_path roots sig_path
                   | Submode _ | Pointer_free _ | Unsized _ ->
                     text (Mode_expr.Constraint.to_string c))))))

(* A [{...}] argument is a row, so a type argument starting with a record type
   is parenthesized. *)
and type_arg roots : Type_expr.arg -> Doc.t = function
  | Ty { txt = Modality (t, mode); _ } when starts_with_record t ->
    parens (type_expr roots ~prec:0 t)
    ^^ text (" @@ " ^ Mode_expr.to_string mode)
  | Ty t ->
    let doc = type_expr roots ~prec:0 t in
    if starts_with_record t then parens doc else doc
  | Row r -> row roots ~label:(fun name -> "`" ^ name) r
  | Mode mode -> text (Mode_expr.to_string mode)

(* Whether [t], printed at precedence 0, starts with a record type. *)
and starts_with_record (t : Type_expr.t) =
  match t.txt with
  | Record _ | Implicit_arrow _ -> true
  | Arrow (first, _)
  | Curried_arrow (first, _, _)
  | Coroutine { arg = first; frame = None; _ }
  | Unboxed_arrow { arg = first; frame = None; _ }
  | Tuple (first :: _)
  | Moded (first, _)
  | Write_mode (first, _)
  | Constrained (first, _)
  | Bounded (first, _)
  | Modality (first, _) -> starts_with_record first
  | Var _ | Wildcard | Con _
  | Tuple []
  | Code _
  | Variant _
  | Mut _
  | Immut _
  | Maybe_mut _
  | Maybe_present _
  | Recursive _
  | Package _
  | Coroutine { frame = Some _; _ }
  | Unboxed_arrow { frame = Some _; _ }
  | Splice _ -> false

(* Whether [t], printed at precedence 0, starts with a splice, which would read
   as a definition's splice after [type t =]. *)
and starts_with_splice (t : Type_expr.t) =
  match t.txt with
  | Splice _ -> true
  | Arrow (first, _)
  | Curried_arrow (first, _, _)
  | Coroutine { arg = first; frame = None; _ }
  | Unboxed_arrow { arg = first; frame = None; _ }
  | Tuple (first :: _)
  | Moded (first, _)
  | Write_mode (first, _)
  | Constrained (first, _)
  | Bounded (first, _)
  | Modality (first, _) -> starts_with_splice first
  | Var _ | Wildcard | Con _
  | Tuple []
  | Code _
  | Record _
  | Variant _
  | Mut _
  | Immut _
  | Maybe_mut _
  | Maybe_present _
  | Recursive _
  | Implicit_arrow _
  | Package _
  | Coroutine { frame = Some _; _ }
  | Unboxed_arrow { frame = Some _; _ } -> false

(* Each entry: its name, and its type unless absent. *)
and row_entries (r : Type_expr.row) =
  match r.txt with
  | Empty -> [], None
  | Var name -> [], Some (text ("..'" ^ name.txt))
  | Extend (name, t, rest) ->
    let entries, tail = row_entries rest in
    (name, Some t) :: entries, tail
  | Absent (name, rest) ->
    let entries, tail = row_entries rest in
    (name, None) :: entries, tail

(* An entry's label, with its presence if written, and its type. *)
and entry_label ~label (name : Name.t) (t : Type_expr.t) =
  match t.txt with
  | Maybe_present (presence, t) -> label name.txt ^ "?'" ^ presence.txt, t
  | _ -> label name.txt, t

and row roots ~label r =
  let entries, tail = row_entries r in
  let entries =
    List.map entries ~f:(fun ((name : Name.t), t) ->
      match t with
      | None -> text ("-" ^ label name.txt)
      | Some t ->
        let name, t = entry_label ~label name t in
        definition ~sep:" :" (text name) (type_expr roots ~prec:0 t))
  in
  text "{"
  ^^ align (group (separate (text ";" ^^ line) (entries @ Option.to_list tail)))
  ^^ text "}"

and variant roots r =
  let entries, tail = row_entries r in
  let tags =
    List.map entries ~f:(fun ((tag : Name.t), t) ->
      match t with
      | None -> text ("-`" ^ tag.txt)
      | Some t ->
        let tag, (t : Type_expr.t) =
          entry_label ~label:(fun tag -> "`" ^ tag) tag t
        in
        (match t.txt with
         | Con ({ txt = Root p; _ }, []) when Path.equal p (Path.name "unit") ->
           text tag
         | Con
             ( { txt =
                   Resolved
                     { name =
                         { module_ = { root = Program; segments = [] }
                         ; name = "unit"
                         }
                     ; views = []
                     }
               ; _
               }
             , [] ) -> text tag
         | _ -> definition ~sep:" of" (text tag) (type_expr roots ~prec:0 t)))
  in
  let tags = separate (text " |" ^^ line) tags in
  let body =
    match entries, tail with
    | _, None -> tags
    | [], Some tail -> tail
    | _ :: _, Some tail -> tags ^^ text ";" ^^ line ^^ tail
  in
  text "[" ^^ align (group body) ^^ text "]"

and type_expr_doc roots t = type_expr roots ~prec:0 t

(* Patterns: [prec] 0 is a whole pattern, 1 a tuple's component, 2 a
   constructor's argument. *)
and pattern roots ~prec (p : Pattern.t) =
  match List_literal.pattern_items p with
  | Some items -> list_literal (List.map items ~f:(pattern roots ~prec:1))
  | None -> pattern_desc roots ~prec p

and pattern_desc roots ~prec (p : Pattern.t) =
  match p.txt with
  | Any -> text "_"
  | Var name -> text name
  | Lit (Int n as l) when Int64.(n < 0L) -> paren_if (prec > 1) (lit l)
  | Lit l -> lit l
  | Deref p -> text "*" ^^ pattern roots ~prec:2 p
  | Tuple [] -> text "()"
  | Tuple [ p ] -> pattern roots ~prec p
  | Tuple ps ->
    paren_if
      (prec > 0)
      (group
         (separate (text "," ^^ line) (List.map ps ~f:(pattern roots ~prec:1))))
  | Array { items; open_ } ->
    let items = List.map items ~f:(pattern roots ~prec:1) in
    if open_
    then array_literal ~trailing:false (items @ [ text ".." ])
    else array_literal items
  | Construct (c, []) -> decl_path roots c
  | Construct (c, args) ->
    let rec unwrap (p : Pattern.t) =
      match p.txt with
      | Tuple [ p ] -> unwrap p
      | _ -> p
    in
    let args =
      match List.map args ~f:unwrap with
      | [ ({ txt = Tuple (_ :: _ :: _); _ } as arg) ] ->
        parens (pattern roots ~prec:2 arg)
      | [ arg ] -> pattern roots ~prec:2 arg
      | args ->
        parens
          (group
             (separate
                (text "," ^^ line)
                (List.map args ~f:(pattern roots ~prec:1))))
    in
    paren_if (prec > 1) (decl_path roots c ^^ text " " ^^ args)
  | Poly_variant (tag, None) -> text ("`" ^ tag.txt)
  | Poly_variant (tag, Some arg) ->
    paren_if (prec > 1) (text ("`" ^ tag.txt ^ " ") ^^ pattern roots ~prec:2 arg)
  | Record fields ->
    braces
      (List.map fields ~f:(fun (p, value) ->
         definition (decl_path roots p) (pattern roots ~prec:1 value)))
  | Poly_record { fields; rest } ->
    let fields =
      List.map fields ~f:(fun (label, value) ->
        definition (text ("`" ^ label.txt)) (pattern roots ~prec:1 value))
    in
    (match rest with
     | Closed -> braces fields
     | Open -> braces ~trailing:false (fields @ [ text ".." ])
     | Bind name -> braces ~trailing:false (fields @ [ text (".." ^ name.txt) ]))
  | Exception p ->
    paren_if (prec > 1) (text "exception " ^^ pattern roots ~prec:1 p)
  | Or _ -> paren_if (prec > 0) (align (alternatives roots p))

(* An or-pattern's alternatives, one per line when broken, each after a [|]. *)
and alternatives roots (p : Pattern.t) =
  match or_chain p with
  | [] -> empty
  | first :: rest ->
    let alternative (p : Pattern.t) =
      match p.txt with
      | Or _ -> parens (align (alternatives roots p))
      | _ -> align (pattern roots ~prec:0 p)
    in
    group
      (alternative first
       ^^ concat
            (List.map rest ~f:(fun p -> line ^^ text case_bar ^^ alternative p))
      )

(* [p1 | p2 | ...]: [|] associates left, so a right operand that is itself an
   or-pattern was parenthesised, and stays one alternative. *)
and or_chain (p : Pattern.t) =
  match p.txt with
  | Or (p, q) -> or_chain p @ [ q ]
  | _ -> [ p ]

and pattern_doc roots p = pattern roots ~prec:0 p

(* [ : t @ m], [ : t] or [ @ m]. *)
and annot_doc roots ({ ty; mode } : Annot.t) =
  let mode_doc = Option.value_map mode ~default:empty ~f:mode_doc in
  match ty with
  | None -> mode_doc
  | Some t ->
    let t, constraints =
      match t.txt with
      | Constrained (t, constraints) -> t, constraints_doc roots constraints
      | _ -> t, empty
    in
    let prec = if Option.is_some mode then 1 else 0 in
    text " : " ^^ type_expr roots ~prec t ^^ mode_doc ^^ constraints

and region roots (ctx : Ctx.t) keyword body =
  group
    (text keyword ^^ nest 2 (line ^^ expr roots { ctx with level = Item } body))

and coroutine_arg_doc roots (arg : Pattern.t) (arg_annot : Annot.t) =
  if Annot.is_none arg_annot
  then (
    match arg.txt with
    | Any -> text "_"
    | Var name -> text name
    | Lit Unit -> text "()"
    | _ -> parens (pattern roots ~prec:0 arg))
  else (
    let pat_doc =
      match arg.txt with
      | Tuple (_ :: _ :: _) | Or _ -> parens (pattern roots ~prec:0 arg)
      | _ -> pattern roots ~prec:0 arg
    in
    parens (pat_doc ^^ annot_doc roots arg_annot))

and binding roots ((binder : Binder.t), annot) =
  let name = Binder.to_string binder in
  if Annot.is_none annot
  then text name
  else parens (text name ^^ annot_doc roots annot)

and let_lhs_doc roots keyword name implicit_params params annot =
  let annot = annot_doc roots annot in
  group
    (keyword
     ^^ text (" " ^ name)
     ^^ nest
          4
          (concat
             (List.map implicit_params ~f:(fun p ->
                line ^^ implicit_param_doc roots ~indent:0 p))
           ^^ concat (List.map params ~f:(fun p -> line ^^ binding roots p))
           ^^ annot))

and macro_suffix roots (m : Macro.t) =
  match m.txt with
  | Path p -> text "." ^^ decl_path roots p
  | Expr e -> text ".(" ^^ expr roots Ctx.top e ^^ text ")"

and let_expr_with_macro roots (ctx : Ctx.t) ~macro_doc (e : Expr.t) =
  let mdoc = Option.value macro_doc ~default:empty in
  match e.txt with
  | Apply_macro (m, inner) ->
    let next_macro = mdoc ^^ text "%apply" ^^ macro_suffix roots m in
    let_expr_with_macro roots ctx ~macro_doc:(Some next_macro) inner
  | Let (name, implicit_params, params, annot, rhs, body)
  | Let_nonrec (name, implicit_params, params, annot, rhs, body) ->
    let keyword =
      match e.txt with
      | Let_nonrec _ -> text "let" ^^ mdoc ^^ text " nonrec"
      | _ -> text "let" ^^ mdoc
    in
    definition
      ~record:(is_bracketed rhs)
      ~ending:"in"
      (let_lhs_doc
         roots
         keyword
         (Binder.to_string name)
         implicit_params
         params
         annot)
      (expr roots Ctx.top rhs)
    ^^ (if ctx.flat then line else hardline)
    ^^ expr roots { ctx with level = Ctx.body ctx } body
  | Let_mut (name, annot, rhs, body) ->
    definition
      ~record:(is_bracketed rhs)
      ~ending:"in"
      (let_lhs_doc
         roots
         (text "let" ^^ mdoc ^^ text " mut")
         (Binder.to_string name)
         []
         []
         annot)
      (expr roots Ctx.top rhs)
    ^^ (if ctx.flat then line else hardline)
    ^^ expr roots { ctx with level = Ctx.body ctx } body
  | Let_module { name; mty; mod_expr; body; implicit_ } ->
    let lhs =
      text "let"
      ^^ mdoc
      ^^ text
           ((if implicit_ then " implicit module " else " module ") ^ name.txt)
      ^^
      match mty with
      | None -> empty
      | Some mty -> text " : " ^^ module_type roots ~indent:0 mty
    in
    definition ~ending:"in" lhs (module_expr roots ~indent:0 mod_expr)
    ^^ (if ctx.flat then line else hardline)
    ^^ expr roots { ctx with level = Ctx.body ctx } body
  | _ -> text "(* " ^^ mdoc ^^ text " *) " ^^ expr roots ctx e

and expr roots ?(parenthesize = false) (ctx : Ctx.t) e =
  let e = unwrap e in
  if parenthesize || (not (bare_at ctx.level e)) || takes_after ctx e
  then parens (flat roots e)
  else bare roots ctx e

and flat roots e = group (bare roots { Ctx.top with flat = true } e)

and bare roots (ctx : Ctx.t) (e : Expr.t) =
  match List_literal.expr_items e with
  | Some items -> list_literal (list_items roots items)
  | None -> bare_desc roots ctx e

and bare_desc roots (ctx : Ctx.t) (e : Expr.t) =
  match e.txt with
  | Seq (first, second) ->
    expr roots { (Ctx.item Semi) with level = Assign } first
    ^^ text ";"
    ^^ (if ctx.flat then line else hardline)
    ^^ expr roots { ctx with level = Seq } second
  | Let _ | Let_nonrec _ | Let_mut _ | Let_module _ ->
    let_expr_with_macro roots ctx ~macro_doc:None e
  | Apply_macro (m, inner) ->
    let_expr_with_macro
      roots
      ctx
      ~macro_doc:(Some (text "%apply" ^^ macro_suffix roots m))
      inner
  | Assign (p, value) ->
    group
      (decl_path roots p
       ^^ text " <-"
       ^^ nest 2 (line ^^ expr roots { ctx with level = Assign } value))
  | Store (target, value) ->
    group
      (postfix roots target
       ^^ text " <-"
       ^^ nest 2 (line ^^ expr roots { ctx with level = Assign } value))
  | Index_set (arr, idx, value) ->
    group
      (postfix roots arr
       ^^ text ".["
       ^^ flat roots idx
       ^^ text "] <-"
       ^^ nest 2 (line ^^ expr roots { ctx with level = Assign } value))
  | Fun (implicit_params, params, body) ->
    group
      (group
         (text "fun"
          ^^ nest
               4
               (concat
                  (List.map implicit_params ~f:(fun p ->
                     line ^^ implicit_param_doc roots ~indent:0 p))
                ^^ concat
                     (List.map params ~f:(fun p -> line ^^ binding roots p)))
          ^^ text " ->")
       ^^ nest 2 (line ^^ expr roots { ctx with level = Ctx.body ctx } body))
  | Coroutine { arg; arg_annot; ret_annot; body; unboxed_closure } ->
    let arrow = if unboxed_closure then " =>>" else " =>" in
    let ret_doc =
      match ret_annot with
      | None -> empty
      | Some ty -> text " : " ^^ type_expr roots ~prec:1 ty
    in
    group
      (group
         (text "fun"
          ^^ nest 4 (line ^^ coroutine_arg_doc roots arg arg_annot ^^ ret_doc)
          ^^ text arrow)
       ^^ nest 2 (line ^^ expr roots { ctx with level = Ctx.body ctx } body))
  | Yield body -> region roots ctx "yield" body
  | Yield_from (co, arg) ->
    let arg_doc e =
      let parenthesize =
        match (unwrap e).txt with
        | Poly_restrict _ -> true
        | _ -> false
      in
      expr roots ~parenthesize (Ctx.at Splice) e
    in
    group
      (text "yield_from" ^^ nest 2 (line ^^ arg_doc co ^^ line ^^ arg_doc arg))
  | Match (scrutinee, arms) ->
    let last = List.length arms - 1 in
    let arm i (p, body) =
      let after : After.t = if i = last then ctx.after else Bar in
      let pattern =
        match (p : Pattern.t).txt with
        | Or _ -> alternatives roots p
        | _ -> align (pattern_doc roots p)
      in
      let doc =
        pattern
        ^^ text " ->"
        ^^ nest
             2
             (line ^^ expr roots { ctx with level = Ctx.body ctx; after } body)
      in
      (* A flat [let] or sequence is only kept on the line of a flat match. *)
      match ctx.flat, (unwrap body).txt with
      | ( true
        , ( Let _
          | Let_nonrec _
          | Seq _
          | Let_mut _
          | Let_module _
          | Apply_macro _ ) ) -> doc
      | _ -> group doc
    in
    let head =
      group
        (text "match"
         ^^ nest
              2
              (line
               ^^ expr
                    roots
                    ~parenthesize:(extends_right scrutinee)
                    Ctx.top
                    scrutinee)
         ^^ line
         ^^ text "with")
    in
    (match arms with
     | [ only ] -> group (head ^^ line ^^ if_break case_bar ^^ arm 0 only)
     | arms ->
       head
       ^^ concat
            (List.mapi arms ~f:(fun i a -> hardline ^^ text case_bar ^^ arm i a)))
  | Tuple (_ :: _ :: _ as es) -> parens (tuple_items roots es)
  | Tuple _ -> text "()"
  | Array items -> array_literal (list_items roots items)
  | Lit l -> lit l
  | Var (p, annot) when Annot.is_none annot ->
    text (decl_path_txt ~root_modules:roots.root_modules p)
  | Var (p, annot) ->
    parens
      (text (decl_path_txt ~root_modules:roots.root_modules p)
       ^^ annot_doc roots annot)
  | Annotated (e, annot) -> parens (flat roots e ^^ annot_doc roots annot)
  | Pack (me, None) ->
    text "(module " ^^ align (module_expr roots ~indent:0 me) ^^ text ")"
  | Pack (me, Some mty) ->
    text "(module "
    ^^ align
         (module_expr roots ~indent:0 me
          ^^ text " : "
          ^^ module_type roots ~indent:0 mty)
    ^^ text ")"
  | Forget (names, body) ->
    region
      roots
      ctx
      ("forget "
       ^ String.concat
           ~sep:", "
           (List.map names ~f:(fun (name : Name.t) -> name.txt))
       ^ " in")
      body
  | Stack body -> region roots ctx "stack_" body
  | Exclave body -> region roots ctx "exclave_" body
  | Region body -> region roots ctx "region_" body
  | Nontail app ->
    group (expr roots (Ctx.at App) app ^^ nest 2 (line ^^ text "[@nontail]"))
  | Attributed (inner, a) ->
    let inner =
      match (unwrap inner).txt with
      | Nontail _ | Attributed _ -> expr roots (Ctx.at Construct) inner
      | _ -> expr roots (Ctx.at App) inner
    in
    group (inner ^^ nest 2 (line ^^ attribute Expr a))
  | App _ | Implicit_app _ ->
    let rec spine (e : Expr.t) args =
      match e.txt with
      | App (f, arg) -> spine f (`Value arg :: args)
      | Implicit_app (f, mod_path) -> spine f (`Implicit mod_path :: args)
      | _ -> e, args
    in
    let f, args = spine e [] in
    let f =
      match (unwrap f).txt with
      | Construct (_, []) when not (is_list_literal (unwrap f)) ->
        expr roots ~parenthesize:true (Ctx.at App) f
      | Poly_variant (_, None) -> expr roots ~parenthesize:true (Ctx.at App) f
      | _ -> expr roots (Ctx.at App) f
    in
    group
      (f
       ^^ nest
            2
            (concat
               (List.map args ~f:(function
                 | `Implicit mod_path ->
                   line ^^ text "{" ^^ decl_path roots mod_path ^^ text "}"
                 | `Value arg ->
                   let parenthesize =
                     match (unwrap arg).txt with
                     | Poly_restrict _ -> true
                     | _ -> false
                   in
                   line ^^ expr roots ~parenthesize (Ctx.at Splice) arg))))
  | Construct (c, []) -> decl_path roots c
  | Poly_variant (tag, None) -> text ("`" ^ tag.txt)
  | Construct _ | Poly_variant _ -> construct roots e
  | Splice { expr = inner; subs } ->
    let subs =
      match subs with
      | None -> empty
      | Some subs ->
        braces
          ~opener:".{"
          (List.map subs ~f:(fun ((name : Name.t), value) ->
             match value with
             | None -> text name.txt
             | Some value -> field roots (text name.txt) value))
    in
    spliced roots inner ^^ subs
  | Type t -> text "type " ^^ type_expr roots ~prec:2 t
  | Quote e ->
    group
      (text ".<" ^^ nest 2 (line ^^ flat roots (unwrap e)) ^^ line ^^ text ">.")
  | Struct_quote [] -> text ".< struct end >."
  | Struct_quote ts ->
    text ".< struct"
    ^^ nest 2 (hardline ^^ toplevels roots ~indent:2 ts)
    ^^ hardline
    ^^ text "end >."
  | Antiquote i -> text (sprintf "%%antiquote.%d" i)
  | In_viewpoint { expr = inner; _ } -> parens (flat roots inner)
  | Deref pointer -> postfix roots pointer ^^ text ".*"
  | Addr place -> text "&" ^^ postfix roots place
  | Offset steps ->
    parens
      (concat
         (List.map steps ~f:(fun (step : Offset_step.t) ->
            text "."
            ^^
            match step with
            | Poly_field label -> text ("`" ^ label.txt)
            | Field ({ txt = Path _; _ } as p) -> decl_path roots p
            | Field p -> parens (decl_path roots p))))
  | At_offset (place, offset) ->
    postfix roots place ^^ text ".@" ^^ expr roots (Ctx.at Atom) offset
  | Index (arr, idx) ->
    postfix roots arr ^^ text ".[" ^^ flat roots idx ^^ text "]"
  | Field (record, p) ->
    let field =
      match p.txt with
      | Path _ -> decl_path roots p
      | Root _ | Resolved _ | Resolved_module _ -> parens (decl_path roots p)
    in
    postfix roots record ^^ text "." ^^ field
  | Poly_field (record, label) -> postfix roots record ^^ text (".`" ^ label.txt)
  | Poly_restrict (record, label) ->
    postfix roots record ^^ text (" \\ `" ^ label.txt)
  | Record fields ->
    braces
      (List.map fields ~f:(fun (p, value) ->
         field roots (decl_path roots p) value))
  | Poly_record fields -> braces (poly_fields roots fields)
  | Poly_extend (fields, record) ->
    braces
      ~trailing:false
      ~tail:(group (text " |" ^^ nest 2 (line ^^ entry roots record)))
      (poly_fields roots ~last_after:After.Bar fields)
  | Poly_update (record, fields) ->
    update roots record (poly_fields roots fields)
  | Record_update (record, fields) ->
    update
      roots
      record
      (List.map fields ~f:(fun (p, value) ->
         field roots (decl_path roots p) value))
  | Expect { txt = ""; _ } -> text "[%expect]"
  | Expect s -> text "[%expect " ^^ text (quoted_string s.txt) ^^ text "]"
  | Error -> text "<error>"

and update roots record fields =
  let record =
    let parenthesize =
      match (unwrap record).txt with
      | Poly_variant _ -> true
      | _ -> false
    in
    expr roots ~parenthesize (Ctx.at Splice) record
  in
  group
    (text "{"
     ^^ record
     ^^ text " with"
     ^^ nest 2 (line ^^ separate (text ";" ^^ line) fields ^^ if_break ";")
     ^^ cut
     ^^ text "}")

(* [C1 (C2 (... Cn args))], with the heads on one line, as each would otherwise
   be indented further than the last, quadratically in deep chains, and a list
   literal [args] docked. *)
and construct roots e =
  let head_and_args (e : Expr.t) =
    match e.txt with
    | Construct (c, args) -> decl_path roots c, args
    | Poly_variant (tag, arg) -> text ("`" ^ tag.txt), Option.to_list arg
    | _ -> assert false
  in
  let rec chain e heads =
    let head, args = head_and_args e in
    match args with
    | [ arg ] when is_construct (unwrap arg) ->
      chain (unwrap arg) (head :: heads)
    | _ -> List.rev heads, head, args
  in
  let heads, head, args = chain e [] in
  let args =
    match args with
    | [ arg ] when is_list_literal (unwrap arg) ->
      text " " ^^ expr roots (Ctx.at Splice) arg
    | [ arg ] ->
      (match (unwrap arg).txt with
       | Tuple (_ :: _ :: _) -> nest 2 (line ^^ parens (expr roots Ctx.top arg))
       | _ -> nest 2 (line ^^ expr roots (Ctx.at Splice) arg))
    | args -> nest 2 (line ^^ parens (tuple_items roots args))
  in
  group
    (concat (List.map heads ~f:(fun head -> head ^^ text " ("))
     ^^ head
     ^^ args
     ^^ text (String.make (List.length heads) ')'))

and spliced roots inner =
  let inner =
    match (unwrap inner).txt with
    | Splice _ | Quote _ -> expr roots ~parenthesize:true Ctx.top inner
    | _ -> expr roots (Ctx.at Postfix) inner
  in
  text ".~" ^^ inner

and postfix roots record =
  expr
    roots
    ~parenthesize:(needs_parens_before_postfix record)
    (Ctx.at Postfix)
    record

and tuple_items roots es =
  let last = List.length es - 1 in
  group
    (separate
       (text "," ^^ line)
       (List.mapi es ~f:(fun i e ->
          let after : After.t = if i = last then Nothing else Comma in
          expr roots (Ctx.item after) e)))

(* A value in [{...}]. *)
and entry roots ?(after = After.Nothing) e =
  expr roots { (Ctx.item ~seq:false after) with level = Assign } e

(* A [let], [match] or [fun] item is parenthesized, though the [;] would end it,
   so items read as separate. *)
and list_items roots items = List.map items ~f:(entry roots ~after:Semi)

and field roots ?after lhs value =
  definition ~record:(is_bracketed value) lhs (entry roots ?after value)

and poly_fields roots ?(last_after = After.Nothing) fields =
  let last = List.length fields - 1 in
  List.mapi fields ~f:(fun i ((label : Name.t), value) ->
    let after = if i = last then last_after else Nothing in
    field roots ~after (text ("`" ^ label.txt)) value)

and expr_doc roots e = expr roots Ctx.top e

and constructor_decl roots ((name : Name.t), args) =
  match args with
  | [] -> text name.txt
  | args ->
    text (name.txt ^ " of ")
    ^^ align
         (group
            (separate
               (text " *" ^^ line)
               (List.map args ~f:(type_expr roots ~prec:2))))

and type_decl
  ?(macro_doc = empty)
  roots
  ({ name; params; kind; nonrec_ } : Type_decl.t)
  =
  let lhs =
    text "type"
    ^^ macro_doc
    ^^ text ((if nonrec_ then " nonrec " else " ") ^ name.txt)
    ^^
    match params with
    | [] -> empty
    | params ->
      text "["
      ^^ align
           (group (separate (text "," ^^ line) (List.map params ~f:type_param)))
      ^^ text "]"
  in
  let rec kind_doc : Type_decl.Kind.t -> _ = function
    | Abstract -> lhs
    | Abstract_unsized -> lhs ^^ text " : unsized"
    | Malformed kind -> kind_doc kind
    | Alias t when starts_with_splice t ->
      definition lhs (parens (type_expr_doc roots t))
    | Alias t -> definition lhs (type_expr_doc roots t)
    | Splice e -> lhs ^^ text " = " ^^ spliced roots e.txt
    | Variant [] -> lhs ^^ text " = |"
    | Variant constructors ->
      group
        (lhs
         ^^ text " ="
         ^^ nest
              2
              (concat
                 (List.mapi constructors ~f:(fun i c ->
                    line
                    ^^ (if i = 0 then if_break case_bar else text case_bar)
                    ^^ constructor_decl roots c))))
    | Record fields ->
      lhs
      ^^ text " = "
      ^^ braces
           (List.map fields ~f:(fun ((name : Name.t), t) ->
              definition ~sep:" :" (text name.txt) (type_expr_doc roots t)))
  in
  kind_doc kind

and toplevel roots ~indent (t : Toplevel.t) =
  toplevel_with_macro roots ~indent ~macro_doc:None t

and toplevel_with_macro roots ~indent ~macro_doc (t : Toplevel.t) =
  let mdoc = Option.value macro_doc ~default:empty in
  match t.txt with
  | Let (name, implicit_params, params, annot, rhs) ->
    definition
      ~record:(is_bracketed rhs)
      (let_lhs_doc
         roots
         (text "let" ^^ mdoc)
         name.txt
         implicit_params
         params
         annot)
      (expr_doc roots rhs)
  | Let_nonrec (name, implicit_params, params, annot, rhs) ->
    definition
      ~record:(is_bracketed rhs)
      (let_lhs_doc
         roots
         (text "let" ^^ mdoc ^^ text " nonrec")
         name.txt
         implicit_params
         params
         annot)
      (expr_doc roots rhs)
  | Let_mut (name, annot, rhs) ->
    definition
      ~record:(is_bracketed rhs)
      (let_lhs_doc
         roots
         (text "let" ^^ mdoc ^^ text " mut")
         name.txt
         []
         []
         annot)
      (expr_doc roots rhs)
  | Type decl -> type_decl ~macro_doc:mdoc roots decl
  | Exception (name, args) | Malformed_exception (name, args) ->
    text "exception" ^^ mdoc ^^ text " " ^^ constructor_decl roots (name, args)
  | External { name; ty; symbol } ->
    definition
      (let_lhs_doc
         roots
         (text "external" ^^ mdoc)
         name.txt
         []
         []
         { ty = Some ty; mode = None })
      (text (string_literal symbol.txt))
  | Module (name, []) ->
    text "module" ^^ mdoc ^^ text (" " ^ name.txt ^ " = struct " ^ module_close)
  | Module (name, members) ->
    text "module"
    ^^ mdoc
    ^^ text (" " ^ name.txt ^ " = struct")
    ^^ nest 2 (hardline ^^ toplevels roots ~indent:(indent + 2) members)
    ^^ hardline
    ^^ text module_close
  | Module_alias (name, None, target) ->
    text "module"
    ^^ mdoc
    ^^ text (" " ^ name.txt ^ " = ")
    ^^ decl_path roots target
  | Module_alias (name, Some mty, target) ->
    text "module"
    ^^ mdoc
    ^^ text (" " ^ name.txt ^ " : ")
    ^^ module_type roots ~indent mty
    ^^ text " = "
    ^^ decl_path roots target
  | Sealed_module (name, mty, body) ->
    text "module"
    ^^ mdoc
    ^^ text (" " ^ name.txt ^ " : ")
    ^^ module_type roots ~indent mty
    ^^ text " = struct"
    ^^ (match body with
        | Struct [] -> text " "
        | Interface_stub -> text " (* interface stub *) "
        | Struct members ->
          nest 2 (hardline ^^ toplevels roots ~indent:(indent + 2) members)
          ^^ hardline)
    ^^ text module_close
  | Module_type (name, mty) ->
    text "module type"
    ^^ mdoc
    ^^ text (" " ^ name.txt ^ " = ")
    ^^ module_type roots ~indent mty
  | Functor { name; params; result; body } ->
    text "module"
    ^^ mdoc
    ^^ text (" " ^ name.txt)
    ^^ functor_params roots ~indent params
    ^^ (match result with
        | None -> empty
        | Some mty -> text " : " ^^ module_type roots ~indent mty)
    ^^ text " = "
    ^^ struct_doc roots ~indent body
  | Module_apply { name; mty; functor_; args } ->
    text "module"
    ^^ mdoc
    ^^ text (" " ^ name.txt)
    ^^ (match mty with
        | None -> empty
        | Some mty -> text " : " ^^ module_type roots ~indent mty)
    ^^ text " = "
    ^^ decl_path roots functor_
    ^^ concat
         (List.map args ~f:(fun (arg : Module_arg.t) ->
            text " ("
            ^^ (match arg with
                | Arg_path path -> decl_path roots path
                | Arg_struct toplevels -> struct_doc roots ~indent toplevels.txt)
            ^^ text ")"))
  | Implicit_module { name; type_params; implicit_params; mty; rhs } ->
    let header =
      match implicit_params, mty with
      | [], None ->
        text "implicit module"
        ^^ mdoc
        ^^ text (" " ^ name.txt)
        ^^ implicit_type_params type_params
      | [], Some mty ->
        text "implicit module"
        ^^ mdoc
        ^^ text (" " ^ name.txt)
        ^^ implicit_type_params type_params
        ^^ text " : "
        ^^ module_type roots ~indent mty
      | _ :: _, _ ->
        group
          (text "implicit module"
           ^^ mdoc
           ^^ text (" " ^ name.txt)
           ^^ implicit_type_params type_params
           ^^ nest
                2
                (concat
                   (List.map implicit_params ~f:(fun p ->
                      line ^^ implicit_param_doc roots ~indent p))
                 ^^
                 match mty with
                 | None -> empty
                 | Some mty ->
                   line ^^ text ": " ^^ module_type roots ~indent mty))
    in
    header
    ^^ text " = "
    ^^
      (match rhs with
      | Implicit_struct members -> struct_doc roots ~indent members
      | Implicit_alias target -> decl_path roots target
      | Implicit_apply { functor_; args } ->
        decl_path roots functor_
        ^^ concat
             (List.map args ~f:(fun (arg : Module_arg.t) ->
                text " ("
                ^^ (match arg with
                    | Arg_path path -> decl_path roots path
                    | Arg_struct toplevels ->
                      struct_doc roots ~indent toplevels.txt)
                ^^ text ")")))
  | Module_splice (name, e, expansion) ->
    splice_toplevel
      roots
      ~indent
      ~mdoc
      ~keyword:"module"
      ~prefix:(" " ^ name.txt ^ " = ")
      e
      expansion
  | Include (e, expansion) ->
    splice_toplevel
      roots
      ~indent
      ~mdoc
      ~keyword:"include"
      ~prefix:" "
      e
      expansion
  | Expect_test { name; body } ->
    definition
      (text "let%expect_test" ^^ mdoc ^^ text (" " ^ string_literal name.txt))
      (expr_doc roots body)
  | Bench { name; param; body } ->
    let lhs =
      text "let%bench" ^^ mdoc ^^ text (" " ^ string_literal name.txt)
    in
    let lhs =
      match param with
      | None -> lhs
      | Some { name = x; args } ->
        lhs
        ^^ text (" " ^ x.txt ^ " in ")
        ^^ list_literal (list_items roots args)
    in
    definition lhs (expr_doc roots body)
  | Attributed (item, a) ->
    toplevel_with_macro roots ~indent ~macro_doc item
    ^^ group (nest 2 (line ^^ attribute Item a))
  | Attribute a ->
    (match macro_doc with
     | None -> attribute Floating a
     | Some outer -> text "(* " ^^ outer ^^ text " *) " ^^ attribute Floating a)
  | Apply (m, inner) ->
    let next_macro = mdoc ^^ text "%apply" ^^ macro_suffix roots m in
    toplevel_with_macro roots ~indent ~macro_doc:(Some next_macro) inner
  | Include_apply (m, items) ->
    text "include"
    ^^ mdoc
    ^^ text "%apply"
    ^^ macro_suffix roots m
    ^^ text " ("
    ^^ struct_doc roots ~indent items
    ^^ text ")"
  | Default_apply m ->
    let doc = text "default %apply" ^^ macro_suffix roots m in
    (match macro_doc with
     | None -> doc
     | Some outer -> text "(* " ^^ outer ^^ text " *) " ^^ doc)
  | Apply_rest m ->
    let doc = text "%%apply" ^^ macro_suffix roots m in
    (match macro_doc with
     | None -> doc
     | Some outer -> text "(* " ^^ outer ^^ text " *) " ^^ doc)

and module_expr roots ~indent (me : Module_expr.t) =
  match me.txt with
  | Struct items -> struct_doc roots ~indent items
  | Path p -> decl_path roots p
  | Apply (f, arg) ->
    let f_doc =
      match f.txt with
      | Path _ | Apply _ | Unpack _ -> module_expr roots ~indent f
      | Struct _ | Constrained _ -> parens (module_expr roots ~indent f)
    in
    let arg_doc =
      match arg.txt with
      | Unpack _ | Constrained _ -> module_expr roots ~indent arg
      | Struct _ | Path _ | Apply _ -> parens (module_expr roots ~indent arg)
    in
    f_doc ^^ text " " ^^ arg_doc
  | Unpack (e, None) -> text "(val " ^^ align (flat roots e) ^^ text ")"
  | Unpack (e, Some mty) ->
    text "(val "
    ^^ align (flat roots e ^^ text " : " ^^ module_type roots ~indent mty)
    ^^ text ")"
  | Constrained (inner, mty) ->
    parens
      (module_expr roots ~indent inner
       ^^ text " : "
       ^^ module_type roots ~indent mty)

and struct_doc roots ~indent members =
  text "struct"
  ^^ (match members with
      | [] -> text " "
      | _ ->
        nest 2 (hardline ^^ toplevels roots ~indent:(indent + 2) members)
        ^^ hardline)
  ^^ text module_close

and functor_params roots ~indent params =
  concat
    (List.map params ~f:(fun ((name : Name.t), mty) ->
       text (" (" ^ name.txt ^ " : ")
       ^^ module_type roots ~indent mty
       ^^ text ")"))

and implicit_param_doc roots ~indent ((name : Name.t), mty) =
  group
    (text ("{" ^ name.txt ^ " : ") ^^ module_type roots ~indent mty ^^ text "}")

and implicit_type_params = function
  | [] -> empty
  | params ->
    text " ["
    ^^ align
         (group (separate (text "," ^^ line) (List.map params ~f:type_param)))
    ^^ text "]"

(* The parameters of nested functor types, and the innermost result. *)
and functor_type (t : Module_type.t) =
  match t.txt with
  | Functor (param, result) ->
    let params, result = functor_type result in
    param :: params, result
  | Path _ | Sig _ | With _ -> [], t

and sig_doc roots ~indent = function
  | [] -> text "sig end"
  | items ->
    text "sig"
    ^^ nest
         2
         (concat
            (List.map items ~f:(fun item ->
               hardline ^^ sig_item roots ~indent:(indent + 2) item)))
    ^^ hardline
    ^^ text "end"

and module_type roots ~indent (t : Module_type.t) =
  match t.txt with
  | Functor _ ->
    let params, result = functor_type t in
    text "functor"
    ^^ functor_params roots ~indent params
    ^^ text " -> "
    ^^ module_type roots ~indent result
  | Path p -> text (Decl_path.to_string p)
  | Sig items -> sig_doc roots ~indent items
  | With (t, c) ->
    module_type roots ~indent t
    ^^ text " with "
    ^^
      (match c with
      | With_type (modules, decl) ->
        let prefix =
          String.concat
            (List.map modules ~f:(fun (name : Name.t) -> name.txt ^ "."))
        in
        type_decl
          roots
          { decl with name = { decl.name with txt = prefix ^ decl.name.txt } }
      | With_module (name, p) ->
        text ("module " ^ name.txt ^ " = " ^ Decl_path.to_string p.txt))

and sig_item roots ~indent (item : Module_type.Item.t) =
  sig_item_with_macro roots ~indent ~macro_doc:None item

and sig_item_with_macro roots ~indent ~macro_doc (item : Module_type.Item.t) =
  let mdoc = Option.value macro_doc ~default:empty in
  match item.txt with
  | Type decl -> type_decl ~macro_doc:mdoc roots decl
  | Val { name; mut_; ty } ->
    definition
      ~sep:" :"
      (text "val" ^^ mdoc ^^ text ((if mut_ then " mut " else " ") ^ name.txt))
      (let ty, modality =
         match ty.txt with
         | Modality (inner, mode) -> inner, Some mode
         | _ -> ty, None
       in
       let ty, constraints =
         match ty.txt with
         | Constrained (inner, constraints) ->
           inner, constraints_doc roots constraints
         | _ -> ty, empty
       in
       let ty, bounds =
         match ty.txt with
         | Bounded (inner, bounds) -> inner, bounds_doc roots bounds
         | _ -> ty, empty
       in
       let ty =
         match modality with
         | None -> type_expr_doc roots ty
         | Some mode ->
           type_expr roots ~prec:1 ty ^^ text (" @@ " ^ Mode_expr.to_string mode)
       in
       ty ^^ bounds ^^ constraints)
  | Exception (name, args) ->
    text "exception" ^^ mdoc ^^ text " " ^^ constructor_decl roots (name, args)
  | Module (name, ({ txt = Functor _; _ } as mty)) ->
    let params, result = functor_type mty in
    text "module"
    ^^ mdoc
    ^^ text (" " ^ name.txt)
    ^^ functor_params roots ~indent params
    ^^ text " : "
    ^^ module_type roots ~indent result
  | Module (name, mty) ->
    text "module"
    ^^ mdoc
    ^^ text (" " ^ name.txt ^ " : ")
    ^^ module_type roots ~indent mty
  | Module_alias (name, target) ->
    text "module"
    ^^ mdoc
    ^^ text (" " ^ name.txt ^ " = ")
    ^^ decl_path roots target
  | Implicit_module { name; type_params; implicit_params; mty; fallback } ->
    (match implicit_params with
     | [] ->
       text "implicit module"
       ^^ mdoc
       ^^ text (" " ^ name.txt)
       ^^ implicit_type_params type_params
       ^^ text " : "
       ^^ module_type roots ~indent mty
     | _ :: _ ->
       group
         (text "implicit module"
          ^^ mdoc
          ^^ text (" " ^ name.txt)
          ^^ implicit_type_params type_params
          ^^ nest
               2
               (concat
                  (List.map implicit_params ~f:(fun p ->
                     line ^^ implicit_param_doc roots ~indent p))
                ^^ line
                ^^ text ": "
                ^^ module_type roots ~indent mty)))
    ^^ text (if fallback then " [@@implicit.fallback]" else "")
  | Module_type (name, mty) ->
    text "module type"
    ^^ mdoc
    ^^ text (" " ^ name.txt ^ " = ")
    ^^ module_type roots ~indent mty
  | Include mty ->
    text "include" ^^ mdoc ^^ text " " ^^ module_type roots ~indent mty
  | Include_splice e -> text "include" ^^ mdoc ^^ text " " ^^ spliced roots e
  | Apply (m, inner) ->
    let next_macro = mdoc ^^ text "%apply" ^^ macro_suffix roots m in
    sig_item_with_macro roots ~indent ~macro_doc:(Some next_macro) inner
  | Include_apply (m, items) ->
    text "include"
    ^^ mdoc
    ^^ text "%apply"
    ^^ macro_suffix roots m
    ^^ text " ("
    ^^ sig_doc roots ~indent items
    ^^ text ")"
  | Default_apply m ->
    let doc = text "default %apply" ^^ macro_suffix roots m in
    (match macro_doc with
     | None -> doc
     | Some outer -> text "(* " ^^ outer ^^ text " *) " ^^ doc)
  | Apply_rest m ->
    let doc = text "%%apply" ^^ macro_suffix roots m in
    (match macro_doc with
     | None -> doc
     | Some outer -> text "(* " ^^ outer ^^ text " *) " ^^ doc)

and splice_toplevel roots ~indent ~mdoc ~keyword ~prefix e expansion =
  match (expansion : _ Located.t option) with
  | None -> text keyword ^^ mdoc ^^ text prefix ^^ spliced roots e
  | Some { txt = toplevels'; loc = _ } ->
    text (keyword ^ "%inline")
    ^^ mdoc
    ^^ text prefix
    ^^ spliced roots e
    ^^ nest
         2
         (match toplevels' with
          | [] -> empty
          | _ -> hardline ^^ toplevels roots ~indent:(indent + 2) toplevels')
    ^^ hardline
    ^^ text "end%inline"

and toplevels (roots : Env.t) ~indent ts =
  let one_line doc = fits_flat ~width:(roots.width - indent) doc in
  let docs =
    List.map ts ~f:(fun (t : Toplevel.t) ->
      let doc = toplevel roots ~indent t in
      (Kind.of_toplevel t, one_line doc, t.loc), doc)
  in
  match docs with
  | [] -> empty
  | (_, first) :: _ ->
    List.fold
      (List.zip_exn (List.drop_last_exn docs) (List.tl_exn docs))
      ~init:first
      ~f:
        (fun
          acc
          ( ((prev_kind, prev_one_line, prev_loc), _)
          , ((kind, one_line, loc), doc) )
        ->
        let compact =
          prev_one_line
          && one_line
          && Kind.equal prev_kind kind
          && (not (Kind.equal prev_kind Other))
          && not (roots.blank_between prev_loc loc)
        in
        acc ^^ hardline ^^ (if compact then empty else hardline) ^^ doc)
;;

let env ?width ?root_modules () = Env.create ?width ?root_modules ()

let type_expr ?width ?root_modules t =
  render ?width (type_expr_doc (env ?width ?root_modules ()) t)
;;

let pattern ?width ?root_modules p =
  render ?width (pattern_doc (env ?width ?root_modules ()) p)
;;

let expr ?width ?root_modules e =
  render ?width (expr_doc (env ?width ?root_modules ()) e)
;;

let toplevel ?(width = 80) ?root_modules t =
  render ~width (toplevel (env ~width ?root_modules ()) ~indent:0 t)
;;

let sig_item ?(width = 80) ?root_modules item =
  render ~width (sig_item (env ~width ?root_modules ()) ~indent:0 item)
;;

let program_doc ~width ~blank_between ts =
  toplevels { (env ~width ()) with blank_between } ~indent:0 ts
;;

let toplevels ?(width = 80) ~indent ts =
  match ts with
  | [] -> ""
  | ts ->
    render
      ~width
      (text (String.make indent ' ')
       ^^ nest indent (toplevels (env ~width ()) ~indent ts))
;;

let program ?(width = 80) ts =
  match ts with
  | [] -> ""
  | ts ->
    render
      ~width
      (program_doc ~width ~blank_between:(fun _ _ -> false) ts ^^ hardline)
;;
