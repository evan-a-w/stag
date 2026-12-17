open! Import
open Syntax

module Error = struct
  type t =
    | Lex of Lexer.Error.t
    | Syntax of
        { loc : Loc.t
        ; message : string
        }
  [@@deriving sexp_of]

  let loc = function
    | Lex error -> error.loc
    | Syntax { loc; _ } -> loc
  ;;

  let message = function
    | Lex error -> Lexer.Error.message error
    | Syntax { message; loc = _ } -> message
  ;;

  let to_string = function
    | Lex error -> Lexer.Error.to_string error
    | Syntax { loc; message } -> sprintf "%s: %s" (Loc.to_string loc) message
  ;;
end

exception Syntax_error of Loc.t * string

type t =
  { tokens : Lexer.Located.t array
  ; comments : Comment.t array
  ; mutable pos : int
  ; mutable bare_tuple_end : int
  (** The [pos] after the last [)] whose contents were a tuple without
      parentheses of its own, as in [(a, b)] but not [((a, b))]. *)
  ; errors : Error.t Queue.t option
  (** Where to record errors, to keep parsing toplevels after them, if any. *)
  ; mutable salvage : (Expr.t -> Toplevel.desc) option
  (** What of the toplevel being parsed parsed, given an [Expr.Error] for the
      rest. *)
  ; lex_errors : int array
  (** The offsets of the lexemes skipped by lexer errors, in order, if
      recovering. *)
  ; mutable limit : int
  (** When recovering, the index of the next token that ends the toplevel being
      parsed (it appears as [Eof]), else that of [Eof]. *)
  ; mutable col : int (** That of the toplevel being parsed, if recovering. *)
  ; steps : int ref (** How many times a token was looked at. *)
  ; spliced_expr : t -> Expr.t
  (** Types hold splices of expressions, and expressions struct quotes of
      declarations, which are parsed after them. *)
  ; struct_toplevels : t -> Toplevel.t list
  ; module_type : t -> Module_type.t
  ; module_expr : t -> Module_expr.t
  }

let peek_at t n =
  incr t.steps;
  let i = t.pos + n in
  t.tokens.(if i >= t.limit then Array.length t.tokens - 1 else i).token
;;

let peek t = peek_at t 0
let loc t = t.tokens.(t.pos).loc

let loc_at t n =
  let i = t.pos + n in
  t.tokens.(if i >= t.limit then Array.length t.tokens - 1 else i).loc
;;

let prev_loc t = t.tokens.(t.pos - 1).loc
let is t token = Token.equal (peek t) token

let advance t =
  match peek t with
  | Eof -> ()
  | _ -> t.pos <- t.pos + 1
;;

let attribute_ahead_with t (ats : Token.t list) =
  is t Lbracket
  && List.for_alli ats ~f:(fun i at -> Token.equal (peek_at t (i + 1)) at)
;;

let expr_attribute_ahead t = attribute_ahead_with t [ At ]

let item_attribute_ahead t =
  attribute_ahead_with t [ At_at ] && not (attribute_ahead_with t [ At_at; At ])
;;

let floating_attribute_ahead t = attribute_ahead_with t [ At_at; At ]

let any_attribute_ahead t =
  attribute_ahead_with t [ At ] || attribute_ahead_with t [ At_at ]
;;

let located ~loc txt = { Located.txt; loc }

(** Located from [start] to the last token consumed. *)
let since t start txt = located ~loc:(Loc.merge start (prev_loc t)) txt

let describe : Token.t -> string = function
  | Eof -> "end of file"
  | Label label -> sprintf "the label `%s" label
  | token -> sprintf "`%s`" (Token.to_string token)
;;

let fail loc message = raise (Syntax_error (loc, message))

(* The token at [pos], even past [limit]. *)
let found t = t.tokens.(t.pos).token

let expected t what =
  match found t with
  | At_at ->
    fail
      (loc t)
      "a modality (`@@`) is only written on a type argument, as in `ptr[t @@ \
       external]`"
  | token ->
    fail (loc t) (sprintf "expected %s, found %s" what (describe token))
;;

let expect t token =
  if is t token then advance t else expected t (describe token)
;;

(** Expects [close], matching the [opener] at [open_loc]. *)
let close t token ~opener ~open_loc =
  if is t token
  then advance t
  else
    fail
      (loc t)
      (sprintf
         "expected %s to close this %s (opened at %d:%d), found %s"
         (describe token)
         (describe opener)
         open_loc.Loc.start.#line
         open_loc.start.#col
         (describe (found t)))
;;

(** Expects [token], which goes with the [opener] at [open_loc]. *)
let expect_for t token ~opener ~open_loc =
  if is t token
  then advance t
  else
    fail
      (loc t)
      (sprintf
         "expected %s for the %s at %d:%d, found %s"
         (describe token)
         (describe opener)
         open_loc.Loc.start.#line
         open_loc.start.#col
         (describe (found t)))
;;

(** Parses [opener items close], with [item]s separated by [sep] and an optional
    trailing [sep]. *)
let delimited t ~opener ~close:closer ~sep ~item =
  let open_loc = loc t in
  expect t opener;
  let rec loop acc =
    if is t closer
    then List.rev acc
    else (
      let acc = item t :: acc in
      if is t sep
      then (
        advance t;
        loop acc)
      else List.rev acc)
  in
  let items = loop [] in
  close t closer ~opener ~open_loc;
  items
;;

(** [[a; b]], with an optional trailing [;]: the items, each with the [[] or
    [;] before it, and the [\]], or the whole [[]] if there are none. *)
let list_items t ~item =
  let open_loc = loc t in
  expect t Lbracket;
  let rec loop before acc =
    if is t Rbracket
    then List.rev acc
    else (
      let acc = (before, item t) :: acc in
      if is t Semi
      then (
        let semi = loc t in
        advance t;
        loop semi acc)
      else List.rev acc)
  in
  let items = loop open_loc [] in
  let close_loc = loc t in
  close t Rbracket ~opener:Lbracket ~open_loc;
  items, if List.is_empty items then Loc.merge open_loc close_loc else close_loc
;;

let lident t ~what =
  match peek t with
  | Lident name ->
    let loc = loc t in
    advance t;
    located ~loc name
  | _ -> expected t what
;;

(* Type names also allow [yield], so module types like [Coroutine] can declare
   an associated [type yield] and refer to [C.yield] / [with type yield = ...]. *)
let type_lident t ~what =
  match peek t with
  | Lident name ->
    let loc = loc t in
    advance t;
    located ~loc name
  | Yield ->
    let loc = loc t in
    advance t;
    located ~loc "yield"
  | _ -> expected t what
;;

let uident t ~what =
  match peek t with
  | Uident name ->
    let loc = loc t in
    advance t;
    located ~loc name
  | _ -> expected t what
;;

let label t ~what =
  match peek t with
  | Label name ->
    let loc = loc t in
    advance t;
    located ~loc name
  | _ -> expected t what
;;

let tyvar t =
  match peek t with
  | Tyvar name ->
    let loc = loc t in
    advance t;
    located ~loc name
  | Weak_tyvar name ->
    fail
      (loc t)
      (sprintf
         "weak type variables like `'_%s` cannot be written, they are only \
          printed"
         name)
  | _ -> expected t "a type variable like `'a`"
;;

(** A path [M.N.x] or [M.N.C], or a root path [.M.N.x], and whether its last
    name is capitalized. With [applications], its modules may apply functors to
    module paths: [F(A).M.x]; with [`Not_last], but not its last, whose
    arguments are left to parse. *)
let rec path ?(applications = `No) ?(allow_yield = false) t ~what =
  let start = loc t in
  let root = is t Root in
  if root then advance t;
  let is_seg : Token.t -> bool = function
    | Uident _ | Lident _ -> true
    | Yield -> allow_yield
    | _ -> false
  in
  let rec args acc =
    match peek t, peek_at t 1 with
    | Lparen, (Uident _ | Root) ->
      let open_loc = loc t in
      advance t;
      let arg, capitalized =
        path
          ~applications:
            (match applications with
             | `No -> `No
             | `Yes | `Not_last -> `Yes)
          t
          ~what:"a module"
      in
      if not capitalized then expected t "a module";
      close t Rparen ~opener:Lparen ~open_loc;
      args ((arg : Decl_path.t Located.t).txt :: acc)
    | _ -> List.rev acc
  in
  let rec go acc =
    match peek t, peek_at t 1, peek_at t 2 with
    | Uident name, Lparen, (Uident _ | Root)
      when not ([%equal: [ `No | `Not_last | `Yes ]] applications `No) ->
      let before = t.pos in
      advance t;
      let segment = Path.Segment.Apply (name, args []) in
      (match peek t, peek_at t 1, applications with
       | Dot, next, _ when is_seg next ->
         advance t;
         go (segment :: acc)
       | _, _, `Not_last ->
         t.pos <- before + 1;
         List.rev (Path.Segment.Name name :: acc), true
       | _, _, (`Yes | `No) -> List.rev (segment :: acc), true)
    | Uident name, Dot, next when is_seg next ->
      advance t;
      advance t;
      go (Path.Segment.Name name :: acc)
    | Uident name, _, _ ->
      advance t;
      List.rev (Path.Segment.Name name :: acc), true
    | Lident name, _, _ ->
      advance t;
      List.rev (Path.Segment.Name name :: acc), false
    | Yield, _, _ when allow_yield ->
      advance t;
      List.rev (Path.Segment.Name "yield" :: acc), false
    | _ -> expected t what
  in
  let segments, capitalized = go [] in
  let path = Path.of_segments_exn segments in
  ( since t start (if root then Decl_path.Root path else Decl_path.Path path)
  , capitalized )
;;

let lowercase_path ?applications ?allow_yield t ~what =
  match path ?applications ?allow_yield t ~what with
  | path, false -> path
  | _, true ->
    t.pos <- t.pos - 1;
    expected t what
;;

let uppercase_path ?applications t ~what =
  match path ?applications t ~what with
  | path, true -> path
  | _, false ->
    t.pos <- t.pos - 1;
    expected t what
;;

(* Types *)

let starts_type : Token.t -> bool = function
  | Underscore
  | Tyvar _
  | Weak_tyvar _
  | Lident _
  | Uident _
  | Root
  | Yield
  | Lparen
  | Lbrace
  | Lbracket
  | Lbracket_bar
  | Less
  | Splice -> true
  | _ -> false
;;

(* [external name :], declaring an external rather than the [external] mode: no
   mode is followed by [name :]. *)
let starts_external t =
  match peek t, peek_at t 1, peek_at t 2 with
  | External, Lident _, Colon -> true
  | _ -> false
;;

let starts_default_directive t =
  match peek t, peek_at t 1 with
  | Lident "default", (At_at | Percent_apply) -> true
  | _ -> false
;;

(** Atoms of a mode, at most one of each axis, up to what isn't one. *)
let mode_atoms t =
  let rec loop acc =
    match peek t with
    | Lident ("and" | "where" | "under" | "as") when not (List.is_empty acc) ->
      List.rev acc
    | _ when starts_default_directive t -> List.rev acc
    | External when (not (List.is_empty acc)) && starts_external t ->
      List.rev acc
    | (Lident _ | External) as token ->
      let name = Token.to_string token in
      (match Mode_expr.Atom.of_string name with
       | None ->
         fail
           (loc t)
           (sprintf
              "unknown mode `%s`, expected one of %s"
              name
              (String.concat
                 ~sep:", "
                 (List.map Mode_expr.Atom.all ~f:(fun atom ->
                    "`" ^ Mode_expr.Atom.to_string atom ^ "`"))))
       | Some atom ->
         (match
            List.find acc ~f:(fun other ->
              Mode_expr.Axis.equal
                (Mode_expr.Atom.axis other)
                (Mode_expr.Atom.axis atom))
          with
          | Some other ->
            fail
              (loc t)
              (sprintf
                 "`%s` and `%s` are both %s modes"
                 (Mode_expr.Atom.to_string other)
                 name
                 (Mode_expr.Axis.to_string (Mode_expr.Atom.axis atom)))
          | None ->
            advance t;
            loop (atom :: acc)))
    | _ -> List.rev acc
  in
  loop []
;;

(* [<=] or [>=], each two tokens, as the bound of the atoms after it. *)
let bound_start t : (Mode_expr.Atom.t list -> Mode_expr.Bound.t) option =
  match peek t, peek_at t 1 with
  | Less, Equal -> Some (fun atoms -> At_most atoms)
  | Greater, Equal -> Some (fun atoms -> At_least atoms)
  | _ -> None
;;

(** [@ 'm], [@ local portable] or [@ local 'm], after the [@]; or
    [@ exclave(m)], or bounds, [@ (m <= global >= gc)]. *)
let rec mode_expr t : Mode_expr.t =
  let start = loc t in
  let starts_var t =
    match peek t with
    | Underscore | Tyvar _ | Weak_tyvar _ -> true
    | _ -> false
  in
  let var t : Mode_expr.Var_name.t =
    match peek t with
    | Underscore ->
      advance t;
      Anonymous
    | _ -> Named (tyvar t).txt
  in
  (* A mode after the variable would be an axis it already gives. *)
  let no_atom_after ?locality t ~var =
    let atom_after name =
      match Mode_expr.Atom.of_string name with
      | Some atom ->
        fail
          (loc t)
          (match Mode_expr.Atom.axis atom, locality with
           | Locality, Some _ -> "a mode has at most one locality"
           | Locality, None ->
             sprintf
               "a locality comes before the mode variable, as in `%s %s`"
               name
               (Mode_expr.Var_name.to_string var)
           | (Stage | Provenance | Access | Ownership), _ ->
             sprintf
               "the mode variable `%s` already gives the %s"
               (Mode_expr.Var_name.to_string var)
               (Mode_expr.Axis.to_string (Mode_expr.Atom.axis atom)))
      | None -> ()
    in
    match peek t with
    | Lident name
      when not
             (List.mem
                [ "and"; "where"; "under"; "as" ]
                name
                ~equal:String.equal) -> atom_after name
    | External when not (starts_external t) ->
      atom_after (Token.to_string External)
    | Tyvar _ | Weak_tyvar _ | Underscore ->
      fail (loc t) "a mode has at most one mode variable"
    | _ -> ()
  in
  let var_bounds t : Mode_expr.Var_bound.t list =
    let open_loc = loc t in
    advance t;
    if is t Rbracket
    then
      fail
        (loc t)
        "inline mode bounds `[...]` must contain at least one bound, as in \
         `'m[<= global]` or `'m[>= portable]`";
    let named_var t : Mode_expr.Var_name.t =
      match peek t with
      | Underscore ->
        fail
          (loc t)
          "cannot use `_` as an inline mode bound target: name the mode \
           variable, like `'m`"
      | _ -> Named (tyvar t).txt
    in
    let parse_one t : Mode_expr.Var_bound.t =
      let dir =
        match peek t, peek_at t 1 with
        | Less, Equal ->
          advance t;
          advance t;
          `At_most
        | Greater, Equal ->
          advance t;
          advance t;
          `At_least
        | _ -> expected t "`<=` or `>=`"
      in
      let target : Mode_expr.Var_bound.Target.t =
        match peek t, peek_at t 1 with
        | Lident name, Lparen
          when Option.is_some (Mode_expr.Axis.of_string name) ->
          let axis = Option.value_exn (Mode_expr.Axis.of_string name) in
          advance t;
          let lparen_loc = loc t in
          advance t;
          if is t Rparen then expected t "a mode variable like `'m`";
          let first = named_var t in
          let rec more acc =
            if is t Comma
            then (
              advance t;
              more (named_var t :: acc))
            else List.rev acc
          in
          let vars = first :: more [] in
          close t Rparen ~opener:Lparen ~open_loc:lparen_loc;
          (match dir, vars with
           | `At_most, _ :: _ :: _ ->
             fail
               lparen_loc
               (sprintf
                  "a projected join `%s(...)` can only be used with `>=`, not \
                   `<=`"
                  (Mode_expr.Axis.to_string axis))
           | _ -> Axis (axis, vars))
        | (Tyvar _ | Weak_tyvar _), _ -> Var (named_var t)
        | Underscore, _ ->
          fail
            (loc t)
            "cannot use `_` as an inline mode bound target: name the mode \
             variable, like `<= 'm`"
        | (Lident _ | External), _ ->
          let atoms = mode_atoms t in
          if List.is_empty atoms
          then
            expected
              t
              "a mode like `global`, a mode variable like `'m`, or an axis \
               like `stage('m)`";
          Atoms atoms
        | _ ->
          expected
            t
            "a mode like `global`, a mode variable like `'m`, or an axis like \
             `stage('m)`"
      in
      match dir with
      | `At_most -> At_most target
      | `At_least -> At_least target
    in
    let rec loop acc =
      let bound = parse_one t in
      let acc = bound :: acc in
      if is t Comma
      then (
        advance t;
        loop acc)
      else if Option.is_some (bound_start t)
      then
        fail
          (loc t)
          "inline mode bounds are separated by `,`, as in `'m[<= global, >= \
           portable]`"
      else (
        close t Rbracket ~opener:Lbracket ~open_loc;
        List.rev acc)
    in
    loop []
  in
  match peek t with
  | Underscore | Tyvar _ | Weak_tyvar _ ->
    let var = var t in
    let mode =
      if is t Lbracket && not (any_attribute_ahead t)
      then since t start (Mode_expr.Var_bounded (var, var_bounds t))
      else since t start (Mode_expr.Var var)
    in
    no_atom_after t ~var;
    mode
  | Lident "meet" when Token.equal (peek_at t 1) Lparen ->
    advance t;
    let open_loc = loc t in
    advance t;
    let a = var t in
    if not (is t Comma) then expected t "`,`";
    advance t;
    let b = var t in
    close t Rparen ~opener:Lparen ~open_loc;
    since t start (Mode_expr.Meet_vars (a, b))
  | Lident "exclave" when Token.equal (peek_at t 1) Lparen ->
    advance t;
    let open_loc = loc t in
    advance t;
    let inner = mode_expr t in
    close t Rparen ~opener:Lparen ~open_loc;
    since t start (Mode_expr.Exclave inner)
  | Lparen ->
    let open_loc = loc t in
    advance t;
    let base = bounds_base t in
    let bounds = mode_bounds t in
    if List.is_empty bounds then expected t "`<=` or `>=`";
    close t Rparen ~opener:Lparen ~open_loc;
    since t start (Mode_expr.Bounded (base, bounds))
  | Lident _ | External ->
    let atoms = mode_atoms t in
    if not (starts_var t)
    then since t start (Mode_expr.Atoms atoms)
    else (
      match atoms with
      | [ atom ] when Mode_expr.Axis.equal (Mode_expr.Atom.axis atom) Locality
        ->
        let var = var t in
        if is t Lbracket && not (any_attribute_ahead t)
        then
          fail
            (loc t)
            "inline mode bounds `[...]` cannot be attached to a \
             locality-qualified mode variable like `local 'm[...]`: write \
             `'m[...]` on a bare mode variable or use a `with` clause";
        let mode = since t start (Mode_expr.Var_at (atom, var)) in
        no_atom_after t ~locality:atom ~var;
        mode
      | _ ->
        fail
          (loc t)
          "only a locality may be written with a mode variable, as in `local \
           'm`: the variable gives the stage and provenance")
  | _ -> expected t "a mode like `local`, or a mode variable like `'m`"

(* After a bracket: the mode the bounds after it apply to, unless they start. *)
and bounds_base t =
  match bound_start t with
  | Some _ -> None
  | None -> Some (mode_expr t)

(* [<= global >= gc], possibly none. *)
and mode_bounds t =
  let rec loop acc =
    match bound_start t with
    | None -> List.rev acc
    | Some bound ->
      advance t;
      advance t;
      let atoms = mode_atoms t in
      if List.is_empty atoms then expected t "a mode like `global`";
      loop (bound atoms :: acc)
  in
  loop []
;;

(** A curried arrow's [@(m)], after the [@]: its brackets are the bounds' too,
    as in [@('m <= global)], [@(<= global)] or [@(exclave('m) >= gc)]. *)
let curried_mode t : Mode_expr.t =
  let start = loc t in
  let open_loc = loc t in
  expect t Lparen;
  let base = bounds_base t in
  let bounds = mode_bounds t in
  close t Rparen ~opener:Lparen ~open_loc;
  match base, bounds with
  | Some base, [] -> base
  | base, bounds -> since t start (Mode_expr.Bounded (base, bounds))
;;

(** A side of a constraint: a mode, or a term of a variable on one axis:
    [axis('m)], or a function of a term, [meet(t, atom)], [meet(t1, ..., tn)],
    [release(t)], [static_if_const(t)] or [const_if_static(t)]. *)
let rec constraint_term t : Mode_expr.Term.t =
  match peek t, peek_at t 1 with
  | Lident name, Lparen ->
    let call ~f =
      advance t;
      let open_loc = loc t in
      advance t;
      let term = f () in
      close t Rparen ~opener:Lparen ~open_loc;
      term
    in
    (match name, Mode_expr.Axis.of_string name with
     | _, Some axis ->
       call ~f:(fun () ->
         let first = mode_expr t in
         if is t Comma
         then (
           let rec more acc =
             if is t Comma
             then (
               advance t;
               more (mode_expr t :: acc))
             else List.rev acc
           in
           Mode_expr.Term.Axis_join (axis, first :: more []))
         else Mode_expr.Term.Axis (axis, first))
     | "meet", None ->
       call ~f:(fun () ->
         let term = constraint_term t in
         if not (is t Comma) then expected t "`,`";
         advance t;
         match peek t, peek_at t 1 with
         | ((Lident _ | External) as token), next
           when not (Token.equal next Lparen) ->
           (match Mode_expr.Atom.of_string (Token.to_string token) with
            | Some atom ->
              advance t;
              Mode_expr.Term.Meet (term, atom)
            | None -> expected t "a mode like `gc`, or a mode variable")
         | _ ->
           let rec more term =
             if is t Comma
             then (
               advance t;
               more (Mode_expr.Term.Meet_terms (term, constraint_term t)))
             else term
           in
           more (Mode_expr.Term.Meet_terms (term, constraint_term t)))
     | "release", None ->
       call ~f:(fun () -> Mode_expr.Term.Release (constraint_term t))
     | "static_if_const", None ->
       call ~f:(fun () -> Mode_expr.Term.Static_if_const (constraint_term t))
     | "const_if_static", None ->
       call ~f:(fun () -> Mode_expr.Term.Const_if_static (constraint_term t))
     | _ -> Mode (mode_expr t))
  | _ -> Mode (mode_expr t)
;;

(** ['a] or [..'r], of a kind. *)
let layout_var t : Mode_expr.Layout_var.t =
  match peek t with
  | Dotdot ->
    advance t;
    Row (tyvar t).txt
  | Tyvar _ -> Ty (tyvar t).txt
  | _ -> expected t "a type variable like `'a`"
;;

(** [?'p], after a row entry's label. *)
let optional_presence t =
  if is t Question
  then (
    advance t;
    Some (tyvar t))
  else None
;;

let layout_constraint t (var : Mode_expr.Layout_var.t) : Mode_expr.Constraint.t =
  match peek t with
  | Lident "pointer_free" ->
    advance t;
    Pointer_free var
  | Lident "unsized" ->
    advance t;
    Unsized var
  | Uident _ | Root ->
    (match var with
     | Row row ->
       let sig_path = uppercase_path ~applications:`Yes t ~what:"a signature" in
       Row_implicit { row; sig_path }
     | Ty name ->
       fail
         (loc t)
         (sprintf
            "implicit signature bounds only apply to row variables like `..'%s \
             : Copy`, not type variables `'%s`; use an implicit module \
             parameter `{M : S}` instead"
            name
            name))
  | _ ->
    expected
      t
      (match var with
       | Row _ -> "`pointer_free`, `unsized`, or a signature like `Copy`"
       | Ty _ -> "`pointer_free` or `unsized`")
;;

(** [with 'm <= 'n and ...], after the [with]. *)
let mode_constraints t =
  let rec loop acc =
    let start = loc t in
    let constraint_ : Mode_expr.Constraint.t =
      match peek t, peek_at t 1 with
      | Tyvar _, Colon | Dotdot, Tyvar _ ->
        let var = layout_var t in
        if not (is t Colon) then expected t "`:`";
        advance t;
        layout_constraint t var
      | _ ->
        let lower = constraint_term t in
        if not (is t Less && Token.equal (peek_at t 1) Equal)
        then expected t "`<=`";
        advance t;
        advance t;
        let upper = constraint_term t in
        Submode { lower; upper }
    in
    (match Mode_expr.Constraint.check constraint_ with
     | Ok () -> ()
     | Error message -> fail (Loc.merge start (prev_loc t)) message);
    let acc = constraint_ :: acc in
    match peek t with
    | Lident "and" ->
      advance t;
      loop acc
    | _ -> List.rev acc
  in
  loop []
;;

(** [{M : S}]: an implicit module parameter. *)
let implicit_param t : Implicit_param.t =
  let open_loc = loc t in
  expect t Lbrace;
  let name = uident t ~what:"an implicit module parameter's name" in
  expect t Colon;
  let mty = t.module_type t in
  close t Rbrace ~opener:Lbrace ~open_loc;
  name, mty
;;

(** Zero or more leading [{M : S}] implicit module parameters. *)
let implicit_params t : Implicit_param.t list =
  let rec loop acc =
    match peek t, peek_at t 1 with
    | Lbrace, Uident _ -> loop (implicit_param t :: acc)
    | _ -> List.rev acc
  in
  loop []
;;

let misplaced_mode =
  "a mode is only written on a function type's argument or result, as in `t @ \
   local -> u`, or on an annotation, as in `(x : t @ local)`"
;;

(* At [=] followed by
   [[]: whether a coroutine yield bracket [=[y]=>] follows. Checks that the matching []]
   is followed by [=>], and that what starts inside [[...]] can start a type
   (not a polymorphic variant tag like [`A], so [where 'a = [`A | `B] => int]
   still parses as an equality with an unboxed arrow on the right). If [=],
   [[], []], and [=>] are glued as [=[]=>], return true so we report a clear
   coroutine error without hijacking [where 'a =[] => int]. *)
let coroutine_bracket_ahead t =
  if not (is t Equal && Token.equal (peek_at t 1) Lbracket)
  then false
  else (
    let glued_empty_coroutine =
      (loc_at t 0).stop.#offset = (loc_at t 1).start.#offset
      && Token.equal (peek_at t 2) Rbracket
      && Token.equal (peek_at t 3) Fat_arrow
      && (loc_at t 2).stop.#offset = (loc_at t 3).start.#offset
    in
    if glued_empty_coroutine
    then true
    else if not (starts_type (peek_at t 2))
    then false
    else (
      let rec scan i ~depth =
        match peek_at t i with
        | Eof -> false
        | Lbracket | Lbracket_bar | Expect_open | Generated_open | Dot_lbracket
          -> scan (i + 1) ~depth:(depth + 1)
        | Rbracket ->
          if depth = 1
          then Token.equal (peek_at t (i + 1)) Fat_arrow
          else scan (i + 1) ~depth:(depth - 1)
        | Bar_rbracket ->
          if depth = 1 then false else scan (i + 1) ~depth:(depth - 1)
        | _ -> scan (i + 1) ~depth
      in
      scan 2 ~depth:1))
;;

(* A type that is not [t @ m]. *)
let rec type_expr t : Type_expr.t =
  let ty = moded_type_expr t in
  match ty.txt with
  | Moded (_, mode) -> fail mode.loc misplaced_mode
  | _ -> ty

(* A type, or [t @ m] that is an annotation's type and mode. *)
and moded_type_expr t : Type_expr.t =
  match peek t, peek_at t 1 with
  | Lbrace, Uident _ ->
    let start = loc t in
    let name, mty = implicit_param t in
    expect t Arrow;
    let codomain = moded_type_expr t in
    located
      ~loc:(Loc.merge start codomain.loc)
      (Type_expr.Implicit_arrow (name, mty, codomain))
  | _ ->
    let domain = arrow_operand t in
    if is t Arrow
    then (
      advance t;
      if is t At
      then (
        advance t;
        let mode = curried_mode t in
        let codomain = moded_type_expr t in
        located
          ~loc:(Loc.merge domain.loc codomain.loc)
          (Type_expr.Curried_arrow (domain, mode, codomain)))
      else (
        let codomain = moded_type_expr t in
        located
          ~loc:(Loc.merge domain.loc codomain.loc)
          (Type_expr.Arrow (domain, codomain))))
    else if is t Fat_arrow
    then (
      advance t;
      let ret = moded_type_expr t in
      located
        ~loc:(Loc.merge domain.loc ret.loc)
        (Type_expr.Unboxed_arrow { arg = domain; ret; frame = None }))
    else if coroutine_bracket_ahead t
    then (
      advance t;
      let open_loc = loc t in
      advance t;
      if is t Rbracket
      then fail (loc t) "expected a yield type inside `=[...]=>`";
      let yield = moded_type_expr t in
      close t Rbracket ~opener:Lbracket ~open_loc;
      expect t Fat_arrow;
      let ret = moded_type_expr t in
      located
        ~loc:(Loc.merge domain.loc ret.loc)
        (Type_expr.Coroutine { arg = domain; yield; ret; frame = None }))
    else domain

and arrow_operand t : Type_expr.t =
  let ty = type_tuple t in
  if is t At
  then (
    advance t;
    let mode = mode_expr t in
    if is t At
    then
      fail
        (loc t)
        "a type has one mode: write its modes together, as in `t @ local \
         portable`";
    located ~loc:(Loc.merge ty.loc mode.loc) (Type_expr.Moded (ty, mode)))
  else ty

and type_tuple t : Type_expr.t =
  let first = type_app t in
  if is t Star
  then (
    let rec loop acc =
      if is t Star
      then (
        advance t;
        loop (type_app t :: acc))
      else List.rev acc
    in
    let tys = loop [ first ] in
    located
      ~loc:(Loc.merge first.loc (List.last_exn tys).loc)
      (Type_expr.Tuple tys))
  else first

and type_app t : Type_expr.t =
  let ty = type_atom t in
  let ty =
    if is t Lbracket && not (any_attribute_ahead t)
    then (
      match ty.txt with
      | Con (path, []) ->
        let args =
          delimited t ~opener:Lbracket ~close:Rbracket ~sep:Comma ~item:type_arg
        in
        if List.is_empty args
        then fail (prev_loc t) "expected a type argument, found `]`";
        if is t Lbracket && not (any_attribute_ahead t)
        then fail (loc t) "type arguments are written once";
        since t ty.loc (Type_expr.Con (path, args))
      | Coroutine { frame = Some _; _ } | Unboxed_arrow { frame = Some _; _ } ->
        fail (loc t) "coroutine frame is written once"
      | _ ->
        fail (loc t) "only type constructors like `list` take type arguments")
    else ty
  in
  (match peek t with
   | Lident ("where" | "as") -> ()
   | _ when starts_default_directive t -> ()
   | Lident _ | Uident _ ->
     fail
       (loc t)
       "type arguments are written after the name, in brackets: `list[int]`"
   | _ -> ());
  ty

and type_arg t : Type_expr.arg =
  let is_atom : Token.t -> bool = function
    | Lident name -> Option.is_some (Mode_expr.Atom.of_string name)
    | External -> true
    | _ -> false
  in
  match peek t with
  (* A row argument may be a code context's, so its entries may have modes.
     [{M : S} -> ...] starts with [{ Uident], which is never a row. *)
  | Lbrace
    when match peek_at t 1 with
         | Uident _ -> false
         | _ -> true -> Row (record_row ~allow_modes:true t)
  | first when is_atom first && is_atom (peek_at t 1) -> Mode (mode_expr t)
  (* A keyword, so never a type. *)
  | External -> Mode (mode_expr t)
  (* An anonymous mode with bounds: [_] alone is a type, a mode if its parameter
     is (as a variable is). *)
  | Underscore when Token.equal (peek_at t 1) Lbracket -> Mode (mode_expr t)
  | (Tyvar _ | Weak_tyvar _)
    when Token.equal (peek_at t 1) Lbracket
         && not (Token.equal (peek_at t 2) At || Token.equal (peek_at t 2) At_at)
    -> Mode (mode_expr t)
  | _ ->
    let ty = type_expr t in
    if is t At_at
    then (
      advance t;
      let mode = mode_expr t in
      Ty
        (located
           ~loc:(Loc.merge ty.loc mode.loc)
           (Type_expr.Modality (ty, mode))))
    else Ty ty

and record_row ?(allow_modes = false) t =
  row
    t
    ~allow_modes
    ~entry_label:(fun t ->
      match peek t with
      | Lident name ->
        fail
          (loc t)
          (sprintf
             "polymorphic record labels are written with a backtick: `%s"
             name)
      | _ -> label t ~what:"a polymorphic record label like `x")
    ~what:"a polymorphic record label like `x"

and type_atom t : Type_expr.t =
  let start = loc t in
  match peek t with
  | Underscore ->
    advance t;
    since t start Type_expr.Wildcard
  | Tyvar _ | Weak_tyvar _ ->
    let var = tyvar t in
    located ~loc:var.loc (Var var.txt : Type_expr.desc)
  | Lident _ | Uident _ | Root | Yield ->
    let path =
      lowercase_path ~applications:`Yes ~allow_yield:true t ~what:"a type name"
    in
    located ~loc:path.loc (Type_expr.Con (path, []))
  | Lparen when Token.equal (peek_at t 1) Module ->
    advance t;
    advance t;
    let mty = t.module_type t in
    close t Rparen ~opener:Lparen ~open_loc:start;
    since t start (Type_expr.Package mty)
  | Lparen ->
    advance t;
    if is t Rparen
    then (
      advance t;
      since t start (Type_expr.Tuple []))
    else (
      let ty = type_expr t in
      let ty =
        if is t (Lident "as")
        then (
          advance t;
          let var = tyvar t in
          since t start (Type_expr.Recursive (ty, var)))
        else ty
      in
      close t Rparen ~opener:Lparen ~open_loc:start;
      let ty = since t start ty.txt in
      let attach_frame =
        match ty.txt with
        | Type_expr.Coroutine ({ frame = None; _ } as c) ->
          Some (fun frame -> Type_expr.Coroutine { c with frame = Some frame })
        | Unboxed_arrow ({ frame = None; _ } as u) ->
          Some
            (fun frame -> Type_expr.Unboxed_arrow { u with frame = Some frame })
        | _ -> None
      in
      match attach_frame with
      | Some with_frame when is t Lbracket && not (any_attribute_ahead t) ->
        let bracket_loc = loc t in
        advance t;
        let frame : Type_expr.Frame.t =
          if is t Rbracket
          then fail (loc t) "expected a frame type or `_`, found `]`"
          else if is t Underscore
          then (
            advance t;
            if is t Colon
            then (
              advance t;
              match peek t with
              | Uident name ->
                (match Frame_ability.of_string name with
                 | Some ability ->
                   advance t;
                   Wildcard ability
                 | None ->
                   fail
                     (loc t)
                     (sprintf
                        "a sealed frame allows `Copy` or `Free`, not `%s`"
                        name))
              | _ -> expected t "`Copy` or `Free`")
            else Wildcard Opaque)
          else Type (frame_type t)
        in
        close t Rbracket ~opener:Lbracket ~open_loc:bracket_loc;
        since t start (with_frame frame)
      | _ -> ty)
  | Lbrace ->
    let row = record_row t in
    since t start (Type_expr.Record row)
  | Lbracket | Lbracket_bar -> variant t
  | Less ->
    advance t;
    let inner = moded_type_expr t in
    close t Greater ~opener:Less ~open_loc:start;
    if not (is t Lbrace)
    then expected t "the code type's context, like `{..'r}`";
    let context = context_row t in
    since t start (Type_expr.Code { inner; context })
  | Splice ->
    advance t;
    let e = t.spliced_expr t in
    since t start (Type_expr.Splice e)
  | _ -> expected t "a type"

(** A coroutine frame type inside [(a =[y]=> r)[...]], allowing nominal
    uppercase frame identifiers like [Read_k] or [Incr.Read_k] in addition to
    ordinary type expressions like ['k] or [M.k['a]]. *)
and frame_type t : Type_expr.t =
  match peek t with
  | Uident _ | Root ->
    let saved = t.pos in
    let p, capitalized =
      path ~applications:`Not_last ~allow_yield:true t ~what:"a frame type"
    in
    if capitalized
    then (
      let ty = located ~loc:p.loc (Type_expr.Con (p, [])) in
      if is t Lbracket && not (any_attribute_ahead t)
      then (
        let args =
          delimited t ~opener:Lbracket ~close:Rbracket ~sep:Comma ~item:type_arg
        in
        if List.is_empty args
        then fail (prev_loc t) "expected a type argument, found `]`";
        since t ty.loc (Type_expr.Con (p, args)))
      else ty)
    else (
      t.pos <- saved;
      type_expr t)
  | _ -> type_expr t

(** A code type's context, [{x : t; ...; ..'r}]. *)
and context_row t =
  row
    t
    ~allow_modes:true
    ~entry_label:(fun t ->
      match peek t with
      | Label name ->
        fail
          (loc t)
          (sprintf
             "the variables of a code context are written without a backtick: \
              %s"
             name)
      | _ -> lident t ~what:"a variable name")
    ~what:"a variable name"

(** A zero width [Empty] row, before the current token. *)
and empty_row t : Type_expr.row =
  let loc = loc t in
  located ~loc:{ loc with stop = loc.start } Type_expr.Empty

and extend_row name ty (rest : Type_expr.row) : Type_expr.row =
  let last =
    match rest.txt with
    | Empty -> ty.Located.loc
    | Extend _ | Absent _ | Var _ -> rest.loc
  in
  located
    ~loc:(Loc.merge name.Located.loc last)
    (Type_expr.Extend (name, ty, rest))

(** [..'r], at [..]. *)
and row_tail t : Type_expr.row =
  let start = loc t in
  expect t Dotdot;
  let var = tyvar t in
  since t start (Type_expr.Var var)

(** [{l : t; ...; ..'r}], located with its braces. An entry's type may be
    [mut t] or [immut t], for a context: [immut] is a keyword only there, before
    a type. *)
and row t ~allow_modes ~entry_label ~what : Type_expr.row =
  let open_loc = loc t in
  expect t Lbrace;
  let entry_type ~allow_write =
    if not allow_modes
    then type_expr t
    else (
      let ty = moded_type_expr t in
      match peek t with
      | Larrow ->
        if not allow_write
        then
          fail
            (loc t)
            "an `immut` context entry is never assigned, so has no write mode \
             `<- ...`";
        advance t;
        let write = mode_expr t in
        located
          ~loc:(Loc.merge ty.loc write.loc)
          (Type_expr.Write_mode (ty, write))
      | _ -> ty)
  in
  let rec loop () : Type_expr.row =
    match peek t with
    | Rbrace -> empty_row t
    | Dotdot -> row_tail t
    | Minus ->
      let start = loc t in
      advance t;
      let name = entry_label t in
      let rest = rest () in
      since t start (Type_expr.Absent (name, rest))
    | Label _ | Lident _ ->
      let name = entry_label t in
      let presence_start = loc t in
      let presence = optional_presence t in
      expect t Colon;
      let ty =
        match peek t with
        | Mut when Token.equal (peek_at t 1) Question ->
          let start = loc t in
          advance t;
          advance t;
          let assigned = tyvar t in
          let ty = entry_type ~allow_write:true in
          since t start (Type_expr.Maybe_mut (assigned, ty))
        | Mut ->
          let start = loc t in
          advance t;
          let ty = entry_type ~allow_write:true in
          since t start (Type_expr.Mut ty)
        | Lident "immut" when starts_type (peek_at t 1) ->
          let start = loc t in
          advance t;
          let ty = entry_type ~allow_write:false in
          since t start (Type_expr.Immut ty)
        | _ -> entry_type ~allow_write:true
      in
      let ty =
        match presence with
        | None -> ty
        | Some presence ->
          since t presence_start (Type_expr.Maybe_present (presence, ty))
      in
      extend_row name ty (rest ())
    | _ -> expected t what
  and rest () =
    match peek t with
    | Semi ->
      advance t;
      loop ()
    | _ -> empty_row t
  in
  let row = loop () in
  close t Rbrace ~opener:Lbrace ~open_loc;
  since t open_loc row.txt

(** [[`A of t | `B; ..'r]]. *)
and variant t : Type_expr.t =
  let start = loc t in
  let leading_bar =
    match peek t with
    | Lbracket_bar ->
      advance t;
      true
    | Lbracket ->
      advance t;
      let bar = is t Bar in
      if bar then advance t;
      bar
    | _ ->
      expect t Lbracket;
      false
  in
  let tail () : Type_expr.row =
    match peek t with
    | Dotdot -> row_tail t
    | _ -> expected t "a row variable like `..'r` after `;`"
  in
  let rec entries ~first : Type_expr.row =
    match peek t with
    | Minus ->
      let start = loc t in
      advance t;
      let tag = label t ~what:"a polymorphic variant tag like `A" in
      let rest = rest () in
      since t start (Type_expr.Absent (tag, rest))
    | Label _ ->
      let tag = label t ~what:"" in
      let presence_start = loc t in
      let presence = optional_presence t in
      let ty =
        if is t Of
        then (
          advance t;
          type_expr t)
        else
          located
            ~loc:tag.loc
            (Type_expr.Con
               (located ~loc:tag.loc (Decl_path.Root (Path.name "unit")), []))
      in
      let ty =
        match presence with
        | None -> ty
        | Some presence ->
          since t presence_start (Type_expr.Maybe_present (presence, ty))
      in
      extend_row tag ty (rest ())
    | Dotdot when first && not leading_bar -> row_tail t
    | Rbracket when first && not leading_bar -> empty_row t
    | _ -> expected t "a polymorphic variant tag like `A"
  and rest () : Type_expr.row =
    match peek t with
    | Bar ->
      advance t;
      entries ~first:false
    | Semi ->
      advance t;
      tail ()
    | _ -> empty_row t
  in
  let row = entries ~first:true in
  close t Rbracket ~opener:Lbracket ~open_loc:start;
  let row = since t start row.txt in
  since t start (Type_expr.Variant row)
;;

(** [[closure m; region; exclave]], after [under]. *)
let bound_locks t =
  if is t (Lident "under")
  then (
    advance t;
    delimited t ~opener:Lbracket ~close:Rbracket ~sep:Semi ~item:(fun t ->
      let start = loc t in
      match peek t with
      | Lident "closure" ->
        advance t;
        let mode =
          match peek t with
          | Semi | Rbracket -> None
          | _ -> Some (mode_expr t)
        in
        since t start (Type_expr.Bound.Lock.Closure mode)
      | Lident "region" ->
        advance t;
        since t start Type_expr.Bound.Lock.Region
      | Lident "exclave" ->
        advance t;
        since t start Type_expr.Bound.Lock.Exclave
      | _ -> expected t "`closure m`, `region` or `exclave`"))
  else []
;;

(** [assign(x : t @ m <= n under [...])], at [assign]. *)
let assign_bound t ~guard : Type_expr.Bound.desc =
  advance t;
  let open_loc = loc t in
  expect t Lparen;
  let name = lident t ~what:"a variable name" in
  expect t Colon;
  let ty = type_tuple t in
  expect t At;
  let inner = mode_expr t in
  if not (is t Less && Token.equal (peek_at t 1) Equal) then expected t "`<=`";
  advance t;
  advance t;
  let outer = mode_expr t in
  let locks = bound_locks t in
  close t Rparen ~opener:Lparen ~open_loc;
  Assign { guard; name; ty; inner; outer; locks }
;;

(** A [val]'s [where b, ...] clause, after [where]: the bounds of its type's
    variables, as printed. *)
let type_bounds t =
  let less_equal () =
    if not (is t Less && Token.equal (peek_at t 1) Equal) then expected t "`<=`";
    advance t;
    advance t
  in
  let conditional ~guard : Type_expr.Bound.desc =
    match peek t, peek_at t 1 with
    | Lident "assign", Lparen -> assign_bound t ~guard
    | _ ->
      let left = type_expr t in
      expect t Equal;
      let right = type_expr t in
      Equal { guard; left; right }
  in
  let bound t : Type_expr.Bound.t =
    let start = loc t in
    let desc : Type_expr.Bound.desc =
      match peek t, peek_at t 1, peek_at t 2 with
      | (Dotdot | Lbrace), _, _ ->
        let lower = if is t Dotdot then row_tail t else context_row t in
        less_equal ();
        let upper = context_row t in
        let except =
          if is t (Lident "except")
          then (
            advance t;
            delimited
              t
              ~opener:Lbracket
              ~close:Rbracket
              ~sep:Semi
              ~item:(fun t -> lident t ~what:"a variable name"))
          else []
        in
        let locks = bound_locks t in
        Row_bound { lower; upper; except; locks }
      | Tyvar _, Less, Equal ->
        let lower = tyvar t in
        less_equal ();
        let upper = tyvar t in
        Presence_bound { lower; upper }
      | Tyvar _, Fat_arrow, _ ->
        let guard = tyvar t in
        advance t;
        conditional ~guard:(Some guard)
      | _ -> conditional ~guard:None
    in
    since t start desc
  in
  let rec loop acc =
    let acc = bound t :: acc in
    if is t Comma
    then (
      advance t;
      loop acc)
    else List.rev acc
  in
  loop []
;;

(* Patterns *)

let starts_pattern_atom : Token.t -> bool = function
  | Underscore
  | Star
  | Lident _
  | Uident _
  | Root
  | Label _
  | Int _
  | Char _
  | String _
  | True
  | False
  | Lparen
  | Lbracket
  | Lbracket_bar
  | Lbrace -> true
  | _ -> false
;;

(** [C (a, b)] has two arguments (a tuple, if [C] is declared with one, which
    the typechecker decides), and [C ((a, b))] one; [arg] was just parsed. *)
let construct_args t (arg : _ Located.t) ~tuple_items =
  match tuple_items arg.txt with
  | Some items when t.bare_tuple_end = t.pos -> items
  | _ -> [ arg ]
;;

(** Closes the parentheses around [contents], recording if [contents] is a tuple
    without parentheses of its own: one starting where its first item does, as
    parentheses are part of a location. *)
let close_parens t ~open_loc (contents : _ Located.t) ~tuple_items =
  close t Rparen ~opener:Lparen ~open_loc;
  match tuple_items contents.txt with
  | Some ((first : _ Located.t) :: _)
    when Loc.Pos.equal first.loc.start contents.loc.start ->
    t.bare_tuple_end <- t.pos
  | _ -> ()
;;

let rec pattern t : Pattern.t =
  let rec alternatives (left : Pattern.t) =
    if is t Bar
    then (
      advance t;
      let right = pattern_tuple t in
      alternatives
        (located ~loc:(Loc.merge left.loc right.loc) (Pattern.Or (left, right))))
    else left
  in
  alternatives (pattern_tuple t)

and pattern_tuple t : Pattern.t =
  let first = pattern_construct t in
  if is t Comma
  then (
    let rec loop acc =
      if is t Comma
      then (
        advance t;
        loop (pattern_construct t :: acc))
      else List.rev acc
    in
    let items = loop [ first ] in
    located
      ~loc:(Loc.merge first.loc (List.last_exn items).loc)
      (Pattern.Tuple items))
  else first

and pattern_construct t : Pattern.t =
  let start = loc t in
  match peek t with
  | Star ->
    advance t;
    let inner = pattern_construct t in
    since t start (Pattern.Deref inner)
  | Uident _ | Root ->
    let path = uppercase_path t ~what:"a constructor" in
    let args =
      if starts_pattern_atom (peek t)
      then (
        let arg = pattern_construct t in
        construct_args t arg ~tuple_items:(function
          | Pattern.Tuple items -> Some items
          | _ -> None))
      else []
    in
    since t start (Pattern.Construct (path, args))
  | Label tag ->
    let tag = located ~loc:start tag in
    advance t;
    let arg =
      if starts_pattern_atom (peek t) then Some (pattern_construct t) else None
    in
    since t start (Pattern.Poly_variant (tag, arg))
  | Exception ->
    advance t;
    let pattern = pattern_construct t in
    since t start (Pattern.Exception pattern)
  | _ -> pattern_atom t

and pattern_atom t : Pattern.t =
  let start = loc t in
  let lit lit =
    advance t;
    since t start (Pattern.Lit lit)
  in
  match peek t with
  | Underscore ->
    advance t;
    since t start Pattern.Any
  | Lident name ->
    advance t;
    since t start (Pattern.Var name)
  | Int n -> lit (Int n)
  | Char c -> lit (Char c)
  | String s -> lit (String s)
  | True -> lit (Bool true)
  | False -> lit (Bool false)
  | Lparen ->
    advance t;
    if is t Rparen
    then (
      advance t;
      since t start (Pattern.Lit Unit))
    else (
      let pattern = pattern t in
      if is t Colon
      then fail (loc t) "type annotations on patterns are not supported";
      close_parens t ~open_loc:start pattern ~tuple_items:(function
        | Pattern.Tuple items -> Some items
        | _ -> None);
      since t start pattern.txt)
  | Lbrace -> record_pattern t
  | Lbracket ->
    let items, close = list_items t ~item:pattern in
    List_literal.pattern ~items ~close
  | Lbracket_bar -> array_pattern t
  | _ -> expected t "a pattern"

and array_pattern t : Pattern.t =
  let start = loc t in
  expect t Lbracket_bar;
  let rec loop acc =
    match peek t with
    | Bar_rbracket -> List.rev acc, false
    | Dotdot ->
      advance t;
      if is t Semi then advance t;
      List.rev acc, true
    | _ ->
      let acc = pattern t :: acc in
      if is t Semi
      then (
        advance t;
        loop acc)
      else List.rev acc, false
  in
  let items, open_ = loop [] in
  close t Bar_rbracket ~opener:Lbracket_bar ~open_loc:start;
  since t start (Pattern.Array { items; open_ })

and record_pattern t : Pattern.t =
  let start = loc t in
  match peek_at t 1 with
  | Lident _ | Uident _ | Root ->
    (* A final [_], as in OCaml, says the other fields are ignored, as they are
       anyway. *)
    let fields =
      delimited t ~opener:Lbrace ~close:Rbrace ~sep:Semi ~item:(fun t ->
        if is t Underscore
           &&
           match peek_at t 1, peek_at t 2 with
           | Rbrace, _ | Semi, Rbrace -> true
           | _ -> false
        then (
          advance t;
          None)
        else (
          let path = lowercase_path t ~what:"a field name" in
          expect t Equal;
          Some (path, pattern t)))
    in
    since t start (Pattern.Record (List.filter_opt fields))
  | _ ->
    advance t;
    let rec loop acc =
      match peek t with
      | Rbrace -> List.rev acc, Pattern.Rest.Closed
      | Dotdot ->
        advance t;
        (match peek t with
         | Lident _ -> List.rev acc, Bind (lident t ~what:"")
         | _ -> List.rev acc, Open)
      | Label _ ->
        let name = label t ~what:"" in
        expect t Equal;
        let acc = (name, pattern t) :: acc in
        if is t Semi
        then (
          advance t;
          loop acc)
        else List.rev acc, Closed
      | _ -> expected t "a polymorphic record label like `x, or `..`"
    in
    let fields, rest = loop [] in
    close t Rbrace ~opener:Lbrace ~open_loc:start;
    since t start (Pattern.Poly_record { fields; rest })
;;

(* Expressions *)

let expr_at ~loc (desc : Expr.desc) : Expr.t = located ~loc desc
let expr_since t start (desc : Expr.desc) : Expr.t = since t start desc

let starts_atom : Token.t -> bool = function
  | Int _
  | Star
  | Amp
  | Char _
  | String _
  | Lident _
  | Uident _
  | Root
  | Label _
  | True
  | False
  | Lparen
  | Lbracket
  | Lbracket_bar
  | Lbrace
  | Quote_open
  | Expect_open
  | Splice -> true
  | _ -> false
;;

let starts_atom_at t = starts_atom (peek t) && not (starts_default_directive t)

(** At [{], whether it starts a nominal record: [{x = ...] or [{M.x = ...]. *)
let nominal_record_ahead t =
  let rec go i =
    match peek_at t i, peek_at t (i + 1) with
    | Uident _, Dot -> go (i + 2)
    | Lident _, Equal -> true
    | _ -> false
  in
  go (if Token.equal (peek_at t 1) Root then 2 else 1)
;;

let pattern_parameter =
  "patterns are not allowed as parameters, only `x`, `_`, `(x : t)` or `(x @ \
   m)`; use `match`"
;;

(** Parses [[@name "payload"]], with as many [@]s as [position] takes, and
    validates it. *)
let attribute t ~(position : Attribute.Position.t) : Attribute.t Located.t =
  let open_loc = loc t in
  advance t;
  (match position with
   | Expr -> expect t At
   | Item -> expect t At_at
   | Floating ->
     expect t At_at;
     expect t At);
  let first =
    match peek t with
    | Implicit ->
      let start = loc t in
      advance t;
      since t start "implicit"
    | _ -> lident t ~what:"an attribute's name, like `warning`"
  in
  let rec dotted (name : Name.t) =
    match peek t, peek_at t 1 with
    | (Dot | Root), Lident next ->
      advance t;
      advance t;
      dotted (since t name.loc (name.txt ^ "." ^ next))
    | _ -> name
  in
  let name = dotted first in
  let payload =
    match peek t with
    | String s ->
      let loc = loc t in
      advance t;
      Some (located ~loc s)
    | _ -> None
  in
  close t Rbracket ~opener:Lbracket ~open_loc;
  let attribute = { Attribute.name; payload } in
  match Attribute.validate attribute ~position with
  | Ok () -> since t open_loc attribute
  | Error (loc, message) -> fail loc message
;;

let nontail_without_application_message =
  "`[@nontail]` is only written after an application, as in `f x [@nontail]`"
;;

(** [: t], [: t @ m] or [@ m], if any. *)
let annot t : Annot.t =
  match peek t with
  | Colon ->
    advance t;
    let ty = moded_type_expr t in
    let ty, mode =
      match ty.txt with
      | Moded (ty, mode) -> ty, Some mode
      | _ -> ty, None
    in
    let ty =
      if is t With
      then (
        advance t;
        let constraints = mode_constraints t in
        located
          ~loc:(Loc.merge ty.loc (prev_loc t))
          (Type_expr.Constrained (ty, constraints)))
      else ty
    in
    { ty = Some ty; mode }
  | At ->
    advance t;
    let mode = mode_expr t in
    if is t With
    then
      fail
        (loc t)
        "mode constraints follow an annotation's type, as in `(x : t @ 'm with \
         'm <= portable)`";
    { ty = None; mode = Some mode }
  | _ -> Annot.none
;;

(** [x], [_], [(x : t)], [(x @ m)] or [(x : t @ m)]. *)
let param t : Binding.t =
  let binder t : Binder.t =
    match peek t with
    | Underscore ->
      let loc = loc t in
      advance t;
      Wildcard loc
    | _ -> Name (lident t ~what:"a parameter")
  in
  match peek t with
  | Lparen ->
    let open_loc = loc t in
    (match peek_at t 1, peek_at t 2 with
     | (Lident _ | Underscore), (Colon | At) -> ()
     | _ -> fail open_loc pattern_parameter);
    advance t;
    let name = binder t in
    let annot = annot t in
    close t Rparen ~opener:Lparen ~open_loc;
    name, annot
  | _ -> binder t, Annot.none
;;

let params t =
  let rec loop acc =
    match peek t with
    | Lident _ | Underscore | Lparen -> loop (param t :: acc)
    | Lbrace ->
      (match peek_at t 1 with
       | Uident _ ->
         fail
           (loc t)
           "implicit module parameters `{M : S}` must precede value parameters"
       | _ -> List.rev acc)
    | _ -> List.rev acc
  in
  loop []
;;

let mut_nonrec = "a mutable variable is never recursive; remove `nonrec`"

(* Whether [nonrec] follows, skipping it. *)
let nonrec_ t =
  is t Nonrec
  &&
  (advance t;
   true)
;;

(* [nonrec_] after [let]. *)
let let_nonrec t =
  let nonrec_loc = loc t in
  let nonrec_ = nonrec_ t in
  if nonrec_ && is t Mut then fail nonrec_loc mut_nonrec;
  nonrec_
;;

(* With [~seq:false], as in a [{...}] entry, [e1; e2] is not parsed (also in the
   bodies of [let] and [match]), leaving the [;] as the separator. *)
let rec expr ?(seq = true) t : Expr.t =
  match peek t with
  | Let -> let_ t ~seq
  | Match -> match_ t ~seq
  | Fun -> fun_ t ~seq
  | Forget -> forget t ~seq
  | _ ->
    let first = assignment t ~seq in
    if seq && is t Semi
    then (
      advance t;
      let second = expr t in
      expr_at ~loc:(Loc.merge first.loc second.loc) (Seq (first, second)))
    else first

and binding_name t : Binder.t =
  if is t Rec
  then fail (loc t) "lets are recursive unless `nonrec`; remove `rec`";
  if is t Nonrec
  then fail (loc t) "`nonrec` is written once, directly after `let`";
  match peek t with
  | Underscore ->
    let loc = loc t in
    advance t;
    Wildcard loc
  | _ -> Name (lident t ~what:"a name to bind")

(** [name implicit_params params : t @ m = e], after [let]. *)
and binding t =
  let name = binding_name t in
  let implicit_params = implicit_params t in
  let params = params t in
  let annot = annot t in
  expect t Equal;
  name, implicit_params, params, annot, expr t

(** [name : t = e], after [let mut]. *)
and mut_binding t =
  expect t Mut;
  if is t Nonrec then fail (loc t) mut_nonrec;
  let name = binding_name t in
  if (not (List.is_empty (implicit_params t))) || not (List.is_empty (params t))
  then fail (Binder.loc name) "a mutable variable has no parameters";
  let annot = annot t in
  expect t Equal;
  name, annot, expr t

and macro_target t : Macro.t =
  let start = loc t in
  match peek t with
  | Dotdot ->
    advance t;
    let p = lowercase_path ~applications:`Yes t ~what:"a macro name" in
    let root_p =
      match p.txt with
      | Decl_path.Path segments ->
        let dot2_start =
          { start with
            start =
              #{ start.start with
                 col = start.start.#col + 1
               ; offset = start.start.#offset + 1
               }
          }
        in
        located ~loc:(Loc.merge dot2_start p.loc) (Decl_path.Root segments)
      | Decl_path.Root _ | Resolved _ | Resolved_module _ -> p
    in
    since t start (Macro.Path root_p)
  | Dot ->
    advance t;
    (match peek t with
     | Lparen ->
       let open_loc = loc t in
       advance t;
       let e = expr t in
       close t Token.Rparen ~opener:Token.Lparen ~open_loc;
       since t start (Macro.Expr e)
     | _ ->
       let p =
         lowercase_path ~applications:`Yes t ~what:"a macro name or `(expr)`"
       in
       since t start (Macro.Path p))
  | _ ->
    fail
      (loc t)
      "expected `.` after `%apply`, as in `%apply.Macro.name` or \
       `%apply.(expr)`"

and maybe_apply_macros t : Macro.t list =
  if is t Percent_apply
  then (
    advance t;
    let m = macro_target t in
    m :: maybe_apply_macros t)
  else []

and let_ t ~seq : Expr.t =
  let start = loc t in
  expect t Let;
  let macros = maybe_apply_macros t in
  let wrap (e : Expr.t) =
    List.fold_right macros ~init:e ~f:(fun m (acc : Expr.t) ->
      expr_at ~loc:(Loc.merge start acc.loc) (Expr.Apply_macro (m, acc)))
  in
  let let_module ~implicit_ =
    let name = uident t ~what:"a module name" in
    let mty =
      if is t Colon
      then (
        advance t;
        Some (t.module_type t))
      else None
    in
    expect t Equal;
    let mod_expr = t.module_expr t in
    expect_for t In ~opener:Let ~open_loc:start;
    let body = expr t ~seq in
    wrap
      (expr_at
         ~loc:(Loc.merge start body.loc)
         (Expr.Let_module { name; mty; mod_expr; body; implicit_ }))
  in
  match peek t with
  | Module ->
    advance t;
    let_module ~implicit_:false
  | Implicit ->
    advance t;
    expect t Module;
    let_module ~implicit_:true
  | _ ->
    let nonrec_ = let_nonrec t in
    (match peek t with
     | Mut ->
       let name, annot, equal = mut_binding t in
       expect_for t In ~opener:Let ~open_loc:start;
       let body = expr t ~seq in
       wrap
         (expr_at
            ~loc:(Loc.merge start body.loc)
            (Expr.Let_mut (name, annot, equal, body)))
     | _ ->
       let name, implicit_params, params, annot, equal = binding t in
       expect_for t In ~opener:Let ~open_loc:start;
       let body = expr t ~seq in
       wrap
         (expr_at
            ~loc:(Loc.merge start body.loc)
            (if nonrec_
             then
               Expr.Let_nonrec
                 (name, implicit_params, params, annot, equal, body)
             else Expr.Let (name, implicit_params, params, annot, equal, body))))

(** [x <- e], right associative, looser than [,]. *)
and assignment t ~seq : Expr.t =
  let target = tuple t ~seq in
  match peek t with
  | Larrow ->
    let store = store_target target in
    advance t;
    let value = assignment t ~seq in
    expr_at ~loc:(Loc.merge target.loc value.loc) (store value)
  | _ -> target

and store_target (target : Expr.t) : Expr.t -> Expr.desc =
  let rec under_deref (e : Expr.t) =
    match e.txt with
    | Deref _ | At_offset _ -> true
    | Field (inner, _) | Poly_field (inner, _) -> under_deref inner
    | _ -> false
  in
  match target.txt with
  | Var (path, annot) when Annot.is_none annot ->
    fun value -> Assign (located ~loc:target.loc path, value)
  | Index (arr, idx) -> fun value -> Index_set (arr, idx, value)
  | (Deref _ | At_offset _ | Field _ | Poly_field _) when under_deref target ->
    fun value -> Store (target, value)
  | Field _ | Poly_field _ ->
    fail
      target.loc
      "only a field of a dereference is mutable, as in [p.*.x <- v]: records \
       are values, and are mutated through pointers"
  | Stack inner | Exclave inner | Region inner ->
    let keyword =
      match target.txt with
      | Stack _ -> "stack_"
      | Exclave _ -> "exclave_"
      | _ -> "region_"
    in
    ignore (store_target inner : Expr.t -> Expr.desc);
    fail
      target.loc
      (sprintf
         "%s applies to one item, not to an assignment: write [%s (x <- v)] to \
          assign inside it"
         keyword
         keyword)
  | _ -> fail target.loc "only a variable or a dereference can be assigned to"

(* After [fun]: whether [=>] or [=>>] follows the parameter(s) (and optional
   return annotation) at depth 0, before [->] or any expression terminator. *)
and is_coroutine_fun t =
  let rec scan i ~depth ~angle =
    match peek_at t i with
    | (Fat_arrow | Fat_arrow_gt) when depth = 0 && angle = 0 -> true
    | Arrow
    | Eof
    | Semi
    | In
    | End
    | End_inline
    | Bar
    | With
    | Rparen
    | Rbracket
    | Rbrace
    | Bar_rbracket
    | Quote_close
    | Let
    | Match
    | Fun
    | Type
    | Module
    | Val
    | Exception
    | Include
    | Struct
    | Sig
    | Functor
    | Yield_from
      when depth = 0 && angle = 0 -> false
    | Eof -> false
    | Less when depth = 0 -> scan (i + 1) ~depth ~angle:(angle + 1)
    | Greater when depth = 0 && angle > 0 ->
      scan (i + 1) ~depth ~angle:(angle - 1)
    | Lparen
    | Lbracket
    | Lbracket_bar
    | Lbrace
    | Expect_open
    | Generated_open
    | Dot_lbracket
    | Dot_lbrace
    | Quote_open -> scan (i + 1) ~depth:(depth + 1) ~angle
    | Rparen | Rbracket | Bar_rbracket | Rbrace | Quote_close ->
      if depth = 0 then false else scan (i + 1) ~depth:(depth - 1) ~angle
    | _ -> scan (i + 1) ~depth ~angle
  in
  scan 0 ~depth:0 ~angle:0

and coroutine_arg t : Pattern.t * Annot.t =
  let start = loc t in
  match peek t with
  | Underscore ->
    advance t;
    located ~loc:start Pattern.Any, Annot.none
  | Lident name ->
    advance t;
    located ~loc:start (Pattern.Var name), Annot.none
  | Lparen ->
    advance t;
    if is t Rparen
    then (
      advance t;
      since t start (Pattern.Lit Lit.Unit), Annot.none)
    else (
      let p = pattern t in
      let a =
        match peek t with
        | Colon | At -> annot t
        | _ -> Annot.none
      in
      close t Rparen ~opener:Lparen ~open_loc:start;
      p, a)
  | _ -> expected t "a parameter"

and coroutine_fun t ~start ~seq : Expr.t =
  let ips = implicit_params t in
  if not (List.is_empty ips)
  then fail start "a coroutine cannot take implicit module parameters";
  if is t Fat_arrow || is t Fat_arrow_gt then expected t "a parameter";
  let arg, arg_annot = coroutine_arg t in
  let ret_annot =
    if is t Colon
    then (
      advance t;
      Some (arrow_operand t))
    else None
  in
  let unboxed_closure =
    match peek t with
    | Fat_arrow ->
      advance t;
      false
    | Fat_arrow_gt ->
      advance t;
      true
    | Lbrace
      when match peek_at t 1 with
           | Uident _ -> true
           | _ -> false ->
      fail (loc t) "a coroutine cannot take implicit module parameters"
    | Lident _ | Underscore | Lparen ->
      fail
        (loc t)
        "a coroutine takes a single argument; use a tuple pattern like fun (x, \
         y) => ..."
    | _ -> expected t "`=>` or `=>>`"
  in
  let body = expr t ~seq in
  expr_at
    ~loc:(Loc.merge start body.loc)
    (Expr.Coroutine { arg; arg_annot; ret_annot; body; unboxed_closure })

and fun_ t ~seq : Expr.t =
  let start = loc t in
  expect t Fun;
  if is_coroutine_fun t
  then coroutine_fun t ~start ~seq
  else (
    let implicit_params = implicit_params t in
    let params = params t in
    if List.is_empty implicit_params && List.is_empty params
    then (
      match peek t with
      | Uident _
      | Label _
      | Int _
      | Char _
      | String _
      | True
      | False
      | Lbrace
      | Lbracket
      | Lbracket_bar -> fail (loc t) pattern_parameter
      | _ -> expected t "a parameter");
    expect t Arrow;
    let body = expr t ~seq in
    expr_at
      ~loc:(Loc.merge start body.loc)
      (Expr.Fun (implicit_params, params, body)))

and match_ t ~seq : Expr.t =
  let start = loc t in
  expect t Match;
  let scrutinee = expr t in
  expect_for t With ~opener:Match ~open_loc:start;
  let with_loc = prev_loc t in
  let exception_arm_ahead t =
    let rec scan i ~depth ~pattern_start =
      match peek_at t i with
      | Eof -> false
      | Lparen | Lbracket | Lbracket_bar | Lbrace ->
        scan (i + 1) ~depth:(depth + 1) ~pattern_start:false
      | Rparen | Rbracket | Bar_rbracket | Rbrace ->
        if depth = 0
        then false
        else scan (i + 1) ~depth:(depth - 1) ~pattern_start:false
      | Arrow when depth = 0 -> true
      | Bar when depth = 0 -> scan (i + 1) ~depth:0 ~pattern_start:true
      | Exception when depth = 0 ->
        if pattern_start
        then scan (i + 1) ~depth:0 ~pattern_start:true
        else false
      | Uident _
      | Lident _
      | Root
      | Dot
      | Underscore
      | Star
      | Label _
      | Int _
      | Char _
      | String _
      | True
      | False
      | Comma
        when depth = 0 -> scan (i + 1) ~depth:0 ~pattern_start:false
      | _ when depth > 0 -> scan (i + 1) ~depth ~pattern_start:false
      | _ -> false
    in
    scan 1 ~depth:0 ~pattern_start:true
  in
  let starts_pattern_at t =
    (not (any_attribute_ahead t))
    && (not (starts_default_directive t))
    &&
    match peek t with
    | Exception -> exception_arm_ahead t
    | tok -> starts_pattern_atom tok
  in
  let has_leading_bar =
    if is t Bar
    then (
      advance t;
      true)
    else false
  in
  if (not has_leading_bar) && not (starts_pattern_at t)
  then expr_at ~loc:(Loc.merge start with_loc) (Expr.Match (scrutinee, []))
  else (
    let rec arms acc =
      let pattern = pattern t in
      expect t Arrow;
      let body = expr t ~seq in
      let acc = (pattern, body) :: acc in
      if is t Bar
      then (
        advance t;
        arms acc)
      else List.rev acc, body
    in
    let arms, last = arms [] in
    expr_at ~loc:(Loc.merge start last.loc) (Expr.Match (scrutinee, arms)))

and tuple t ~seq : Expr.t =
  let first = tuple_item t ~seq in
  if is t Comma
  then (
    let rec loop acc =
      if is t Comma
      then (
        advance t;
        loop (tuple_item t ~seq :: acc))
      else List.rev acc
    in
    let items = loop [ first ] in
    expr_at ~loc:(Loc.merge first.loc (List.last_exn items).loc) (Tuple items))
  else first

and tuple_item t ~seq : Expr.t =
  match peek t with
  | Let -> let_ t ~seq
  | Match -> match_ t ~seq
  | Fun -> fun_ t ~seq
  | Stack_ | Exclave_ | Region_ -> region t ~seq
  | Forget -> forget t ~seq
  | Yield ->
    let start = loc t in
    advance t;
    let body = tuple_item t ~seq in
    expr_at ~loc:(Loc.merge start body.loc) (Expr.Yield body)
  | _ -> construct t

(** [stack_ e], [exclave_ e] or [region_ e]: [e] is a tuple's item, so
    [stack_ e1, e2] is [(stack_ e1), e2] and [region_ e1; e2] is
    [(region_ e1); e2]. *)
and region t ~seq : Expr.t =
  let start = loc t in
  let keyword = peek t in
  advance t;
  let body = tuple_item t ~seq in
  expr_at
    ~loc:(Loc.merge start body.loc)
    (match keyword with
     | Exclave_ -> Exclave body
     | Region_ -> Region body
     | _ -> Stack body)

(** [forget x, y in e]. *)
and forget t ~seq : Expr.t =
  let start = loc t in
  expect t Forget;
  let rec names acc =
    let acc = lident t ~what:"a name to forget" :: acc in
    if is t Comma
    then (
      advance t;
      names acc)
    else List.rev acc
  in
  let names = names [] in
  expect_for t In ~opener:Forget ~open_loc:start;
  let body = expr t ~seq in
  expr_at ~loc:(Loc.merge start body.loc) (Expr.Forget (names, body))

(** A value in [{...}]. *)
and entry_value t = assignment t ~seq:false

and construct ?(in_argument = false) t : Expr.t =
  let start = loc t in
  let saved = t.pos in
  match peek t with
  | Uident _ | Root ->
    (match path t ~what:"" with
     | path, true ->
       if any_attribute_ahead t
       then
         attributes ~in_argument t (expr_since t start (Construct (path, [])))
       else (
         let args =
           if starts_atom_at t
           then (
             let arg = construct ~in_argument:true t in
             construct_args t arg ~tuple_items:(function
               | Expr.Tuple items -> Some items
               | _ -> None))
           else []
         in
         expr_since t start (Construct (path, args)))
     | _, false ->
       t.pos <- saved;
       app ~in_argument t)
  | Label tag ->
    let tag = located ~loc:start tag in
    advance t;
    if any_attribute_ahead t
    then
      attributes ~in_argument t (expr_since t start (Poly_variant (tag, None)))
    else (
      let arg =
        if starts_atom_at t then Some (construct ~in_argument:true t) else None
      in
      expr_since t start (Poly_variant (tag, arg)))
  | Type ->
    advance t;
    expr_since t start (Type (type_app t))
  | Yield_from ->
    advance t;
    let co = splice t in
    let arg = splice t in
    expr_since t start (Yield_from (co, arg))
  | _ -> app ~in_argument t

(* At [{], whether it is an explicit implicit module argument [{M}], [{M.N}],
   [{.M.N}], [{F(A)}], [{F(A).Sub}], etc., immediately closed by [}].
   Distinguishes [{M}] from record expressions like [{M.x = 1}], [{.M.x = 1}],
   [{M.r with x = 1}], and [{Empty with x = 1}]. *)
and implicit_arg_ahead t =
  let rec mod_path i =
    let i = if Token.equal (peek_at t i) Root then i + 1 else i in
    segments i
  and segments i =
    match peek_at t i with
    | Uident _ ->
      let i = functor_args (i + 1) in
      (match peek_at t i with
       | Dot -> segments (i + 1)
       | _ -> Some i)
    | _ -> None
  and functor_args i =
    match peek_at t i with
    | Lparen ->
      (match mod_path (i + 1) with
       | Some j when Token.equal (peek_at t j) Rparen -> functor_args (j + 1)
       | _ -> i)
    | _ -> i
  in
  if not (is t Lbrace)
  then false
  else (
    match mod_path 1 with
    | Some j -> Token.equal (peek_at t j) Rbrace
    | None -> false)

(* [in_argument]: [t] is a constructor's argument, which an attribute can't
   follow, as it would read as applying to the construction. *)
and app ?(in_argument = false) t : Expr.t =
  let rec loop (f : Expr.t) =
    if implicit_arg_ahead t
    then (
      let open_loc = loc t in
      advance t;
      let mod_path = uppercase_path ~applications:`Yes t ~what:"a module" in
      close t Rbrace ~opener:Lbrace ~open_loc;
      loop (expr_since t f.loc (Expr.Implicit_app (f, mod_path))))
    else if starts_atom_at t && not (any_attribute_ahead t)
    then (
      let arg = splice t in
      loop (expr_at ~loc:(Loc.merge f.loc arg.loc) (Expr.App (f, arg))))
    else f
  in
  attributes ~in_argument t (loop (splice t))

(* [e [@a] [@b]], of the attributes following [e]. *)
and attributes ?(in_argument = false) t (e : Expr.t) : Expr.t =
  if expr_attribute_ahead t
  then (
    let attribute = attribute t ~position:Expr in
    let name = attribute.txt.name.txt in
    let after_argument () =
      fail
        attribute.loc
        (sprintf
           "`[@%s]` can't follow a constructor's argument: parenthesize the \
            argument, as in `C (f x [@%s])`"
           name
           name)
    in
    match name, e.txt with
    | "nontail", (App _ | Implicit_app _) when in_argument -> after_argument ()
    | "nontail", (App _ | Implicit_app _) ->
      attributes t (expr_since t e.loc (Nontail e))
    | "nontail", _ -> fail attribute.loc nontail_without_application_message
    | _ when in_argument -> after_argument ()
    | _ -> attributes t (expr_since t e.loc (Attributed (e, attribute.txt))))
  else e

and splice t : Expr.t =
  match peek t with
  | Amp ->
    let start = loc t in
    advance t;
    let place = postfix t in
    expr_since t start (Addr place)
  | Star ->
    let start = loc t in
    advance t;
    let inner = splice t in
    expr_since t start (Deref inner)
  | Splice ->
    let start = loc t in
    advance t;
    let expr =
      match peek t with
      | Splice -> splice t
      | _ -> postfix t
    in
    let subs =
      if is t Dot_lbrace
      then
        Some
          (delimited
             t
             ~opener:Dot_lbrace
             ~close:Rbrace
             ~sep:Semi
             ~item:(fun t ->
               let name = lident t ~what:"a variable to provide" in
               if is t Equal
               then (
                 advance t;
                 name, Some (entry_value t))
               else name, None))
      else None
    in
    expr_since t start (Splice { expr; subs })
  | _ ->
    let e = postfix t in
    if is t Dot_lbrace
    then
      fail
        (loc t)
        "substitutions `.{...}` are only written after a splice `.~e`";
    e

and postfix t : Expr.t =
  let rec loop (e : Expr.t) =
    match peek t with
    | Dot_star ->
      advance t;
      loop (expr_since t e.loc (Deref e))
    | Dot_lbracket ->
      let open_loc = loc t in
      advance t;
      let index = expr t in
      close t Rbracket ~opener:Dot_lbracket ~open_loc;
      loop (expr_since t e.loc (Index (e, index)))
    | Dot ->
      advance t;
      (match peek t with
       | Label _ ->
         let label = label t ~what:"" in
         loop (expr_since t e.loc (Poly_field (e, label)))
       | Lparen ->
         let open_loc = loc t in
         advance t;
         if not (is t Root)
         then expected t "a root path like `.M.x`: `e.(.M.x)`";
         let field = lowercase_path t ~what:"a field name" in
         close t Rparen ~opener:Lparen ~open_loc;
         loop (expr_since t e.loc (Field (e, field)))
       | _ ->
         let field = lowercase_path t ~what:"a field name" in
         loop (expr_since t e.loc (Field (e, field))))
    | Dot_at ->
      advance t;
      let offset = atom t in
      loop (expr_since t e.loc (At_offset (e, offset)))
    | Backslash ->
      advance t;
      let label = label t ~what:"a polymorphic record label like `x" in
      loop (expr_since t e.loc (Poly_restrict (e, label)))
    | _ -> e
  in
  loop (atom t)

(* At [(]: [(.a.`b)], field paths and labels after [.]s, then [)]. A root path
   alone in parentheses, [(.x)], is one too. *)
and is_offset_literal t =
  let rec name i =
    match peek_at t i, peek_at t (i + 1) with
    | Uident _, Dot -> name (i + 2)
    | Lident _, _ -> Some (i + 1)
    | _ -> None
  in
  let step i =
    match peek_at t i, peek_at t (i + 1) with
    | Label _, _ -> Some (i + 1)
    | Lparen, Root ->
      (match name (i + 2) with
       | Some j when Token.equal (peek_at t j) Rparen -> Some (j + 1)
       | Some _ | None -> None)
    | _ -> name i
  in
  let rec steps i =
    match step i with
    | None -> false
    | Some j ->
      (match peek_at t j with
       | Dot -> steps (j + 1)
       | Rparen -> true
       | _ -> false)
  in
  match peek_at t 1 with
  | Root | Dot -> steps 2
  | _ -> false

and offset_literal t =
  let start = loc t in
  advance t;
  let rec steps acc =
    advance t;
    let step : Offset_step.t =
      match peek t with
      | Label _ -> Poly_field (label t ~what:"")
      | Lparen ->
        let open_loc = loc t in
        advance t;
        let field = lowercase_path t ~what:"a field name" in
        close t Rparen ~opener:Lparen ~open_loc;
        Field field
      | _ -> Field (lowercase_path t ~what:"a field name")
    in
    match peek t with
    | Dot -> steps (step :: acc)
    | _ -> List.rev (step :: acc)
  in
  let steps = steps [] in
  close t Rparen ~opener:Lparen ~open_loc:start;
  expr_since t start (Offset steps)

and atom t : Expr.t =
  let start = loc t in
  let lit lit =
    advance t;
    expr_since t start (Expr.Lit lit)
  in
  match peek t with
  | Int n -> lit (Int n)
  | Char c -> lit (Char c)
  | String s -> lit (String s)
  | True -> lit (Bool true)
  | False -> lit (Bool false)
  | Lident _ | Uident _ | Root ->
    (match path t ~what:"" with
     | path, true -> expr_since t start (Construct (path, []))
     | path, false -> expr_since t start (Var (path.txt, Annot.none)))
  | Label tag ->
    advance t;
    expr_since t start (Poly_variant (located ~loc:start tag, None))
  | Lparen when is_offset_literal t -> offset_literal t
  | Lparen when Token.equal (peek_at t 1) Module ->
    advance t;
    advance t;
    let me = t.module_expr t in
    let mty =
      if is t Colon
      then (
        advance t;
        Some (t.module_type t))
      else None
    in
    close t Rparen ~opener:Lparen ~open_loc:start;
    expr_since t start (Expr.Pack (me, mty))
  | Lparen ->
    advance t;
    if is t Rparen
    then (
      advance t;
      expr_since t start (Lit Unit))
    else (
      let e = expr t in
      match peek t with
      | Colon | At ->
        let annot = annot t in
        close t Rparen ~opener:Lparen ~open_loc:start;
        expr_since t start (Expr.annotated e annot)
      | _ ->
        close_parens t ~open_loc:start e ~tuple_items:(function
          | Expr.Tuple items -> Some items
          | _ -> None);
        expr_since t start e.txt)
  | Lbrace -> record t
  | Quote_open when [%equal: Token.t] (peek_at t 1) Struct ->
    advance t;
    let struct_loc = loc t in
    advance t;
    let toplevels = t.struct_toplevels t in
    close t End ~opener:Struct ~open_loc:struct_loc;
    close t Quote_close ~opener:Quote_open ~open_loc:start;
    expr_since t start (Struct_quote toplevels)
  | Lbracket ->
    let items, close = list_items t ~item:entry_value in
    List_literal.expr ~items ~close
  | Lbracket_bar ->
    let items =
      delimited
        t
        ~opener:Lbracket_bar
        ~close:Bar_rbracket
        ~sep:Semi
        ~item:entry_value
    in
    expr_since t start (Array items)
  | Quote_open ->
    advance t;
    let e = expr t in
    close t Quote_close ~opener:Quote_open ~open_loc:start;
    expr_since t start (Quote e)
  | Expect_open ->
    advance t;
    let expected =
      match peek t with
      | String s ->
        let loc = loc t in
        advance t;
        located ~loc s
      | _ -> located ~loc:{ start with start = start.stop } ""
    in
    close t Rbracket ~opener:Expect_open ~open_loc:start;
    expr_since t start (Expect expected)
  | _ -> expected t "an expression"

and poly_field t =
  let name = label t ~what:"a polymorphic record label like `x" in
  expect t Equal;
  name, entry_value t

and nominal_field t =
  let path = lowercase_path t ~what:"a field name" in
  expect t Equal;
  path, entry_value t

and record t : Expr.t =
  let start = loc t in
  match peek_at t 1 with
  | Rbrace ->
    advance t;
    advance t;
    expr_since t start (Poly_record [])
  | Label _ ->
    advance t;
    let rec loop acc =
      let acc = poly_field t :: acc in
      match peek t with
      | Semi ->
        advance t;
        (match peek t with
         | Rbrace -> List.rev acc, None
         | _ -> loop acc)
      | Bar ->
        advance t;
        List.rev acc, Some (entry_value t)
      | _ -> List.rev acc, None
    in
    let fields, base = loop [] in
    close t Rbrace ~opener:Lbrace ~open_loc:start;
    (match base with
     | None -> expr_since t start (Poly_record fields)
     | Some base -> expr_since t start (Poly_extend (fields, base)))
  | _ when nominal_record_ahead t ->
    let fields =
      delimited t ~opener:Lbrace ~close:Rbrace ~sep:Semi ~item:nominal_field
    in
    expr_since t start (Record fields)
  | _ ->
    advance t;
    let base = splice t in
    if not (is t With) then expected t "`with` or a record field";
    advance t;
    let rec loop acc ~field =
      let acc = field t :: acc in
      if is t Semi
      then (
        advance t;
        if is t Rbrace then List.rev acc else loop acc ~field)
      else List.rev acc
    in
    (match peek t with
     | Label _ ->
       let fields = loop [] ~field:poly_field in
       close t Rbrace ~opener:Lbrace ~open_loc:start;
       expr_since t start (Poly_update (base, fields))
     | _ ->
       let fields = loop [] ~field:nominal_field in
       close t Rbrace ~opener:Lbrace ~open_loc:start;
       expr_since t start (Record_update (base, fields)))
;;

(* Declarations *)

let salvage t f = t.salvage <- Some f

let type_param t : Type_decl.Param.t Located.t =
  let start = loc t in
  match peek t with
  | Tyvar _ | Weak_tyvar _ ->
    let var = tyvar t in
    (match peek t, peek_at t 1 with
     | Colon, Lident "mode" ->
       advance t;
       advance t;
       since t start (Type_decl.Param.Mode var.txt)
     | Colon, Lident "unsized" ->
       advance t;
       advance t;
       since t start (Type_decl.Param.Unsized_ty var.txt)
     | Colon, _ ->
       advance t;
       expected t "`mode` or `unsized`"
     | _ -> located ~loc:var.loc (Type_decl.Param.Ty var.txt))
  | Lbrace ->
    advance t;
    expect t Dotdot;
    let var = tyvar t in
    close t Rbrace ~opener:Lbrace ~open_loc:start;
    since t start (Type_decl.Param.Row var.txt)
  | _ -> expected t "a type parameter like `'a` or `{..'r}`"
;;

(** [t @@ m], with [t] parsed by [ty], or [t]. *)
let maybe_modality t ~(ty : _ -> Type_expr.t) : Type_expr.t =
  match peek t with
  | Global_ ->
    fail (loc t) "a modality is written after the type: `t @@ global`"
  | _ ->
    let inner = ty t in
    if is t At_at
    then (
      advance t;
      let mode = mode_expr t in
      located
        ~loc:(Loc.merge inner.loc mode.loc)
        (Type_expr.Modality (inner, mode)))
    else inner
;;

(* [parsed] is told the arguments parsed so far, as they are parsed. An
   exception's arguments are always global, so have no modality. *)
let constructor_args ?(parsed = ignore) ~exception_ t =
  if is t Of
  then (
    advance t;
    let rec args acc =
      let arg = maybe_modality t ~ty:type_app in
      (match arg.txt with
       | Modality _ when exception_ ->
         fail
           arg.loc
           "an exception's arguments are always global, and have no modality"
       | _ -> ());
      let acc = arg :: acc in
      parsed (List.rev acc);
      match peek t with
      | At ->
        fail
          (loc t)
          (if exception_
           then "an exception's arguments have no mode, they are always global"
           else
             "a constructor's argument has no mode: to make it always global, \
              write `t @@ global`")
      | Star ->
        advance t;
        args acc
      | Arrow ->
        fail
          (loc t)
          "a constructor argument of function type must be parenthesized: `C \
           of (a -> b)`"
      | _ -> List.rev acc
    in
    args [])
  else []
;;

(* [parsed] is told the members parsed so far, including the one being parsed
   once it is named, as they are parsed. *)
let type_kind t ~(parsed : Type_decl.Kind.t -> unit) : Type_decl.Kind.t =
  match peek t, peek_at t 1 with
  | Splice, _ ->
    let start = loc t in
    advance t;
    let e = postfix t in
    (match peek t with
     | Star | Arrow ->
       fail
         (loc t)
         (sprintf
            "a type splice `.~e` defines the whole type: to splice part of an \
             alias, write it in parentheses, as in `type t = (.~e * u)`")
     | _ -> ());
    Splice (since t start e)
  | Uident _, Dot -> Alias (type_expr t)
  | Uident _, Lparen
    when match peek_at t 2 with
         | Uident _ | Root -> true
         | _ -> false -> Alias (type_expr t)
  | (Bar | Uident _), _ ->
    let leading_bar = is t Bar in
    if leading_bar then advance t;
    (match peek t with
     | Uident _ ->
       let rec loop acc =
         let name = uident t ~what:"a constructor name" in
         let parsed_args args =
           parsed (Variant (List.rev ((name, args) :: acc)))
         in
         parsed_args [];
         let acc =
           (name, constructor_args t ~exception_:false ~parsed:parsed_args)
           :: acc
         in
         parsed (Variant (List.rev acc));
         if is t Bar
         then (
           advance t;
           loop acc)
         else List.rev acc
       in
       Variant (loop [])
     | _ -> Variant [])
  | Lbrace, Lident _ ->
    let fields = ref [] in
    Record
      (delimited t ~opener:Lbrace ~close:Rbrace ~sep:Semi ~item:(fun t ->
         let name = lident t ~what:"a field name" in
         (* For the name, whose type is never looked at. *)
         let missing = located ~loc:name.loc (Type_expr.Tuple []) in
         parsed (Record (List.rev ((name, missing) :: !fields)));
         expect t Colon;
         let field = name, maybe_modality t ~ty:type_expr in
         fields := field :: !fields;
         parsed (Record (List.rev !fields));
         field))
  | _ -> Alias (type_expr t)
;;

(* [salvage] is told what parsed of it so far, as it is parsed. *)
let type_decl ?(allow_unsized = true) t ~salvage : Type_decl.t =
  let nonrec_ = nonrec_ t in
  let name = type_lident t ~what:"a type name" in
  let salvage params kind =
    salvage { Type_decl.name; params; kind = Malformed kind; nonrec_ }
  in
  salvage [] Abstract;
  let params =
    if is t Lbracket && not (any_attribute_ahead t)
    then (
      let params =
        delimited t ~opener:Lbracket ~close:Rbracket ~sep:Comma ~item:type_param
      in
      if List.is_empty params
      then fail (prev_loc t) "expected a type parameter, found `]`";
      params)
    else []
  in
  salvage params Abstract;
  let kind =
    if is t Equal
    then (
      advance t;
      type_kind t ~parsed:(salvage params))
    else if allow_unsized && is t Colon
    then (
      advance t;
      match peek t with
      | Lident "unsized" ->
        advance t;
        Abstract_unsized
      | _ -> expected t "`unsized`")
    else Abstract
  in
  salvage params kind;
  { name; params; kind; nonrec_ }
;;

let optional_type_params t =
  if is t Lbracket && not (any_attribute_ahead t)
  then (
    let params =
      delimited t ~opener:Lbracket ~close:Rbracket ~sep:Comma ~item:type_param
    in
    if List.is_empty params
    then fail (prev_loc t) "expected a type parameter, found `]`";
    params)
  else []
;;

(* What follows a skipped lexeme in a toplevel parsed as if it were not there,
   so the toplevel is salvaged as if it were a syntax error. Those in a [struct]
   are in the toplevels in it. *)
let with_lex_errors t (toplevel : Toplevel.t) ~start =
  let start = t.tokens.(start).loc.start.#offset in
  let stop = (loc t).start.#offset in
  match toplevel.txt, t.salvage with
  | ( ( Module _
      | Sealed_module _
      | Functor _
      | Module_apply _
      | Implicit_module _
      | Module_splice (_, _, Some _)
      | Include (_, Some _) )
    , _ )
  | _, None -> toplevel
  | _, Some desc ->
    if Array.binary_search
         t.lex_errors
         ~compare:Int.compare
         `First_greater_than_or_equal_to
         start
       |> function
       | None -> false
       | Some i -> t.lex_errors.(i) < stop
    then { toplevel with txt = desc (expr_at ~loc:toplevel.loc Error) }
    else toplevel
;;

let first_on_line t i =
  i = 0 || t.tokens.(i).loc.start.#line > t.tokens.(i - 1).loc.stop.#line
;;

(* Whether the token at [i] is a toplevel keyword or [[@@@] first on its line
   and not indented more than [col]. *)
let starts_toplevel_at t i ~col =
  let token i =
    if i < Array.length t.tokens then t.tokens.(i).token else Token.Eof
  in
  match token i with
  | Let
  | Type
  | Exception
  | External
  | Module
  | Implicit
  | Module_inline
  | Include
  | Include_inline
  | Let_expect_test
  | Let_bench
  | Percent_percent_apply ->
    first_on_line t i && t.tokens.(i).loc.start.#col <= col
  | Lident "default" when Token.equal (token (i + 1)) Percent_apply ->
    first_on_line t i && t.tokens.(i).loc.start.#col <= col
  | Lbracket ->
    (match token (i + 1), token (i + 2) with
     | At_at, At -> first_on_line t i && t.tokens.(i).loc.start.#col <= col
     | _ -> false)
  | _ -> false
;;

(* The index of the first token from [from] that starts a toplevel not indented
   more than [col], or of [Eof]. *)
let next_toplevel t ~from ~col =
  let rec go i =
    incr t.steps;
    match t.tokens.(i).token with
    | Eof -> i
    | _ when starts_toplevel_at t i ~col -> i
    | _ -> go (i + 1)
  in
  go from
;;

let closer : Token.t -> Token.t option = function
  | Lparen -> Some Rparen
  | Lbracket | Expect_open | Generated_open | Dot_lbracket -> Some Rbracket
  | Lbracket_bar -> Some Bar_rbracket
  | Lbrace | Dot_lbrace -> Some Rbrace
  | Quote_open -> Some Quote_close
  | Struct | Sig -> Some End
  | Module_inline | Include_inline -> Some End_inline
  | _ -> None
;;

(* The innermost bracket opened from [start] and not closed before [stop], with
   its closer, if any. *)
let unclosed t ~start ~stop =
  let rec go i open_ =
    incr t.steps;
    if i >= stop
    then List.hd open_
    else (
      let ({ token; loc } : Lexer.Located.t) = t.tokens.(i) in
      match closer token, token with
      | Some closer, _ -> go (i + 1) ((token, loc, closer) :: open_)
      | ( None
        , ( Rparen
          | Rbracket
          | Bar_rbracket
          | Rbrace
          | Quote_close
          | End
          | End_inline ) ) ->
        go (i + 1) (List.tl open_ |> Option.value ~default:[])
      | None, _ -> go (i + 1) open_)
  in
  go start []
;;

let rec toplevel t : Toplevel.t =
  if floating_attribute_ahead t
  then (
    let attribute = attribute t ~position:Floating in
    located ~loc:attribute.loc (Toplevel.Attribute attribute.txt))
  else item_attributes t (item t)

(* [item [@@a] [@@b]]: the item with the attributes following it. *)
and item_attributes t (item : Toplevel.t) =
  if item_attribute_ahead t
  then (
    salvage t (fun _ -> item.txt);
    let attribute = attribute t ~position:Item in
    item_attributes
      t
      (located
         ~loc:(Loc.merge item.loc attribute.loc)
         (Toplevel.Attributed (item, attribute.txt))))
  else item

and item t : Toplevel.t =
  let start = loc t in
  let wrap_apply macros (tl : Toplevel.t) =
    List.fold_right macros ~init:tl ~f:(fun m acc ->
      since t start (Toplevel.Apply (m, acc)))
  in
  match peek t with
  | Let ->
    advance t;
    let macro = maybe_apply_macros t in
    if is t Mut
    then (
      let binder, annot, equal = mut_binding t in
      let name =
        match binder with
        | Name name -> name
        | Wildcard loc -> located ~loc "_"
      in
      if is t In
      then
        fail
          (loc t)
          "unexpected `in`: a toplevel `let` is a declaration, without `in`";
      wrap_apply macro (since t start (Toplevel.Let_mut (name, annot, equal))))
    else (
      let nonrec_ = let_nonrec t in
      let let_ name implicit_params params annot body : Toplevel.desc =
        if nonrec_
        then Let_nonrec (name, implicit_params, params, annot, body)
        else Let (name, implicit_params, params, annot, body)
      in
      let name =
        match binding_name t with
        | Name name -> name
        | Wildcard loc -> located ~loc "_"
      in
      salvage t (fun error -> let_ name [] [] Annot.none error);
      let implicit_params = implicit_params t in
      salvage t (fun error -> let_ name implicit_params [] Annot.none error);
      let params = params t in
      salvage t (fun error -> let_ name implicit_params params Annot.none error);
      let annot = annot t in
      salvage t (fun error -> let_ name implicit_params params annot error);
      expect t Equal;
      let equal = expr t in
      if is t In
      then (
        salvage t (fun _ -> let_ name implicit_params params annot equal);
        fail
          (loc t)
          "unexpected `in`: a toplevel `let` is a declaration, without `in`");
      wrap_apply
        macro
        (since t start (let_ name implicit_params params annot equal)))
  | Type ->
    advance t;
    let macro = maybe_apply_macros t in
    let decl =
      type_decl t ~salvage:(fun decl -> salvage t (fun _ -> Type decl))
    in
    wrap_apply macro (since t start (Toplevel.Type decl))
  | Exception ->
    advance t;
    let macro = maybe_apply_macros t in
    let name = uident t ~what:"a constructor name" in
    let parsed args = salvage t (fun _ -> Malformed_exception (name, args)) in
    parsed [];
    let args = constructor_args t ~exception_:true ~parsed in
    wrap_apply macro (since t start (Toplevel.Exception (name, args)))
  | External ->
    advance t;
    let macro = maybe_apply_macros t in
    let name = lident t ~what:"the external's name" in
    expect t Colon;
    let ty = type_expr t in
    expect t Equal;
    let symbol =
      match peek t with
      | String s ->
        let loc = loc t in
        advance t;
        located ~loc s
      | _ -> expected t "the external's C symbol, a string"
    in
    wrap_apply macro (since t start (Toplevel.External { name; ty; symbol }))
  | Implicit ->
    advance t;
    expect t Module;
    let macro = maybe_apply_macros t in
    let name = uident t ~what:"an implicit module name" in
    let type_params = optional_type_params t in
    let implicit_params = implicit_params t in
    let mty =
      if is t Colon
      then (
        advance t;
        Some (module_type t))
      else None
    in
    expect t Equal;
    let rhs : Implicit_module_rhs.t =
      match peek t with
      | Uident _ | Root ->
        let target =
          uppercase_path ~applications:`Not_last t ~what:"a module"
        in
        (match module_args t with
         | [] -> Implicit_alias target
         | args -> Implicit_apply { functor_ = target; args })
      | _ ->
        let struct_loc = loc t in
        if Option.is_none mty
        then
          fail
            struct_loc
            "an `implicit module` with a `struct ... end` body requires a \
             signature annotation `: S`";
        expect t Struct;
        let toplevels = toplevels t ~in_struct:true in
        close_recovering t Token.End ~opener:Token.Struct ~open_loc:struct_loc;
        Implicit_struct toplevels
    in
    wrap_apply
      macro
      (since
         t
         start
         (Toplevel.Implicit_module
            { name; type_params; implicit_params; mty; rhs }))
  | Module ->
    advance t;
    if is t Type
    then (
      advance t;
      let macro = maybe_apply_macros t in
      let name = uident t ~what:"a module type name" in
      expect t Equal;
      wrap_apply
        macro
        (since t start (Toplevel.Module_type (name, module_type t))))
    else (
      let macro = maybe_apply_macros t in
      let name = uident t ~what:"a module name" in
      let inner =
        match peek t with
        | Lparen ->
          let params = functor_params t in
          let result =
            if is t Colon
            then (
              advance t;
              Some (module_type t))
            else None
          in
          expect t Equal;
          let body = struct_ t in
          since
            t
            start
            (Toplevel.Functor
               { name; params; result; body = (body : _ Located.t).txt })
        | Colon ->
          advance t;
          let mty = module_type t in
          expect t Equal;
          (match peek t with
           | Uident _ ->
             let target =
               uppercase_path ~applications:`Not_last t ~what:"a module"
             in
             (match module_args t with
              | [] ->
                since t start (Toplevel.Module_alias (name, Some mty, target))
              | args ->
                since
                  t
                  start
                  (Toplevel.Module_apply
                     { name; mty = Some mty; functor_ = target; args }))
           | _ ->
             let struct_loc = loc t in
             expect t Struct;
             let toplevels = toplevels t ~in_struct:true in
             close_recovering
               t
               Token.End
               ~opener:Token.Struct
               ~open_loc:struct_loc;
             since
               t
               start
               (Toplevel.Sealed_module (name, mty, Struct toplevels)))
        | _ ->
          salvage t (fun error -> Module_splice (name, error, None));
          expect t Equal;
          (match peek t with
           | Splice ->
             let expr = declaration_splice t in
             let expansion =
               expansion t ~keyword:Token.Module ~open_loc:start
             in
             since t start (Toplevel.Module_splice (name, expr, expansion))
           | Uident _ ->
             let target =
               uppercase_path ~applications:`Not_last t ~what:"a module"
             in
             (match module_args t with
              | [] -> since t start (Toplevel.Module_alias (name, None, target))
              | args ->
                since
                  t
                  start
                  (Toplevel.Module_apply
                     { name; mty = None; functor_ = target; args }))
           | Functor ->
             advance t;
             let rec params acc =
               let acc = acc @ functor_params t in
               expect t Arrow;
               if is t Functor
               then (
                 advance t;
                 params acc)
               else acc
             in
             let params = params [] in
             let body = struct_ t in
             since
               t
               start
               (Toplevel.Functor
                  { name; params; result = None; body = body.txt })
           | _ ->
             let struct_loc = loc t in
             expect t Struct;
             let toplevels = toplevels t ~in_struct:true in
             close_recovering
               t
               Token.End
               ~opener:Token.Struct
               ~open_loc:struct_loc;
             since t start (Toplevel.Module (name, toplevels)))
      in
      wrap_apply macro inner)
  | Module_inline ->
    advance t;
    let macro = maybe_apply_macros t in
    let name = uident t ~what:"a module name" in
    salvage t (fun error ->
      (wrap_apply
         macro
         (since t start (Toplevel.Module_splice (name, error, None))))
        .txt);
    expect t Equal;
    (match peek t with
     | Splice ->
       let expr = declaration_splice t in
       let expansion =
         expansion t ~keyword:Token.Module_inline ~open_loc:start
       in
       wrap_apply
         macro
         (since t start (Toplevel.Module_splice (name, expr, expansion)))
     | _ -> expected t "a declaration splice `.~e` after `module%inline M =`")
  | Include ->
    advance t;
    (match maybe_apply_macros t with
     | _ :: _ as macros ->
       if is t Lparen && Token.equal (peek_at t 1) Struct
       then (
         let open_loc = loc t in
         advance t;
         let struct_loc = loc t in
         advance t;
         let items = toplevels t ~in_struct:true in
         close_recovering t Token.End ~opener:Token.Struct ~open_loc:struct_loc;
         close t Token.Rparen ~opener:Token.Lparen ~open_loc;
         let outer = List.drop_last_exn macros in
         let last = List.last_exn macros in
         wrap_apply outer (since t start (Toplevel.Include_apply (last, items))))
       else (
         salvage t (fun error ->
           (wrap_apply macros (since t start (Toplevel.Include (error, None))))
             .txt);
         match peek t with
         | Splice ->
           let expr = declaration_splice t in
           wrap_apply macros (since t start (Toplevel.Include (expr, None)))
         | _ ->
           expected
             t
             "a block `(struct ... end)` or declaration splice `.~e` after \
              `include%apply`")
     | [] ->
       (match peek t with
        | Splice ->
          salvage t (fun error -> Include (error, None));
          let expr = declaration_splice t in
          let expansion = expansion t ~keyword:Token.Include ~open_loc:start in
          since t start (Toplevel.Include (expr, expansion))
        | _ ->
          salvage t (fun error -> Include (error, None));
          expected t "a declaration splice `.~e` after `include`"))
  | Include_inline ->
    advance t;
    let macro = maybe_apply_macros t in
    salvage t (fun error ->
      (wrap_apply macro (since t start (Toplevel.Include (error, None)))).txt);
    (match peek t with
     | Splice ->
       let expr = declaration_splice t in
       let expansion =
         expansion t ~keyword:Token.Include_inline ~open_loc:start
       in
       wrap_apply macro (since t start (Toplevel.Include (expr, expansion)))
     | _ -> expected t "a declaration splice `.~e` after `include%inline`")
  | Lident "default" when Token.equal (peek_at t 1) Percent_apply ->
    advance t;
    advance t;
    since t start (Toplevel.Default_apply (macro_target t))
  | Percent_percent_apply ->
    advance t;
    since t start (Toplevel.Apply_rest (macro_target t))
  | Let_expect_test ->
    advance t;
    let macro = maybe_apply_macros t in
    let name =
      match peek t with
      | String s ->
        let loc = loc t in
        advance t;
        located ~loc s
      | _ -> expected t "the name of the test, a string"
    in
    salvage t (fun body ->
      (wrap_apply macro (since t start (Toplevel.Expect_test { name; body })))
        .txt);
    expect t Equal;
    let body = expr t in
    wrap_apply macro (since t start (Toplevel.Expect_test { name; body }))
  | Let_bench ->
    advance t;
    let macro = maybe_apply_macros t in
    let name =
      match peek t with
      | String s ->
        let loc = loc t in
        advance t;
        located ~loc s
      | _ -> expected t "the name of the benchmark, a string"
    in
    salvage t (fun body ->
      (wrap_apply
         macro
         (since t start (Toplevel.Bench { name; param = None; body })))
        .txt);
    let param =
      match peek t with
      | Lident _ ->
        let name = lident t ~what:"a parameter" in
        expect t In;
        let open_loc = loc t in
        (match List.map (fst (list_items t ~item:entry_value)) ~f:snd with
         | [] -> fail open_loc "a parameterised benchmark needs an argument"
         | args -> Some { Bench_param.name; args })
      | _ -> None
    in
    salvage t (fun body ->
      (wrap_apply macro (since t start (Toplevel.Bench { name; param; body })))
        .txt);
    expect t Equal;
    let body = expr t in
    wrap_apply macro (since t start (Toplevel.Bench { name; param; body }))
  | _ ->
    expected
      t
      "a declaration (`let`, `type`, `exception`, `module` or `include`)"

(* The next toplevel after the broken one at [start]: the next toplevel keyword
   first on its line and not indented more than the broken one, or, in a
   [struct], the [end] closing it, by nesting or by being less indented.
   Unmatched closing brackets are skipped. *)
and resync t ~start ~in_struct =
  let col = t.tokens.(start).loc.start.#col in
  let rec go i ~depth =
    incr t.steps;
    let ({ token; loc } : Lexer.Located.t) = t.tokens.(i) in
    match token with
    | Eof -> i
    | _ when starts_toplevel_at t i ~col -> i
    | (End | End_inline)
      when in_struct && first_on_line t i && loc.start.#col < col -> i
    | token when Option.is_some (closer token) -> go (i + 1) ~depth:(depth + 1)
    | (End | End_inline) when in_struct && depth = 0 -> i
    | Rparen | Rbracket | Rbrace | End | End_inline | Quote_close ->
      go (i + 1) ~depth:(Int.max 0 (depth - 1))
    | _ -> go (i + 1) ~depth
  in
  go (start + 1) ~depth:0

(* [.~e], the declarations [e] generates. *)
and declaration_splice t =
  advance t;
  postfix t

(* After [include%inline] or [module%inline], the declarations up to
   [end%inline], from the end of the splice (and comments on its line) to the
   start of [end%inline]. *)
and expansion t ~(keyword : Token.t) ~open_loc =
  match keyword with
  | Module_inline | Include_inline ->
    let splice_end = (prev_loc t).stop in
    let last_comment =
      Array.fold t.comments ~init:None ~f:(fun last (comment : Comment.t) ->
        if comment.next_token = t.pos
           && comment.loc.start.#line = splice_end.#line
           && comment.loc.start.#offset >= splice_end.#offset
        then Some comment
        else last)
    in
    let start =
      match last_comment with
      | Some comment -> comment.loc.stop
      | None -> splice_end
    in
    let toplevels = toplevels t ~in_struct:true in
    let end_loc = loc t in
    close_recovering t End_inline ~opener:keyword ~open_loc;
    Some (located ~loc:{ end_loc with start; stop = end_loc.start } toplevels)
  | _ -> None

(* [(X : S) (Y : T)]: at least one. *)
and functor_params t =
  let rec go acc =
    match peek t with
    | Lparen ->
      let open_loc = loc t in
      advance t;
      let name = uident t ~what:"a functor parameter's name" in
      expect t Colon;
      let mty = module_type t in
      close t Rparen ~opener:Lparen ~open_loc;
      go ((name, mty) :: acc)
    | _ when List.is_empty acc -> expected t "a functor parameter `(X : S)`"
    | _ -> List.rev acc
  in
  go []

(* [struct ... end]. *)
and struct_ t =
  let start = loc t in
  expect t Struct;
  let toplevels = toplevels t ~in_struct:true in
  close_recovering t Token.End ~opener:Token.Struct ~open_loc:start;
  since t start toplevels

(* The arguments of a functor application: [(P)] or [(struct ... end)], any
   number. *)
and module_args t =
  match peek t with
  | Lparen ->
    let open_loc = loc t in
    advance t;
    let arg : Module_arg.t =
      match peek t with
      | Struct -> Arg_struct (struct_ t)
      | _ -> Arg_path (uppercase_path t ~what:"a module or `struct`")
    in
    close t Rparen ~opener:Lparen ~open_loc;
    arg :: module_args t
  | _ -> []

and module_expr_unpack t : Module_expr.t =
  let start = loc t in
  expect t Lparen;
  expect t Val;
  let e = expr t in
  let mty =
    if is t Colon
    then (
      advance t;
      Some (module_type t))
    else None
  in
  close t Rparen ~opener:Lparen ~open_loc:start;
  since t start (Module_expr.Unpack (e, mty))

and module_expr t : Module_expr.t =
  let start = loc t in
  let base =
    match peek t with
    | Struct ->
      let items = struct_ t in
      since t start (Module_expr.Struct items.txt)
    | Lparen when Token.equal (peek_at t 1) Val -> module_expr_unpack t
    | Lparen ->
      advance t;
      let me = module_expr t in
      let me =
        if is t Colon
        then (
          advance t;
          let mty = module_type t in
          since t start (Module_expr.Constrained (me, mty)))
        else me
      in
      close t Rparen ~opener:Lparen ~open_loc:start;
      since t start me.txt
    | Uident _ | Root ->
      let p = uppercase_path ~applications:`Not_last t ~what:"a module" in
      since t start (Module_expr.Path p)
    | _ -> expected t "a module expression"
  in
  let rec apply acc =
    match peek t with
    | Lparen when Token.equal (peek_at t 1) Val ->
      let arg = module_expr_unpack t in
      apply (since t start (Module_expr.Apply (acc, arg)))
    | Lparen ->
      let open_loc = loc t in
      advance t;
      let arg = module_expr t in
      let arg =
        if is t Colon
        then (
          advance t;
          let mty = module_type t in
          since t open_loc (Module_expr.Constrained (arg, mty)))
        else arg
      in
      close t Rparen ~opener:Lparen ~open_loc;
      apply (since t start (Module_expr.Apply (acc, arg)))
    | _ -> acc
  in
  apply base

(* [S], [sig ... end] or [(mty)], then any [with] constraints, or
   [functor (X : S) -> T]. *)
and module_type t : Module_type.t =
  let start = loc t in
  match peek t with
  | Functor ->
    advance t;
    let params = functor_params t in
    expect t Arrow;
    let result = module_type t in
    List.fold_right params ~init:result ~f:(fun param result ->
      since t start (Module_type.Functor (param, result)))
  | _ -> module_type_with t ~start

and module_type_with t ~start : Module_type.t =
  let base =
    match peek t with
    | Sig ->
      let sig_loc = loc t in
      advance t;
      let rec items acc =
        match peek t with
        | End | Eof -> List.rev acc
        | _ -> items (sig_item t :: acc)
      in
      let items = items [] in
      close_recovering t Token.End ~opener:Token.Sig ~open_loc:sig_loc;
      since t start (Module_type.Sig items)
    | Lparen ->
      advance t;
      let mty = module_type t in
      expect t Rparen;
      mty
    | _ ->
      let path = uppercase_path t ~what:"a module type" in
      since t start (Module_type.Path path.txt)
  in
  constraints t ~start base

and constraints t ~start mty =
  if is t With
  then (
    advance t;
    let constraint_ : Module_type.Constraint.t =
      match peek t with
      | Type ->
        advance t;
        let rec modules acc =
          match peek t, peek_at t 1 with
          | Uident _, Dot ->
            let name = uident t ~what:"a module name" in
            advance t;
            modules (name :: acc)
          | _ -> List.rev acc
        in
        let modules = modules [] in
        let decl = type_decl ~allow_unsized:false t ~salvage:ignore in
        (match decl.kind with
         | Alias _ -> ()
         | _ -> fail (prev_loc t) "expected `type t = ty` after `with`");
        With_type (modules, decl)
      | Module ->
        advance t;
        let name = uident t ~what:"a module name" in
        expect t Equal;
        With_module (name, uppercase_path t ~what:"a module")
      | _ -> expected t "`type` or `module` after `with`"
    in
    constraints t ~start (since t start (Module_type.With (mty, constraint_))))
  else mty

and sig_items_until_end t =
  let rec items acc =
    match peek t with
    | End | Eof -> List.rev acc
    | _ -> items (sig_item t :: acc)
  in
  items []

and sig_item t : Module_type.Item.t =
  let start = loc t in
  let wrap_apply macros (item : Module_type.Item.t) =
    List.fold_right macros ~init:item ~f:(fun m acc ->
      since t start (Module_type.Item.Apply (m, acc)))
  in
  match peek t with
  | Type ->
    advance t;
    let macro = maybe_apply_macros t in
    wrap_apply
      macro
      (since t start (Module_type.Item.Type (type_decl t ~salvage:ignore)))
  | Val ->
    advance t;
    let macro = maybe_apply_macros t in
    let mut_ = is t Mut in
    if mut_ then advance t;
    let name = lident t ~what:"a value name" in
    expect t Colon;
    let ty = maybe_modality t ~ty:type_expr in
    (* [where] and [with] are of the type inside the modality. *)
    let under_modality ty ~f : Type_expr.t =
      match ty.Located.txt with
      | Type_expr.Modality (inner, mode) ->
        located
          ~loc:(Loc.merge ty.loc (prev_loc t))
          (Type_expr.Modality (f inner, mode))
      | _ -> f ty
    in
    let ty =
      if is t (Lident "where")
      then (
        advance t;
        let bounds = type_bounds t in
        under_modality ty ~f:(fun inner ->
          located
            ~loc:(Loc.merge inner.loc (prev_loc t))
            (Type_expr.Bounded (inner, bounds))))
      else ty
    in
    let ty =
      if is t With
      then (
        advance t;
        let constraints = mode_constraints t in
        under_modality ty ~f:(fun inner ->
          located
            ~loc:(Loc.merge inner.loc (prev_loc t))
            (Type_expr.Constrained (inner, constraints))))
      else ty
    in
    wrap_apply macro (since t start (Module_type.Item.Val { name; mut_; ty }))
  | Exception ->
    advance t;
    let macro = maybe_apply_macros t in
    let name = uident t ~what:"a constructor name" in
    let args = constructor_args t ~exception_:true in
    wrap_apply macro (since t start (Module_type.Item.Exception (name, args)))
  | Module ->
    advance t;
    if is t Type
    then (
      advance t;
      let macro = maybe_apply_macros t in
      let name = uident t ~what:"a module type name" in
      expect t Equal;
      wrap_apply
        macro
        (since t start (Module_type.Item.Module_type (name, module_type t))))
    else (
      let macro = maybe_apply_macros t in
      let name = uident t ~what:"a module name" in
      let inner =
        match peek t with
        | Equal ->
          advance t;
          let target = uppercase_path ~applications:`Yes t ~what:"a module" in
          since t start (Module_type.Item.Module_alias (name, target))
        | Lparen ->
          let params = functor_params t in
          expect t Colon;
          let result = module_type t in
          since
            t
            start
            (Module_type.Item.Module
               ( name
               , List.fold_right params ~init:result ~f:(fun param result ->
                   since t start (Module_type.Functor (param, result))) ))
        | _ ->
          expect t Colon;
          since t start (Module_type.Item.Module (name, module_type t))
      in
      wrap_apply macro inner)
  | Implicit ->
    advance t;
    expect t Module;
    let macro = maybe_apply_macros t in
    let name = uident t ~what:"an implicit module name" in
    let type_params = optional_type_params t in
    let implicit_params = implicit_params t in
    expect t Colon;
    let mty = module_type t in
    let fallback =
      if item_attribute_ahead t
      then (
        let attr = attribute t ~position:Item in
        if String.equal attr.txt.name.txt "implicit.fallback"
        then true
        else fail attr.loc "Expected `[@@implicit.fallback]`")
      else false
    in
    wrap_apply
      macro
      (since
         t
         start
         (Module_type.Item.Implicit_module
            { name; type_params; implicit_params; mty; fallback }))
  | Include ->
    advance t;
    (match maybe_apply_macros t with
     | _ :: _ as macros ->
       if is t Lparen && Token.equal (peek_at t 1) Sig
       then (
         let open_loc = loc t in
         advance t;
         let sig_loc = loc t in
         advance t;
         let items = sig_items_until_end t in
         close_recovering t Token.End ~opener:Token.Sig ~open_loc:sig_loc;
         close t Token.Rparen ~opener:Token.Lparen ~open_loc;
         let outer = List.drop_last_exn macros in
         let last = List.last_exn macros in
         wrap_apply
           outer
           (since t start (Module_type.Item.Include_apply (last, items))))
       else (
         let inner =
           match peek t with
           | Splice ->
             let expr = declaration_splice t in
             since t start (Module_type.Item.Include_splice expr)
           | _ -> since t start (Module_type.Item.Include (module_type t))
         in
         wrap_apply macros inner)
     | [] ->
       (match peek t with
        | Splice ->
          let expr = declaration_splice t in
          since t start (Module_type.Item.Include_splice expr)
        | _ -> since t start (Module_type.Item.Include (module_type t))))
  | Lident "default" when Token.equal (peek_at t 1) At_at ->
    advance t;
    let at_at_loc = loc t in
    fail
      (Loc.merge start at_at_loc)
      "`default @@ ...` is not valid; use `default %apply.Stag.Sig.const_vals` \
       or `default %apply.(Stag.Sig.modality [...])`"
  | Lident "default" when Token.equal (peek_at t 1) Percent_apply ->
    advance t;
    advance t;
    since t start (Module_type.Item.Default_apply (macro_target t))
  | Percent_percent_apply ->
    advance t;
    since t start (Module_type.Item.Apply_rest (macro_target t))
  | _ -> expected t "a signature item"

and close_recovering t (token : Token.t) ~(opener : Token.t) ~open_loc =
  match t.errors with
  | None -> close t token ~opener ~open_loc
  | Some errors ->
    (try close t token ~opener ~open_loc with
     | Syntax_error (loc, message) ->
       Queue.enqueue errors (Syntax { loc; message }))

and toplevels t ~in_struct =
  let stop () =
    match peek t with
    | Eof -> true
    | End | End_inline -> in_struct || Option.is_none t.errors
    | _ -> false
  in
  match t.errors with
  | None ->
    let rec loop acc =
      if stop () then List.rev acc else loop (toplevel t :: acc)
    in
    loop []
  | Some errors ->
    let no_limit = Array.length t.tokens - 1 in
    let outer_limit = t.limit in
    let outer_col = t.col in
    let outer_salvage = t.salvage in
    (* Unless the declarations in it are not indented more than it. *)
    let limit = if t.limit = t.pos then no_limit else t.limit in
    let rec loop acc =
      t.limit <- limit;
      if stop ()
      then List.rev acc
      else (
        let start = t.pos in
        t.salvage <- None;
        t.col <- t.tokens.(start).loc.start.#col;
        t.limit <- Int.min limit (next_toplevel t ~from:(start + 1) ~col:t.col);
        match
          match peek t with
          | (Rparen | Rbracket | Rbrace | Quote_close | End | End_inline) as
            token -> fail (loc t) (sprintf "unmatched %s" (describe token))
          | _ -> toplevel t
        with
        | toplevel -> loop (with_lex_errors t toplevel ~start :: acc)
        | exception Syntax_error (loc, message) ->
          let message =
            match
              t.pos = t.limit
              && t.limit < Array.length t.tokens - 1
              && Loc.equal loc t.tokens.(t.limit).loc
            with
            | false -> message
            | true ->
              (match unclosed t ~start ~stop:t.limit with
               | None -> message
               | Some (opener, open_loc, closer) ->
                 sprintf
                   "expected %s to close this %s (opened at %d:%d), found %s"
                   (describe closer)
                   (describe opener)
                   open_loc.start.#line
                   open_loc.start.#col
                   (describe (found t)))
          in
          Queue.enqueue errors (Syntax { loc; message });
          let salvage = t.salvage in
          t.pos <- resync t ~start ~in_struct;
          let loc = Loc.merge t.tokens.(start).loc (prev_loc t) in
          (match salvage with
           | None -> loop acc
           | Some desc -> loop (located ~loc (desc (expr_at ~loc Error)) :: acc)))
    in
    let toplevels = loop [] in
    t.salvage <- outer_salvage;
    t.col <- outer_col;
    t.limit
    <- (if outer_limit = no_limit || t.pos <= outer_limit
        then outer_limit
        else next_toplevel t ~from:t.pos ~col:outer_col);
    toplevels
;;

let create ~tokens ~comments ~errors ~lex_errors ~steps =
  { tokens
  ; comments = Array.of_list comments
  ; pos = 0
  ; bare_tuple_end = -1
  ; errors
  ; salvage = None
  ; lex_errors
  ; limit = Array.length tokens - 1
  ; col = 0
  ; steps
  ; spliced_expr = postfix
  ; struct_toplevels = toplevels ~in_struct:true
  ; module_type
  ; module_expr
  }
;;

let run_with_comments ?(steps = ref 0) ~file source f =
  match Lexer.tokenize_with_comments ~file source with
  | Error error -> Result.Error (Error.Lex error)
  | Ok (tokens, comments) ->
    let t = create ~tokens ~comments ~errors:None ~lex_errors:[||] ~steps in
    (match
       let result = f t in
       (match peek t with
        | Eof -> ()
        | (Rparen | Rbracket | Rbrace | Quote_close | Greater | End | End_inline)
          as token -> fail (loc t) (sprintf "unmatched %s" (describe token))
        | _ -> expected t "end of file");
       result
     with
     | result -> Ok (result, tokens, comments)
     | exception Syntax_error (loc, message) -> Error (Syntax { loc; message }))
;;

let run ?steps ~file source f =
  Result.map (run_with_comments ?steps ~file source f) ~f:(fun (result, _, _) ->
    result)
;;

let program ~file source =
  Timings.record Parse (fun () -> run ~file source (toplevels ~in_struct:false))
;;

let program_with_comments ~file source =
  run_with_comments ~file source (toplevels ~in_struct:false)
;;

let expr ~file source = run ~file source expr
let pattern ~file source = run ~file source pattern
let type_expr ~file source = run ~file source type_expr

let recover ~steps ~file source =
  let { Lexer.Recovered.tokens; comments; errors = lex_errors } =
    Lexer.tokenize_recovering ~file source
  in
  let skipped =
    List.filter lex_errors ~f:Lexer.Error.skipped
    |> List.map ~f:(fun (error : Lexer.Error.t) -> error.loc)
  in
  match lex_errors, run ~steps ~file source (toplevels ~in_struct:false) with
  | [], Ok program -> program, []
  | _ ->
    let errors = Queue.create () in
    let t =
      create
        ~tokens
        ~comments
        ~errors:(Some errors)
        ~lex_errors:
          (List.map skipped ~f:(fun loc -> loc.start.#offset) |> Array.of_list)
        ~steps
    in
    let program = toplevels t ~in_struct:false in
    (* A syntax error at the token after a skipped lexeme is likely due to it. *)
    let after_skipped =
      List.filter_map skipped ~f:(fun loc ->
        Array.binary_search
          tokens
          ~compare:(fun (token : Lexer.Located.t) offset ->
            Int.compare token.loc.start.#offset offset)
          `First_greater_than_or_equal_to
          loc.stop.#offset
        |> Option.globalize Int.globalize
        |> Option.map ~f:(fun i -> tokens.(i).loc.start.#offset))
      |> Int.Set.of_list
    in
    let start (error : Error.t) = (Error.loc error).start.#offset in
    let errors =
      List.map lex_errors ~f:(fun error -> Error.Lex error)
      @ List.filter (Queue.to_list errors) ~f:(fun error ->
        not (Set.mem after_skipped (start error)))
      |> List.stable_sort ~compare:(Comparable.lift Int.compare ~f:start)
      |> List.remove_consecutive_duplicates
           ~which_to_keep:`First
           ~equal:(fun a b -> start a = start b)
    in
    program, errors
;;

let program_recovering ?(steps = ref 0) ~file source =
  Timings.record Parse (fun () -> recover ~steps ~file source)
;;

let interface_parts ?(parsed = ref []) t : Interface.t =
  let rec go acc =
    parsed := acc;
    match peek t with
    | Eof -> List.rev acc
    | Generated_open ->
      let start = loc t in
      advance t;
      let name =
        match peek t with
        | Uident _ -> Some (uident t ~what:"a module name")
        | Lident _ | Yield -> Some (type_lident t ~what:"a value or type name")
        | _ -> None
      in
      let rec items acc =
        match peek t with
        | Rbracket | Eof -> List.rev acc
        | _ -> items (sig_item t :: acc)
      in
      let items = items [] in
      close t Rbracket ~opener:Generated_open ~open_loc:start;
      let block =
        { Interface.Generated.name; items; loc = Loc.merge start (prev_loc t) }
      in
      go (Interface.Part.Generated block :: acc)
    | _ -> go (Interface.Part.Item (sig_item t) :: acc)
  in
  go []
;;

let interface ~file source = run ~file source (interface_parts ?parsed:None)

let interface_recovering ~file source =
  let parsed = ref [] in
  match run ~file source (interface_parts ~parsed) with
  | Ok interface -> interface, None
  | Error error -> List.rev !parsed, Some error
;;
