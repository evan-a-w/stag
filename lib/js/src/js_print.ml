open! Import
open Js_ast

let quote_string s =
  let buf = Buffer.create (String.length s + 2) in
  Buffer.add_char buf '"';
  String.iter s ~f:(fun c ->
    match c with
    | '\\' -> Buffer.add_string buf "\\\\"
    | '"' -> Buffer.add_string buf "\\\""
    | '\n' -> Buffer.add_string buf "\\n"
    | '\r' -> Buffer.add_string buf "\\r"
    | '\t' -> Buffer.add_string buf "\\t"
    | _ ->
      let code = Char.to_int c in
      if code >= 0x20 && code <= 0x7E
      then Buffer.add_char buf c
      else Buffer.add_string buf (sprintf "\\x%02x" code));
  Buffer.add_char buf '"';
  Buffer.contents buf
;;

let is_ident_start = function
  | 'a' .. 'z' | 'A' .. 'Z' | '_' | '$' -> true
  | _ -> false
;;

let is_ident_cont = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '$' -> true
  | _ -> false
;;

let is_valid_ident_name s =
  let len = String.length s in
  if len = 0 || not (is_ident_start s.[0])
  then false
  else (
    let rec loop i =
      if i >= len
      then true
      else if is_ident_cont s.[i]
      then loop (i + 1)
      else false
    in
    loop 1)
;;

let binop_prec : Binop.t -> int = function
  | Or -> 3
  | And -> 4
  | Bit_or -> 5
  | Bit_xor -> 6
  | Bit_and -> 7
  | Eq | Neq -> 8
  | Lt | Le | Gt | Ge | Instanceof | In -> 9
  | Shl | Shr | Ushr -> 10
  | Add | Sub -> 11
  | Mul | Div | Mod -> 12
;;

let binop_str : Binop.t -> string = function
  | Add -> "+"
  | Sub -> "-"
  | Mul -> "*"
  | Div -> "/"
  | Mod -> "%"
  | Eq -> "==="
  | Neq -> "!=="
  | Lt -> "<"
  | Le -> "<="
  | Gt -> ">"
  | Ge -> ">="
  | And -> "&&"
  | Or -> "||"
  | Bit_and -> "&"
  | Bit_or -> "|"
  | Bit_xor -> "^"
  | Shl -> "<<"
  | Shr -> ">>"
  | Ushr -> ">>>"
  | Instanceof -> "instanceof"
  | In -> "in"
;;

let rec expr_prec : Expr.t -> int = function
  | Raw _ -> 0
  | Seq [] -> 16
  | Seq [ e ] -> expr_prec e
  | Seq _ -> 1
  | Assign _ | Arrow _ | Ternary _ -> 2
  | Binop (op, _, _) -> binop_prec op
  | Unop _ -> 13
  | Int n when n < 0 -> 13
  | Bigint n when Int64.(n < 0L) -> 13
  | Fn _ -> 14
  | New _ -> 14
  | Call _ | Field _ | Index _ -> 15
  | Ident _
  | Int _
  | Bigint _
  | Bool _
  | String _
  | Null
  | Undefined
  | Array _
  | Object _
  | Object_spread _ -> 16
;;

let starts_with_minus : Expr.t -> bool = function
  | Int n -> n < 0
  | Bigint n -> Int64.(n < 0L)
  | Unop (Neg, _) -> true
  | _ -> false
;;

let rec starts_with_brace : Expr.t -> bool = function
  | Object _ | Object_spread _ -> true
  | Field (e, _) | Index (e, _) | Call (e, _) | Assign (e, _) ->
    expr_prec e >= 15 && starts_with_brace e
  | Ternary (e, _, _) -> expr_prec e >= 3 && starts_with_brace e
  | Binop (op, e, _) -> expr_prec e >= binop_prec op && starts_with_brace e
  | Seq (e :: _) -> expr_prec e >= 2 && starts_with_brace e
  | _ -> false
;;

let rec needs_stmt_parens : Expr.t -> bool = function
  | Object _ | Object_spread _ | Fn _ -> true
  | Field (e, _) | Index (e, _) | Call (e, _) | Assign (e, _) ->
    expr_prec e >= 15 && needs_stmt_parens e
  | Ternary (e, _, _) -> expr_prec e >= 3 && needs_stmt_parens e
  | Binop (op, e, _) -> expr_prec e >= binop_prec op && needs_stmt_parens e
  | Seq (e :: _) -> expr_prec e >= 2 && needs_stmt_parens e
  | _ -> false
;;

let rec contains_call_in_member_chain : Expr.t -> bool = function
  | Call _ -> true
  | Field (e, _) | Index (e, _) -> contains_call_in_member_chain e
  | _ -> false
;;

let add_indent buf level =
  for _ = 1 to level * 2 do
    Buffer.add_char buf ' '
  done
;;

let add_prop_key buf k =
  if String.equal k "__proto__"
  then Buffer.add_string buf "[\"__proto__\"]"
  else if is_valid_ident_name k
  then Buffer.add_string buf k
  else Buffer.add_string buf (quote_string k)
;;

let add_params buf params =
  Buffer.add_char buf '(';
  List.iteri params ~f:(fun i p ->
    if i > 0 then Buffer.add_string buf ", ";
    Buffer.add_string buf p);
  Buffer.add_char buf ')'
;;

let rec add_expr buf ~indent ~min_prec expr =
  let prec = expr_prec expr in
  let wrap = prec < min_prec in
  if wrap then Buffer.add_char buf '(';
  add_expr_unwrapped buf ~indent expr;
  if wrap then Buffer.add_char buf ')'

and add_expr_unwrapped buf ~indent = function
  | Expr.Ident id -> Buffer.add_string buf id
  | Int n -> Buffer.add_string buf (Int.to_string n)
  | Bigint n ->
    Buffer.add_string buf (Int64.to_string n);
    Buffer.add_char buf 'n'
  | Bool true -> Buffer.add_string buf "true"
  | Bool false -> Buffer.add_string buf "false"
  | String s -> Buffer.add_string buf (quote_string s)
  | Null -> Buffer.add_string buf "null"
  | Undefined -> Buffer.add_string buf "undefined"
  | Array items ->
    Buffer.add_char buf '[';
    List.iteri items ~f:(fun i item ->
      if i > 0 then Buffer.add_string buf ", ";
      add_expr buf ~indent ~min_prec:2 item);
    Buffer.add_char buf ']'
  | Object [] -> Buffer.add_string buf "{}"
  | Object fields ->
    Buffer.add_string buf "{ ";
    add_object_fields buf ~indent fields;
    Buffer.add_string buf " }"
  | Object_spread (base, fields) ->
    Buffer.add_string buf "{ ...";
    add_expr buf ~indent ~min_prec:2 base;
    if not (List.is_empty fields)
    then (
      Buffer.add_string buf ", ";
      add_object_fields buf ~indent fields);
    Buffer.add_string buf " }"
  | Field (obj, field) ->
    (match obj with
     | Expr.Int _ ->
       Buffer.add_char buf '(';
       add_expr_unwrapped buf ~indent obj;
       Buffer.add_char buf ')'
     | _ -> add_expr buf ~indent ~min_prec:15 obj);
    if is_valid_ident_name field && not (String.equal field "__proto__")
    then (
      Buffer.add_char buf '.';
      Buffer.add_string buf field)
    else (
      Buffer.add_char buf '[';
      Buffer.add_string buf (quote_string field);
      Buffer.add_char buf ']')
  | Index (obj, idx) ->
    add_expr buf ~indent ~min_prec:15 obj;
    Buffer.add_char buf '[';
    add_expr buf ~indent ~min_prec:1 idx;
    Buffer.add_char buf ']'
  | Call (callee, args) ->
    add_expr buf ~indent ~min_prec:15 callee;
    add_args buf ~indent args
  | New (callee, args) ->
    Buffer.add_string buf "new ";
    if expr_prec callee < 15 || contains_call_in_member_chain callee
    then (
      Buffer.add_char buf '(';
      add_expr buf ~indent ~min_prec:0 callee;
      Buffer.add_char buf ')')
    else add_expr_unwrapped buf ~indent callee;
    add_args buf ~indent args
  | Unop (op, inner) ->
    (match op with
     | Neg ->
       Buffer.add_char buf '-';
       if starts_with_minus inner
       then (
         Buffer.add_char buf '(';
         add_expr buf ~indent ~min_prec:0 inner;
         Buffer.add_char buf ')')
       else add_expr buf ~indent ~min_prec:13 inner
     | Not ->
       Buffer.add_char buf '!';
       add_expr buf ~indent ~min_prec:13 inner
     | Bit_not ->
       Buffer.add_char buf '~';
       add_expr buf ~indent ~min_prec:13 inner
     | Typeof ->
       Buffer.add_string buf "typeof ";
       add_expr buf ~indent ~min_prec:13 inner)
  | Binop (op, lhs, rhs) ->
    let p = binop_prec op in
    add_expr buf ~indent ~min_prec:p lhs;
    Buffer.add_char buf ' ';
    Buffer.add_string buf (binop_str op);
    Buffer.add_char buf ' ';
    if Binop.equal op Sub && starts_with_minus rhs
    then (
      Buffer.add_char buf '(';
      add_expr buf ~indent ~min_prec:0 rhs;
      Buffer.add_char buf ')')
    else add_expr buf ~indent ~min_prec:(p + 1) rhs
  | Ternary (cond, then_, else_) ->
    add_expr buf ~indent ~min_prec:3 cond;
    Buffer.add_string buf " ? ";
    add_expr buf ~indent ~min_prec:3 then_;
    Buffer.add_string buf " : ";
    add_expr buf ~indent ~min_prec:2 else_
  | Assign (lhs, rhs) ->
    add_expr buf ~indent ~min_prec:15 lhs;
    Buffer.add_string buf " = ";
    add_expr buf ~indent ~min_prec:2 rhs
  | Arrow { params; body } ->
    (match params with
     | [ p ] -> Buffer.add_string buf p
     | _ -> add_params buf params);
    Buffer.add_string buf " => ";
    (match body with
     | Arrow_body.Expr e ->
       if starts_with_brace e || expr_prec e < 2
       then (
         Buffer.add_char buf '(';
         add_expr buf ~indent ~min_prec:0 e;
         Buffer.add_char buf ')')
       else add_expr buf ~indent ~min_prec:2 e
     | Arrow_body.Block stmts -> add_block buf ~indent stmts)
  | Fn { name; params; body } ->
    Buffer.add_string buf "function";
    (match name with
     | None -> ()
     | Some n ->
       Buffer.add_char buf ' ';
       Buffer.add_string buf n);
    add_params buf params;
    Buffer.add_char buf ' ';
    add_block buf ~indent body
  | Seq [] -> Buffer.add_string buf "undefined"
  | Seq [ e ] -> add_expr_unwrapped buf ~indent e
  | Seq es ->
    List.iteri es ~f:(fun i e ->
      if i > 0 then Buffer.add_string buf ", ";
      add_expr buf ~indent ~min_prec:2 e)
  | Raw s -> Buffer.add_string buf s

and add_object_fields buf ~indent fields =
  List.iteri fields ~f:(fun i (k, v) ->
    if i > 0 then Buffer.add_string buf ", ";
    add_prop_key buf k;
    Buffer.add_string buf ": ";
    add_expr buf ~indent ~min_prec:2 v)

and add_args buf ~indent args =
  Buffer.add_char buf '(';
  List.iteri args ~f:(fun i arg ->
    if i > 0 then Buffer.add_string buf ", ";
    add_expr buf ~indent ~min_prec:2 arg);
  Buffer.add_char buf ')'

and add_block buf ~indent = function
  | [] -> Buffer.add_string buf "{}"
  | stmts ->
    Buffer.add_string buf "{\n";
    add_stmts buf ~indent:(indent + 1) stmts;
    add_indent buf indent;
    Buffer.add_char buf '}'

and add_stmts buf ~indent stmts =
  List.iter stmts ~f:(fun stmt ->
    add_stmt buf ~indent stmt;
    Buffer.add_char buf '\n')

and add_if buf ~indent ~cond ~then_ ~else_ =
  Buffer.add_string buf "if (";
  add_expr buf ~indent ~min_prec:0 cond;
  Buffer.add_string buf ") ";
  add_block buf ~indent then_;
  match else_ with
  | [] -> ()
  | [ Stmt.If { cond; then_; else_ } ] ->
    Buffer.add_string buf " else ";
    add_if buf ~indent ~cond ~then_ ~else_
  | _ ->
    Buffer.add_string buf " else ";
    add_block buf ~indent else_

and add_stmt buf ~indent = function
  | Stmt.Const (id, expr) ->
    add_indent buf indent;
    Buffer.add_string buf "const ";
    Buffer.add_string buf id;
    Buffer.add_string buf " = ";
    add_expr buf ~indent ~min_prec:0 expr;
    Buffer.add_char buf ';'
  | Let (id, None) ->
    add_indent buf indent;
    Buffer.add_string buf "let ";
    Buffer.add_string buf id;
    Buffer.add_char buf ';'
  | Let (id, Some expr) ->
    add_indent buf indent;
    Buffer.add_string buf "let ";
    Buffer.add_string buf id;
    Buffer.add_string buf " = ";
    add_expr buf ~indent ~min_prec:0 expr;
    Buffer.add_char buf ';'
  | Assign (lhs, rhs) ->
    add_indent buf indent;
    add_expr buf ~indent ~min_prec:15 lhs;
    Buffer.add_string buf " = ";
    add_expr buf ~indent ~min_prec:2 rhs;
    Buffer.add_char buf ';'
  | Expr expr ->
    add_indent buf indent;
    if needs_stmt_parens expr
    then (
      Buffer.add_char buf '(';
      add_expr buf ~indent ~min_prec:0 expr;
      Buffer.add_char buf ')')
    else add_expr buf ~indent ~min_prec:0 expr;
    Buffer.add_char buf ';'
  | Return None ->
    add_indent buf indent;
    Buffer.add_string buf "return;"
  | Return (Some expr) ->
    add_indent buf indent;
    Buffer.add_string buf "return ";
    add_expr buf ~indent ~min_prec:0 expr;
    Buffer.add_char buf ';'
  | Throw expr ->
    add_indent buf indent;
    Buffer.add_string buf "throw ";
    add_expr buf ~indent ~min_prec:0 expr;
    Buffer.add_char buf ';'
  | Block stmts ->
    add_indent buf indent;
    add_block buf ~indent stmts
  | If { cond; then_; else_ } ->
    add_indent buf indent;
    add_if buf ~indent ~cond ~then_ ~else_
  | While { cond; body } ->
    add_indent buf indent;
    Buffer.add_string buf "while (";
    add_expr buf ~indent ~min_prec:0 cond;
    Buffer.add_string buf ") ";
    add_block buf ~indent body
  | Switch { expr; cases; default } ->
    add_indent buf indent;
    Buffer.add_string buf "switch (";
    add_expr buf ~indent ~min_prec:0 expr;
    Buffer.add_string buf ") {\n";
    List.iter cases ~f:(fun (case_expr, stmts) ->
      add_indent buf (indent + 1);
      Buffer.add_string buf "case ";
      add_expr buf ~indent:(indent + 1) ~min_prec:0 case_expr;
      Buffer.add_string buf ":\n";
      add_stmts buf ~indent:(indent + 2) stmts);
    (match default with
     | None -> ()
     | Some stmts ->
       add_indent buf (indent + 1);
       Buffer.add_string buf "default:\n";
       add_stmts buf ~indent:(indent + 2) stmts);
    add_indent buf indent;
    Buffer.add_char buf '}'
  | Break ->
    add_indent buf indent;
    Buffer.add_string buf "break;"
  | Continue ->
    add_indent buf indent;
    Buffer.add_string buf "continue;"
  | Try { body; catch; finally } ->
    add_indent buf indent;
    Buffer.add_string buf "try ";
    add_block buf ~indent body;
    (match catch with
     | None -> ()
     | Some (exn_id, catch_body) ->
       Buffer.add_string buf " catch (";
       Buffer.add_string buf exn_id;
       Buffer.add_string buf ") ";
       add_block buf ~indent catch_body);
    (match finally with
     | None -> ()
     | Some finally_body ->
       Buffer.add_string buf " finally ";
       add_block buf ~indent finally_body)
  | Function { name; params; body } ->
    add_indent buf indent;
    Buffer.add_string buf "function ";
    Buffer.add_string buf name;
    add_params buf params;
    Buffer.add_char buf ' ';
    add_block buf ~indent body
  | Import_namespace { alias; from } ->
    add_indent buf indent;
    Buffer.add_string buf "import * as ";
    Buffer.add_string buf alias;
    Buffer.add_string buf " from ";
    Buffer.add_string buf (quote_string from);
    Buffer.add_char buf ';'
  | Export_const (id, expr) ->
    add_indent buf indent;
    Buffer.add_string buf "export const ";
    Buffer.add_string buf id;
    Buffer.add_string buf " = ";
    add_expr buf ~indent ~min_prec:0 expr;
    Buffer.add_char buf ';'
  | Raw s ->
    let trimmed = String.rstrip s ~drop:(Char.equal '\n') in
    if indent = 0
    then Buffer.add_string buf trimmed
    else
      String.split_lines trimmed
      |> List.iteri ~f:(fun i line ->
        if i > 0 then Buffer.add_char buf '\n';
        if not (String.is_empty line)
        then (
          add_indent buf indent;
          Buffer.add_string buf line))
  | Comment text ->
    let lines =
      if String.is_empty text then [ "" ] else String.split_lines text
    in
    List.iteri lines ~f:(fun i line ->
      if i > 0 then Buffer.add_char buf '\n';
      add_indent buf indent;
      if String.is_empty line
      then Buffer.add_string buf "//"
      else (
        Buffer.add_string buf "// ";
        Buffer.add_string buf line))
;;

let expr_to_string expr =
  let buf = Buffer.create 64 in
  add_expr buf ~indent:0 ~min_prec:0 expr;
  Buffer.contents buf
;;

let stmt_to_string stmt =
  let buf = Buffer.create 64 in
  add_stmt buf ~indent:0 stmt;
  Buffer.contents buf
;;

let program_to_string stmts =
  let buf = Buffer.create 256 in
  add_stmts buf ~indent:0 stmts;
  Buffer.contents buf
;;
