open! Import

let reserved_words =
  String.Set.of_list
    [ (* JS keywords & literals *)
      "await"
    ; "break"
    ; "case"
    ; "catch"
    ; "class"
    ; "const"
    ; "continue"
    ; "debugger"
    ; "default"
    ; "delete"
    ; "do"
    ; "else"
    ; "enum"
    ; "export"
    ; "extends"
    ; "false"
    ; "finally"
    ; "for"
    ; "function"
    ; "if"
    ; "import"
    ; "in"
    ; "instanceof"
    ; "new"
    ; "null"
    ; "return"
    ; "super"
    ; "switch"
    ; "this"
    ; "throw"
    ; "true"
    ; "try"
    ; "typeof"
    ; "var"
    ; "void"
    ; "while"
    ; "with"
    ; "yield"
    ; (* Strict-mode reserved & special bindings *)
      "implements"
    ; "interface"
    ; "let"
    ; "package"
    ; "private"
    ; "protected"
    ; "public"
    ; "static"
    ; "arguments"
    ; "eval"
    ; "__proto__"
    ; (* Standard JS & Node globals *)
      "Number"
    ; "Object"
    ; "String"
    ; "Map"
    ; "Set"
    ; "BigInt"
    ; "Error"
    ; "Symbol"
    ; "Array"
    ; "Function"
    ; "Promise"
    ; "globalThis"
    ; "undefined"
    ; "NaN"
    ; "Infinity"
    ; "Buffer"
    ; "process"
    ; "console"
    ; "Math"
    ; "JSON"
    ; "Boolean"
    ; "RegExp"
    ; "Date"
    ; "Uint8Array"
    ; "Int32Array"
    ; "DataView"
    ; "ArrayBuffer"
    ; "Proxy"
    ; "Reflect"
    ; "WeakMap"
    ; "WeakSet"
    ; "TypeError"
    ; "RangeError"
    ; "SyntaxError"
    ; "ReferenceError"
    ]
;;

let is_reserved s = Set.mem reserved_words s
let is_runtime_ident s = String.is_prefix s ~prefix:"$"

let sanitize raw =
  let buf = Buffer.create (String.length raw + 4) in
  String.iter raw ~f:(function
    | '\'' -> Buffer.add_string buf "_p"
    | '.' -> Buffer.add_char buf '_'
    | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_') as c -> Buffer.add_char buf c
    | _ -> Buffer.add_char buf '_');
  let base = Buffer.contents buf in
  let base =
    if String.is_empty base
    then "_"
    else if Char.is_digit base.[0] || is_reserved base
    then "_" ^ base
    else base
  in
  Js_ast.Ident.of_string base
;;

module Scope = struct
  type t =
    { used : String.Hash_set.t
    ; counts : int String.Table.t
    }

  let create () =
    { used = String.Hash_set.create (); counts = String.Table.create () }
  ;;

  let copy t = { used = Hash_set.copy t.used; counts = Hashtbl.copy t.counts }
  let reserve t ident = Hash_set.add t.used (Js_ast.Ident.to_string ident)

  let fresh_ident t raw =
    let base = Js_ast.Ident.to_string (sanitize raw) in
    let start = Hashtbl.find t.counts base |> Option.value ~default:1 in
    let rec pick n =
      let candidate = if n = 1 then base else sprintf "%s$%d" base n in
      if Hash_set.mem t.used candidate
      then pick (n + 1)
      else (
        Hash_set.add t.used candidate;
        Hashtbl.set t.counts ~key:base ~data:(n + 1);
        Js_ast.Ident.of_string candidate)
    in
    pick start
  ;;

  let fresh_ident_with_stamp t ~base ~stamp =
    let sanitized = Js_ast.Ident.to_string (sanitize base) in
    let candidate = sprintf "%s$%d" sanitized stamp in
    if not (Hash_set.mem t.used candidate)
    then (
      Hash_set.add t.used candidate;
      Js_ast.Ident.of_string candidate)
    else fresh_ident t base
  ;;
end
