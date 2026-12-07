open! Import

module Kind = struct
  module T = struct
    type t =
      | Print_string
      | Print_endline
      | Print_int
      | Print_char
      | Prerr_string
      | Prerr_endline
      | Flush
      | Read_line
      | Read_all_stdin
      | Read_file
      | Write_file
      | Argv
      | Int_add
      | Int_sub
      | Int_mul
      | Int_div
      | Int_rem
      | Int_neg
      | Int_equal
      | Int_compare
      | Int_lt
      | Int_le
      | Int_gt
      | Int_ge
      | Int_band
      | Int_bor
      | Int_bxor
      | Int_bnot
      | Int_ult
      | Int_ule
      | Int_ugt
      | Int_uge
      | Int_to_string
      | Int_of_string_exn
      | String_concat
      | String_append
      | String_length
      | String_get
      | String_sub
      | String_equal
      | String_compare
      | Char_equal
      | Char_code
      | Char_of_code
      | Char_to_string
      | Bool_not
      | Bool_equal
    [@@deriving compare, equal, hash, sexp_of, enumerate]
  end

  include T
  include Comparable.Make_plain (T)
  include Hashable.Make_plain (T)
end

module Value = struct
  type t =
    | Int of int64
    | Bool of bool
    | String of string
    | Char of char
    | Unit
    | String_list of string list
    | String_option of string option
  [@@deriving sexp_of]
end

module Exception = struct
  type t =
    | Division_by_zero
    | Invalid_argument of string
    | Failure of string
    | Sys_error of string
  [@@deriving sexp_of]
end

module Io = struct
  type t =
    { output : string -> unit
    ; argv : string list
    }
end

module Base_type = struct
  type t =
    | Int
    | Bool
    | String
    | Char
    | Unit
    | String_list
    | String_option
  [@@deriving compare, equal, sexp_of]

  let ty : t -> Type.ty = function
    | Int -> Type.int
    | Bool -> Type.bool
    | String -> Type.string
    | Char -> Type.char
    | Unit -> Type.unit
    | String_list -> TCon (Prelude_type.name List, [ ATy Type.string ])
    | String_option -> TCon (Prelude_type.name Option, [ ATy Type.string ])
  ;;
end

type t =
  { kind : Kind.t
  ; module_ : string option
  ; short_name : string
  ; name : string
  ; args : Base_type.t list
  ; result : Base_type.t
  ; run_time_only : bool
  ; impl : io:Io.t -> Value.t list -> (Value.t, Exception.t) Result.t
  }

let kind t = t.kind
let equal a b = Kind.equal a.kind b.kind
let sexp_of_t t = Sexp.Atom t.name
let arg_types t = t.args
let result_type t = t.result
let args t = List.map t.args ~f:Base_type.ty
let result t = Base_type.ty t.result
let arity t = List.length t.args
let name t = t.name
let run_time_only t = t.run_time_only

let bad_args t args =
  raise_s
    [%message
      "Prim applied to ill-typed arguments" (t : t) (args : Value.t list)]
;;

let apply t ~io args =
  if List.length args <> arity t then bad_args t args;
  t.impl ~io args
;;

let prim ?(run_time_only = false) ?module_ kind short_name args result impl =
  let name =
    match module_ with
    | Some m -> m ^ "." ^ short_name
    | None -> short_name
  in
  let rec t =
    { kind
    ; module_
    ; short_name
    ; name
    ; args
    ; result
    ; run_time_only
    ; impl =
        (fun ~io args ->
          match impl ~io args with
          | Some result -> result
          | None -> bad_args t args)
    }
  in
  t
;;

let int_compare a b =
  Value.Int (if Int64.(a < b) then -1L else if Int64.(a > b) then 1L else 0L)
;;

let int_binop kind short_name f =
  prim ~module_:"Int" kind short_name [ Int; Int ] Int (fun ~io:_ -> function
    | [ Int a; Int b ] -> Some (Ok (Value.Int (f a b)))
    | _ -> None)
;;

let int_division kind short_name f =
  prim ~module_:"Int" kind short_name [ Int; Int ] Int (fun ~io:_ -> function
    | [ Int _; Int 0L ] -> Some (Error Exception.Division_by_zero)
    | [ Int a; Int b ] -> Some (Ok (Value.Int (f a b)))
    | _ -> None)
;;

let int_relation kind short_name f =
  prim ~module_:"Int" kind short_name [ Int; Int ] Bool (fun ~io:_ -> function
    | [ Int a; Int b ] -> Some (Ok (Value.Bool (f a b)))
    | _ -> None)
;;

let sys_error f =
  Some
    (match f () with
     | value -> Ok value
     | exception Sys_error message -> Error (Exception.Sys_error message))
;;

let print kind short_name (arg : Base_type.t) to_string =
  prim kind short_name [ arg ] Unit (fun ~io -> function
    | [ value ] ->
      Option.bind (to_string value) ~f:(fun string ->
        sys_error (fun () ->
          io.output string;
          Value.Unit))
    | _ -> None)
;;

let unary ?module_ kind short_name arg result f =
  prim ?module_ kind short_name [ arg ] result (fun ~io:_ -> function
    | [ value ] -> f value
    | _ -> None)
;;

let binary ?module_ kind short_name args result f =
  prim ?module_ kind short_name args result (fun ~io:_ -> function
    | [ a; b ] -> f a b
    | _ -> None)
;;

let ok value = Some (Ok value)

(* Flushes stdout first, so a terminal shows the program's output in order. *)
let prerr kind short_name to_string =
  prim kind short_name [ String ] Unit (fun ~io:_ -> function
    | [ String s ] ->
      sys_error (fun () ->
        Out_channel.flush stdout;
        Out_channel.output_string stderr (to_string s);
        Out_channel.flush stderr;
        Value.Unit)
    | _ -> None)
;;

(* Reading stdin flushes stdout, so a prompt shows before the program waits. *)
let read_stdin kind short_name result read =
  prim
    ~run_time_only:true
    kind
    short_name
    [ Unit ]
    result
    (fun ~io:_ -> function
    | [ Unit ] ->
      sys_error (fun () ->
        Out_channel.flush stdout;
        read In_channel.stdin)
    | _ -> None)
;;

(* Without its [\n] or [\r\n]: unlike [In_channel.input_line], keeps a [\r]
   ending the input. *)
let read_line stdin =
  let buffer = Buffer.create 80 in
  let rec loop () =
    match In_channel.input_char stdin with
    | None ->
      if Buffer.length buffer = 0 then None else Some (Buffer.contents buffer)
    | Some '\n' ->
      let line = Buffer.contents buffer in
      Some (String.chop_suffix line ~suffix:"\r" |> Option.value ~default:line)
    | Some c ->
      Buffer.add_char buffer c;
      loop ()
  in
  loop ()
;;

(* Base may return an argument itself (eg. [String.sub] of the whole string,
   [String.concat] of one part), but a prim's result must be new. *)
let fresh s = Bytes.to_string (Bytes.of_string s)

(* Only an optional minus and decimal digits, unlike OCaml's [int_of_string]. *)
let int_of_string s =
  let digits = String.chop_prefix s ~prefix:"-" |> Option.value ~default:s in
  if (not (String.is_empty digits)) && String.for_all digits ~f:Char.is_digit
  then Int64.of_string_opt s
  else None
;;

let define : Kind.t -> t = function
  | Print_string ->
    print Print_string "print_string" String (function
      | String s -> Some s
      | _ -> None)
  | Print_endline ->
    print Print_endline "print_endline" String (function
      | String s -> Some (s ^ "\n")
      | _ -> None)
  | Print_int ->
    print Print_int "print_int" Int (function
      | Int n -> Some (Int64.to_string n)
      | _ -> None)
  | Print_char ->
    print Print_char "print_char" Char (function
      | Char c -> Some (String.of_char c)
      | _ -> None)
  | Prerr_string -> prerr Prerr_string "prerr_string" Fn.id
  | Prerr_endline -> prerr Prerr_endline "prerr_endline" (fun s -> s ^ "\n")
  | Flush ->
    prim Flush "flush" [ Unit ] Unit (fun ~io:_ -> function
      | [ Unit ] ->
        sys_error (fun () ->
          Out_channel.flush stdout;
          Out_channel.flush stderr;
          Value.Unit)
      | _ -> None)
  | Read_line ->
    read_stdin Read_line "read_line" String_option (fun stdin ->
      Value.String_option (read_line stdin))
  | Read_all_stdin ->
    read_stdin Read_all_stdin "read_all_stdin" String (fun stdin ->
      Value.String (In_channel.input_all stdin))
  | Read_file ->
    prim
      ~run_time_only:true
      Read_file
      "read_file"
      [ String ]
      String
      (fun ~io:_ -> function
      | [ String path ] ->
        sys_error (fun () -> Value.String (In_channel.read_all path))
      | _ -> None)
  | Write_file ->
    prim
      ~run_time_only:true
      Write_file
      "write_file"
      [ String; String ]
      Unit
      (fun ~io:_ -> function
      | [ String path; String data ] ->
        sys_error (fun () ->
          Out_channel.write_all path ~data;
          Value.Unit)
      | _ -> None)
  | Argv ->
    prim
      ~run_time_only:true
      Argv
      "argv"
      [ Unit ]
      String_list
      (fun ~io -> function
      | [ Unit ] -> ok (Value.String_list (List.map io.argv ~f:fresh))
      | _ -> None)
  | Int_add -> int_binop Int_add "add" Int64.( + )
  | Int_sub -> int_binop Int_sub "sub" Int64.( - )
  | Int_mul -> int_binop Int_mul "mul" Int64.( * )
  | Int_div ->
    int_division Int_div "div" (fun a b ->
      if Int64.(a = min_value && b = -1L)
      then Int64.min_value
      else Int64.( / ) a b)
  | Int_rem ->
    int_division Int_rem "rem" (fun a b ->
      if Int64.(a = min_value && b = -1L) then 0L else Int64.rem a b)
  | Int_neg ->
    unary ~module_:"Int" Int_neg "neg" Int Int (function
      | Int n -> ok (Value.Int (Int64.neg n))
      | _ -> None)
  | Int_equal -> int_relation Int_equal "equal" Int64.equal
  | Int_compare ->
    binary ~module_:"Int" Int_compare "compare" [ Int; Int ] Int (fun a b ->
      match a, b with
      | Int a, Int b -> ok (int_compare a b)
      | _ -> None)
  | Int_lt -> int_relation Int_lt "lt" Int64.( < )
  | Int_le -> int_relation Int_le "le" Int64.( <= )
  | Int_gt -> int_relation Int_gt "gt" Int64.( > )
  | Int_ge -> int_relation Int_ge "ge" Int64.( >= )
  | Int_band -> int_binop Int_band "band" Int64.bit_and
  | Int_bor -> int_binop Int_bor "bor" Int64.bit_or
  | Int_bxor -> int_binop Int_bxor "bxor" Int64.bit_xor
  | Int_bnot ->
    unary ~module_:"Int" Int_bnot "bnot" Int Int (function
      | Int n -> ok (Value.Int (Int64.bit_not n))
      | _ -> None)
  | Int_ult ->
    int_relation Int_ult "ult" (fun a b ->
      Stdlib.Int64.unsigned_compare a b < 0)
  | Int_ule ->
    int_relation Int_ule "ule" (fun a b ->
      Stdlib.Int64.unsigned_compare a b <= 0)
  | Int_ugt ->
    int_relation Int_ugt "ugt" (fun a b ->
      Stdlib.Int64.unsigned_compare a b > 0)
  | Int_uge ->
    int_relation Int_uge "uge" (fun a b ->
      Stdlib.Int64.unsigned_compare a b >= 0)
  | Int_to_string ->
    unary ~module_:"Int" Int_to_string "to_string" Int String (function
      | Int n -> ok (Value.String (Int64.to_string n))
      | _ -> None)
  | Int_of_string_exn ->
    unary ~module_:"Int" Int_of_string_exn "of_string_exn" String Int (function
      | String s ->
        Some
          (match int_of_string s with
           | Some n -> Ok (Value.Int n)
           | None ->
             Error (Failure (sprintf "Int.of_string_exn: invalid integer %S" s)))
      | _ -> None)
  | String_concat ->
    binary
      ~module_:"String"
      String_concat
      "concat"
      [ String; String_list ]
      String
      (fun a b ->
         match a, b with
         | String sep, String_list parts ->
           ok (Value.String (fresh (String.concat ~sep parts)))
         | _ -> None)
  | String_append ->
    binary
      ~module_:"String"
      String_append
      "append"
      [ String; String ]
      String
      (fun a b ->
         match a, b with
         | String a, String b -> ok (Value.String (a ^ b))
         | _ -> None)
  | String_length ->
    unary ~module_:"String" String_length "length" String Int (function
      | String s -> ok (Value.Int (Int64.of_int (String.length s)))
      | _ -> None)
  | String_get ->
    binary ~module_:"String" String_get "get" [ String; Int ] Char (fun a b ->
      match a, b with
      | String s, Int i ->
        let slen = String.length s in
        Some
          (if Int64.(i >= 0L && i < of_int slen)
           then Ok (Value.Char s.[Int64.to_int_trunc i])
           else
             Error
               (Invalid_argument
                  (sprintf
                     "String.get: index %Ld out of bounds of a string of \
                      length %d"
                     i
                     slen)))
      | _ -> None)
  | String_sub ->
    prim
      ~module_:"String"
      String_sub
      "sub"
      [ String; Int; Int ]
      String
      (fun ~io:_ -> function
      | [ String s; Int pos; Int len ] ->
        let slen = String.length s in
        let slen64 = Int64.of_int slen in
        Some
          (if Int64.(
                pos >= 0L && len >= 0L && pos <= slen64 && len <= slen64 - pos)
           then
             Ok
               (Value.String
                  (fresh
                     (String.sub
                        s
                        ~pos:(Int64.to_int_trunc pos)
                        ~len:(Int64.to_int_trunc len))))
           else
             Error
               (Invalid_argument
                  (sprintf
                     "String.sub: invalid substring (position %Ld, length %Ld) \
                      of a string of length %d"
                     pos
                     len
                     slen)))
      | _ -> None)
  | String_equal ->
    binary
      ~module_:"String"
      String_equal
      "equal"
      [ String; String ]
      Bool
      (fun a b ->
         match a, b with
         | String a, String b -> ok (Value.Bool (String.equal a b))
         | _ -> None)
  | String_compare ->
    binary
      ~module_:"String"
      String_compare
      "compare"
      [ String; String ]
      Int
      (fun a b ->
         match a, b with
         | String a, String b ->
           ok
             (Value.Int
                (Int64.of_int (Int.sign (String.compare a b) |> Sign.to_int)))
         | _ -> None)
  | Char_equal ->
    binary ~module_:"Char" Char_equal "equal" [ Char; Char ] Bool (fun a b ->
      match a, b with
      | Char a, Char b -> ok (Value.Bool (Char.equal a b))
      | _ -> None)
  | Char_code ->
    unary ~module_:"Char" Char_code "code" Char Int (function
      | Char c -> ok (Value.Int (Int64.of_int (Char.to_int c)))
      | _ -> None)
  | Char_of_code ->
    unary ~module_:"Char" Char_of_code "of_code" Int Char (function
      | Int n ->
        Some
          (if Int64.(n >= 0L && n <= 255L)
           then Ok (Value.Char (Char.of_int_exn (Int64.to_int_trunc n)))
           else
             Error
               (Invalid_argument
                  (sprintf "Char.of_code: invalid character code %Ld" n)))
      | _ -> None)
  | Char_to_string ->
    unary ~module_:"Char" Char_to_string "to_string" Char String (function
      | Char c -> ok (Value.String (String.of_char c))
      | _ -> None)
  | Bool_not ->
    unary ~module_:"Bool" Bool_not "not" Bool Bool (function
      | Bool b -> ok (Value.Bool (not b))
      | _ -> None)
  | Bool_equal ->
    binary ~module_:"Bool" Bool_equal "equal" [ Bool; Bool ] Bool (fun a b ->
      match a, b with
      | Bool a, Bool b -> ok (Value.Bool (Bool.equal a b))
      | _ -> None)
;;

let by_kind =
  Kind.Map.of_alist_exn (List.map Kind.all ~f:(fun k -> k, define k))
;;

let of_kind k = Map.find_exn by_kind k
let all = List.map Kind.all ~f:of_kind
let by_name = String.Map.of_alist_exn (List.map all ~f:(fun t -> t.name, t))
let find path = Map.find by_name (Syntax.Path.to_string path)

let canonical_name t =
  let segments =
    match t.module_ with
    | Some m -> [ "Prim"; m ]
    | None -> [ "Prim" ]
  in
  Canonical_name.create (Module_path.prelude segments) t.short_name
  |> Canonical_name.to_string
;;

let of_canonical_name name =
  match Canonical_name.of_string name with
  | { module_ = { root = Prelude; segments = "Prim" :: rest }; name } ->
    find (Syntax.Path.of_list_exn (rest @ [ name ]))
  | _ -> None
;;

let modules = List.filter_map all ~f:(fun t -> t.module_) |> String.Set.of_list
let is_module name = Set.mem modules name
