open! Import

type t =
  | Int of int64
  | Char of char
  | String of string
  | Lident of string
  | Uident of string
  | Label of string
  | Tyvar of string
  | Weak_tyvar of string
  | True
  | False
  | Let
  | Rec
  | Nonrec
  | Mut
  | Stack_ (** [stack_] *)
  | Exclave_ (** [exclave_] *)
  | Region_ (** [region_] *)
  | Global_ (** [global_] *)
  | Forget
  | Let_expect_test (** [let%expect_test] *)
  | Let_bench (** [let%bench] *)
  | In
  | Match
  | With
  | Fun
  | Yield
  | Yield_from
  | Exception
  | External
  | Type
  | Of
  | Module
  | Implicit
  | Struct
  | Sig
  | Functor
  | Val
  | Include
  | End
  | Module_inline (** [module%inline] *)
  | Include_inline (** [include%inline] *)
  | End_inline (** [end%inline] *)
  | Lparen
  | Rparen
  | Lbracket
  | Lbracket_bar (** [[|] *)
  | Expect_open (** [[%expect] *)
  | Generated_open (** [[%%generated] *)
  | Rbracket
  | Bar_rbracket (** [|]] *)
  | Lbrace
  | Rbrace
  | Comma
  | Semi
  | Colon
  | Equal
  | Bar
  | Arrow
  | Fat_arrow
  | Fat_arrow_gt
  | Larrow
  | Star
  | Amp
  | Dot
  | Dot_at
  | Dot_star
  | Root
  | Dot_lbrace (** [.{], substitutions of a splice *)
  | Dot_lbracket (** [.[], array indexing *)
  | Dotdot
  | Underscore
  | Backslash
  | Minus
  | Question
  | Quote_open
  | Quote_close
  | Less
  | Greater
  | Splice
  | At
  | At_at
  | Percent_apply
  | Percent_percent_apply
  | Eof
[@@deriving sexp_of, compare, equal]

let keyword = function
  | "true" -> Some True
  | "false" -> Some False
  | "let" -> Some Let
  | "rec" -> Some Rec
  | "nonrec" -> Some Nonrec
  | "mut" -> Some Mut
  | "stack_" -> Some Stack_
  | "exclave_" -> Some Exclave_
  | "region_" -> Some Region_
  | "global_" -> Some Global_
  | "forget" -> Some Forget
  | "in" -> Some In
  | "match" -> Some Match
  | "with" -> Some With
  | "fun" -> Some Fun
  | "yield" -> Some Yield
  | "yield_from" -> Some Yield_from
  | "exception" -> Some Exception
  | "external" -> Some External
  | "type" -> Some Type
  | "of" -> Some Of
  | "module" -> Some Module
  | "implicit" -> Some Implicit
  | "struct" -> Some Struct
  | "sig" -> Some Sig
  | "functor" -> Some Functor
  | "val" -> Some Val
  | "include" -> Some Include
  | "end" -> Some End
  | _ -> None
;;

let to_string = function
  | Int n -> Int64.to_string n
  | Char c -> sprintf "'%s'" (Char.escaped c)
  | String s -> sprintf "\"%s\"" (String.escaped s)
  | Lident s | Uident s -> s
  | Label s -> "`" ^ s
  | Tyvar s -> "'" ^ s
  | Weak_tyvar s -> "'_" ^ s
  | True -> "true"
  | False -> "false"
  | Let -> "let"
  | Rec -> "rec"
  | Nonrec -> "nonrec"
  | Mut -> "mut"
  | Stack_ -> "stack_"
  | Exclave_ -> "exclave_"
  | Region_ -> "region_"
  | Global_ -> "global_"
  | Forget -> "forget"
  | Let_expect_test -> "let%expect_test"
  | Let_bench -> "let%bench"
  | In -> "in"
  | Match -> "match"
  | With -> "with"
  | Fun -> "fun"
  | Yield -> "yield"
  | Yield_from -> "yield_from"
  | Exception -> "exception"
  | External -> "external"
  | Type -> "type"
  | Of -> "of"
  | Module -> "module"
  | Implicit -> "implicit"
  | Struct -> "struct"
  | Sig -> "sig"
  | Functor -> "functor"
  | Val -> "val"
  | Include -> "include"
  | End -> "end"
  | Module_inline -> "module%inline"
  | Include_inline -> "include%inline"
  | End_inline -> "end%inline"
  | Lparen -> "("
  | Rparen -> ")"
  | Lbracket -> "["
  | Lbracket_bar -> "[|"
  | Expect_open -> "[%expect"
  | Generated_open -> "[%%generated"
  | Rbracket -> "]"
  | Bar_rbracket -> "|]"
  | Lbrace -> "{"
  | Rbrace -> "}"
  | Comma -> ","
  | Semi -> ";"
  | Colon -> ":"
  | Equal -> "="
  | Bar -> "|"
  | Arrow -> "->"
  | Fat_arrow -> "=>"
  | Fat_arrow_gt -> "=>>"
  | Larrow -> "<-"
  | Star -> "*"
  | Amp -> "&"
  | Dot -> "."
  | Dot_at -> ".@"
  | Dot_star -> ".*"
  | Root -> "."
  | Dot_lbrace -> ".{"
  | Dot_lbracket -> ".["
  | Dotdot -> ".."
  | Underscore -> "_"
  | Backslash -> "\\"
  | Minus -> "-"
  | Question -> "?"
  | Quote_open -> ".<"
  | Quote_close -> ">."
  | Less -> "<"
  | Greater -> ">"
  | Splice -> ".~"
  | At -> "@"
  | At_at -> "@@"
  | Percent_apply -> "%apply"
  | Percent_percent_apply -> "%%apply"
  | Eof -> "end of file"
;;

let ends_atom : t -> bool = function
  | Int _
  | String _
  | Lident _
  | Uident _
  | Label _
  | Tyvar _
  | Weak_tyvar _
  | True
  | False
  | Rparen
  | Rbracket
  | Bar_rbracket
  | Rbrace
  | Dot_star
  | Quote_close
  | Underscore
  | Char _
  | Percent_apply
  | Percent_percent_apply -> true
  | Let
  | Rec
  | Nonrec
  | Mut
  | Stack_
  | Exclave_
  | Region_
  | Global_
  | Forget
  | Let_expect_test
  | Let_bench
  | In
  | Match
  | With
  | Fun
  | Yield
  | Yield_from
  | Exception
  | External
  | Type
  | Of
  | Module
  | Implicit
  | Struct
  | Sig
  | Functor
  | Val
  | Include
  | End
  | Module_inline
  | Include_inline
  | End_inline
  | Lparen
  | Lbracket
  | Lbracket_bar
  | Expect_open
  | Generated_open
  | Lbrace
  | Comma
  | Semi
  | Colon
  | Equal
  | Bar
  | Arrow
  | Fat_arrow
  | Fat_arrow_gt
  | Larrow
  | Star
  | Amp
  | Dot
  | Dot_at
  | Root
  | Dot_lbrace
  | Dot_lbracket
  | Dotdot
  | Backslash
  | Minus
  | Question
  | Quote_open
  | Less
  | Greater
  | Splice
  | At
  | At_at
  | Eof -> false
;;

let ends_code : t -> bool = function
  | Lparen
  | Lbracket
  | Lbracket_bar
  | Lbrace
  | Dot_lbrace
  | Dot_lbracket
  | Expect_open
  | Generated_open
  | Quote_open
  | Splice
  | Equal
  | Arrow
  | Fat_arrow
  | Fat_arrow_gt
  | Larrow
  | Colon
  | Bar
  | Of
  | Star
  | Amp
  | Dot
  | Dot_at
  | Root
  | Backslash
  | Minus
  | Question
  | Less
  | Let
  | Let_expect_test
  | Let_bench
  | Match
  | Fun
  | Yield
  | Yield_from
  | Functor
  | Exception
  | External
  | Type
  | Module
  | Implicit
  | Include
  | Module_inline
  | Include_inline
  | Stack_
  | Exclave_
  | Region_
  | Global_
  | Forget
  | At
  | At_at
  | Percent_apply
  | Percent_percent_apply -> false
  | Int _
  | Char _
  | String _
  | Lident _
  | Uident _
  | Label _
  | Tyvar _
  | Weak_tyvar _
  | True
  | False
  | Rec
  | Nonrec
  | Mut
  | In
  | With
  | Struct
  | Sig
  | Val
  | End
  | End_inline
  | Rparen
  | Rbracket
  | Bar_rbracket
  | Rbrace
  | Comma
  | Semi
  | Dotdot
  | Dot_star
  | Underscore
  | Quote_close
  | Greater
  | Eof -> true
;;

let follows = function
  | Rparen
  | Rbracket
  | Bar_rbracket
  | Rbrace
  | End
  | End_inline
  | Quote_close
  | Semi
  | Comma
  | In
  | With
  | Arrow
  | Fat_arrow
  | Fat_arrow_gt
  | Equal -> true
  | _ -> false
;;
