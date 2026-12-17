open! Import

module Ident = struct
  type t = string [@@deriving compare, equal, hash, sexp_of]

  let of_string s = s
  let to_string s = s
end

module Unop = struct
  type t =
    | Neg
    | Not
    | Bit_not
    | Typeof
  [@@deriving compare, equal, sexp_of]
end

module Binop = struct
  type t =
    | Add
    | Sub
    | Mul
    | Div
    | Mod
    | Eq
    | Neq
    | Lt
    | Le
    | Gt
    | Ge
    | And
    | Or
    | Bit_and
    | Bit_or
    | Bit_xor
    | Shl
    | Shr
    | Ushr
    | Instanceof
    | In
  [@@deriving compare, equal, sexp_of]
end

module Types = struct
  type expr =
    | Ident of Ident.t
    | Int of int
    | Bigint of int64
    | Bool of bool
    | String of string
    | Null
    | Undefined
    | Array of expr list
    | Object of (string * expr) list
    | Object_spread of expr * (string * expr) list
    | Field of expr * string
    | Index of expr * expr
    | Call of expr * expr list
    | New of expr * expr list
    | Unop of Unop.t * expr
    | Binop of Binop.t * expr * expr
    | Ternary of expr * expr * expr
    | Assign of expr * expr
    | Arrow of
        { params : Ident.t list
        ; body : arrow_body
        }
    | Fn of
        { name : Ident.t option
        ; params : Ident.t list
        ; body : stmt list
        }
    | Seq of expr list
    | Raw of string

  and arrow_body =
    | Expr of expr
    | Block of stmt list

  and stmt =
    | Const of Ident.t * expr
    | Let of Ident.t * expr option
    | Assign of expr * expr
    | Expr of expr
    | Return of expr option
    | Throw of expr
    | Block of stmt list
    | If of
        { cond : expr
        ; then_ : stmt list
        ; else_ : stmt list
        }
    | While of
        { cond : expr
        ; body : stmt list
        }
    | Switch of
        { expr : expr
        ; cases : (expr * stmt list) list
        ; default : stmt list option
        }
    | Break
    | Continue
    | Try of
        { body : stmt list
        ; catch : (Ident.t * stmt list) option
        ; finally : stmt list option
        }
    | Function of
        { name : Ident.t
        ; params : Ident.t list
        ; body : stmt list
        }
    | Import_namespace of
        { alias : Ident.t
        ; from : string
        }
    | Export_const of Ident.t * expr
    | Raw of string
    | Comment of string
  [@@deriving compare, equal, sexp_of]
end

module Expr = struct
  type t = Types.expr =
    | Ident of Ident.t
    | Int of int
    | Bigint of int64
    | Bool of bool
    | String of string
    | Null
    | Undefined
    | Array of t list
    | Object of (string * t) list
    | Object_spread of t * (string * t) list
    | Field of t * string
    | Index of t * t
    | Call of t * t list
    | New of t * t list
    | Unop of Unop.t * t
    | Binop of Binop.t * t * t
    | Ternary of t * t * t
    | Assign of t * t
    | Arrow of
        { params : Ident.t list
        ; body : Types.arrow_body
        }
    | Fn of
        { name : Ident.t option
        ; params : Ident.t list
        ; body : Types.stmt list
        }
    | Seq of t list
    | Raw of string
  [@@deriving compare, equal, sexp_of]
end

module Arrow_body = struct
  type t = Types.arrow_body =
    | Expr of Expr.t
    | Block of Types.stmt list
  [@@deriving compare, equal, sexp_of]
end

module Stmt = struct
  type t = Types.stmt =
    | Const of Ident.t * Expr.t
    | Let of Ident.t * Expr.t option
    | Assign of Expr.t * Expr.t
    | Expr of Expr.t
    | Return of Expr.t option
    | Throw of Expr.t
    | Block of t list
    | If of
        { cond : Expr.t
        ; then_ : t list
        ; else_ : t list
        }
    | While of
        { cond : Expr.t
        ; body : t list
        }
    | Switch of
        { expr : Expr.t
        ; cases : (Expr.t * t list) list
        ; default : t list option
        }
    | Break
    | Continue
    | Try of
        { body : t list
        ; catch : (Ident.t * t list) option
        ; finally : t list option
        }
    | Function of
        { name : Ident.t
        ; params : Ident.t list
        ; body : t list
        }
    | Import_namespace of
        { alias : Ident.t
        ; from : string
        }
    | Export_const of Ident.t * Expr.t
    | Raw of string
    | Comment of string
  [@@deriving compare, equal, sexp_of]
end

module Program = struct
  type t = Stmt.t list [@@deriving compare, equal, sexp_of]
end
