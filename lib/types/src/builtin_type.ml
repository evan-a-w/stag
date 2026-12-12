open! Import

module Param = struct
  type t =
    | Ty of string
    | Mode of string
  [@@deriving sexp_of]
end

module Layout = struct
  type t =
    | Pointer_free
    | Has_pointers
  [@@deriving sexp_of]
end

module Cells = struct
  type t =
    | None_reached
    | Reached
    | Of_contents
  [@@deriving sexp_of]
end

module Kind = struct
  type t =
    | Int
    | Bool
    | Char
    | Unit
    | String
    | Exn
    | Exn_tag
    | Error
    | Ptr
    | Array
    | Box
    | Offset
    | Raw_ptr
  [@@deriving sexp_of, equal, compare]
end

module Mode_sugar = struct
  type t =
    { arity : int
    ; default : Mode_arg.Const.t
    }
  [@@deriving sexp_of]
end

type t =
  { name : Canonical_name.t
  ; kind : Kind.t
  ; declared : Param.t list option
  ; layout : Layout.t
  ; cells : Cells.t
  ; variances : Variance.t list
  ; mode_sugar : Mode_sugar.t option
  ; by_value_indirection : bool
  }
[@@deriving sexp_of]

let name (kind : Kind.t) =
  match kind with
  | Int -> Canonical_name.toplevel "int"
  | Bool -> Canonical_name.toplevel "bool"
  | Char -> Canonical_name.toplevel "char"
  | Unit -> Canonical_name.toplevel "unit"
  | String -> Canonical_name.toplevel "string"
  | Exn -> Canonical_name.toplevel "exn"
  | Exn_tag -> Canonical_name.toplevel "<exn_tag>"
  | Error -> Canonical_name.toplevel "<error>"
  | Ptr -> Canonical_name.toplevel "ptr"
  | Array -> Canonical_name.toplevel "array"
  | Box -> Prelude_name.box
  | Offset -> Prelude_name.offset
  | Raw_ptr -> Prelude_name.Unsafe.Raw_ptr.t
;;

let scalar kind =
  { name = name kind
  ; kind
  ; declared = Some []
  ; layout = Pointer_free
  ; cells = None_reached
  ; variances = []
  ; mode_sugar = None
  ; by_value_indirection = false
  }
;;

let all =
  [ scalar Int
  ; scalar Bool
  ; scalar Char
  ; scalar Unit
  ; { name = name String
    ; kind = String
    ; declared = Some []
    ; layout = Has_pointers
    ; cells = None_reached
    ; variances = []
    ; mode_sugar = None
    ; by_value_indirection = false
    }
  ; (* Its constructors may hold anything. *)
    { name = name Exn
    ; kind = Exn
    ; declared = Some []
    ; layout = Has_pointers
    ; cells = Reached
    ; variances = []
    ; mode_sugar = None
    ; by_value_indirection = false
    }
  ; (* Internal generative exception tag; never declared in user scope. *)
    { name = name Exn_tag
    ; kind = Exn_tag
    ; declared = None
    ; layout = Pointer_free
    ; cells = None_reached
    ; variances = []
    ; mode_sugar = None
    ; by_value_indirection = false
    }
  ; { name = name Error
    ; kind = Error
    ; declared = Some []
    ; layout = Has_pointers
    ; cells = None_reached
    ; variances = []
    ; mode_sugar = None
    ; by_value_indirection = false
    }
  ; { name = name Ptr
    ; kind = Ptr
    ; declared = Some [ Ty "a"; Mode "p" ]
    ; layout = Has_pointers
    ; cells = Reached
    ; variances = [ Variance.Invariant; Invariant ]
    ; mode_sugar = Some { arity = 2; default = Mode_arg.Const.default }
    ; by_value_indirection = true
    }
  ; { name = name Array
    ; kind = Array
    ; declared = Some [ Ty "a" ]
    ; layout = Has_pointers
    ; cells = Reached
    ; variances = [ Variance.Invariant ]
    ; mode_sugar = None
    ; by_value_indirection = true
    }
  ; { name = name Box
    ; kind = Box
    ; declared = None
    ; layout = Has_pointers
    ; cells = Of_contents
    ; variances = [ Variance.Covariant ]
    ; mode_sugar = None
    ; by_value_indirection = true
    }
  ; (* A byte offset. *)
    { name = name Offset
    ; kind = Offset
    ; declared = None
    ; layout = Pointer_free
    ; cells = None_reached
    ; variances = [ Variance.Invariant; Invariant; Invariant ]
    ; mode_sugar = Some { arity = 3; default = Mode_arg.Const.top }
    ; by_value_indirection = false
    }
  ; (* An address, not traced. *)
    { name = name Raw_ptr
    ; kind = Raw_ptr
    ; declared = None
    ; layout = Pointer_free
    ; cells = Reached
    ; variances = []
    ; mode_sugar = None
    ; by_value_indirection = false
    }
  ]
;;

let declared = List.filter all ~f:(fun t -> Option.is_some t.declared)

let by_name =
  Canonical_name.Map.of_alist_exn (List.map all ~f:(fun t -> t.name, t))
;;

let find name = Map.find by_name name
let find_kind name = Option.map (find name) ~f:(fun t -> t.kind)

let by_value_indirection name =
  Option.exists (find name) ~f:(fun t -> t.by_value_indirection)
;;
