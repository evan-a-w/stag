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
  { name : string
  ; kind : Kind.t
  ; declared : Param.t list option
  ; layout : Layout.t
  ; cells : Cells.t
  ; variances : Variance.t list
  ; mode_sugar : Mode_sugar.t option
  ; by_value_indirection : bool
  }
[@@deriving sexp_of]

let scalar name kind =
  { name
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
  [ scalar "int" Int
  ; scalar "bool" Bool
  ; scalar "char" Char
  ; scalar "unit" Unit
  ; { name = "string"
    ; kind = String
    ; declared = Some []
    ; layout = Has_pointers
    ; cells = None_reached
    ; variances = []
    ; mode_sugar = None
    ; by_value_indirection = false
    }
  ; (* Its constructors may hold anything. *)
    { name = Type.exn_name
    ; kind = Exn
    ; declared = Some []
    ; layout = Has_pointers
    ; cells = Reached
    ; variances = []
    ; mode_sugar = None
    ; by_value_indirection = false
    }
  ; { name = Type.error_name
    ; kind = Error
    ; declared = Some []
    ; layout = Has_pointers
    ; cells = None_reached
    ; variances = []
    ; mode_sugar = None
    ; by_value_indirection = false
    }
  ; { name = Type.ptr_name
    ; kind = Ptr
    ; declared = Some [ Ty "a"; Mode "p" ]
    ; layout = Has_pointers
    ; cells = Reached
    ; variances = [ Variance.Invariant; Invariant ]
    ; mode_sugar = Some { arity = 2; default = Mode_arg.Const.default }
    ; by_value_indirection = true
    }
  ; { name = Type.array_name
    ; kind = Array
    ; declared = Some [ Ty "a" ]
    ; layout = Has_pointers
    ; cells = Reached
    ; variances = [ Variance.Invariant ]
    ; mode_sugar = None
    ; by_value_indirection = true
    }
  ; { name = Type.box_name
    ; kind = Box
    ; declared = None
    ; layout = Has_pointers
    ; cells = Of_contents
    ; variances = [ Variance.Covariant ]
    ; mode_sugar = None
    ; by_value_indirection = true
    }
  ; (* A byte offset. *)
    { name = Type.offset_name
    ; kind = Offset
    ; declared = None
    ; layout = Pointer_free
    ; cells = None_reached
    ; variances = [ Variance.Invariant; Invariant; Invariant ]
    ; mode_sugar = Some { arity = 3; default = Mode_arg.Const.top }
    ; by_value_indirection = false
    }
  ; (* An address, not traced. *)
    { name = Type.raw_ptr_name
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
let by_name = String.Map.of_alist_exn (List.map all ~f:(fun t -> t.name, t))
let find name = Map.find by_name name

let by_value_indirection name =
  Option.exists (find name) ~f:(fun t -> t.by_value_indirection)
;;
