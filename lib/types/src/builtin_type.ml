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

type t =
  { name : string
  ; declared : Param.t list option
  ; layout : Layout.t
  ; cells : Cells.t
  }
[@@deriving sexp_of]

let scalar name =
  { name; declared = Some []; layout = Pointer_free; cells = None_reached }
;;

let all =
  [ scalar "int"
  ; scalar "bool"
  ; scalar "char"
  ; scalar "unit"
  ; { name = "string"
    ; declared = Some []
    ; layout = Has_pointers
    ; cells = None_reached
    }
  ; (* Its constructors may hold anything. *)
    { name = Type.exn_name
    ; declared = Some []
    ; layout = Has_pointers
    ; cells = Reached
    }
  ; { name = Type.error_name
    ; declared = Some []
    ; layout = Has_pointers
    ; cells = None_reached
    }
  ; { name = Type.ptr_name
    ; declared = Some [ Ty "a"; Mode "p" ]
    ; layout = Has_pointers
    ; cells = Reached
    }
  ; { name = Type.array_name
    ; declared = Some [ Ty "a" ]
    ; layout = Has_pointers
    ; cells = Reached
    }
  ; { name = Type.box_name
    ; declared = None
    ; layout = Has_pointers
    ; cells = Of_contents
    }
  ; (* A byte offset. *)
    { name = Type.offset_name
    ; declared = None
    ; layout = Pointer_free
    ; cells = None_reached
    }
  ; (* An address, not traced. *)
    { name = Type.raw_ptr_name
    ; declared = None
    ; layout = Pointer_free
    ; cells = Reached
    }
  ]
;;

let declared = List.filter all ~f:(fun t -> Option.is_some t.declared)
let by_name = String.Map.of_alist_exn (List.map all ~f:(fun t -> t.name, t))
let find name = Map.find by_name name
