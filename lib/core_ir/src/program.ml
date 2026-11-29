open! Import

type t =
  { statics : Static_data.t array
  ; globals : Global.t array
  ; exn_names : string array
  ; externs : Extern_decl.t array
  ; functions : Func.t array
  ; init_fns : Fn_id.t list
  ; entry_fn : Fn_id.t option
  }
[@@deriving sexp_of, compare, equal]
