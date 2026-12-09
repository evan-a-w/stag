open! Import

type t =
  { statics : Static_data.t Static_id.Map.t
  ; globals : Global.t Global_id.Map.t
  ; exn_names : string array
  ; externs : Extern_decl.t array
  ; functions : Func.t Fn_id.Map.t
  ; init_fns : Fn_id.t list
  ; entry_fn : Fn_id.t option
  }
[@@deriving sexp_of, compare, equal]

let of_arrays
  ~statics
  ~globals
  ~exn_names
  ~externs
  ~functions
  ~init_fns
  ~entry_fn
  =
  let by_id map array ~id =
    Array.fold array ~init:map ~f:(fun acc x ->
      Map.add_exn acc ~key:(id x) ~data:x)
  in
  { statics =
      by_id Static_id.Map.empty statics ~id:(fun (s : Static_data.t) -> s.id)
  ; globals = by_id Global_id.Map.empty globals ~id:(fun (g : Global.t) -> g.id)
  ; exn_names
  ; externs
  ; functions = by_id Fn_id.Map.empty functions ~id:(fun (f : Func.t) -> f.id)
  ; init_fns
  ; entry_fn
  }
;;
