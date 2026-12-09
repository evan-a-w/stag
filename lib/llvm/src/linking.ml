open! Import

type t =
  | Program
  | Exported_program
  | Jit_program_object of Core_ir.Lower.Jit.Module.t
  | Jit_run_object of Core_ir.Lower.Jit.Module.t

let entry_symbol ({ id; _ } : Core_ir.Lower.Jit.Module.t) =
  sprintf "stag_jit_entry_%d" id
;;

let program_init_symbol ({ id; _ } : Core_ir.Lower.Jit.Module.t) =
  sprintf "stag_jit_program_%d" id
;;

let run_fini_symbol ({ id; _ } : Core_ir.Lower.Jit.Module.t) =
  sprintf "stag_jit_fini_%d" id
;;

let global_scalar_symbol id =
  sprintf "stag_g_%d_scalar" (Core_ir.Global_id.to_int id)
;;

let owner_cell_symbol ({ owner_cell; _ } : Core_ir.Lower.Jit.Module.t) =
  global_scalar_symbol owner_cell
;;

let digest_symbol = "stag_program_digest"

let program_digest program =
  Md5.digest_string (Core_ir.Printer.program_to_string program) |> Md5.to_hex
;;

let static_symbol id = sprintf "stag_s_%d" (Core_ir.Static_id.to_int id)
