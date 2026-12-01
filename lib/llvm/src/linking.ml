open! Import

type t =
  | Program
  | Exported_program
  | Jit_module of Core_ir.Lower.Jit.Module.t

let entry_symbol ({ first_fn; _ } : Core_ir.Lower.Jit.Module.t) =
  sprintf "stag_jit_entry_%d" first_fn
;;

let digest_symbol = "stag_program_digest"

let program_digest program =
  Md5.digest_string (Core_ir.Printer.program_to_string program) |> Md5.to_hex
;;

let static_symbol id = sprintf "stag_s_%d" (Core_ir.Static_id.to_int id)
