open! Import

module Value_flag : sig
  type t =
    { name : string
    ; aliases : string list
    ; allow_equals : bool
    }
end

(** Normalizes [flag=value] arguments for [subcommand] into [[flag; value]],
    stopping at [--] and skipping values consumed by flags in [value_flags]. *)
val normalize_subcommand_flags
  :  subcommand:string
  -> value_flags:Value_flag.t list
  -> string list
  -> string list

(** Value flags shared between [stag compile] and [stag-build compile]. *)
val shared_compile_value_flags : Value_flag.t list
