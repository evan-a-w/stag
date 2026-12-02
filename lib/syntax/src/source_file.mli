open! Import

(** A file of a program, which is the module named after it, as in OCaml:
    [dir/foo_bar.stag] is [Foo_bar]. *)
type t =
  { path : string (** As given, which locations name. *)
  ; contents : string
  }
[@@deriving sexp_of]

(** [".stag"]. *)
val extension : string

(** [Foo_bar] for [dir/foo_bar.stag] or [dir/Foo_bar.stag] (or [.stagi]). Errs
    unless the basename is [.stag] after a letter followed by letters, digits,
    [_] and [']. *)
val module_name : string -> (string, string) Result.t

module Error : sig
  type t =
    | Parse of Parser.Error.t
    | Invalid_file_name of
        { path : string
        ; message : string
        }
    | No_implementation of string
    (** The path of an interface whose implementation is not given. *)
  [@@deriving sexp_of]

  (** [Invalid_file_name] is at the start of the file. *)
  val loc : t -> Loc.t
end

(** The module of the file: [Toplevel.Module], named at the start of the file,
    of its toplevels. *)
val parse : t -> (Syntax.Toplevel.t, Error.t) Result.t

(** As [parse], past syntax errors ([Parser.program_recovering]): [None] only
    for an invalid file name. *)
val parse_recovering : t -> Syntax.Toplevel.t option * Error.t list

(** [".stagi"]: an interface, which seals the implementation of its name. *)
val interface_extension : string

val is_interface : string -> bool
val parse_interface : t -> (Interface.t, Error.t) Result.t

(** The [Toplevel.Module] [toplevel] as a [Sealed_module] of [interface], of the
    file [path]. *)
val sealed
  :  Syntax.Toplevel.t
  -> Interface.t
  -> path:string
  -> Syntax.Toplevel.t

module Parsed : sig
  type nonrec t =
    { modules : Syntax.Toplevel.t option list
    (** Of the implementations, in order, as [parse_recovering]. *)
    ; orphans : (t * Interface.t) list (** Interfaces with no implementation. *)
    ; errors : Error.t list
    }
end

(** Parses the implementations in [files] as [parse_recovering], each sealed by
    the interface in [files] of the same path but for the extension, if any. *)
val parse_all_recovering : t list -> Parsed.t

(** The error of an interface with no implementation. *)
val no_implementation : t * Interface.t -> Error.t
