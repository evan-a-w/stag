open! Import

(** A [.stagi] file: the signature of the [.stag] file (or library) of its name,
    as the items of a [sig ... end]. *)

(** [[%%generated]] or [[%%generated name]]: items the build keeps equal to the
    inferred signature of what the rest of the interface doesn't declare, or of
    the items named [name]. *)
module Generated : sig
  type t =
    { name : Syntax.Name.t option
    ; items : Syntax.Module_type.Item.t list
    ; loc : Loc.t (** Of the whole block. *)
    }
  [@@deriving sexp_of]
end

module Part : sig
  type t =
    | Item of Syntax.Module_type.Item.t
    | Generated of Generated.t
  [@@deriving sexp_of]
end

type t = Part.t list [@@deriving sexp_of]

(** The items of its signature, those of generated blocks in place. *)
val items : t -> Syntax.Module_type.Item.t list

val generated : t -> Generated.t list

(** [sig items end], located at the start of [file]. *)
val module_type : t -> file:string -> Syntax.Module_type.t

(** The names [item] declares in its namespace: values, types, exceptions,
    modules and module types are each named apart. *)
val declared_name : Syntax.Module_type.Item.t -> Item_namespace.Name.t option

(** A block's source, as the build writes it: [[%%generated], the name if
    any, then [items] indented by two, each on its own lines, then [\]]. *)
val print_generated : name:string option -> lines:string list -> string
