open! Import

(** A declaration that is not abstract, as reflection gives it
    ([Stag.Type.Decl.t]): its constructors and fields by canonical name, and
    views, and the types in it by canonical name ([Syntax.Decl_path.Resolved]). *)

module Kind : sig
  type t =
    | Variant of (Syntax.Decl_name.t * Syntax.Type_expr.t list) list
    | Record of (Syntax.Decl_name.t * Syntax.Type_expr.t) list
    | Alias of Syntax.Type_expr.t
end

type t =
  { params : Syntax.Type_decl.Param.t Located.t list
  ; kind : Kind.t
  }

(** [t] as seen through [views]: its constructors, fields and types. *)
val seen_through : t -> Syntax.Decl_name.View.t list -> t

(** Maps every canonical [Module_path.t] inside [t] (in its constructors,
    fields, type references and views) with [f]. *)
val map_paths : t -> f:(Module_path.t -> Module_path.t) -> t

(** What [Stag.Type.decl] returns: [decl], as a value of [decl_type], the record
    type [Stag.Type.Decl.t]. *)
module Reflection : sig
  type nonrec t =
    { decl : t option
    ; decl_type : Typed.Record_type.t
    }
end
