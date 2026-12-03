open! Import

(** A view a declaration is seen through, and the module it views. *)
module View : sig
  type t =
    { path : string list (** The view's own canonical path. *)
    ; target : string list (** Of the module it views, aliases followed. *)
    }
  [@@deriving compare, equal, hash, sexp_of]
end

(** A declaration by its canonical name, seen through [views]: the sealed views
    (sealed aliases, or aliases a signature describes) it was named through,
    outermost first. Transparent aliases are never views. What
    [Decl_path.Resolved] and the refs of reflection and [Stag.Code.erase] hold. *)
type t =
  { name : string
  ; views : View.t list
  }
[@@deriving compare, equal, hash, sexp_of]

(** Seen through no view. *)
val canonical : string -> t

(** Whether the declaration of canonical [name] is in the module [module_] or a
    module within it. *)
val within : string -> module_:string list -> bool

(** [views] with those of [added] whose targets enclose the declaration of
    canonical [name] before them, but those already in [views]. *)
val add_views : string -> View.t list -> added:View.t list -> View.t list

(** The canonical names of the path naming it through its outermost view, if it
    has one. *)
val through_view : t -> string list option

(** As [Prelude_path.to_string_hum] of its name, then [ via V] for each view. *)
val to_string_hum : t -> string
