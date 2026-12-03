open! Import

(** A view a declaration is seen through, and the module it views. *)
module View : sig
  type t =
    { path : Module_path.t (** The view's own canonical path. *)
    ; target : Module_path.t
    (** Of the module it views (transparent aliases followed, stopping at
        views). *)
    }
  [@@deriving compare, equal, hash, sexp_of]
end

(** A declaration by its canonical name, seen through [views]: the sealed views
    (sealed aliases, or aliases a signature describes) it was named through,
    outermost first. Transparent aliases are never views. What
    [Decl_path.Resolved] and the refs of reflection and [Stag.Code.erase] hold. *)
type t =
  { name : Canonical_name.t
  ; views : View.t list
  }
[@@deriving compare, equal, hash, sexp_of]

(** Seen through no view. *)
val of_canonical : Canonical_name.t -> t

val canonical : string -> t
val canonical_string : t -> string

(** Whether the declaration [name] is in [module_] or a module within it. *)
val within : Canonical_name.t -> module_:Module_path.t -> bool

(** [views] with those of [added] (outermost first) whose targets enclose the
    declaration as seen after its inner views, before them, skipping duplicates. *)
val add_views
  :  Canonical_name.t
  -> View.t list
  -> added:View.t list
  -> View.t list

(** The declaration's path folded through its views innermost to outermost, if
    any view applied. *)
val through_view : t -> Canonical_name.t option

(** As [Canonical_name.to_string_hum] of its name, then [ via V] for each view. *)
val to_string_hum : t -> string
