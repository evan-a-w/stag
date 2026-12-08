open! Import

(** Splices of code whose context isn't known there, in the same quote with the
    same locals in scope, resolve the entries that reach it later alike: their
    bounds are the same, kept once, so they share one site and the toplevels it
    captured. *)
module Key : sig
  type t =
    { quote : int
    ; locals : String.Set.t
    }
  [@@deriving compare, sexp_of]

  include Comparable.S_plain with type t := t
end

type t =
  { site : Type.splice_site
  ; captured : Typed.Toplevel_ident.t String.Table.t
  }
