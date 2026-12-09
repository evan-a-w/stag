open! Import

(** How an entry of code spliced here is provided: by [provider], which may be a
    local of the quote bound around the splice to what the entry's name, written
    here, would refer to ([binding]), as for a value of an earlier stage, which
    the code embeds. *)
type t =
  { provider : Typed.Provider.t
  ; binding : (Typed.Ident.t * Typed.Expr.t) option
  }

val of_provider : Typed.Provider.t -> t

(** [splice] within the bindings of [provided]. *)
val bind_around : t list -> Typed.Expr.t -> Typed.Expr.t
