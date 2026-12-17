open! Import

(** The ownership each capture of a coroutine literal is used at in its body, at
    least: [borrowed] if no use takes it as [owned] (returns, yields, frees or
    stores it). Freeing the frame frees its captures, so its [Free] and [Copy]
    need each capture whose [Free] does something [borrowed]. *)
type t

val create : unit -> t

(** The variable of [capture], made by [fresh] at its first use. *)
val of_capture : t -> Typed.Ident.t -> fresh:(unit -> Mode.Var.t) -> Mode.Var.t

val find : t -> Typed.Ident.t -> Mode.Var.t option
