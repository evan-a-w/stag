open! Import

(** Region and closure lock chains crossed between a binding (outer) and a use
    or assignment (inner), shared by [Mode_rules] and [Unify]. *)

module Lock : sig
  type t =
    | Closure of Var.t
    | Region
    | Exclave
  [@@deriving sexp_of]

  val equal : t -> t -> bool
end

(** How [locks] (innermost first) transforms locality between outer and inner. *)
val locality_map : ?assign:bool -> Lock.t list -> Locality_map.t

(** Constrains [outer] and [inner] across [locks] (innermost first): for
    [assign = false], reading [outer] at [inner]; for [assign = true], assigning
    [inner] into [outer]. *)
val apply
  :  ids:Id_source.t
  -> rank:int
  -> crossing:Crossing.t
  -> assign:bool
  -> name:string
  -> ?loc:Loc.t
  -> Lock.t list
  -> outer:Var.t
  -> inner:Var.t
  -> (unit, Mode_error.t) Result.t
