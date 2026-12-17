open! Import

val is_reserved : string -> bool
val is_runtime_ident : string -> bool

(** Sanitizes a Stag name into a readable, safe JS identifier that never starts
    with [$] and never collides with JS reserved words or standard globals. *)
val sanitize : string -> Js_ast.Ident.t

module Scope : sig
  type t

  val create : unit -> t
  val copy : t -> t
  val reserve : t -> Js_ast.Ident.t -> unit
  val fresh_ident : t -> string -> Js_ast.Ident.t
  val fresh_ident_with_stamp : t -> base:string -> stamp:int -> Js_ast.Ident.t
end
