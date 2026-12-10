open! Import
module Env = Env
module Scope = Scope
module Syntax_value = Syntax_value

module Value : sig
  include module type of struct
    include Value
  end

  val type_id : t Type_equal.Id.t
  val to_syntax : 'a Generated_syntax.t -> t -> loc:Loc.t -> 'a Or_error.t

  (** What code embedding [persistent] embeds. *)
  val captures : captured Typed.Ident.Map.t -> Captures.t
end

include Interpreter_intf.S with module Value := Value

(** The binders from outside the closure [ident] that it reads when called,
    including itself if it is recursive and those embedded by quotes it builds.
    Only the expansions of toplevel splices are read. *)
val captures
  :  ident:Typed.Ident.t
  -> args:Typed.Ident.t list
  -> body:Typed.Expr.t
  -> Typed.Ident.Hash_set.t

(** Drops dead weak-table entries (such as [observes_memo]). *)
val collect : t -> unit

(** The number of entries of each table that grows as code is built and run, for
    tests that what running code adds is freed after it. *)
val table_sizes : t -> (string * int) list
