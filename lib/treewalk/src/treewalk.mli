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

(** The runtime type resolver (with all type declarations and coroutine frames
    registered during checking). *)
val runtime_types : t -> Runtime_types.t

(** A type variable id not used by the program's types. *)
val fresh_type_id : t -> Type.Id.t

(** The canonical name recorded for a compile-time [Fresh_exn] id, if any. *)
val fresh_exn_name : t -> int64 -> Canonical_name.t option

(** The stamp counter used during checking and evaluation. *)
val stamps : t -> Stamp_counter.t

(** The global env slot of [ident], if bound (for persistent value lifting). *)
val find_slot : t -> ident:Typed.Ident.t -> Value.t Env.Slot.t option

(** The number of entries of each table that grows as code is built and run, for
    tests that what running code adds is freed after it. *)
val table_sizes : t -> (string * int) list
