open! Import

(** An interpreter of any implementation, with its state. Its functions are
    those of [Interpreter_intf.S]. *)
type t = T : (module Interpreter_intf.S with type t = 'a) * 'a -> t

(** A value of any interpreter's. *)
module Value : sig
  type t [@@deriving sexp_of]

  val to_string_hum : ?max_length:int -> t -> string
  val to_syntax : t -> 'a Generated_syntax.t -> loc:Loc.t -> 'a Or_error.t

  (** [Interpreter_intf.Value.same], false of values of different kinds of
      interpreter. *)
  val same
    :  t
    -> t
    -> same_name:(Module_path.t -> Module_path.t -> bool)
    -> bool
end

val create : (module Interpreter_intf.S) -> stamps:Stamp_counter.t -> t

(** Makes interpreters of the same kind as [t], with state of their own. *)
val creator : t -> stamps:Stamp_counter.t -> t

(** Of the interpreter module [t] is of. *)
val kind : t -> Type_equal.Id.Uid.t

val set_output : t -> (string -> unit) -> unit
val set_argv : t -> string list -> unit
val with_input : t -> In_channel.t -> f:(unit -> 'a) @ local -> 'a
val with_output : t -> (string -> unit) -> f:(unit -> 'a) @ local -> 'a
val set_limits : t -> Limits.t -> unit

val set_check_code
  :  t
  -> (Run_code.t -> ty:Type.ty option -> level:int -> Typed.Expr.t Or_error.t)
  -> unit

val set_viewpoint_seal : t -> Viewpoint_seal.t -> unit
val set_fresh_type_id : t -> (unit -> Type.Id.t) -> unit
val set_frames : t -> Frames.t -> unit

val add_type_decl
  :  t
  -> name:Canonical_name.t
  -> decl:Signature.Type_decl.t
  -> unit

val add_scc : t -> Typed.Scc.t -> allocations:Typed.Allocation.t list -> unit

val splice
  :  t
  -> code:Typed.Expr.t
  -> owner:Typed.Ident.Owner.t
  -> level:int
  -> viewpoint:Module_path.t
  -> entry:(string -> (Typed.Var_ref.t * Syntax.Decl_name.View.t list) option)
  -> reflect:Reflector.t
  -> (Typed.Expr.t * Captures.t) Or_error.t

val run
  :  t
  -> ?viewpoint:Module_path.t
  -> Typed.Expr.t
  -> level:int
  -> reflect:Reflector.t
  -> Value.t Or_error.t

val apply_syntax
  :  t
  -> ?viewpoint:Module_path.t
  -> Value.t
  -> input_kind:'a Generated_syntax.t
  -> input:'a
  -> output_kind:'b Generated_syntax.t
  -> loc:Loc.t
  -> reflect:Reflector.t
  -> 'b Or_error.t

val run_expect_test
  :  t
  -> Typed.Expect_test.t
  -> on_expect:(string Located.t -> unit)
  -> unit Or_error.t

val eval_toplevel : t -> ident:Typed.Toplevel_ident.t -> unit Or_error.t
val find : t -> ident:Typed.Ident.t -> Value.t Or_error.t

(** [find] of a toplevel. *)
val find_toplevel : t -> ident:Typed.Toplevel_ident.t -> Value.t Or_error.t

(** The state, if [t] is of the implementation [id] names. *)
val state : t -> 'a Type_equal.Id.t -> 'a option
