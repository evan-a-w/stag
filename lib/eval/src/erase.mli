open! Import

(** The syntax of code, for [Stag.Code.erase]: its own binders by their names
    (renamed, eg. [x_1], where a name would capture another variable), its free
    variables by name, and what it refers to outside it by canonical name
    ([Syntax.Decl_path.Resolved]): toplevels, prims, intrinsics, constructors
    and fields. Nodes keep the locations of the quotes they come from.

    Errs on a variable bound outside the code that is not a toplevel, a local
    function the code embeds, as nothing names it where the code is spliced. *)

module Error : sig
  type t =
    | Reached_error
    (** Of code with what did not check ([Typed.Expr.Desc.Error]). *)
    | Inexpressible of Base.Error.t
    (** Of what no syntax names where the code is spliced: a local it embeds, an
        external, or an intrinsic only the prelude may use. *)
  [@@deriving sexp_of]
end

(** With [embedded], a local the code embeds is named [embedded] of it, rather
    than an error: syntax to compare code by, not to splice.

    With [should_seal], each [In_viewpoint] node is preserved as an opaque
    [Syntax.Expr.In_viewpoint] only when [should_seal] returns [true]; by
    default every [In_viewpoint] node is preserved. *)
val expr
  :  ?embedded:(Typed.Ident.t -> string)
  -> ?should_seal:(viewpoint:Module_path.t -> sealed_ty:Type.ty option -> bool)
  -> Typed.Expr.t
  -> (Syntax.Expr.t, Error.t) Result.t

(** Erases a code value quoted at [code_vp] with static inner type [sealed_ty],
    called from [caller_vp]. Preserves [In_viewpoint] opaquely when [seal]
    requires sealing across the boundary. *)
val code
  :  ?seal:Viewpoint_seal.t
  -> code_vp:Module_path.t
  -> caller_vp:Module_path.t option
  -> sealed_ty:Type.ty option
  -> Typed.Expr.t
  -> (Syntax.Expr.t, Error.t) Result.t
