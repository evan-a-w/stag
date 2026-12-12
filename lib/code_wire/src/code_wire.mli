open! Import

(** The code wire format (see [docs/plans.md], "Code wire format"): the one
    encoding of code crossing between OCaml and the C runtime. [Writer] writes
    templates from typed trees, for [stag_quote.c] to build code values from;
    [Reader] reads the code [stag_quote.c] writes back for [Stag.Code.run]. The
    tags are [Code_wire_tags]'. *)

module Tags = Stag_code_wire_tags.Code_wire_tags

(** A value or polymorphic local code embeds: in a template, one the quote's
    evaluation boxes or references; read back, one [Stag.Code.run] binds around
    the code. *)
module Capture : sig
  module Kind : sig
    type 'ty t =
      | Plain of
          { ty : 'ty
          (** Its exact type, its modes fixed as the instance making the code
              has them. *)
          ; binding : Mode.Const.t (** The mode it is bound at. *)
          ; box : Run_code.Capture_box.t
          }
      | Poly of
          { poly_id : int
          ; sub_captures : int list
          (** Indices of its sub-captures in the capture table, each strictly
              less than this capture's index. *)
          }
    [@@deriving sexp_of]
  end

  type ('ident, 'ty) t =
    { ident : 'ident
    ; direct : bool
    (** Whether the quote body references this capture directly (rather than
        only reaching it through a [Poly] capture's [sub_captures]). *)
    ; kind : 'ty Kind.t
    }
  [@@deriving sexp_of]
end

module Writer : sig
  (** The indices into the code's reference array (the template's static
      pointers) of the statics it refers to, and the program's ids of viewpoints
      and sealed types. *)
  module Statics : sig
    type t =
      { decl_ref : Decl_ref.t -> int
      ; annot : Syntax.Annot.t -> int (** Never given [Syntax.Annot.none]. *)
      ; type_expr : Syntax.Type_expr.t -> int
      ; viewpoint : Module_path.t -> int
      ; sealed_ty : Type.ty -> int
      }
  end

  (** How splices of the quote being written are filled. *)
  module Holes : sig
    type t =
      | None_ (** The tree isn't a quote's body: no splice is a hole. *)
      | Of_quote of { sealed_ty : index:int -> Typed.Expr.t -> Type.ty }
      (** The splices of the quote's own level are holes, numbered in order,
          filled when the template is built; [sealed_ty] gives the sealed type
          of the hole for the splice. *)
  end

  (** The types of the nodes of the quote being written, as the instance of the
      code making it has them: each node's type [instantiate]d, with its mode
      variables kept as variables (each plain capture fixes its own modes). *)
  module Types = Stag_eval.Instance_types

  module Written : sig
    type t =
      { bytes : string
      ; holes : int
      }
  end

  val write
    :  statics:Statics.t
    -> holes:Holes.t
    -> types:Types.t
    -> captures:(Typed.Ident.t, Type.ty * Mode.Const.t Int.Map.t) Capture.t list
         (** Each with its type and the points the instance fixed its mode
             variables at ([Captures.Modes]). *)
    -> viewpoint:Module_path.t option
    -> Typed.Expr.t
    -> Written.t Or_error.t
end

module Reader : sig
  (** Source widths in template capture-table order: the exact box size in bytes
      for plain captures, one owner pointer for polymorphic captures. Only the
      prefix through the capture table is read and validated. *)
  val capture_widths : string -> int array Or_error.t

  (** What the reference array's indices, viewpoint ids and sealed type ids the
      code refers to are. *)
  module Statics : sig
    type t =
      { decl_ref : int -> Decl_ref.t option
      ; annot : int -> Syntax.Annot.t option
      ; type_expr : int -> Syntax.Type_expr.t option
      ; viewpoint : int -> Module_path.t option
      ; sealed_ty : int -> Type.ty option
      }
  end

  (** Its idents are fresh ([stamps]), of [owner], without infos: the check
      gives them theirs. *)
  val read
    :  statics:Statics.t
    -> stamps:Stamp_counter.t
    -> owner:Typed.Ident.Owner.t
    -> string
    -> Run_code.Decoded.Code.t Or_error.t
end
