open! Import

(** The code wire format (see [docs/plans.md], "Code wire format"): the one
    encoding of code crossing between OCaml and the C runtime. [Writer] writes
    templates from typed trees, for [stag_quote.c] to build code values from;
    [Reader] reads the code [stag_quote.c] writes back for [Stag.Code.run]. The
    tags are [Code_wire_tags]'. *)

module Tags = Stag_code_wire_tags.Code_wire_tags

(** A value code embeds: in a template, one the quote's evaluation boxes; read
    back, one [Stag.Code.run] binds around the code. *)
module Capture : sig
  type 'ident t =
    { ident : 'ident
    ; type_id : int
    (** Of the program's capture types ([Prog_ctx.intern_capture_ty]). *)
    ; scalar_bytes : int
    ; ptr_words : int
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
      ; sealed_ty : Type.ty option -> int
      }
  end

  (** How splices of the quote being written are filled. *)
  module Holes : sig
    type t =
      | None_ (** The tree isn't a quote's body: no splice is a hole. *)
      | Of_quote of { sealed_ty : index:int -> Typed.Expr.t -> int }
      (** The splices of the quote's own level are holes, numbered in order,
          filled when the template is built; [sealed_ty] gives the sealed type
          id of the hole for the splice. *)
  end

  module Written : sig
    type t =
      { bytes : string
      ; stamps : int Typed.Ident.Map.t
      (** Of its binders and captures: below [Tags.initial_quote_stamp]. *)
      ; holes : int
      }
  end

  val write
    :  statics:Statics.t
    -> holes:Holes.t
    -> captures:Typed.Ident.t Capture.t list
    -> viewpoint:Module_path.t option
    -> Typed.Expr.t
    -> Written.t Or_error.t
end

module Reader : sig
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

  module Read : sig
    type t =
      { expr : Run_code.Decoded.Expr.t
      ; captures : Typed.Ident.t Capture.t list
      (** In table order; the [Persistent_local]s of [expr] refer to these
          idents. *)
      }
    [@@deriving sexp_of]
  end

  (** Its idents are fresh ([stamps]), of [owner]; each capture's has the info
      [capture_info] gives for its type id. *)
  val read
    :  statics:Statics.t
    -> stamps:Stamp_counter.t
    -> owner:Typed.Ident.Owner.t
    -> capture_info:(type_id:int -> Typed.Ident_info.t Or_error.t)
    -> string
    -> Read.t Or_error.t
end
