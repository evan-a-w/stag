open! Import

(** The canonical names of the prelude's items the compiler refers to, as
    modules and values of their paths: [Prelude_name.Stag.Expr.t] names
    [Stag.Expr.t]. A constructor's value is its name in lowercase
    ([Prelude_name.Stag.Type.Kind.variant]). *)

val cons : Canonical_name.t
val coroutine_done : Canonical_name.t
val coroutine_running : Canonical_name.t
val division_by_zero : Canonical_name.t
val never : Canonical_name.t
val nil : Canonical_name.t
val none : Canonical_name.t
val return_ : Canonical_name.t
val some : Canonical_name.t
val step : Canonical_name.t
val yield : Canonical_name.t
val box : Canonical_name.t
val call : Canonical_name.t
val resume : Canonical_name.t

(** The module type of an implicit a [yield_from] of a user coroutine resumes it
    through. *)
val coroutine : Canonical_name.t

val call_read_only : Canonical_name.t
val copy : Canonical_name.t
val free : Canonical_name.t

(** The prelude's [copy] and [free] functions, of an implicit [Copy] or [Free]. *)
val copy_value : Canonical_name.t

val free_value : Canonical_name.t
val list : Canonical_name.t
val offset : Canonical_name.t
val option : Canonical_name.t

module Box : sig
  val make : Canonical_name.t
end

module Ptr : sig
  val make : Canonical_name.t
end

module Stag : sig
  val append : Canonical_name.t

  module Constructor_ref : sig
    val t : Canonical_name.t
  end

  module Expr : sig
    val t : Canonical_name.t
  end

  module Field_ref : sig
    val t : Canonical_name.t
  end

  module Implicit_module_rhs : sig
    val t : Canonical_name.t
  end

  module Layout : sig
    val size_of : Canonical_name.t
  end

  module Lit : sig
    val t : Canonical_name.t
  end

  module Macro : sig
    val t : Canonical_name.t
  end

  module Module_arg : sig
    val t : Canonical_name.t
  end

  module Module_expr : sig
    val t : Canonical_name.t
  end

  module Module_ref : sig
    val t : Canonical_name.t
  end

  module Module_type : sig
    val t : Canonical_name.t

    module Constraint : sig
      val t : Canonical_name.t
    end

    module Item : sig
      val t : Canonical_name.t
    end
  end

  module Mode_expr : sig
    val t : Canonical_name.t

    module Atom : sig
      val t : Canonical_name.t
    end

    module Axis : sig
      val t : Canonical_name.t
    end

    module Bound : sig
      val t : Canonical_name.t
    end

    module Constraint : sig
      val t : Canonical_name.t
    end

    module Layout_var : sig
      val t : Canonical_name.t
    end

    module Term : sig
      val t : Canonical_name.t
    end

    module Var_bound : sig
      val t : Canonical_name.t

      module Target : sig
        val t : Canonical_name.t
      end
    end

    module Var_name : sig
      val t : Canonical_name.t
    end
  end

  module Offset_step : sig
    val t : Canonical_name.t
  end

  module Path : sig
    val t : Canonical_name.t
  end

  module Pattern : sig
    val t : Canonical_name.t

    module Rest : sig
      val t : Canonical_name.t
    end
  end

  module Sealed_expr : sig
    val t : Canonical_name.t
  end

  module Sig_item : sig
    val t : Canonical_name.t
  end

  module Toplevel : sig
    val t : Canonical_name.t
  end

  module Type : sig
    val t : Canonical_name.t

    module Decl : sig
      val t : Canonical_name.t
    end

    module Kind : sig
      val alias : Canonical_name.t
      val record : Canonical_name.t
      val variant : Canonical_name.t
    end
  end

  module Type_decl : sig
    module Kind : sig
      val t : Canonical_name.t
    end

    module Param : sig
      val t : Canonical_name.t
    end
  end

  module Type_expr : sig
    val t : Canonical_name.t

    module Arg : sig
      val t : Canonical_name.t
    end

    module Bound : sig
      val t : Canonical_name.t
    end

    module Bound_lock : sig
      val t : Canonical_name.t
    end

    module Frame : sig
      val t : Canonical_name.t
    end

    module Frame_ability : sig
      val t : Canonical_name.t
    end

    module Row : sig
      val t : Canonical_name.t
    end
  end

  module Type_ref : sig
    val t : Canonical_name.t

    module Path : sig
      val prelude : Canonical_name.t
      val program : Canonical_name.t
      val t : Canonical_name.t
    end
  end

  module Value_ref : sig
    val t : Canonical_name.t
  end
end

module Unsafe : sig
  module Raw_ptr : sig
    val t : Canonical_name.t
  end
end

(** Every name above. *)
val all : Canonical_name.t list
