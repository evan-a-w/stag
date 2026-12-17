open! Import

(** A use of a variable in a quote, at [loc], where its binding, at [var_level],
    was unusable, so it is a free variable of the quote. *)
module Unusable_in_quote : sig
  type t =
    { loc : Loc.t
    ; var_level : Env.Level.t
    ; used_at : Env.Level.t
    }
  [@@deriving compare, equal, hash, sexp_of]
end

(** An abstract type of an implicit parameter, named as the code refers to it:
    [K.t] is [{ param = "K"; segments = []; name = "t" }]. *)
module Instance_type_name : sig
  type t =
    { param : string
    ; segments : string list
    ; name : string
    }
  [@@deriving compare, equal, hash, sexp_of]

  val to_string : t -> string
end

(** Why a quote can't embed a local of an earlier level. *)
module Not_embeddable_why : sig
  type t =
    | Defining (** It is used in its own definition. *)
    | Unknown
    (** Its stage isn't known to be [portable], though it could be: eg. an
        unannotated parameter. *)
    | Nonportable (** Its value is known not to be [portable]. *)
  [@@deriving compare, equal, hash, sexp_of]
end

(** What generates declarations: an include (or a spliced module), or the splice
    defining a type [type t = .~e]. *)
module Splice_kind : sig
  type t =
    | Include
    | Type_definition
  [@@deriving compare, equal, hash, sexp_of]
end

module Yield_kind : sig
  type t =
    | Yield
    | Yield_from
  [@@deriving compare, equal, hash, sexp_of]

  val keyword : t -> string
end

(** A [region_] or [exclave_], which a suspension may not be within. *)
module Region_kind : sig
  type t =
    | Region
    | Exclave
  [@@deriving compare, equal, hash, sexp_of]

  val keyword : t -> string
end

(** How a yielding local function is used other than by a direct call. *)
module Yielding_misuse : sig
  type t =
    | Not_called (** As a value. *)
    | Partially_applied of
        { arity : int
        ; given : int
        }
    | Across_boundary
    (** Within a [->] function, a coroutine or a quote nested in the coroutine
        it yields to. *)
    | Recursive_not_tail
    | Recursive_in_handler
    (** Within the scrutinee of a [match] with [exception] cases. *)
  [@@deriving compare, equal, hash, sexp_of]
end

module Kind : sig
  (** Names of toplevels, types, constructors and fields are canonical, except
      for paths ([Syntax.Decl_path.t]), which are as written. *)
  type t =
    | Unification_error of Unification_error.t
    | Not_in_scope of Syntax.Decl_path.t
    | Duplicate_toplevel of Canonical_name.t
    | Duplicate_substitution of string
    | Unused_substitution of string
    (** An explicit substitution of a name that the spliced code doesn't have as
        a free variable. *)
    | Variable_used_at_wrong_level of
        { name : string
        ; var_level : Env.Level.t
        ; used_at : Env.Level.t
        }
    | Free_in_spliced_code of
        { name : string
        ; unusable : Unusable_in_quote.t
        }
    (** Code is spliced where [name] is unbound, from a quote that had [name] as
        a free variable: there, [name] was bound in another quote of the same
        level ([unusable]), so not usable. *)
    | Captured_late of string
    (** The entry [name] reached the rest of the context of code spliced here
        once the splice was settled, though a local or toplevel here would bind
        it ([Typecheck.pending_splice]). *)
    | Not_embeddable of
        { name : string
        ; why : Not_embeddable_why.t
        ; spliced : bool [@sexp.bool]
        (** Whether spliced code uses [name], rather than the quote. *)
        }
    | Embedded_at_unknown_type of
        { name : Value_name.t
        ; ty : string
        }
    (** The code a splice gave embeds [name], of type [ty], whose layout depends
        on type variables not known when the splice ran. *)
    | Forgotten of string
    | Duplicate_forget of string
    | Unbound_module of Syntax.Decl_path.t
    | Unbound_type of Syntax.Decl_path.t
    | Unbound_type_variable of string
    | Type_variable_kind_mismatch of string
    | Unbound_constructor of Syntax.Decl_path.t
    | Unbound_field of Syntax.Decl_path.t
    | No_such_constructor of
        { type_name : Canonical_name.t
        ; constructor : string
        }
    | No_such_field of
        { type_name : Canonical_name.t
        ; field : string
        }
    | Type_arity_mismatch of
        { type_name : Syntax.Decl_path.t
        ; expected : int
        ; got : int
        }
    | Type_arg_kind_mismatch of
        { type_name : Syntax.Decl_path.t
        ; param : Syntax.Type_decl.Param.t
        }
    | Cyclic_type_alias of Canonical_name.t
    | Infinite_type_layout of Canonical_name.t
    | Non_regular_recursive_alias of Canonical_name.t
    | Duplicate_module of Canonical_name.t
    | Unbound_module_type of Syntax.Decl_path.t
    | Module_type_declared_later of
        { path : Syntax.Decl_path.t
        ; later : Loc.t
        ; outer : Canonical_name.t
        }
    | Invalid_constraint of string
    | Duplicate_signature_item of Item_namespace.Name.t
    | Signature_missing of
        { kind : string
        ; name : string
        }
    | Signature_value_mismatch of
        { name : string
        ; got : string
        ; expected : string
        ; outer_reasons : Mode.Reason.t list option
        ; defined_at : Loc.t
        }
    | Signature_value_returns_function of
        { name : string
        ; suggested : string
        ; defined_at : Loc.t
        }
    | Signature_type_mismatch of
        { name : string
        ; defined_at : Loc.t
        }
    | Signature_exception_mismatch of
        { name : string
        ; defined_at : Loc.t
        }
    | Exception_views_differ of
        { name : Canonical_name.t
        ; other : Canonical_name.t
        ; viewpoint : Module_path.t
        ; described : bool
        (** [name]'s module is an alias a signature describes. *)
        }
    | Signature_module_type_mismatch of
        { name : string
        ; defined_at : Loc.t
        }
    | Signature_not_mutable of
        { name : string
        ; defined_at : Loc.t
        }
    | Signature_not_implicit of
        { name : string
        ; defined_at : Loc.t
        }
    | Signature_implicit_mismatch of
        { name : string
        ; reason : string
        }
    | Signature_module_alias_mismatch of
        { name : string
        ; expected : Syntax.Decl_path.t
        }
    | Package_functor_sig
    | Package_polymorphic_value of { name : string }
    | Package_mode_polymorphic_value of { name : string }
    | Package_implicit_value of { name : string }
    | Package_implicit_module of { name : string }
    | Package_unsized_value of
        { kind : string
        ; name : string
        ; ty : string
        }
    | Package_sealed_frame of { name : string }
    | Package_type_unknown
    | Not_a_package of { got : string }
    | Unpack_type_unknown
    | Local_module_unsupported of string
    | Misplaced_implicit_arrow
    | Row_implicit_in_declaration of string
    | Implicit_functor_sig
    | Implicit_module_missing_sig of string
    | Implicit_module_no_named_sig of { name : string }
    | Implicit_module_unsupported_param of
        { name : string
        ; param : string
        }
    | Implicit_non_decreasing of
        { name : string
        ; param : string
        ; reason : string
        }
    | No_implicit_found of
        { sig_name : string
        ; target_types : string
        ; unconstrained_var : bool
        ; trace : string list
        }
    | Ambiguous_implicit of
        { sig_name : string
        ; target_types : string
        ; candidates : string list
        }
    | Implicit_resolution_depth_exceeded of
        { sig_name : string
        ; target_types : string
        ; limit : int
        }
    | Implicit_specialize_depth_exceeded of
        { name : Canonical_name.t
        ; limit : int
        }
    | Too_many_implicit_args of
        { expected : int
        ; got : int
        }
    | Not_an_implicit_function
    | Implicit_arg_mismatch of
        { param : string
        ; arg : string
        ; reason : string
        }
    | Implicit_local_unpacked_package of string
    | Implicit_type_param_in_nominal_type of
        { type_name : string
        ; param : string
        }
    | Implicit_type_param_not_generalized of
        { name : string
        ; param : string
        }
    | Higher_rank_implicit
    | Module_alias_cycle of string
    | Functor_as_module of string
    | Functor_instantiated_infinitely of Canonical_name.t
    | Functor_applications_too_deep of int
    | Functor_argument_cut of string
    | Struct_argument_named of
        { argument : string
        ; functor_ : string
        }
    | Splice_differs_in_instance of
        { instance : Module_path.t
        ; functor_ : Module_path.t
        }
    | Splice_incomparable_in_instance of
        { instance : Module_path.t
        ; functor_ : Module_path.t
        }
    | Functor_application_in_value_path of string
    | Not_a_functor of string
    | Functor_arity of
        { functor_ : string
        ; expected : int
        ; got : int
        }
    | Functor_signature_mismatch of
        { name : string
        ; reason : string
        }
    | Functor_argument_mismatch of
        { functor_ : string
        ; param : string
        ; error : t
        }
    | Functor_signature_param_mismatch of
        { name : string
        ; param : string
        ; impl_param : string
        ; error : t
        }
    | Functor_signature_result_mismatch of
        { name : string
        ; error : t
        }
    | Module_type_cycle of string
    | Signature_cycle of Module_path.t
    | Signature_immutable of string
    (** A module type or sealed module, not yet checked. *)
    | Ambiguous_view of
        { name : Canonical_name.t
        ; views : Module_path.t list
        }
    (** A canonical ref a seal hides, that several views expose through
        different seals. *)
    | Duplicate_type of Canonical_name.t
    | Duplicate_type_parameter of
        { type_name : string
        ; param : string
        }
    | Unsized_type_parameter of
        { type_name : string
        ; param : string
        }
    | Duplicate_constructor of Canonical_name.t
    | Duplicate_field of Canonical_name.t
    | Repeated_field of string (** In a record expression or pattern. *)
    | Constructor_arity_mismatch of
        { constructor : Canonical_name.t
        ; expected : int
        ; got : int
        }
    | Missing_field of Canonical_name.t
    | Fields_of_different_types of
        { field : Canonical_name.t
        ; expected_type : Canonical_name.t
        ; actual_type : Canonical_name.t
        }
    | Empty_record
    | Misplaced_exception_pattern
    | Match_without_value_cases
    | Non_exhaustive_match of string
    (** A value of the scrutinee no case matches, as a pattern. *)
    | Unused_arm
    | Unused_exception_arm
    | Duplicate_pattern_variable of string
    | Or_pattern_variable_missing of string
    | Or_pattern_variable_type of
        { name : string
        ; error : Unification_error.t
        }
    | Duplicate_parameter of string
    | Duplicate_row_entry of string
    | Assign_to_immutable of string
    | Store_not_through_pointer
    (** A [Store] whose target is not a dereference, or a field of one. *)
    | Store_into_box (** A [Store] through a [box], which is immutable. *)
    | Not_addressable of string (** [&e] of what has no address, and why. *)
    | Exclave_not_in_tail_position
    (** [exclave_ e] other than as the result of a function body. *)
    | Stack_not_on_allocation (** [stack_ e] where [e] allocates nothing. *)
    | Compile_time_use_of_mutable of
        { toplevel : Canonical_name.t
        ; mutable_ : Canonical_name.t
        }
    (** Of [toplevel], which may use the mutable toplevel [mutable_] when run:
        mutable toplevels have only a runtime instance. *)
    | Compile_time_use_of_param of
        { toplevel : Canonical_name.t
        ; param : Module_path.t
        ; direct : bool
        }
    (** Of [toplevel], which is ([direct]) or may use when run a value of the
        functor's parameter [param], by its canonical name ([F.O]). *)
    | Compile_time_use_of_interface_stub of
        { toplevel : Canonical_name.t
        ; interface : Module_path.t
        }
    (** Of [toplevel], which is or may use when run a value of the module
        [interface], known by its interface only: its code is left out. *)
    | Mode_error of Mode.Error.t
    (** A value whose mode exceeds what its use allows, eg. a [nonportable] one
        captured by a closure used in a quote. *)
    | Mutable_used_outside_its_code of
        { name : string
        ; var_level : Env.Level.t
        ; used_at : Env.Level.t
        }
    (** A [let mut] local used in a quote or at compile time, outside the code
        that binds it. *)
    | Toplevel_initialization_cycle of Canonical_name.t list
    | Used_before_defined of
        { name : string
        ; shadows : bool (** It is also bound outside its definition. *)
        } (** A local value used in computing itself. *)
    | Compile_time_use_of_toplevel_being_checked of Canonical_name.t
    (** It can't be evaluated yet. *)
    | Compile_time_use_of_instance_being_checked of
        { kind : [ `Free | `Copy ]
        ; ty : Type.ty
        }
    (** The [Free] or [Copy] instance the checker makes for [ty] (as a frame's,
        of the values it holds) can't be evaluated yet. *)
    | Expect_outside_expect_test
    | Splice_evaluation_failed of
        { code : Typed.Expr.t (** The toplevel splice's. *)
        ; error : Error.t
        }
    | Malformed_syntax_splice of Error.t
    (** What a toplevel splice of a [Stag.Expr.t] evaluated to is not syntax. *)
    | Syntax_splice_with_substitutions
    | Expect_in_syntax_splice
    (** All of a splice of syntax is at the splice, so its [[%expect]]s could
        not be told apart nor corrected. *)
    | Toplevel_splice_of_neither of Type.ty
    (** The type of a toplevel splice's expression, neither code nor
        [Stag.Expr.t]. *)
    | In_syntax_splice of
        { generated : Syntax.Expr.t
        ; error : t
        }
    (** An error in the expression [generated] a toplevel splice of a
        [Stag.Expr.t] here gave. *)
    | Declaration_splice_failed of Error.t
    (** Evaluating the declaration splice's expression failed. *)
    | Malformed_declarations of Error.t
    (** What the declaration splice's expression evaluated to is not syntax (see
        [Syntax_value]). *)
    | Malformed_struct_quote of string
    (** A struct quote [.< struct ... end >.] that is not declarations with
        antiquotes, eg. one with an antiquote where a name is expected: the
        message says why. *)
    | Misplaced_type_splice
    | Splice_in_signature
    (** A type splice within a quote or compile-time code, where nothing
        evaluates it. *)
    | Misplaced_mut
    (** [mut t] other than as the type of an entry of a code type's context. *)
    | Misplaced_presence (** [x?'p : t] other than as an entry of a row. *)
    | Not_recursive of string (** [(t as 'a)] where [t] has no ['a]. *)
    | Contradictory_bound
    (** A [where] bound that makes a presence both present and absent. *)
    | Misplaced_modality
    (** [t @@ m] other than as a field's or constructor argument's type or
        [ptr]'s argument. *)
    | Frame_wildcard_in_declaration
    (** A coroutine type in a declaration with its frame [_] or unwritten. *)
    | Type_wildcard_outside_annotation
    | Frame_ability_outside_signature
    (** [(a =[y]=> r)[_ : Copy]] other than in a signature. *)
    | Frame_ability_unsealed
    (** [_ : Copy] on a frame a signature does not seal: one its value takes
        rather than gives. *)
    | Sealed_frame_not_determined of
        { name : string
        ; index : int
        }
    (** A signature's [val name] seals the frame of its [index]th coroutine type
        written [_] (from 0), and its implementation gives no one frame there. *)
    | Coroutine_holds_instance_type_constructor of
        { types : Instance_type_name.t list }
    (** A coroutine literal's frame holds values of [types], type constructors
        with parameters of implicit parameters of the code around it: laid out
        as each implicit argument has them, while a frame's variables stand only
        for types. *)
    | Sealed_frame_holds_instance_type of
        { name : string
        ; types : Instance_type_name.t list
        }
    (** A signature's [val name] seals a frame its implementation gives, which
        holds values of the abstract [types] of its implicit parameters: it is
        laid out as each argument has them, so is no one frame. *)
    | Sealed_frame_ability_not_held of
        { name : string
        ; index : int
        ; ability : Frame_ability.t
        ; reason : string
        }
    (** The [index]th frame of the [val name] written [_ : Copy] (or [Free]),
        whose implementation's frame does not allow it, as [reason] says. *)
    | Abstract_type_not_inferred of
        { type_name : string
        ; value : string
        }
    (** An abstract type of a signature its implementation does not define, and
        the signature's first [val value] mentioning it does not infer. *)
    | Locality_in_mode_argument
    (** A locality in a mode argument, as in [ptr[t @@ local]] or
        [cell[t, local]]: mode arguments are on stage and provenance only. *)
    | Relative_locality_modality
    (** A [regional] or [local] modality on a field or constructor argument. *)
    | Writable_modality
    (** A [writable] modality on a field or constructor argument. *)
    | Mode_variable_in_declaration of Syntax.Mode_expr.Var_name.t
    (** A mode variable in a declaration's type, whose arrows have fixed modes. *)
    | Pointer_free_in_declaration of Syntax.Mode_expr.Layout_var.t
    (** A [pointer_free] constraint in a declaration's type. *)
    | Unsized_in_declaration of Syntax.Mode_expr.Layout_var.t
    (** An [unsized] constraint in a declaration's type. *)
    | Abstract_unsized_in_struct of string
    (** [type t : unsized] written in a structure instead of a signature. *)
    | Unbound_constrained_variable of
        { var : Syntax.Mode_expr.Layout_var.t
        ; other_kind : bool (** The other kind of variable of its name is. *)
        ; constraint_name : string
        } (** A [with] constraint on a variable its annotation does not bind. *)
    | Anonymous_mode_in_constraint
    (** [_] in a [with] constraint, which would relate nothing else. *)
    | Invalid_mode of string
    (** A mode whose atoms contradict each other, as [const external], or a
        [with] constraint on no mode variable. *)
    | Invalid_external of
        { symbol : string
        ; problem : C_signature.Problem.t
        } (** An [external] whose type has no C signature. *)
    | Invalid_external_symbol of string
    (** An [external]'s symbol is empty or contains a NUL character. *)
    | Invalid_js_attribute
    (** [[@@js]] written on an item other than an [external] declaration. *)
    | Invalid_export of
        { symbol : string
        ; reason : string
        } (** An invalid [[@@export "sym"]] attribute. *)
    | Duplicate_export of
        { symbol : string
        ; first_loc : Loc.t
        } (** Two toplevels exported with the same C symbol name. *)
    | Export_external_collision of
        { symbol : string
        ; other_loc : Loc.t
        }
    (** A C symbol name is both declared [external] and exported with
        [[@@export]]. *)
    | Spliced_code_assigns_immutable of string
    (** Code spliced where the variable it assigns is not mutable. *)
    | Type_splice_failed of Error.t
    (** Evaluating the type splice's expression failed. *)
    | Malformed_type_splice of Error.t
    (** What the type splice's expression evaluated to is not syntax. *)
    | In_type_splice of
        { generated : Syntax.Type_expr.t
        ; error : t
        } (** An error in the type [generated] the type splice here gave. *)
    | Via_quote of
        { toplevel : Canonical_name.t
        ; quote : Loc.t
        ; error : t
        }
    (** An error of an instance here of the scheme of [toplevel], in its quote
        at [quote]: its code uses a toplevel at a type the instance makes wrong. *)
    | Type_splice_cycle
    (** Evaluating the type splice needs the splice itself, eg. its expression
        uses the declaration it is in. *)
    | Nested_type_splice
    (** A type splice gave a type or definition containing a type splice. *)
    | Type_definition_cycle of
        { name : Canonical_name.t
        ; splice : Loc.t
        }
    (** The type [name] is needed here while the splice at [splice] computes its
        definition. *)
    | Declaration_splice_cycle of
        { name : string (** The path looked up. *)
        ; module_ : string option
        (** The spliced module, or [None] for an include or a type's definition. *)
        ; splice : Loc.t
        ; splice_kind : Splice_kind.t
        }
    (** What the declaration splice at [splice] generates is needed here, while
        generating it. *)
    | Generated_after_include of
        { error : t
        ; include_ : Loc.t
        ; splice_kind : Splice_kind.t
        }
    (** [error], for a name the splice at [include_], after this point,
        generates. *)
    | Maybe_generated_by_running_include of
        { error : t
        ; include_ : Loc.t
        ; splice_kind : Splice_kind.t
        ; after : bool
        }
    (** [error], for a name the splice at [include_], being generated, may
        define: before this point, or [after] it, where it would be visible only
        after the splice. *)
    | Hidden_by_signature of
        { error : t
        ; module_ : Module_path.t
        ; erroneous : bool
        }
    (** [error], for a member that the signature of [module_] hides: if
        [erroneous], as its declaration there failed to elaborate. *)
    | Shadowed_prelude_module of
        { error : t
        ; module_ : string
        ; shadowed_by : Loc.t
        }
    (** [error], for a path through the program's module [module_], declared at
        [shadowed_by], which the prelude's has. *)
    | In_implicit_argument of
        { error : t
        ; param : string
        ; declared_at : Loc.t
        }
    (** [error], of the argument to the implicit parameter [param], located
        where it is passed: [declared_at] is where [error] was, in the
        parameter's signature. *)
    | In_generated_declaration of
        { declaration : string (** Eg. [let f], [type t]. *)
        ; generated : Syntax.Toplevel.t option
        ; error : t
        }
    (** An error in a declaration generated by a declaration splice, located at
        the splice. [generated] is [None] where an earlier error shows it. *)
    | Already_reported of Error_sink.Reported.t
    (** In place of an error reported already, eg. what the declaration splice
        that failed would have generated, to report nothing more. *)
    | Alias_unresolvable of Module_path.t
    (** [Already_reported], for a path through the alias module of this
        canonical name, which failed to resolve. *)
    | Yield_outside_coroutine of Yield_kind.t
    | Yield_across_function of
        { what : Yield_kind.t
        ; function_loc : Loc.t
        } (** Within a [->] function within a coroutine. *)
    | Yield_in_region of
        { what : Yield_kind.t
        ; region : Region_kind.t
        ; region_loc : Loc.t
        }
    | Yield_in_unboxed_closure of Yield_kind.t
    | Yield_from_not_coroutine of Type.ty
    | Coroutine_parameter_not_exhaustive of string
    | Recursive_frame of
        { name : string
        ; ty : Type.ty
        }
    (** A coroutine's frame keeps [name], of type [ty], which holds that frame
        itself by value. *)
    | Coroutine_copy_mismatch of
        { literal_loc : Loc.t
        ; recorded : Loc.t option
        }
    | Coroutine_late_capture of { captures : string list }
    | Specialised_coroutine_layout of
        { literal_loc : Loc.t
        ; held_apart : string list
        }
    (** A copy in code of the coroutine literal at [literal_loc] holds other
        values than the literal ([Frames.Copy_mismatch.Other_shape]), or the
        literal's identity is that of the one at [recorded], of another program
        ([Other_literal]). *)
    | Yielding_function_misuse of
        { name : string
        ; misuse : Yielding_misuse.t
        }
    | Not_callable of Type.ty
    (** [f x] of an [f] whose type is neither a function nor callable. *)
    | Callable_not_mutable of
        { name : string
        ; ty : Type.ty
        }
    (** [f x] of an immutable [f] that changes as it is called: a coroutine. *)
    | Unsupported of string
    (** A parsed language construct not yet implemented in the typechecker. *)
    | Internal_error of Error.t
    (** A bug in the checker, rather than in the program. *)
  [@@deriving sexp_of]
end

(** The names of the program's types and modules that shadow the prelude's where
    an error is: those declared, other than by an include, in the modules
    enclosing it. *)
module In_scope : sig
  type t =
    { types : String.Set.t
    ; modules : String.Set.t
    ; root_modules : String.Set.t (** The program's root modules. *)
    }
end

(** Where in the source the error is, [Loc.none] for code generated by a
    toplevel splice with no better location. [in_scope] is [None] until the
    error leaves the module it is in. *)
type t =
  { loc : Loc.t
  ; kind : Kind.t
  ; in_scope : In_scope.t option
  }

(** As [kind]'s, followed by [@ loc] unless [loc] is [Loc.none]. *)
val sexp_of_t : t -> Sexp.t

val create : loc:Loc.t -> Kind.t -> t

(** With the types of [error] as they are now, so later unification doesn't
    change it. *)
val unification_error : loc:Loc.t -> Unification_error.t -> t

(** [unification_error] of an [Error]. *)
val lift : loc:Loc.t -> ('a, Unification_error.t) Result.t -> ('a, t) Result.t

(** [Error] of [create]. *)
val error : loc:Loc.t -> Kind.t -> ('a, t) Result.t

val already_reported : Error_sink.Reported.t -> t

(** The witness of an [Already_reported], or of an [Alias_unresolvable]: not
    shown, as reported already. *)
val reported : t -> Error_sink.Reported.t option

val is_already_reported : t -> bool

(** Drops an error that [reason] reports. *)
val explained_by : Error_sink.Reported.Assume.t -> t -> unit

(** Reports [t], unless it is [Already_reported]: as [wrap t], or as is if
    [Alias_unresolvable], which the alias's check explains, and which reporting
    has run. *)
val report_wrapped
  :  t
  -> report:(t -> Error_sink.Reported.t)
  -> wrap:(t -> t)
  -> Error_sink.Reported.t

(** The module and [erroneous] of the [Hidden_by_signature] [t] is, or wraps. *)
val hidden_by_signature : t -> (Module_path.t * bool) option

(** Whether [t] is, or wraps, a [Compile_time_use_of_interface_stub]. *)
val is_interface_stub_use : t -> bool

(** The runtime error of a splice evaluation failure [t] is, or wraps. *)
val splice_evaluation_error : t -> Error.t option

(** [t] with [in_scope], unless it has one. *)
val within : t -> in_scope:In_scope.t Lazy.t -> t

(** A human readable message, without the location, as OCaml's [Error: ...]. The
    prelude's names are written with [Prelude_path.root] where [in_scope]
    shadows them, which must be known. *)
val message : t -> string
