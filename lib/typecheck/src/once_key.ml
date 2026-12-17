open! Import

module Error_key = struct
  module Param_key = struct
    type t =
      | Ty of string
      | Row of string
      | Mode of string
    [@@deriving compare, equal, hash, sexp_of]

    let of_param : Syntax.Type_decl.Param.t -> t = function
      | Ty s | Unsized_ty s -> Ty s
      | Row s -> Row s
      | Mode s -> Mode s
    ;;
  end

  module C_problem_key = struct
    type t =
      | Not_a_function
      | Argument of Type_key.t
      | Result of Type_key.t
      | Unit_argument
      | Pointer of Type_key.t
      | Pointer_result of Type_key.t
    [@@deriving compare, equal, hash, sexp_of]

    let of_problem : C_signature.Problem.t -> t = function
      | Not_a_function -> Not_a_function
      | Argument ty -> Argument (Type_key.of_ty ty)
      | Result ty -> Result (Type_key.of_ty ty)
      | Unit_argument -> Unit_argument
      | Pointer ty -> Pointer (Type_key.of_ty ty)
      | Pointer_result ty -> Pointer_result (Type_key.of_ty ty)
    ;;
  end

  module Kind = struct
    type t =
      | Unification_error of Type_key.Unification_error_key.t
      | Not_in_scope of Syntax.Decl_path.t
      | Duplicate_toplevel of Canonical_name.t
      | Duplicate_substitution of string
      | Unused_substitution of string
      | Variable_used_at_wrong_level of
          { name : string
          ; var_level : Env.Level.t
          ; used_at : Env.Level.t
          }
      | Free_in_spliced_code of
          { name : string
          ; unusable : Typecheck_error.Unusable_in_quote.t
          }
      | Captured_late of string
      | Not_embeddable of
          { name : string
          ; why : Typecheck_error.Not_embeddable_why.t
          ; spliced : bool
          }
      | Embedded_at_unknown_type of
          { name : Value_name.t
          ; ty : string
          }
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
          ; param : Param_key.t
          }
      | Cyclic_type_alias of Canonical_name.t
      | Infinite_type_layout of Canonical_name.t
      | Non_regular_recursive_alias of Canonical_name.t
      | Duplicate_module of Canonical_name.t
      | Unbound_module_type of Syntax.Decl_path.t
      | Module_type_declared_later of
          Syntax.Decl_path.t * Loc.t * Canonical_name.t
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
      | Module_alias_cycle of string
      | Module_type_cycle of string
      | Signature_cycle of Module_path.t
      | Splice_in_signature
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
      | Compile_time_use_of_interface_stub of
          { toplevel : Canonical_name.t
          ; interface : Module_path.t
          }
      | Compile_time_use_of_param of
          { toplevel : Canonical_name.t
          ; param : Module_path.t
          ; direct : bool
          }
      | Signature_immutable of string
      | Ambiguous_view of
          { name : Canonical_name.t
          ; views : Module_path.t list
          }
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
      | Repeated_field of string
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
      | Unused_arm
      | Unused_exception_arm
      | Duplicate_pattern_variable of string
      | Or_pattern_variable_missing of string
      | Or_pattern_variable_type of
          { name : string
          ; error : Type_key.Unification_error_key.t
          }
      | Duplicate_parameter of string
      | Duplicate_row_entry of string
      | Assign_to_immutable of string
      | Store_not_through_pointer
      | Store_into_box
      | Not_addressable of string
      | Exclave_not_in_tail_position
      | Stack_not_on_allocation
      | Compile_time_use_of_mutable of
          { toplevel : Canonical_name.t
          ; mutable_ : Canonical_name.t
          }
      | Mode_error of Mode.Error.t
      | Mutable_used_outside_its_code of
          { name : string
          ; var_level : Env.Level.t
          ; used_at : Env.Level.t
          }
      | Toplevel_initialization_cycle of Canonical_name.t list
      | Used_before_defined of
          { name : string
          ; shadows : bool
          }
      | Compile_time_use_of_toplevel_being_checked of Canonical_name.t
      | Compile_time_use_of_instance_being_checked of
          [ `Free | `Copy ] * Type_key.t
      | Expect_outside_expect_test
      | Splice_evaluation_failed of
          { code_loc : Loc.t
          ; error : string
          }
      | Malformed_syntax_splice of string
      | Syntax_splice_with_substitutions
      | Expect_in_syntax_splice
      | Toplevel_splice_of_neither of Type_key.t
      | In_syntax_splice of t
      | Declaration_splice_failed of string
      | Malformed_declarations of string
      | Malformed_struct_quote of string
      | Misplaced_type_splice
      | Misplaced_mut
      | Misplaced_presence
      | Not_recursive of string
      | Contradictory_bound
      | Misplaced_modality
      | Frame_wildcard_in_declaration
      | Type_wildcard_outside_annotation
      | Frame_ability_outside_signature
      | Frame_ability_unsealed
      | Sealed_frame_not_determined of
          { name : string
          ; index : int
          }
      | Coroutine_holds_instance_type_constructor of
          Typecheck_error.Instance_type_name.t list
      | Sealed_frame_holds_instance_type of
          string * Typecheck_error.Instance_type_name.t list
      | Sealed_frame_ability_not_held of
          { name : string
          ; index : int
          ; ability : Frame_ability.t
          ; reason : string
          }
      | Abstract_type_not_inferred of
          { type_name : string
          ; value : string
          }
      | Yield_outside_coroutine of Typecheck_error.Yield_kind.t
      | Yield_across_function of
          { what : Typecheck_error.Yield_kind.t
          ; function_loc : Loc.t
          }
      | Yield_in_region of
          { what : Typecheck_error.Yield_kind.t
          ; region : Typecheck_error.Region_kind.t
          ; region_loc : Loc.t
          }
      | Yield_in_unboxed_closure of Typecheck_error.Yield_kind.t
      | Yield_from_not_coroutine of Type_key.t
      | Coroutine_parameter_not_exhaustive of string
      | Recursive_frame of
          { name : string
          ; ty : Type_key.t
          }
      | Coroutine_copy_mismatch of
          { literal_loc : Loc.t
          ; recorded : Loc.t option
          }
      | Coroutine_late_capture of string list
      | Specialised_coroutine_layout of Loc.t * string list
      | Not_callable of Type_key.t
      | Callable_not_mutable of
          { name : string
          ; ty : Type_key.t
          }
      | Yielding_function_misuse of
          { name : string
          ; misuse : Typecheck_error.Yielding_misuse.t
          }
      | Locality_in_mode_argument
      | Relative_locality_modality
      | Mode_variable_in_declaration of Syntax.Mode_expr.Var_name.t
      | Pointer_free_in_declaration of Syntax.Mode_expr.Layout_var.t
      | Unsized_in_declaration of Syntax.Mode_expr.Layout_var.t
      | Abstract_unsized_in_struct of string
      | Unbound_constrained_variable of
          { var : Syntax.Mode_expr.Layout_var.t
          ; other_kind : bool
          ; constraint_name : string
          }
      | Anonymous_mode_in_constraint
      | Invalid_mode of string
      | Invalid_external of
          { symbol : string
          ; problem : C_problem_key.t
          }
      | Invalid_external_symbol of string
      | Invalid_js_attribute
      | Invalid_export of
          { symbol : string
          ; reason : string
          }
      | Duplicate_export of
          { symbol : string
          ; first_loc : Loc.t
          }
      | Export_external_collision of
          { symbol : string
          ; other_loc : Loc.t
          }
      | Spliced_code_assigns_immutable of string
      | Type_splice_failed of string
      | Malformed_type_splice of string
      | In_type_splice of t
      | Via_quote of
          { toplevel : Canonical_name.t
          ; quote : Loc.t
          ; error : t
          }
      | Type_splice_cycle
      | Nested_type_splice
      | Type_definition_cycle of
          { name : Canonical_name.t
          ; splice : Loc.t
          }
      | Declaration_splice_cycle of
          { name : string
          ; module_ : string option
          ; splice : Loc.t
          ; splice_kind : Typecheck_error.Splice_kind.t
          }
      | Generated_after_include of
          { error : t
          ; include_ : Loc.t
          ; splice_kind : Typecheck_error.Splice_kind.t
          }
      | Maybe_generated_by_running_include of
          { error : t
          ; include_ : Loc.t
          ; splice_kind : Typecheck_error.Splice_kind.t
          ; after : bool
          }
      | Hidden_by_signature of
          { error : t
          ; module_ : Module_path.t
          ; erroneous : bool
          }
      | Shadowed_prelude_module of
          { error : t
          ; module_ : string
          ; shadowed_by : Loc.t
          }
      | In_implicit_argument of
          { error : t
          ; param : string
          ; declared_at : Loc.t
          }
      | In_generated_declaration of
          { declaration : string
          ; error : t
          }
      | Writable_modality
      | Package_functor_sig
      | Package_polymorphic_value of string
      | Package_mode_polymorphic_value of string
      | Package_implicit_value of string
      | Package_implicit_module of string
      | Package_unsized_value of string * string * string
      | Package_sealed_frame of string
      | Package_type_unknown
      | Not_a_package of string
      | Unpack_type_unknown
      | Local_module_unsupported of string
      | Misplaced_implicit_arrow
      | Row_implicit_in_declaration of string
      | Implicit_functor_sig
      | Implicit_module_missing_sig of string
      | Implicit_module_no_named_sig of string
      | Implicit_module_unsupported_param of string * string
      | Implicit_non_decreasing of string * string * string
      | No_implicit_found of string * string * bool * string list
      | Ambiguous_implicit of string * string * string list
      | Implicit_resolution_depth_exceeded of string * string * int
      | Implicit_specialize_depth_exceeded of Canonical_name.t * int
      | Too_many_implicit_args of int * int
      | Not_an_implicit_function
      | Implicit_arg_mismatch of string * string * string
      | Implicit_local_unpacked_package of string
      | Implicit_type_param_in_nominal_type of string * string
      | Implicit_type_param_not_generalized of string * string
      | Higher_rank_implicit
      | Already_reported
      | Alias_unresolvable of Module_path.t
      | Unsupported of string
      | Internal_error of string
    [@@deriving compare, equal, hash, sexp_of]

    let rec of_kind : Typecheck_error.Kind.t -> t = function
      | Unification_error (Bound_var e) -> Mode_error e
      | Unification_error e ->
        Unification_error (Type_key.Unification_error_key.of_error e)
      | Not_in_scope p -> Not_in_scope p
      | Duplicate_toplevel s -> Duplicate_toplevel s
      | Duplicate_substitution s -> Duplicate_substitution s
      | Unused_substitution s -> Unused_substitution s
      | Variable_used_at_wrong_level { name; var_level; used_at } ->
        Variable_used_at_wrong_level { name; var_level; used_at }
      | Free_in_spliced_code { name; unusable } ->
        Free_in_spliced_code { name; unusable }
      | Captured_late name -> Captured_late name
      | Not_embeddable { name; why; spliced } ->
        Not_embeddable { name; why; spliced }
      | Embedded_at_unknown_type { name; ty } ->
        Embedded_at_unknown_type { name; ty }
      | Forgotten s -> Forgotten s
      | Duplicate_forget s -> Duplicate_forget s
      | Unbound_module p -> Unbound_module p
      | Unbound_type p -> Unbound_type p
      | Unbound_type_variable s -> Unbound_type_variable s
      | Type_variable_kind_mismatch s -> Type_variable_kind_mismatch s
      | Unbound_constructor p -> Unbound_constructor p
      | Unbound_field p -> Unbound_field p
      | No_such_constructor { type_name; constructor } ->
        No_such_constructor { type_name; constructor }
      | No_such_field { type_name; field } -> No_such_field { type_name; field }
      | Type_arity_mismatch { type_name; expected; got } ->
        Type_arity_mismatch { type_name; expected; got }
      | Type_arg_kind_mismatch { type_name; param } ->
        Type_arg_kind_mismatch { type_name; param = Param_key.of_param param }
      | Cyclic_type_alias s -> Cyclic_type_alias s
      | Infinite_type_layout s -> Infinite_type_layout s
      | Non_regular_recursive_alias s -> Non_regular_recursive_alias s
      | Duplicate_module s -> Duplicate_module s
      | Unbound_module_type p -> Unbound_module_type p
      | Module_type_declared_later { path; later; outer } ->
        Module_type_declared_later (path, later, outer)
      | Invalid_constraint s -> Invalid_constraint s
      | Duplicate_signature_item item -> Duplicate_signature_item item
      | Signature_missing { kind; name } -> Signature_missing { kind; name }
      | Signature_value_mismatch
          { name; got; expected; outer_reasons = _; defined_at } ->
        Signature_value_mismatch { name; got; expected; defined_at }
      | Signature_value_returns_function { name; suggested; defined_at } ->
        Signature_value_returns_function { name; suggested; defined_at }
      | Signature_type_mismatch { name; defined_at } ->
        Signature_type_mismatch { name; defined_at }
      | Signature_exception_mismatch { name; defined_at } ->
        Signature_exception_mismatch { name; defined_at }
      | Exception_views_differ { name; other; viewpoint; described } ->
        Exception_views_differ { name; other; viewpoint; described }
      | Signature_module_type_mismatch { name; defined_at } ->
        Signature_module_type_mismatch { name; defined_at }
      | Signature_not_mutable { name; defined_at } ->
        Signature_not_mutable { name; defined_at }
      | Signature_not_implicit { name; defined_at } ->
        Signature_not_implicit { name; defined_at }
      | Signature_implicit_mismatch { name; reason } ->
        Signature_implicit_mismatch { name; reason }
      | Signature_module_alias_mismatch { name; expected } ->
        Signature_module_alias_mismatch { name; expected }
      | Module_alias_cycle s -> Module_alias_cycle s
      | Module_type_cycle s -> Module_type_cycle s
      | Signature_cycle s -> Signature_cycle s
      | Splice_in_signature -> Splice_in_signature
      | Functor_as_module s -> Functor_as_module s
      | Functor_instantiated_infinitely s -> Functor_instantiated_infinitely s
      | Functor_applications_too_deep n -> Functor_applications_too_deep n
      | Functor_argument_cut s -> Functor_argument_cut s
      | Struct_argument_named { argument; functor_ } ->
        Struct_argument_named { argument; functor_ }
      | Splice_differs_in_instance { instance; functor_ } ->
        Splice_differs_in_instance { instance; functor_ }
      | Splice_incomparable_in_instance { instance; functor_ } ->
        Splice_incomparable_in_instance { instance; functor_ }
      | Functor_application_in_value_path s ->
        Functor_application_in_value_path s
      | Not_a_functor s -> Not_a_functor s
      | Functor_arity { functor_; expected; got } ->
        Functor_arity { functor_; expected; got }
      | Functor_signature_mismatch { name; reason } ->
        Functor_signature_mismatch { name; reason }
      | Functor_argument_mismatch { functor_; param; error } ->
        Functor_argument_mismatch { functor_; param; error = of_kind error }
      | Functor_signature_param_mismatch { name; param; impl_param; error } ->
        Functor_signature_param_mismatch
          { name; param; impl_param; error = of_kind error }
      | Functor_signature_result_mismatch { name; error } ->
        Functor_signature_result_mismatch { name; error = of_kind error }
      | Compile_time_use_of_interface_stub { toplevel; interface } ->
        Compile_time_use_of_interface_stub { toplevel; interface }
      | Compile_time_use_of_param { toplevel; param; direct } ->
        Compile_time_use_of_param { toplevel; param; direct }
      | Signature_immutable s -> Signature_immutable s
      | Ambiguous_view { name; views } -> Ambiguous_view { name; views }
      | Duplicate_type s -> Duplicate_type s
      | Duplicate_type_parameter { type_name; param } ->
        Duplicate_type_parameter { type_name; param }
      | Unsized_type_parameter { type_name; param } ->
        Unsized_type_parameter { type_name; param }
      | Duplicate_constructor s -> Duplicate_constructor s
      | Duplicate_field s -> Duplicate_field s
      | Repeated_field s -> Repeated_field s
      | Constructor_arity_mismatch { constructor; expected; got } ->
        Constructor_arity_mismatch { constructor; expected; got }
      | Missing_field s -> Missing_field s
      | Fields_of_different_types { field; expected_type; actual_type } ->
        Fields_of_different_types { field; expected_type; actual_type }
      | Empty_record -> Empty_record
      | Misplaced_exception_pattern -> Misplaced_exception_pattern
      | Match_without_value_cases -> Match_without_value_cases
      | Non_exhaustive_match s -> Non_exhaustive_match s
      | Unused_arm -> Unused_arm
      | Unused_exception_arm -> Unused_exception_arm
      | Duplicate_pattern_variable s -> Duplicate_pattern_variable s
      | Or_pattern_variable_missing s -> Or_pattern_variable_missing s
      | Or_pattern_variable_type { name; error } ->
        Or_pattern_variable_type
          { name; error = Type_key.Unification_error_key.of_error error }
      | Duplicate_parameter s -> Duplicate_parameter s
      | Duplicate_row_entry s -> Duplicate_row_entry s
      | Assign_to_immutable s -> Assign_to_immutable s
      | Store_not_through_pointer -> Store_not_through_pointer
      | Store_into_box -> Store_into_box
      | Not_addressable s -> Not_addressable s
      | Exclave_not_in_tail_position -> Exclave_not_in_tail_position
      | Stack_not_on_allocation -> Stack_not_on_allocation
      | Compile_time_use_of_mutable { toplevel; mutable_ } ->
        Compile_time_use_of_mutable { toplevel; mutable_ }
      | Mode_error e -> Mode_error e
      | Mutable_used_outside_its_code { name; var_level; used_at } ->
        Mutable_used_outside_its_code { name; var_level; used_at }
      | Toplevel_initialization_cycle ss -> Toplevel_initialization_cycle ss
      | Used_before_defined { name; shadows } ->
        Used_before_defined { name; shadows }
      | Compile_time_use_of_toplevel_being_checked s ->
        Compile_time_use_of_toplevel_being_checked s
      | Compile_time_use_of_instance_being_checked { kind; ty } ->
        Compile_time_use_of_instance_being_checked (kind, Type_key.of_ty ty)
      | Expect_outside_expect_test -> Expect_outside_expect_test
      | Splice_evaluation_failed { code; error } ->
        Splice_evaluation_failed
          { code_loc = code.loc; error = Error.to_string_mach error }
      | Malformed_syntax_splice e ->
        Malformed_syntax_splice (Error.to_string_mach e)
      | Syntax_splice_with_substitutions -> Syntax_splice_with_substitutions
      | Expect_in_syntax_splice -> Expect_in_syntax_splice
      | Toplevel_splice_of_neither ty ->
        Toplevel_splice_of_neither (Type_key.of_ty ty)
      | In_syntax_splice { generated = _; error } ->
        In_syntax_splice (of_kind error)
      | Declaration_splice_failed e ->
        Declaration_splice_failed (Error.to_string_mach e)
      | Malformed_declarations e ->
        Malformed_declarations (Error.to_string_mach e)
      | Malformed_struct_quote s -> Malformed_struct_quote s
      | Misplaced_type_splice -> Misplaced_type_splice
      | Misplaced_mut -> Misplaced_mut
      | Misplaced_presence -> Misplaced_presence
      | Not_recursive name -> Not_recursive name
      | Contradictory_bound -> Contradictory_bound
      | Misplaced_modality -> Misplaced_modality
      | Frame_wildcard_in_declaration -> Frame_wildcard_in_declaration
      | Type_wildcard_outside_annotation -> Type_wildcard_outside_annotation
      | Frame_ability_outside_signature -> Frame_ability_outside_signature
      | Frame_ability_unsealed -> Frame_ability_unsealed
      | Sealed_frame_not_determined { name; index } ->
        Sealed_frame_not_determined { name; index }
      | Coroutine_holds_instance_type_constructor { types } ->
        Coroutine_holds_instance_type_constructor types
      | Sealed_frame_holds_instance_type { name; types } ->
        Sealed_frame_holds_instance_type (name, types)
      | Sealed_frame_ability_not_held { name; index; ability; reason } ->
        Sealed_frame_ability_not_held { name; index; ability; reason }
      | Abstract_type_not_inferred { type_name; value } ->
        Abstract_type_not_inferred { type_name; value }
      | Yield_outside_coroutine what -> Yield_outside_coroutine what
      | Yield_across_function { what; function_loc } ->
        Yield_across_function { what; function_loc }
      | Yield_in_region { what; region; region_loc } ->
        Yield_in_region { what; region; region_loc }
      | Yield_in_unboxed_closure what -> Yield_in_unboxed_closure what
      | Yield_from_not_coroutine ty ->
        Yield_from_not_coroutine (Type_key.of_ty ty)
      | Coroutine_parameter_not_exhaustive s ->
        Coroutine_parameter_not_exhaustive s
      | Recursive_frame { name; ty } ->
        Recursive_frame { name; ty = Type_key.of_ty ty }
      | Coroutine_copy_mismatch { literal_loc; recorded } ->
        Coroutine_copy_mismatch { literal_loc; recorded }
      | Coroutine_late_capture { captures } -> Coroutine_late_capture captures
      | Specialised_coroutine_layout { literal_loc; held_apart } ->
        Specialised_coroutine_layout (literal_loc, held_apart)
      | Not_callable ty -> Not_callable (Type_key.of_ty ty)
      | Callable_not_mutable { name; ty } ->
        Callable_not_mutable { name; ty = Type_key.of_ty ty }
      | Yielding_function_misuse { name; misuse } ->
        Yielding_function_misuse { name; misuse }
      | Locality_in_mode_argument -> Locality_in_mode_argument
      | Relative_locality_modality -> Relative_locality_modality
      | Mode_variable_in_declaration s -> Mode_variable_in_declaration s
      | Pointer_free_in_declaration var -> Pointer_free_in_declaration var
      | Unsized_in_declaration var -> Unsized_in_declaration var
      | Abstract_unsized_in_struct name -> Abstract_unsized_in_struct name
      | Unbound_constrained_variable { var; other_kind; constraint_name } ->
        Unbound_constrained_variable { var; other_kind; constraint_name }
      | Anonymous_mode_in_constraint -> Anonymous_mode_in_constraint
      | Invalid_mode s -> Invalid_mode s
      | Invalid_external { symbol; problem } ->
        Invalid_external { symbol; problem = C_problem_key.of_problem problem }
      | Invalid_external_symbol s -> Invalid_external_symbol s
      | Invalid_js_attribute -> Invalid_js_attribute
      | Invalid_export { symbol; reason } -> Invalid_export { symbol; reason }
      | Duplicate_export { symbol; first_loc } ->
        Duplicate_export { symbol; first_loc }
      | Export_external_collision { symbol; other_loc } ->
        Export_external_collision { symbol; other_loc }
      | Spliced_code_assigns_immutable s -> Spliced_code_assigns_immutable s
      | Type_splice_failed e -> Type_splice_failed (Error.to_string_mach e)
      | Malformed_type_splice e ->
        Malformed_type_splice (Error.to_string_mach e)
      | In_type_splice { generated = _; error } ->
        In_type_splice (of_kind error)
      | Via_quote { toplevel; quote; error } ->
        Via_quote { toplevel; quote; error = of_kind error }
      | Type_splice_cycle -> Type_splice_cycle
      | Nested_type_splice -> Nested_type_splice
      | Type_definition_cycle { name; splice } ->
        Type_definition_cycle { name; splice }
      | Declaration_splice_cycle { name; module_; splice; splice_kind } ->
        Declaration_splice_cycle { name; module_; splice; splice_kind }
      | Generated_after_include { error; include_; splice_kind } ->
        Generated_after_include { error = of_kind error; include_; splice_kind }
      | Maybe_generated_by_running_include
          { error; include_; splice_kind; after } ->
        Maybe_generated_by_running_include
          { error = of_kind error; include_; splice_kind; after }
      | Hidden_by_signature { error; module_; erroneous } ->
        Hidden_by_signature { error = of_kind error; module_; erroneous }
      | Shadowed_prelude_module { error; module_; shadowed_by } ->
        Shadowed_prelude_module { error = of_kind error; module_; shadowed_by }
      | In_implicit_argument { error; param; declared_at } ->
        In_implicit_argument { error = of_kind error; param; declared_at }
      | In_generated_declaration { declaration; generated = _; error } ->
        In_generated_declaration { declaration; error = of_kind error }
      | Writable_modality -> Writable_modality
      | Package_functor_sig -> Package_functor_sig
      | Package_polymorphic_value { name } -> Package_polymorphic_value name
      | Package_mode_polymorphic_value { name } ->
        Package_mode_polymorphic_value name
      | Package_implicit_value { name } -> Package_implicit_value name
      | Package_implicit_module { name } -> Package_implicit_module name
      | Package_unsized_value { kind; name; ty } ->
        Package_unsized_value (kind, name, ty)
      | Package_sealed_frame { name } -> Package_sealed_frame name
      | Package_type_unknown -> Package_type_unknown
      | Not_a_package { got } -> Not_a_package got
      | Unpack_type_unknown -> Unpack_type_unknown
      | Local_module_unsupported what -> Local_module_unsupported what
      | Misplaced_implicit_arrow -> Misplaced_implicit_arrow
      | Row_implicit_in_declaration row -> Row_implicit_in_declaration row
      | Implicit_functor_sig -> Implicit_functor_sig
      | Implicit_module_missing_sig name -> Implicit_module_missing_sig name
      | Implicit_module_no_named_sig { name } ->
        Implicit_module_no_named_sig name
      | Implicit_module_unsupported_param { name; param } ->
        Implicit_module_unsupported_param (name, param)
      | Implicit_non_decreasing { name; param; reason } ->
        Implicit_non_decreasing (name, param, reason)
      | No_implicit_found { sig_name; target_types; unconstrained_var; trace }
        -> No_implicit_found (sig_name, target_types, unconstrained_var, trace)
      | Ambiguous_implicit { sig_name; target_types; candidates } ->
        Ambiguous_implicit (sig_name, target_types, candidates)
      | Implicit_resolution_depth_exceeded { sig_name; target_types; limit } ->
        Implicit_resolution_depth_exceeded (sig_name, target_types, limit)
      | Implicit_specialize_depth_exceeded { name; limit } ->
        Implicit_specialize_depth_exceeded (name, limit)
      | Too_many_implicit_args { expected; got } ->
        Too_many_implicit_args (expected, got)
      | Not_an_implicit_function -> Not_an_implicit_function
      | Implicit_arg_mismatch { param; arg; reason } ->
        Implicit_arg_mismatch (param, arg, reason)
      | Implicit_local_unpacked_package name ->
        Implicit_local_unpacked_package name
      | Implicit_type_param_in_nominal_type { type_name; param } ->
        Implicit_type_param_in_nominal_type (type_name, param)
      | Implicit_type_param_not_generalized { name; param } ->
        Implicit_type_param_not_generalized (name, param)
      | Higher_rank_implicit -> Higher_rank_implicit
      | Already_reported _ -> Already_reported
      | Alias_unresolvable s -> Alias_unresolvable s
      | Unsupported s -> Unsupported s
      | Internal_error e -> Internal_error (Error.to_string_mach e)
    ;;
  end

  module T = struct
    type t =
      { loc : Loc.t
      ; kind : Kind.t
      }
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)

  let of_error (error : Typecheck_error.t) =
    { loc = error.loc; kind = Kind.of_kind error.kind }
  ;;
end

module T = struct
  type t =
    | Warning of Error_key.t
    | Mode_mismatch of Mode.Reason.t list
    | Mode_has_pointers of Mode.Reason.t
    | Mode_error of Mode.Error.t
    | Quoted_use of
        { loc : Loc.t
        ; error : Error_key.t
        }
    | Seal_item of
        { path : Module_path.t
        ; kind : Error_key.Kind.t
        }
    | Generated_declaration of
        { loc : Loc.t
        ; declaration : string
        }
    | Initialization_cycle of Loc.t
    | Functor_cut of Loc.t
  [@@deriving compare, equal, hash, sexp_of]
end

include T
include Hashable.Make_plain (T)
