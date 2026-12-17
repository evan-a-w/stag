open! Import

module Unusable_in_quote = struct
  type t =
    { loc : Loc.t
    ; var_level : Env.Level.t
    ; used_at : Env.Level.t
    }
  [@@deriving compare, equal, hash, sexp_of]
end

module Instance_type_name = struct
  type t =
    { param : string
    ; segments : string list
    ; name : string
    }
  [@@deriving compare, equal, hash, sexp_of]

  let to_string { param; segments; name } =
    String.concat ~sep:"." ((param :: segments) @ [ name ])
  ;;
end

module Not_embeddable_why = struct
  type t =
    | Defining
    | Unknown
    | Nonportable
  [@@deriving compare, equal, hash, sexp_of]
end

module Splice_kind = struct
  type t =
    | Include
    | Type_definition
  [@@deriving compare, equal, hash, sexp_of]
end

module Yield_kind = struct
  type t =
    | Yield
    | Yield_from
  [@@deriving compare, equal, hash, sexp_of]

  let keyword = function
    | Yield -> "yield"
    | Yield_from -> "yield_from"
  ;;
end

module Region_kind = struct
  type t =
    | Region
    | Exclave
  [@@deriving compare, equal, hash, sexp_of]

  let keyword = function
    | Region -> "region_"
    | Exclave -> "exclave_"
  ;;
end

module Yielding_misuse = struct
  type t =
    | Not_called
    | Partially_applied of
        { arity : int
        ; given : int
        }
    | Across_boundary
    | Recursive_not_tail
    | Recursive_in_handler
  [@@deriving compare, equal, hash, sexp_of]
end

module Kind = struct
  type t =
    | Unification_error of Unification_error.t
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
        ; unusable : Unusable_in_quote.t
        }
    | Captured_late of string
    | Not_embeddable of
        { name : string
        ; why : Not_embeddable_why.t
        ; spliced : bool [@sexp.bool]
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
        ; outer_reasons : Mode.Reason.t list option [@sexp.option]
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
    | Compile_time_use_of_param of
        { toplevel : Canonical_name.t
        ; param : Module_path.t
        ; direct : bool
        }
    | Compile_time_use_of_interface_stub of
        { toplevel : Canonical_name.t
        ; interface : Module_path.t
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
        { kind : [ `Free | `Copy ]
        ; ty : Type.ty
        }
    | Expect_outside_expect_test
    | Splice_evaluation_failed of
        { code : Typed.Expr.t
        ; error : Error.t
        }
    | Malformed_syntax_splice of Error.t
    | Syntax_splice_with_substitutions
    | Expect_in_syntax_splice
    | Toplevel_splice_of_neither of Type.ty
    | In_syntax_splice of
        { generated : Syntax.Expr.t [@sexp.opaque]
        ; error : t
        }
    | Declaration_splice_failed of Error.t
    | Malformed_declarations of Error.t
    | Malformed_struct_quote of string
    | Misplaced_type_splice
    | Splice_in_signature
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
        { types : Instance_type_name.t list }
    | Sealed_frame_holds_instance_type of
        { name : string
        ; types : Instance_type_name.t list
        }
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
    | Locality_in_mode_argument
    | Relative_locality_modality
    | Writable_modality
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
        ; problem : C_signature.Problem.t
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
    | Type_splice_failed of Error.t
    | Malformed_type_splice of Error.t
    | In_type_splice of
        { generated : Syntax.Type_expr.t [@sexp.opaque]
        ; error : t
        }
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
        ; splice_kind : Splice_kind.t
        }
    | Generated_after_include of
        { error : t
        ; include_ : Loc.t
        ; splice_kind : Splice_kind.t
        }
    | Maybe_generated_by_running_include of
        { error : t
        ; include_ : Loc.t
        ; splice_kind : Splice_kind.t
        ; after : bool
        }
    | Hidden_by_signature of
        { error : t
        ; module_ : Module_path.t
        ; erroneous : bool [@sexp.bool]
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
        ; generated : Syntax.Toplevel.t option [@sexp.opaque]
        ; error : t
        }
    | Already_reported of Error_sink.Reported.t
    | Alias_unresolvable of Module_path.t
    | Yield_outside_coroutine of Yield_kind.t
    | Yield_across_function of
        { what : Yield_kind.t
        ; function_loc : Loc.t
        }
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
    | Coroutine_copy_mismatch of
        { literal_loc : Loc.t
        ; recorded : Loc.t option
        }
    | Coroutine_late_capture of { captures : string list }
    | Specialised_coroutine_layout of
        { literal_loc : Loc.t
        ; held_apart : string list
        }
    | Yielding_function_misuse of
        { name : string
        ; misuse : Yielding_misuse.t
        }
    | Not_callable of Type.ty
    | Callable_not_mutable of
        { name : string
        ; ty : Type.ty
        }
    | Unsupported of string
    | Internal_error of Error.t
  [@@deriving sexp_of]
end

module In_scope = struct
  type t =
    { types : String.Set.t
    ; modules : String.Set.t
    ; root_modules : String.Set.t
    }

  let shadows t kind name =
    Set.mem
      (match kind with
       | `Type -> t.types
       | `Module -> t.modules)
      name
  ;;
end

type t =
  { loc : Loc.t
  ; kind : Kind.t
  ; in_scope : In_scope.t option
  }

let sexp_of_t { loc; kind; in_scope = _ } =
  [%sexp_of: Kind.t Located.t] { txt = kind; loc }
;;

(* An instance needing pointer-free values is where it fails: the binding that
   gave it pointers, at [loc], is said in the reason. *)
let at_instance ~loc (error : Mode.Error.t) =
  match error with
  | Has_pointers { because; bound = { instance = Some instance; _ } as bound }
    ->
    let because =
      List.map because ~f:(fun (reason : Mode.Reason.t) ->
        if Loc.is_none reason.loc && not (Loc.equal loc instance)
        then { reason with loc }
        else reason)
    in
    Some (instance, Mode.Error.Has_pointers { because; bound })
  | Has_pointers _ | Mismatch _ | Unequal _ | Exceeds _ -> None
;;

let create ~loc (kind : Kind.t) =
  let relocated =
    match kind with
    | Mode_error error ->
      Option.map (at_instance ~loc error) ~f:(fun (loc, error) ->
        loc, Kind.Mode_error error)
    | Unification_error (Bound_var error) ->
      Option.map (at_instance ~loc error) ~f:(fun (loc, error) ->
        loc, Kind.Unification_error (Bound_var error))
    | _ -> None
  in
  let loc, kind = Option.value relocated ~default:(loc, kind) in
  { loc; kind; in_scope = None }
;;

let within t ~in_scope =
  match t.in_scope with
  | Some _ -> t
  | None -> { t with in_scope = Some (force in_scope) }
;;

let unification_error ~loc error =
  create ~loc (Unification_error (Unification_error.snapshot error))
;;

let already_reported reported = create ~loc:Loc.none (Already_reported reported)

let reported t =
  match t.kind with
  | Already_reported reported -> Some reported
  | Alias_unresolvable _ -> Some (Error_sink.Reported.assume Alias_check)
  | _ -> None
;;

let explained_by reason (_ : t) =
  ignore (Error_sink.Reported.assume reason : Error_sink.Reported.t)
;;

let is_already_reported t = Option.is_some (reported t)

let report_wrapped t ~report ~wrap =
  match t.kind with
  | Already_reported reported -> reported
  | Alias_unresolvable _ -> report t
  | _ -> report (wrap t)
;;

let hidden_by_signature t =
  let rec of_kind : Kind.t -> _ = function
    | Hidden_by_signature { module_; erroneous; error = _ } ->
      Some (module_, erroneous)
    | In_syntax_splice { error; _ }
    | In_type_splice { error; _ }
    | Via_quote { error; _ }
    | Generated_after_include { error; _ }
    | Maybe_generated_by_running_include { error; _ }
    | Shadowed_prelude_module { error; _ }
    | In_implicit_argument { error; _ }
    | In_generated_declaration { error; _ } -> of_kind error
    | _ -> None
  in
  of_kind t.kind
;;

let is_interface_stub_use t =
  let rec of_kind : Kind.t -> _ = function
    | Compile_time_use_of_interface_stub _ -> true
    | In_syntax_splice { error; _ }
    | In_type_splice { error; _ }
    | Via_quote { error; _ }
    | Generated_after_include { error; _ }
    | Maybe_generated_by_running_include { error; _ }
    | Hidden_by_signature { error; _ }
    | Shadowed_prelude_module { error; _ }
    | In_implicit_argument { error; _ }
    | In_generated_declaration { error; _ } -> of_kind error
    | _ -> false
  in
  of_kind t.kind
;;

let splice_evaluation_error t =
  let rec of_kind : Kind.t -> Error.t option = function
    | Splice_evaluation_failed { error; code = _ }
    | Declaration_splice_failed error
    | Type_splice_failed error -> Some error
    | In_syntax_splice { error; _ }
    | In_type_splice { error; _ }
    | Via_quote { error; _ }
    | Generated_after_include { error; _ }
    | Maybe_generated_by_running_include { error; _ }
    | Hidden_by_signature { error; _ }
    | Shadowed_prelude_module { error; _ }
    | In_implicit_argument { error; _ }
    | In_generated_declaration { error; _ } -> of_kind error
    | Unification_error _
    | Not_in_scope _
    | Duplicate_toplevel _
    | Duplicate_substitution _
    | Unused_substitution _
    | Variable_used_at_wrong_level _
    | Free_in_spliced_code _
    | Captured_late _
    | Not_embeddable _
    | Embedded_at_unknown_type _
    | Forgotten _
    | Duplicate_forget _
    | Unbound_module _
    | Unbound_type _
    | Unbound_type_variable _
    | Type_variable_kind_mismatch _
    | Unbound_constructor _
    | Unbound_field _
    | No_such_constructor _
    | No_such_field _
    | Type_arity_mismatch _
    | Type_arg_kind_mismatch _
    | Cyclic_type_alias _
    | Infinite_type_layout _
    | Non_regular_recursive_alias _
    | Duplicate_module _
    | Unbound_module_type _
    | Module_type_declared_later _
    | Invalid_constraint _
    | Duplicate_signature_item _
    | Signature_missing _
    | Signature_value_mismatch _
    | Signature_value_returns_function _
    | Signature_type_mismatch _
    | Signature_exception_mismatch _
    | Exception_views_differ _
    | Signature_module_type_mismatch _
    | Signature_not_mutable _
    | Signature_not_implicit _
    | Signature_implicit_mismatch _
    | Signature_module_alias_mismatch _
    | Module_alias_cycle _
    | Module_type_cycle _
    | Signature_cycle _
    | Signature_immutable _
    | Ambiguous_view _
    | Duplicate_type _
    | Duplicate_type_parameter _
    | Unsized_type_parameter _
    | Duplicate_constructor _
    | Duplicate_field _
    | Repeated_field _
    | Constructor_arity_mismatch _
    | Missing_field _
    | Fields_of_different_types _
    | Empty_record
    | Misplaced_exception_pattern
    | Match_without_value_cases
    | Non_exhaustive_match _
    | Unused_arm
    | Unused_exception_arm
    | Duplicate_pattern_variable _
    | Or_pattern_variable_missing _
    | Or_pattern_variable_type _
    | Duplicate_parameter _
    | Duplicate_row_entry _
    | Assign_to_immutable _
    | Store_not_through_pointer
    | Store_into_box
    | Not_addressable _
    | Exclave_not_in_tail_position
    | Stack_not_on_allocation
    | Compile_time_use_of_mutable _
    | Mode_error _
    | Mutable_used_outside_its_code _
    | Toplevel_initialization_cycle _
    | Used_before_defined _
    | Compile_time_use_of_toplevel_being_checked _
    | Compile_time_use_of_instance_being_checked _
    | Expect_outside_expect_test
    | Malformed_syntax_splice _
    | Syntax_splice_with_substitutions
    | Expect_in_syntax_splice
    | Toplevel_splice_of_neither _
    | Malformed_declarations _
    | Malformed_struct_quote _
    | Misplaced_type_splice
    | Misplaced_mut
    | Misplaced_presence
    | Not_recursive _
    | Contradictory_bound
    | Misplaced_modality
    | Frame_wildcard_in_declaration
    | Type_wildcard_outside_annotation
    | Frame_ability_outside_signature
    | Frame_ability_unsealed
    | Sealed_frame_not_determined _
    | Coroutine_holds_instance_type_constructor _
    | Sealed_frame_holds_instance_type _
    | Sealed_frame_ability_not_held _
    | Abstract_type_not_inferred _
    | Locality_in_mode_argument
    | Relative_locality_modality
    | Writable_modality
    | Mode_variable_in_declaration _
    | Pointer_free_in_declaration _
    | Unsized_in_declaration _
    | Abstract_unsized_in_struct _
    | Unbound_constrained_variable _
    | Anonymous_mode_in_constraint
    | Invalid_mode _
    | Invalid_external _
    | Invalid_external_symbol _
    | Invalid_js_attribute
    | Invalid_export _
    | Duplicate_export _
    | Export_external_collision _
    | Spliced_code_assigns_immutable _
    | Malformed_type_splice _
    | Type_splice_cycle
    | Nested_type_splice
    | Type_definition_cycle _
    | Declaration_splice_cycle _
    | Splice_in_signature
    | Functor_as_module _
    | Functor_instantiated_infinitely _
    | Functor_applications_too_deep _
    | Functor_argument_cut _
    | Struct_argument_named _
    | Splice_differs_in_instance _
    | Splice_incomparable_in_instance _
    | Functor_application_in_value_path _
    | Not_a_functor _
    | Functor_arity _
    | Functor_signature_mismatch _
    | Functor_argument_mismatch _
    | Functor_signature_param_mismatch _
    | Functor_signature_result_mismatch _
    | Compile_time_use_of_param _
    | Compile_time_use_of_interface_stub _
    | Package_functor_sig
    | Package_polymorphic_value _
    | Package_mode_polymorphic_value _
    | Package_implicit_value _
    | Package_implicit_module _
    | Package_unsized_value _
    | Package_sealed_frame _
    | Package_type_unknown
    | Not_a_package _
    | Unpack_type_unknown
    | Local_module_unsupported _
    | Misplaced_implicit_arrow
    | Row_implicit_in_declaration _
    | Implicit_functor_sig
    | Implicit_module_missing_sig _
    | Implicit_module_no_named_sig _
    | Implicit_module_unsupported_param _
    | Implicit_non_decreasing _
    | No_implicit_found _
    | Ambiguous_implicit _
    | Implicit_resolution_depth_exceeded _
    | Implicit_specialize_depth_exceeded _
    | Too_many_implicit_args _
    | Not_an_implicit_function
    | Implicit_arg_mismatch _
    | Implicit_local_unpacked_package _
    | Implicit_type_param_in_nominal_type _
    | Implicit_type_param_not_generalized _
    | Higher_rank_implicit
    | Already_reported _
    | Alias_unresolvable _
    | Yield_outside_coroutine _
    | Yield_across_function _
    | Yield_in_region _
    | Yield_in_unboxed_closure _
    | Yield_from_not_coroutine _
    | Coroutine_parameter_not_exhaustive _
    | Recursive_frame _
    | Coroutine_copy_mismatch _
    | Coroutine_late_capture _
    | Specialised_coroutine_layout _
    | Not_callable _
    | Callable_not_mutable _
    | Yielding_function_misuse _
    | Unsupported _
    | Internal_error _ -> None
  in
  of_kind t.kind
;;

let runtime_message error =
  match Runtime_error.of_error error with
  | Some error -> Runtime_error.message error
  | None -> Error.to_string_hum error
;;

let level_name level =
  match level with
  | 0 -> "runtime (level 0)"
  | level when level < 0 -> sprintf "compile time (level %d)" level
  | level -> sprintf "inside %d quote(s) (level %d)" level level
;;

(* Why a type has pointers is given once in a message: [said] are the reasons
   given already. *)
let mode_reasons ?(said = String.Hash_set.create ()) because =
  let candidates =
    List.filter_map because ~f:(fun ({ loc; what; shown } : Mode.Reason.t) ->
      let text =
        if Loc.is_none loc
        then what
        else sprintf "%s (at %s)" what (Loc.to_string loc)
      in
      match shown with
      | Always -> Some (`Shown, text)
      | If_alone -> Some (`If_alone, text)
      | Once ->
        Option.some_if
          (Hash_set.strict_add said text |> Hash_set.Ok_or_duplicate.is_ok)
          (`Shown, text))
  in
  let alone =
    List.for_all candidates ~f:(fun (kind, _) ->
      match kind with
      | `If_alone -> true
      | `Shown -> false)
  in
  List.filter_map candidates ~f:(fun (kind, text) ->
    match kind with
    | `Shown -> Some text
    | `If_alone -> Option.some_if alone text)
  |> List.remove_consecutive_duplicates ~equal:String.equal
  |> String.concat ~sep:", then "
;;

let because_clause = function
  | "" -> ""
  | reasons -> ", because " ^ reasons
;;

let mode_message : Mode.Error.t -> string =
  let point (type a) (axis : a Mode.Axis.t) (point : a) =
    let module C = (val Mode.Axis.chain axis) in
    Sexp.to_string (C.sexp_of_t point) |> String.lowercase
  in
  function
  | Has_pointers { because; bound } ->
    sprintf
      "This type has pointers%s, but must be pointer-free%s"
      (because_clause (mode_reasons because))
      (because_clause (mode_reasons [ bound.reason ]))
  | Mismatch { var = _; axis; lower; upper; lower_because; upper_because } ->
    let said = String.Hash_set.create () in
    let lower_because = mode_reasons ~said lower_because in
    let upper_because = mode_reasons ~said upper_because in
    sprintf
      "This is %s%s, but must be at most %s%s"
      (point axis lower)
      (because_clause lower_because)
      (point axis upper)
      (because_clause upper_because)
  | Unequal { axis; first; second; because } ->
    sprintf
      "The modes %s and %s must be equal%s"
      (point axis first)
      (point axis second)
      (because_clause (mode_reasons [ because ]))
  | Exceeds { axis; lower; upper; because } ->
    sprintf
      "This is %s, but must be at most %s%s"
      (point axis lower)
      (point axis upper)
      (because_clause (mode_reasons [ because ]))
;;

let unification_message (error : Unification_error.t) ~show_type =
  let printer =
    Type.Printer.create
      ~type_name:show_type
      ~unsized:true
      ~name_mode_args:true
      ()
  in
  let ty = Type.Printer.ty printer in
  let row row = ty (TRecord { id = -1; row }) in
  let arg : Type.arg -> string = function
    | ATy t -> ty t
    | ARow r -> "row " ^ row r
    | AMode _ -> "a mode"
  in
  let message =
    match error with
    | Type_mismatch (expected, actual, reason) ->
      let expected = ty expected in
      let actual = ty actual in
      let reason =
        match reason with
        | Base_types_not_equal _ | Structural_mismatch -> ""
        | Args_length_mismatch (a, b) ->
          sprintf "\nThey have different numbers of arguments: %d and %d." a b
        | Mismatch_arg_kind (a, b) ->
          let a = arg a in
          sprintf "\nThe arguments %s and %s are of different kinds." a (arg b)
        | Modes error when String.equal expected actual ->
          "\nTheir modes differ, in ways types don't print: "
          ^ mode_message error
        | Modes error -> "\nTheir modes differ: " ^ mode_message error
        | Unknown_variances (name, error) ->
          sprintf
            "\n\
             The definition of %s is not known yet, as its splice is still \
             being run, so its arguments must be equal, but their modes \
             differ: %s"
            (Canonical_name.to_string name)
            (mode_message error)
        | Distinct_coroutine_frames (a, b) ->
          let frame : Frame_id.t -> string = function
            | Literal { loc; id = _ } ->
              sprintf "the coroutine at %s" (Loc.to_string loc)
            | Sealed { value; _ } ->
              sprintf "a coroutine %s returns" (Canonical_name.to_string value)
          in
          sprintf
            "\n\
             They are the frames of different coroutines, %s and %s: each \
             coroutine literal has a frame type of its own."
            (frame a)
            (frame b)
      in
      sprintf
        "This expression has type %s but an expression was expected of type \
         %s%s"
        actual
        expected
        reason
    | Row_mismatch (expected, actual, reason) ->
      let row =
        match reason with
        | Assigned _ | Modes _ -> Type.Printer.context printer
        | Missing_label _
        | Presence_mismatch _
        | Cyclic_row
        | Structural_mismatch -> row
      in
      let expected = row expected in
      let actual = row actual in
      let reason =
        match reason with
        | Missing_label label -> sprintf "\nThe label %s is missing." label
        | Presence_mismatch label ->
          sprintf
            "\nThe label %s is present in one and absent in the other."
            label
        | Assigned label ->
          sprintf
            "\nThe code of one assigns %s, which the other requires it not to."
            label
        | Modes (label, error) ->
          sprintf "\nThe modes of %s don't match: %s" label (mode_message error)
        | Cyclic_row -> "\nThe row would be cyclic."
        | Structural_mismatch -> ""
      in
      sprintf
        "The row %s is incompatible with the row %s%s"
        actual
        expected
        reason
    | Occurs_check_failed var ->
      (* Named as the variable of the scheme it would be in, not as weak. Use a
         printer without [~unsized:true] so the synthetic generic var does not
         emit a spurious [with 'a : unsized] clause on the error message. *)
      let occurs_printer = Type.Printer.create ~type_name:show_type () in
      let var_str =
        match var with
        | ATy (TVar var) ->
          Type.Printer.ty occurs_printer (TVar (Type.Var.create var.id Generic))
        | ARow (RVar var) ->
          "row "
          ^ Type.Printer.ty
              occurs_printer
              (TRecord { id = -1; row = RVar (Type.Var.create var.id Generic) })
        | ATy t -> Type.Printer.ty occurs_printer t
        | ARow r ->
          "row " ^ Type.Printer.ty occurs_printer (TRecord { id = -1; row = r })
        | AMode _ -> "a mode"
      in
      sprintf "The type variable %s occurs inside its own definition" var_str
    | Assigned_in_record (name, assigned) ->
      sprintf
        "The row %s has %s assigned by code, but it is also the row of a \
         record or variant, whose entries can't be [mut]"
        (row assigned)
        name
    | Bound_var error -> mode_message error
    | Abstract_type_escapes path ->
      sprintf
        "The abstract type or module %s would escape its scope"
        (Module_path.to_string_hum ~kind:`Module path)
    | Unsized_type bad_ty ->
      sprintf
        "The type `%s` is unsized (contains an abstract type from an unpacked \
         first-class module); wrap it in `box[...]` or `ptr[...]`"
        (ty bad_ty)
  in
  message ^ Type.Printer.where printer
;;

let rec kind_message (kind : Kind.t) ~show =
  let show_type name = show ~kind:`Type (Canonical_name.path name) in
  let show_module = show ~kind:`Module in
  let decl_path : Syntax.Decl_path.t -> string = function
    | (Path _ | Root _) as path -> Syntax.Decl_path.to_string path
    | Resolved name -> show_type name.name
    | Resolved_module path -> show_module path
  in
  match kind with
  | Unification_error error -> unification_message error ~show_type
  | Not_in_scope path -> sprintf "Unbound value %s" (decl_path path)
  | Duplicate_toplevel name ->
    sprintf
      "The value %s is defined more than once in this module"
      (Canonical_name.to_string name)
  | Unused_substitution name ->
    sprintf
      "%s is substituted, but the spliced code has no free variable %s"
      name
      name
  | Duplicate_substitution name ->
    sprintf "The variable %s is substituted more than once" name
  | Variable_used_at_wrong_level { name; var_level; used_at } ->
    sprintf
      "The variable %s is bound at %s but used at %s; only toplevels may be \
       used at an earlier level"
      name
      (level_name var_level)
      (level_name used_at)
  | Captured_late name ->
    sprintf
      "The free variable %s of the code spliced here reaches it only once the \
       splice was settled, though %s is bound here: whether it is bound here \
       would depend on what was known when. Annotate the spliced code's \
       context so that it names %s before the splice (eg. where the code is \
       bound), or write [forget %s in .~...] around the splice to keep %s free \
       here"
      name
      name
      name
      name
      name
  | Free_in_spliced_code
      { name; unusable = { var_level; used_at = _; loc = _ } } ->
    sprintf
      "Unbound value %s, which the spliced code uses: %s is a free variable of \
       the quote that made it, as the %s in scope there, %s, is bound in \
       another quote"
      name
      name
      name
      (level_name var_level)
  | Not_embeddable { name; why; spliced } ->
    let forget =
      if spliced
      then
        sprintf
          "write [forget %s in .~...] around the splice to keep %s a free \
           variable there"
          name
          name
      else
        sprintf
          "write [forget %s in ...] to make %s a free variable of the quote"
          name
          name
    in
    let because, fix =
      match why with
      | Defining -> "it is still being defined", String.capitalize forget
      | Unknown ->
        ( "it may not be portable"
        , sprintf "Bind it as (%s @ portable) to embed it, or %s" name forget )
      | Nonportable -> "it isn't portable", String.capitalize forget
    in
    sprintf
      "The quote can't embed %s%s, as %s. %s"
      (if spliced then "the spliced code's free variable " else "")
      name
      because
      fix
  | Embedded_at_unknown_type { name; ty } ->
    sprintf
      "The code embeds %s, of type %s, whose type variables were not known \
       when the splice ran, so it was made at another type than it may be used \
       at. Annotate %s's type"
      (Value_name.to_string name)
      ty
      (Value_name.to_string name)
  | Duplicate_forget name -> sprintf "%s is forgotten twice" name
  | Forgotten name ->
    sprintf
      "%s is not in scope here: it was forgotten by [forget %s in ...]"
      name
      name
  | Unbound_module path -> sprintf "Unbound module %s" (decl_path path)
  | Unbound_type path -> sprintf "Unbound type %s" (decl_path path)
  | Unbound_type_variable name -> sprintf "Unbound type variable '%s" name
  | Type_variable_kind_mismatch name ->
    sprintf
      "The variable %s is used as more than one of a type, a row and a mode"
      name
  | Unbound_constructor path ->
    sprintf "Unbound constructor %s" (decl_path path)
  | Unbound_field path -> sprintf "Unbound record field %s" (decl_path path)
  | No_such_constructor { type_name; constructor } ->
    sprintf
      "The variant type %s has no constructor %s"
      (show_type type_name)
      constructor
  | No_such_field { type_name; field } ->
    sprintf "The record type %s has no field %s" (show_type type_name) field
  | Type_arity_mismatch { type_name; expected; got } ->
    sprintf
      "The type %s expects %d argument(s), but is given %d"
      (decl_path type_name)
      expected
      got
  | Type_arg_kind_mismatch { type_name; param } ->
    let expected =
      match param with
      | Ty _ | Unsized_ty _ -> "a type"
      | Row _ -> "a row"
      | Mode _ -> "a mode"
    in
    sprintf
      "The parameter %s of type %s expects %s"
      (Syntax.Type_decl.Param.name param)
      (decl_path type_name)
      expected
  | Cyclic_type_alias name ->
    sprintf "The type abbreviation %s is cyclic" (Canonical_name.to_string name)
  | Non_regular_recursive_alias name ->
    sprintf
      "The recursive type abbreviation %s is used with different arguments in \
       its definition"
      (Canonical_name.to_string name)
  | Infinite_type_layout name ->
    sprintf
      "The type %s contains itself by value; break the cycle with ptr"
      (Canonical_name.to_string name)
  | Duplicate_module name ->
    sprintf
      "The module %s is defined more than once"
      (Canonical_name.to_string name)
  | Unbound_module_type path ->
    sprintf "Unbound module type %s" (decl_path path)
  | Module_type_declared_later { path; later; outer } ->
    sprintf
      "The module type %s here is the one declared after it (at %s), not %s: \
       rename one of them"
      (decl_path path)
      (Loc.to_string later)
      (Canonical_name.to_string outer)
  | Invalid_constraint message -> message
  | Duplicate_signature_item (namespace, name) ->
    sprintf
      "The signature already declares the %s %s"
      (Item_namespace.to_string namespace)
      name
  | Signature_missing { kind; name } ->
    sprintf "The %s %s of the signature is not defined by the module" kind name
  | Signature_value_mismatch
      { name; got; expected; outer_reasons; defined_at = _ } ->
    let outer =
      match outer_reasons with
      | None -> ""
      | Some reasons ->
        let why = mode_reasons reasons in
        if String.is_empty why
        then " (a mode variable is constrained by an outer binding)"
        else
          sprintf
            " (a mode variable is constrained by an outer binding: %s)"
            why
    in
    sprintf
      "The value %s has type %s, which is not as general as the type %s of the \
       signature%s"
      name
      got
      expected
      outer
  | Signature_value_returns_function { name; suggested; defined_at = _ } ->
    sprintf
      "The value %s returns a function value that may be local, but the \
       signature's curried arrow lets a tail call give it further arguments: \
       write the mode of the function value it returns, as in %s"
      name
      suggested
  | Signature_type_mismatch { name; defined_at = _ } ->
    sprintf "The type %s does not match its declaration in the signature" name
  | Signature_exception_mismatch { name; defined_at = _ } ->
    sprintf
      "The exception %s does not match its declaration in the signature"
      name
  | Exception_views_differ { name; other; viewpoint; described } ->
    let module_ (name : Canonical_name.t) = name.module_.segments in
    let rec relative a b =
      match a, b with
      | x :: (_ :: _ as a), y :: (_ :: _ as b)
        when Module_path.Segment.equal x y -> relative a b
      | _ -> a, b
    in
    let show segments =
      Module_path.to_string_hum (Module_path.program segments)
    in
    let alias, target = relative (module_ name) (module_ other) in
    sprintf
      "The exception %s takes other arguments than %s, the same exception, as \
       seen from %s: one would make values of the other's types. To share the \
       types, %s `module %s = %s`%s"
      (Canonical_name.to_string name)
      (Canonical_name.to_string other)
      (match viewpoint with
       | { segments = []; _ } -> "the root"
       | path -> Module_path.to_string path)
      (if described then "declare" else "define")
      (show alias)
      (show target)
      (if described then " in the signature" else "")
  | Signature_module_type_mismatch { name; defined_at = _ } ->
    sprintf
      "The module type %s does not match its declaration in the signature"
      name
  | Signature_not_mutable { name; defined_at = _ } ->
    sprintf
      "The signature has [val mut %s], but the module's %s is not mutable"
      name
      name
  | Signature_not_implicit { name; defined_at = _ } ->
    sprintf
      "The signature requires [implicit module %s], but the module's %s is not \
       declared implicit"
      name
      name
  | Signature_implicit_mismatch { name; reason } ->
    sprintf
      "The implicit module %s does not match its declaration in the signature: \
       %s"
      name
      reason
  | Signature_module_alias_mismatch { name; expected } ->
    sprintf
      "The module %s does not match its declaration in the signature: it must \
       be an alias of %s"
      name
      (decl_path expected)
  | Module_alias_cycle name -> sprintf "The module alias %s is cyclic" name
  | Functor_as_module name ->
    sprintf "%s is a functor: apply it, as in %s(M)" name name
  | Splice_differs_in_instance { instance; functor_ } ->
    sprintf
      "This splice expands differently in the instance %s than in %s's body: a \
       functor's splices must give the same code for every argument"
      (Module_path.to_string_hum instance)
      (Module_path.to_string_hum functor_)
  | Splice_incomparable_in_instance { instance; functor_ } ->
    sprintf
      "This splice's code can't be compared between %s's body and its instance \
       %s: it embeds a local value of compile-time code that the interpreter \
       can't compare, such as a function or a polymorphic value; a functor's \
       splices must give the same code for every argument"
      (Module_path.to_string_hum functor_)
      (Module_path.to_string_hum instance)
  | Struct_argument_named { argument; functor_ } ->
    sprintf
      "%s is a [struct] argument written in an application: it can only be \
       named as that argument, not of %s"
      argument
      functor_
  | Functor_argument_cut name ->
    sprintf
      "The module %s is in an instance of a functor that applies it to ever \
       larger arguments, so its values can't be used"
      name
  | Functor_applications_too_deep limit ->
    sprintf "Functor applications are nested too deeply (limit %d)" limit
  | Functor_instantiated_infinitely name ->
    sprintf
      "The value %s is in an instance of a functor that applies it to ever \
       larger arguments, so its code would need infinitely many instances"
      (Canonical_name.to_string name)
  | Functor_application_in_value_path name ->
    sprintf
      "The functor %s can't be applied in a value's path: bind its instance, \
       as in module M = %s(A), and use M's value"
      name
      name
  | Not_a_functor name -> sprintf "%s is not a functor" name
  | Functor_arity { functor_; expected; got } ->
    sprintf
      "The functor %s takes %d argument%s, not %d"
      functor_
      expected
      (if expected = 1 then "" else "s")
      got
  | Functor_argument_mismatch { functor_; param; error } ->
    sprintf
      "The argument for the parameter %s of %s does not match its signature: %s"
      param
      functor_
      (kind_message error ~show)
  | Functor_signature_param_mismatch { name; param; impl_param; error } ->
    sprintf
      "The functor %s does not match its declaration in the signature: its \
       parameter %s must accept every module the signature's parameter %s \
       accepts, but %s does not match %s's signature: %s"
      name
      impl_param
      param
      param
      impl_param
      (kind_message error ~show)
  | Functor_signature_result_mismatch { name; error } ->
    sprintf
      "The functor %s does not match its declaration in the signature: its \
       result does not match the signature's: %s"
      name
      (kind_message error ~show)
  | Functor_signature_mismatch { name; reason } ->
    sprintf
      "The functor %s does not match its declaration in the signature: %s"
      name
      reason
  | Module_type_cycle name ->
    sprintf "The module type %s is defined in terms of itself" name
  | Signature_cycle module_ ->
    sprintf
      "The signature of %s is defined in terms of itself"
      (show_module module_)
  | Ambiguous_view { name; views } ->
    sprintf
      "The reference to %s, which a signature hides here, is ambiguous: the \
       views %s each expose it differently, and nothing says which it is seen \
       through"
      (show_type name)
      (String.concat ~sep:", " (List.map views ~f:show_module))
  | Signature_immutable name ->
    sprintf
      "The variable %s is not mutable outside its module: its signature has \
       [val], not [val mut]"
      name
  | Duplicate_type name ->
    sprintf
      "The type %s is defined more than once in this module"
      (Canonical_name.to_string name)
  | Duplicate_type_parameter { type_name; param } ->
    sprintf "The parameter %s occurs more than once in type %s" param type_name
  | Unsized_type_parameter { type_name; param } ->
    sprintf
      "The parameter '%s of type %s can't be declared unsized: only an \
       implicit module's type parameters can"
      param
      type_name
  | Duplicate_constructor name ->
    sprintf
      "The constructor %s is defined more than once in this module"
      (Canonical_name.to_string name)
  | Duplicate_field name ->
    sprintf
      "The record field %s is defined more than once in this module"
      (Canonical_name.to_string name)
  | Repeated_field name ->
    sprintf "The field %s is given more than once in this record" name
  | Constructor_arity_mismatch { constructor; expected; got } ->
    sprintf
      "The constructor %s expects %d argument(s), but is applied to %d"
      (show_type constructor)
      expected
      got
  | Missing_field name ->
    sprintf
      "Some record fields are undefined: %s"
      (Canonical_name.to_string name)
  | Fields_of_different_types { field; expected_type; actual_type } ->
    sprintf
      "The record field %s belongs to the type %s but is mixed here with \
       fields of type %s"
      (Canonical_name.to_string field)
      (show_type actual_type)
      (show_type expected_type)
  | Empty_record -> "A record must have at least one field"
  | Misplaced_exception_pattern ->
    "An exception pattern is only allowed at the top of a match case, as in \
     [match e with | exception E -> ...]"
  | Match_without_value_cases ->
    "A match must have a case for the value, not only exception cases"
  | Non_exhaustive_match missing ->
    sprintf
      "This match is not exhaustive [non-exhaustive]: it does not cover `%s`"
      missing
  | Unused_arm ->
    "This case is unused [unused-arm]: the cases before it match every value \
     it does"
  | Unused_exception_arm ->
    "This exception case is unused [unused-arm]: the exception cases before it \
     match every exception it does"
  | Duplicate_pattern_variable name ->
    sprintf "The variable %s is bound several times in this matching" name
  | Or_pattern_variable_missing name ->
    sprintf
      "The variable %s is bound by only one side of this or-pattern, but both \
       sides must bind the same variables"
      name
  | Or_pattern_variable_type { name; error } ->
    sprintf
      "The variable %s has different types on the two sides of this \
       or-pattern: %s"
      name
      (unification_message error ~show_type)
  | Duplicate_parameter name ->
    sprintf "The parameter %s is bound several times in this function" name
  | Duplicate_row_entry name ->
    sprintf "The label %s is given more than once" name
  | Mutable_used_outside_its_code { name; var_level; used_at } ->
    sprintf
      "The mutable variable %s is bound at %s but used at %s: a [let mut] \
       local can only be used by the code that binds it, not in a quote or at \
       compile time"
      name
      (level_name var_level)
      (level_name used_at)
  | Compile_time_use_of_param { toplevel; param; direct } ->
    let toplevel = Canonical_name.to_string toplevel in
    let reason =
      "a functor's parameters' values are only known per application"
    in
    if direct
    then
      sprintf
        "The parameter's value %s is used at compile time: %s"
        toplevel
        reason
    else
      sprintf
        "The toplevel %s is used at compile time, but it may use a value of %s \
         when run: %s"
        toplevel
        (match Module_path.split_last param with
         | Some (functor_, name) ->
           sprintf
             "the parameter %s of the functor %s"
             (Module_path.Segment.name name)
             (Module_path.to_string_hum functor_)
         | None -> "the parameter " ^ Module_path.to_string_hum param)
        reason
  | Compile_time_use_of_interface_stub { toplevel; interface } ->
    let interface_only =
      sprintf
        "%s is checked by its interface only, without its code"
        (Module_path.to_string_hum interface)
    in
    if Module_path.is_prefix toplevel.module_ ~prefix:interface
    then
      sprintf
        "The value %s is used at compile time, but %s"
        (Canonical_name.to_string toplevel)
        interface_only
    else
      sprintf
        "The toplevel %s is used at compile time, but it may use a value of %s \
         when run, and %s"
        (Canonical_name.to_string toplevel)
        (Module_path.to_string_hum interface)
        interface_only
  | Compile_time_use_of_mutable { toplevel; mutable_ } ->
    let same = Canonical_name.equal toplevel mutable_ in
    let toplevel = Canonical_name.to_string toplevel in
    let mutable_ = Canonical_name.to_string mutable_ in
    if same
    then
      sprintf
        "The mutable toplevel %s is used at compile time: mutable toplevels \
         exist only at runtime"
        toplevel
    else
      sprintf
        "The toplevel %s is used at compile time, but it may use the mutable \
         toplevel %s when run: mutable toplevels exist only at runtime"
        toplevel
        mutable_
  | Mode_error error -> mode_message error
  | Assign_to_immutable name ->
    sprintf
      "The variable %s is not mutable: only one bound by [let mut] can be \
       assigned to"
      name
  | Exclave_not_in_tail_position ->
    "[exclave_] ends the function's region, so must be the function's result, \
     in tail position"
  | Stack_not_on_allocation ->
    "[stack_] allocates its value on the stack, so must be on an allocation: a \
     closure, a quote, [Ptr.make e], or a record, tuple or constructor holding \
     one (records, tuples and constructors are values)"
  | Store_into_box ->
    "A box is immutable: only a pointer ([ptr]) can be stored to"
  | Not_addressable why -> sprintf "This has no address to take: %s" why
  | Store_not_through_pointer ->
    "Only a pointer can be stored to: [p.* <- v], or a field of it, as in \
     [p.*.x <- v]. Records are values, so a field is stored through a pointer \
     to the record"
  | Used_before_defined { name; shadows } ->
    sprintf
      "%s is used before its value is defined (a value may not depend on \
       itself)%s"
      name
      (if shadows
       then
         sprintf
           ". Lets are recursive, so this %s is the one being defined, not the \
            %s outside it: write `let nonrec %s` to use the outer one, or \
            rename one of them"
           name
           name
           name
       else "")
  | Toplevel_initialization_cycle cycle ->
    let cycle = List.map cycle ~f:Canonical_name.to_string in
    sprintf
      "The value of %s may be needed to compute itself: %s"
      (List.hd_exn cycle)
      (String.concat cycle ~sep:" -> ")
  | Compile_time_use_of_toplevel_being_checked name ->
    sprintf
      "The toplevel %s is used at compile time before it is fully checked (it \
       is in the same recursive group as this splice)"
      (Canonical_name.to_string name)
  | Compile_time_use_of_instance_being_checked { kind; ty } ->
    let printer =
      Type.Printer.create
        ~type_name:show_type
        ~unsized:true
        ~name_mode_args:true
        ()
    in
    let ty = Type.Printer.ty printer ty in
    sprintf
      "The %s instance of %s is used at compile time before it is fully \
       checked (what it frees or copies is in the same recursive group as this \
       splice)%s"
      (match kind with
       | `Free -> "Free"
       | `Copy -> "Copy")
      ty
      (Type.Printer.where printer)
  | Expect_outside_expect_test ->
    "[%expect] is only allowed in the body of a let%expect_test where it runs \
     with the test: not in a quote's code nor in a toplevel splice"
  | Splice_evaluation_failed { code = _; error } ->
    sprintf
      "This toplevel splice failed at compile time: %s"
      (runtime_message error)
  | Malformed_syntax_splice error ->
    sprintf "This splice gave malformed syntax: %s" (Error.to_string_hum error)
  | Syntax_splice_with_substitutions ->
    "A splice of syntax (a Stag.Expr.t) is checked where it is, so it takes no \
     substitutions"
  | Expect_in_syntax_splice ->
    "A splice of syntax can't give an [%expect]: its expected output is \
     generated, so it could not be corrected"
  | Toplevel_splice_of_neither ty ->
    let printer =
      Type.Printer.create
        ~type_name:show_type
        ~unsized:true
        ~name_mode_args:true
        ()
    in
    let ty = Type.Printer.ty printer ty in
    sprintf
      "This expression has type %s, but a toplevel splice is of code (of type \
       <'a>{..'r}) or of syntax (of type Stag.Expr.t)%s"
      ty
      (Type.Printer.where printer)
  | In_syntax_splice { generated = _; error } ->
    sprintf "In the expression this splice gave: %s" (kind_message error ~show)
  | Declaration_splice_failed error ->
    sprintf
      "This declaration splice failed at compile time: %s"
      (runtime_message error)
  | Malformed_struct_quote message -> message
  | Spliced_code_assigns_immutable name ->
    sprintf
      "The spliced code assigns %s (its context has %s : mut ...), so it must \
       be provided by a variable bound by [let mut] or a mutable toplevel"
      name
      name
  | Mode_variable_in_declaration Anonymous ->
    "The anonymous mode _ is not allowed in a declaration: its arrows have \
     fixed modes, written as atoms like [local], or a mode parameter declared \
     ['p : mode]"
  | Anonymous_mode_in_constraint ->
    "The anonymous mode _ can't be constrained: name a mode variable like 'm \
     instead"
  | Mode_variable_in_declaration (Named var) ->
    sprintf
      "The mode variable '%s is not allowed in a declaration unless it is a \
       parameter declared ['%s : mode]: its arrows have fixed modes"
      var
      var
  | Pointer_free_in_declaration var ->
    sprintf
      "The constraint %s : pointer_free is not allowed in a declaration: its \
       layouts are those of its parameters"
      (Syntax.Mode_expr.Layout_var.to_string var)
  | Unsized_in_declaration var ->
    sprintf
      "The constraint %s : unsized is not allowed in a declaration: its \
       layouts are those of its parameters"
      (Syntax.Mode_expr.Layout_var.to_string var)
  | Abstract_unsized_in_struct name ->
    sprintf
      "The type %s cannot be declared `: unsized` in a structure: `type %s : \
       unsized` is only allowed in signatures"
      name
      name
  | Unbound_constrained_variable { var; other_kind; constraint_name } ->
    let shown = Syntax.Mode_expr.Layout_var.to_string var in
    (match var, other_kind with
     | Ty name, true ->
       sprintf
         "The constrained variable %s is not in the type: ..'%s is a row \
          variable, constrained as ..'%s : %s"
         shown
         name
         name
         constraint_name
     | Row name, true ->
       sprintf
         "The constrained variable %s is not in the type: '%s is a type \
          variable, constrained as '%s : %s"
         shown
         name
         name
         constraint_name
     | (Ty _ | Row _), false ->
       sprintf "The constrained variable %s is not in the type" shown)
  | Invalid_mode why -> sprintf "This mode is invalid: %s" why
  | Invalid_external { symbol; problem } ->
    let printer =
      Type.Printer.create
        ~type_name:show_type
        ~unsized:true
        ~name_mode_args:true
        ()
    in
    let problem =
      match problem with
      | Not_a_function -> "it must be a function"
      | Argument ty ->
        sprintf
          "C functions can't take arguments of type %s, only int, C integer \
           types (C.int etc.), bool, char and string%s"
          (Type.Printer.ty printer ty)
          (Type.Printer.where printer)
      | Result ty ->
        sprintf
          "C functions can't return values of type %s, only int, C integer \
           types (C.int etc.), bool, char and unit%s"
          (Type.Printer.ty printer ty)
          (Type.Printer.where printer)
      | Unit_argument ->
        "unit can only be the only argument, of a C function of no arguments"
      | Pointer ty ->
        sprintf
          "%s would be passed to C as a pointer, which is not supported yet%s"
          (Type.Printer.ty printer ty)
          (Type.Printer.where printer)
      | Pointer_result ty ->
        sprintf
          "%s would be returned by C as a pointer, which is not supported yet%s"
          (Type.Printer.ty printer ty)
          (Type.Printer.where printer)
    in
    sprintf "The external %s has no C signature: %s" symbol problem
  | Invalid_external_symbol symbol ->
    sprintf
      "The external symbol %S is invalid: it must be non-empty, with no NUL \
       character"
      symbol
  | Invalid_js_attribute ->
    "`[@@js]` is only allowed on `external` declarations"
  | Invalid_export { symbol; reason } ->
    sprintf "Invalid [@@export %S]: %s" symbol reason
  | Duplicate_export { symbol; first_loc } ->
    sprintf
      "Duplicate [@@export %S]: already exported at %s"
      symbol
      (Loc.to_string first_loc)
  | Export_external_collision { symbol; other_loc } ->
    sprintf
      "Symbol %S collides between [@@export] and [external] (other declaration \
       at %s)"
      symbol
      (Loc.to_string other_loc)
  | Misplaced_modality ->
    "A modality is only written on a record field's type, a constructor's \
     argument or a pointer's type argument, as in [ptr[string @@ external]]"
  | Abstract_type_not_inferred { type_name; value } ->
    sprintf
      "The implementation does not define type %s, and the signature's value \
       %s, the first to mention it, does not give it one definition over its \
       parameters (which must be distinct type variables there)"
      type_name
      value
  | Coroutine_holds_instance_type_constructor { types } ->
    sprintf
      "This coroutine holds a value of %s, a type with parameters of an \
       implicit parameter of the code around it, across a suspension: its \
       frame would be laid out as each implicit argument has it, which a \
       coroutine type can't yet name. Don't keep the value across the \
       suspension, or give the parameter's signature the type's definition"
      (String.concat
         ~sep:", "
         (List.map types ~f:(fun type_ ->
            Instance_type_name.to_string type_ ^ "[...]")))
  | Sealed_frame_holds_instance_type { name; types } ->
    sprintf
      "The signature seals the frame of %s, but its implementation's frame \
       holds values of %s, the abstract type%s of its implicit parameters: it \
       is laid out as each implicit argument has %s, so it is no one frame. \
       Leave the frame unsealed, or name the type%s in the implicit \
       parameter's signature (with type t = 'a)"
      name
      (String.concat ~sep:", " (List.map types ~f:Instance_type_name.to_string))
      (if List.length types = 1 then "" else "s")
      (if List.length types = 1 then "it" else "them")
      (if List.length types = 1 then "" else "s")
  | Sealed_frame_not_determined { name; index } ->
    sprintf
      "The implementation of %s does not give the frame of its coroutine type \
       number %d written [_] one type, over the value's type variables: the \
       signature seals it, so it is the same frame wherever %s is used"
      name
      (index + 1)
      name
  | Sealed_frame_ability_not_held { name; index; ability; reason } ->
    let ability =
      Option.value (Frame_ability.to_string ability) ~default:"Opaque"
    in
    sprintf
      "The signature says the frame of %s's coroutine type number %d allows \
       [%s], but its implementation's frame does not: %s"
      name
      (index + 1)
      ability
      reason
  | Type_wildcard_outside_annotation ->
    "The type _ is only allowed in an annotation, as a type to infer: a \
     declaration or a signature's [val] names its types"
  | Frame_wildcard_in_declaration ->
    "A coroutine type in a declaration names its frame: write it as a \
     parameter, as in [(a =[y]=> r)['k]]"
  | Frame_ability_outside_signature ->
    "A frame's ability, as in [(a =[y]=> r)[_ : Copy]], is only allowed in a \
     signature, where it says what users may do with the frame it seals"
  | Frame_ability_unsealed ->
    "A frame's ability, as in [(a =[y]=> r)[_ : Copy]], is only allowed on a \
     frame the signature seals: one its value gives, not one it takes"
  | Locality_in_mode_argument ->
    "A mode argument is on stage and provenance only ([const], [portable], \
     [nonportable], [static], [gc], [external]) or a mode variable, as in \
     [ptr[string @@ external]]: a pointer's cell is always [global], and a \
     type's mode parameters relate only stage and provenance"
  | Relative_locality_modality ->
    "A modality's locality can only be [global]: [regional] and [local] are \
     relative to a region, and a part read from a block returned to the \
     caller's region (with [exclave_]) would outlive the region it was \
     allocated in"
  | Writable_modality ->
    "A modality can't be [writable]: access is deep, so what is read from a \
     [read_only] block is [read_only] whatever its field's modality"
  | Misplaced_mut ->
    "Only an entry of a code type's context can be [mut] or [immut], for a \
     variable the code assigns or doesn't"
  | Splice_in_signature ->
    "Splices aren't allowed in signatures' type definitions: a signature is \
     not evaluated"
  | Misplaced_presence ->
    "Only an entry of a row can be written with a presence, as [x?'p : t]"
  | Contradictory_bound -> "This bound makes a presence both present and absent"
  | Not_recursive name ->
    sprintf
      "This type has no '%s, so `as '%s` makes no cycle: write the type alone"
      name
      name
  | Misplaced_type_splice ->
    "A type splice runs at compile time, so it may be in a declaration, but \
     not within a quote or a compile-time expression"
  | Type_splice_failed error ->
    sprintf
      "This type splice failed at compile time: %s"
      (runtime_message error)
  | Malformed_type_splice error ->
    sprintf
      "This type splice gave malformed syntax: %s"
      (Error.to_string_hum error)
  | In_type_splice { generated = _; error } ->
    sprintf "In the type this type splice gave: %s" (kind_message error ~show)
  | Via_quote { toplevel; quote = _; error } ->
    sprintf
      "In this instance of %s, a use in its quote is wrong: %s"
      (Canonical_name.to_string toplevel)
      (kind_message error ~show)
  | Type_splice_cycle ->
    "This type splice's expression depends on the splice itself (eg. it uses \
     the declaration the splice is in), so it can't be evaluated"
  | Nested_type_splice ->
    "This type splice gave a type or definition that itself contains a type \
     splice: what a splice gives may not contain splices"
  | Type_definition_cycle { name; splice } ->
    sprintf
      "The type %s is needed here while its definition is being computed by \
       the type splice at %s, whose expression uses this code"
      (Canonical_name.to_string name)
      (Loc.to_string splice)
  | Malformed_declarations error ->
    sprintf
      "This declaration splice generated malformed declarations: %s"
      (Error.to_string_hum error)
  | Declaration_splice_cycle
      { name; module_ = None; splice; splice_kind = Type_definition } ->
    sprintf
      "%s can't be resolved here: the type splice at %s comes before this \
       point and may define it, but it is still being computed (its expression \
       uses this code). Move this code before the type or into another module"
      name
      (Loc.to_string splice)
  | Declaration_splice_cycle
      { name; module_ = None; splice; splice_kind = Include } ->
    sprintf
      "%s can't be resolved here: the include at %s comes before this point \
       and may define it, but it is still being generated (its expression uses \
       this code). Move this code before the include or into another module"
      name
      (Loc.to_string splice)
  | Declaration_splice_cycle
      { name; module_ = Some module_; splice; splice_kind = _ } ->
    sprintf
      "A declaration splice depends on what it generates: %s needs the \
       declarations of the module %s, which the splice at %s is generating, as \
       its expression uses this code"
      name
      module_
      (Loc.to_string splice)
  | Generated_after_include { error; _ }
  | Maybe_generated_by_running_include { error; _ } -> kind_message error ~show
  | Hidden_by_signature { error; module_; erroneous } ->
    sprintf
      "%s (the signature of %s %s)"
      (kind_message error ~show)
      (show ~kind:`Type module_)
      (if erroneous then "declares it erroneously" else "hides it")
  | Shadowed_prelude_module { error; module_; shadowed_by = _ } ->
    sprintf
      "%s (the prelude's module %s is shadowed by the program's %s)"
      (kind_message error ~show)
      module_
      module_
  | In_implicit_argument { error; param; declared_at = _ } ->
    sprintf
      "%s (of the argument to the implicit parameter %s)"
      (kind_message error ~show)
      param
  | In_generated_declaration { declaration; generated = _; error } ->
    sprintf
      "In the declaration `%s` generated by this splice: %s"
      declaration
      (kind_message error ~show)
  | Already_reported _ | Alias_unresolvable _ -> "An error reported already"
  | Package_functor_sig ->
    "A first-class module package cannot have a functor signature"
  | Package_polymorphic_value { name } ->
    sprintf
      "The value `%s` in a first-class module package cannot be polymorphic"
      name
  | Package_mode_polymorphic_value { name } ->
    sprintf
      "The value `%s` in a first-class module package is mode-polymorphic \
       without a unique most-general monomorphic mode; annotate its modes \
       explicitly"
      name
  | Package_implicit_value { name } ->
    sprintf
      "The value `%s` in a first-class module package cannot take implicit \
       module parameters"
      name
  | Package_implicit_module { name } ->
    sprintf
      "First-class module package signatures cannot contain `implicit module \
       %s`; implicits are resolved statically"
      name
  | Package_unsized_value { kind; name; ty } ->
    sprintf
      "The %s `%s` of type `%s` in a first-class module package has an \
       abstract unsized type; wrap it in `box[...]` or `ptr[...]`, or expose \
       its definition with `with type ... = ...`"
      kind
      name
      ty
  | Package_sealed_frame { name } ->
    sprintf
      "The value `%s` of a first-class module package seals a coroutine's \
       frame with an ability (`[_ : Copy]` or `[_ : Free]`): a package cannot, \
       as the instances are of each module packed"
      name
  | Package_type_unknown ->
    "Cannot determine the module type of this first-class module; annotate it \
     as `(module M : S)`"
  | Not_a_package { got } ->
    sprintf
      "This expression has type %s, which is not a first-class module package"
      got
  | Unpack_type_unknown ->
    "Cannot determine the module type to unpack; annotate it as `(val e : S)`"
  | Local_module_unsupported what ->
    sprintf "%s is not supported inside a local module" what
  | Misplaced_implicit_arrow ->
    "Implicit module parameters `{M : S} -> ...` may only appear at the top \
     level of a value or function type"
  | Row_implicit_in_declaration row ->
    sprintf
      "Row implicit constraint `..'%s : ...` is not allowed in a type \
       declaration"
      row
  | Implicit_functor_sig ->
    "An implicit module or implicit parameter cannot have a functor signature"
  | Implicit_module_missing_sig name ->
    sprintf
      "Implicit module `%s` defined as a `struct ... end` requires a signature \
       annotation `: S`"
      name
  | Implicit_module_no_named_sig { name } ->
    sprintf
      "Implicit module `%s` has no named signature; annotate it with a named \
       module type or `include` a named module type"
      name
  | Implicit_module_unsupported_param { name; param } ->
    sprintf
      "Implicit module `%s` parameter `%s` must be a plain type parameter"
      name
      param
  | Implicit_non_decreasing { name; param; reason } ->
    sprintf
      "Implicit module `%s` fails the termination check on parameter `%s`: %s"
      name
      param
      reason
  | No_implicit_found { sig_name; target_types; unconstrained_var; trace } ->
    let target_desc =
      if String.is_empty target_types
      then ""
      else sprintf " for %s" target_types
    in
    if unconstrained_var
    then
      sprintf
        "No implicit `%s` found%s: type variable is unconstrained (add an \
         implicit parameter `{M : %s ...}`, a type annotation, or an explicit \
         argument `{M}`)"
        sig_name
        target_desc
        sig_name
    else (
      match trace with
      | [] -> sprintf "No implicit `%s` found%s" sig_name target_desc
      | _ ->
        sprintf
          "No implicit `%s`%s: %s"
          sig_name
          target_desc
          (String.concat ~sep:"; " trace))
  | Ambiguous_implicit { sig_name; target_types; candidates } ->
    let target_desc =
      if String.is_empty target_types
      then ""
      else sprintf " for %s" target_types
    in
    sprintf
      "Ambiguous implicit `%s`%s: matching candidates %s (pass an explicit \
       argument `{M}` to disambiguate)"
      sig_name
      target_desc
      (String.concat ~sep:", " candidates)
  | Implicit_resolution_depth_exceeded { sig_name; target_types; limit } ->
    let target_desc =
      if String.is_empty target_types
      then ""
      else sprintf " for %s" target_types
    in
    sprintf
      "Implicit resolution depth limit (%d) exceeded while searching for `%s`%s"
      limit
      sig_name
      target_desc
  | Implicit_specialize_depth_exceeded { name; limit } ->
    sprintf
      "Implicit specialisation depth limit (%d) exceeded for `%s` (possible \
       polymorphic implicit recursion)"
      limit
      (Canonical_name.to_string name)
  | Too_many_implicit_args { expected; got } ->
    sprintf
      "Too many explicit implicit module arguments: expected at most %d, got %d"
      expected
      got
  | Not_an_implicit_function ->
    "This value does not take an implicit module parameter"
  | Implicit_arg_mismatch { param; arg; reason } ->
    sprintf
      "Explicit implicit module argument `%s` for parameter `%s` does not \
       match its signature: %s"
      arg
      param
      reason
  | Implicit_local_unpacked_package name ->
    sprintf
      "Local implicit module `%s` cannot unpack a first-class module `(val \
       ...)`; implicit modules must be static"
      name
  | Implicit_type_param_in_nominal_type { type_name; param } ->
    sprintf
      "Type parameter `'%s` of enclosing implicit module cannot escape into \
       nominal type definition `%s`"
      param
      type_name
  | Implicit_type_param_not_generalized { name; param } ->
    sprintf
      "Type parameter `'%s` of enclosing implicit module could not be \
       generalised in `%s`"
      param
      name
  | Higher_rank_implicit ->
    "Implicitly parameterised values cannot escape as first-class or \
     higher-rank values"
  | Yield_outside_coroutine what ->
    sprintf
      "`%s` is only allowed inside a coroutine (`fun p => ...`)"
      (Yield_kind.keyword what)
  | Yield_across_function { what; function_loc } ->
    sprintf
      "`%s` cannot cross a regular function (`->`, at %s): it belongs to the \
       nearest enclosing coroutine, and a function may be called after that \
       coroutine has suspended"
      (Yield_kind.keyword what)
      (Loc.to_string function_loc)
  | Yield_in_region { what; region; region_loc } ->
    sprintf
      "`%s` cannot be within `%s` (at %s): the region would be left at the \
       suspension, while what it holds is still in use when the coroutine \
       resumes"
      (Yield_kind.keyword what)
      (Region_kind.keyword region)
      (Loc.to_string region_loc)
  | Yield_in_unboxed_closure what ->
    sprintf
      "`%s` is not allowed directly inside an unboxed closure (`fun p =>> \
       ...`): its body's value is what it yields"
      (Yield_kind.keyword what)
  | Yield_from_not_coroutine ty ->
    let printer =
      Type.Printer.create
        ~type_name:show_type
        ~unsized:true
        ~name_mode_args:true
        ()
    in
    let ty = Type.Printer.ty printer ty in
    sprintf
      "`yield_from` runs a coroutine, but this expression has type %s, which \
       is neither a coroutine nor a pointer to one%s"
      ty
      (Type.Printer.where printer)
  | Coroutine_copy_mismatch { literal_loc; recorded = None } ->
    sprintf
      "This copy of the coroutine at %s holds other values than it, as code \
       spliced into it refers to locals of the code it is in: its frame would \
       differ from the coroutine's"
      (Loc.to_string literal_loc)
  | Specialised_coroutine_layout { literal_loc; held_apart } ->
    let why =
      match held_apart with
      | [] -> ""
      | names ->
        sprintf
          ": it refers to %s, of a local instance and with type variables of \
           its own, so holds what %s refers to"
          (String.concat ~sep:", " names)
          (match names with
           | [ _ ] -> "that"
           | _ -> "each")
    in
    sprintf
      "The coroutine at %s, which this call gives out, holds the values of \
       this call's implicit arguments otherwise than the function's own \
       coroutine does%s; so its frame can't be of that coroutine's type. Pass \
       a module-level instance, or one whose values have no type variables of \
       their own"
      (Loc.to_string literal_loc)
      why
  | Coroutine_late_capture { captures } ->
    sprintf
      "This coroutine's frame is laid out before an implicit argument in its \
       body is resolved, to what it would then capture (%s): annotate the \
       argument's type so that it is known where the coroutine is"
      (String.concat ~sep:", " captures)
  | Coroutine_copy_mismatch { literal_loc; recorded = Some recorded } ->
    sprintf
      "This copy of the coroutine at %s has the identity of the coroutine at \
       %s: the code is of another program"
      (Loc.to_string literal_loc)
      (Loc.to_string recorded)
  | Recursive_frame { name; ty } ->
    let printer =
      Type.Printer.create
        ~type_name:show_type
        ~unsized:true
        ~name_mode_args:true
        ()
    in
    let ty = Type.Printer.ty printer ty in
    sprintf
      "This coroutine's frame would contain itself: `%s`, of type %s, is live \
       across a suspension and holds the coroutine by value. Keep it behind a \
       `box` or `ptr`%s"
      name
      ty
      (Type.Printer.where printer)
  | Not_callable ty ->
    let printer =
      Type.Printer.create
        ~type_name:show_type
        ~unsized:true
        ~name_mode_args:true
        ()
    in
    let ty = Type.Printer.ty printer ty in
    sprintf
      "This expression has type %s, which is not a function nor callable: it \
       cannot be applied%s"
      ty
      (Type.Printer.where printer)
  | Callable_not_mutable { name; ty } ->
    let printer =
      Type.Printer.create
        ~type_name:show_type
        ~unsized:true
        ~name_mode_args:true
        ()
    in
    let ty = Type.Printer.ty printer ty in
    sprintf
      "`%s`, of type %s, changes as it is called, but it is immutable: bind it \
       with `let mut` to call it%s"
      name
      ty
      (Type.Printer.where printer)
  | Coroutine_parameter_not_exhaustive missing ->
    sprintf
      "A coroutine's parameter pattern must match every argument: it does not \
       cover `%s`"
      missing
  | Yielding_function_misuse { name; misuse } ->
    (match misuse with
     | Not_called ->
       sprintf
         "`%s` yields, so it can only be called directly with all its \
          arguments: it cannot be returned, stored or passed as a value"
         name
     | Partially_applied { arity; given } ->
       sprintf
         "`%s` yields, so it must be called with all its arguments (%d), not \
          partially applied (to %d)"
         name
         arity
         given
     | Across_boundary ->
       sprintf
         "`%s` yields to the enclosing coroutine, so it cannot be used inside \
          a nested function, coroutine or quote"
         name
     | Recursive_not_tail ->
       sprintf
         "recursive call to yielding local function `%s` must be in tail \
          position"
         name
     | Recursive_in_handler ->
       sprintf
         "recursive call to yielding local function `%s` cannot be inside the \
          scrutinee of a `match` with `exception` cases: the handler would \
          accumulate"
         name)
  | Unsupported message -> sprintf "Unsupported: %s" message
  | Internal_error error ->
    sprintf "Internal error in the checker: %s" (Error.to_string_hum error)
;;

let message { kind; loc = _; in_scope } =
  let in_scope =
    match in_scope with
    | Some in_scope -> in_scope
    | None ->
      raise_s
        [%message
          "Typecheck_error.message: not within a module" (kind : Kind.t)]
  in
  kind_message kind ~show:(fun ~kind path ->
    Module_path.to_string_hum
      path
      ~shadowed:(In_scope.shadows in_scope)
      ~root_modules:in_scope.root_modules
      ~kind)
;;

let lift ~loc result = Result.map_error result ~f:(unification_error ~loc)
let error ~loc kind = Error (create ~loc kind)
