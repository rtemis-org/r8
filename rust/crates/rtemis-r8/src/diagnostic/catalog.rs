//! The catalog of R8's messages: each code with its kind and severity.
//!
//! A code is the stable key of a message, `[a-z][a-z0-9_]*`. The host's
//! dispatcher names a message by its key: the code of an error, the code of a
//! warning after `warn_`, and the code of information after `info_`. The core
//! words each entry as a record from its typed facts ([`super::facts`], and
//! [`super::messages`] for a message that a host names by its key with its
//! facts). The family of refusals of
//! an argument of the wrong kind has one code for each pair of
//! [`Takes`] and [`super::Object`] ([`refusals`]).
//!
//! Where the call sites of one message raise it as errors of different kinds,
//! each kind has its own code: the key for the kind of most sites, and the key
//! followed by `_` and the kind's name for each other, such as `refused_period` and
//! `refused_period_type`. A compiled error carries the code that the compiled
//! code returned ([`COMPILED`]).

use super::facts::Takes;
use super::{Kind, MISSING_VALUES, Severity};

/// A message of the catalog.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Entry {
    /// The code.
    pub code: &'static str,
    /// What the message is about.
    pub kind: Kind,
    /// Error, warning, or information.
    pub severity: Severity,
}

impl Entry {
    /// The code.
    pub fn code(&self) -> String {
        self.code.to_string()
    }

    /// The key by which a host's dispatcher names the message: the code of an
    /// error, `warn_` and the code of a warning, and `info_` and the code of
    /// information.
    pub fn key(&self) -> String {
        match self.severity {
            Severity::Error => self.code.to_string(),
            Severity::Warning => format!("warn_{}", self.code),
            Severity::Info => format!("info_{}", self.code),
        }
    }
}

use Kind::{
    Argument, Called, CodecMissing, Compiled, Conversion, Cost, Declaration, Default, Dispatch,
    File, Internal, Operation, OtherDeclaration, OtherDeclarationDispatch, Panic, Progress, Result,
    Rules, Setting, Stale, Syntax, Type, Types, Value,
};

const fn record(code: &'static str, kind: Kind, severity: Severity) -> Entry {
    Entry {
        code,
        kind,
        severity,
    }
}

/// The keys of a compiled error and of a panic of compiled code, whose code is
/// the one that the compiled code returned.
pub const COMPILED: [&str; 2] = ["compiled_error", "compiled_panic"];

/// The code of each problem of a rule (`RuleError::code`), in code-point
/// order: the compiler's, the reader's of the IR, the parser's of r8's text
/// (`ParseErrorKind::CODES`), and those of `each()` and of a computed column.
/// A message of the catalog shows it beside the problem, and a code that is
/// also an entry of the catalog, such as `too_deep`, names the same refusal.
pub const RULE_CODES: &[&str] = &[
    "calc_name",
    "calc_name_key",
    "calc_name_repeated",
    "calc_names",
    "calc_summary",
    "calc_type",
    "column_type",
    "each_argument",
    "each_base_type",
    "each_column",
    "each_key",
    "each_none",
    "each_pattern",
    "each_two",
    "map_each",
    "rule_aggregate",
    "rule_arity",
    "rule_array_literal",
    "rule_call",
    "rule_call_argument",
    "rule_call_type",
    "rule_call_unknown",
    "rule_closure",
    "rule_comparison_chained",
    "rule_date",
    "rule_each",
    "rule_element",
    "rule_error",
    "rule_field",
    "rule_field_ambiguous",
    "rule_float_equality",
    "rule_if_without_else",
    "rule_level",
    "rule_loose_equality",
    "rule_missing_constant",
    "rule_na_rm",
    "rule_negation_ambiguous",
    "rule_not_logical",
    "rule_number",
    "rule_operands_form",
    "rule_operation",
    "rule_operator",
    "rule_path",
    "rule_pattern",
    "rule_probability",
    "rule_result",
    "rule_syntax",
    "rule_truncated_remainder",
    "rule_type",
    "rule_unit",
    "rule_variant",
    "rule_when",
    "rule_zone",
    "session_rule_conditional",
    "session_value_not_constant",
    "session_value_unknown",
    "template_value",
    "too_deep",
    "unknown_rule_function",
    "val_in_text",
    "zone_mismatch",
];

/// The messages of R8's conditions, in the order of their codes; those of table
/// files are [`IO_ENTRIES`].
pub static ENTRIES: &[Entry] = &[
    record("aggregates_not_list", Declaration, Severity::Error),
    record("annotation_undefined", Declaration, Severity::Error),
    record("arg_outside_params", Declaration, Severity::Error),
    record("argument_not_calc", Declaration, Severity::Error),
    record("base_masked", Declaration, Severity::Error),
    record("bounds_twice", Declaration, Severity::Error),
    record("by_in_aggregates", Declaration, Severity::Error),
    record("calc_after_aggregates", Declaration, Severity::Error),
    record("calc_calls_dots_function", Declaration, Severity::Error),
    record("calcs_calc", Declaration, Severity::Error),
    record("calcs_empty", Declaration, Severity::Error),
    record("calcs_none", Declaration, Severity::Error),
    record("calcs_option", Declaration, Severity::Error),
    record("calcs_splice", Declaration, Severity::Error),
    record("calcs_stored", Declaration, Severity::Error),
    record("checksum_differs", File, Severity::Error),
    record("checksum_missing", File, Severity::Error),
    record("codec_missing", CodecMissing, Severity::Error),
    record("codec_stale", CodecMissing, Severity::Error),
    record("class_namespace_missing", Declaration, Severity::Error),
    record("class_outdated", Declaration, Severity::Error),
    record("class_rules", Declaration, Severity::Error),
    record("enum_extended", Declaration, Severity::Error),
    record("enum_union", Declaration, Severity::Error),
    record("variant_outside", Declaration, Severity::Error),
    record("column_declared_twice", Declaration, Severity::Error),
    record("column_outside_table", Declaration, Severity::Error),
    record("comparison_types_differ", Dispatch, Severity::Error),
    record("compiled_error", Compiled, Severity::Error),
    record(
        "compiled_impl_trait_unregistered",
        Declaration,
        Severity::Error,
    ),
    record("compiled_panic", Panic, Severity::Error),
    record("compute_with_context", Declaration, Severity::Error),
    record("converter_source_count", Declaration, Severity::Error),
    record("converter_source_invalid", Declaration, Severity::Error),
    record("copy_omits_open", Declaration, Severity::Error),
    record("copy_omits_rules", Declaration, Severity::Error),
    record("copy_source_kind", Declaration, Severity::Error),
    record("count_invalid", Declaration, Severity::Error),
    record("declaration_changed", OtherDeclaration, Severity::Error),
    record(
        "declaration_changed_dispatch",
        OtherDeclarationDispatch,
        Severity::Error,
    ),
    record("declaration_failed", Declaration, Severity::Error),
    record("declarations_cycle", Declaration, Severity::Error),
    record("declarations_differ_exports", Declaration, Severity::Error),
    record("default_mixes_kinds", Declaration, Severity::Error),
    record("default_not_value", Declaration, Severity::Error),
    record("default_not_writable", Declaration, Severity::Error),
    record("defaults_without_extends", Declaration, Severity::Error),
    record("description_invalid", Declaration, Severity::Error),
    record("dispatch_ambiguous", Dispatch, Severity::Error),
    record("dispatch_count", Declaration, Severity::Error),
    record("dispatch_invalid", Declaration, Severity::Error),
    record("dispatch_name_reserved", Declaration, Severity::Error),
    record(
        "dispatched_position_constrained",
        Declaration,
        Severity::Error,
    ),
    record(
        "dispatched_position_field_type",
        Declaration,
        Severity::Error,
    ),
    record("dispatched_position_invalid", Declaration, Severity::Error),
    record("dispatched_position_null", Declaration, Severity::Error),
    record("dispatched_position_scalar", Declaration, Severity::Error),
    record("dyn_generic_dispatch", Declaration, Severity::Error),
    record("dyn_of_enum", Declaration, Severity::Error),
    record("dyn_of_invalid", Declaration, Severity::Error),
    record("dyn_of_struct", Declaration, Severity::Error),
    record(
        "elementwise_condition_missing",
        Declaration,
        Severity::Error,
    ),
    record("exports_unregistered", Declaration, Severity::Error),
    record("extends_invalid", Declaration, Severity::Error),
    record("extension_not_writable", Declaration, Severity::Error),
    record("field_annotation", Declaration, Severity::Error),
    record("field_annotation_missing", Declaration, Severity::Error),
    record("field_matrix_sensitive", Declaration, Severity::Error),
    record("field_table_sensitive", Declaration, Severity::Error),
    record("field_type_missing", Declaration, Severity::Error),
    record("flag_invalid", Declaration, Severity::Error),
    record("from_impl_missing", Dispatch, Severity::Error),
    record("from_reserved", Declaration, Severity::Error),
    record("function_body_dispatches", Declaration, Severity::Error),
    record("function_declared_again", Dispatch, Severity::Error),
    record("function_name_invalid", Declaration, Severity::Error),
    record("function_package_load_failed", Dispatch, Severity::Error),
    record("function_return_unchecked", Declaration, Severity::Error),
    record("function_signatures_differ", Declaration, Severity::Error),
    record("function_unregistered", Dispatch, Severity::Error),
    record("generated_file_stale", Declaration, Severity::Error),
    record("generic_exists", Declaration, Severity::Error),
    record("generic_method_missing", Dispatch, Severity::Error),
    record("generic_name_invalid", Declaration, Severity::Error),
    record("generic_name_reserved", Declaration, Severity::Error),
    record("generic_name_taken", Declaration, Severity::Error),
    record("generic_trait_taken", Declaration, Severity::Error),
    record("generic_trait_unregistered", Declaration, Severity::Error),
    record("host_class_any", Declaration, Severity::Error),
    record("host_class_class_invalid", Declaration, Severity::Error),
    record("host_class_implicit_package", Declaration, Severity::Error),
    record("host_class_implicit_system", Declaration, Severity::Error),
    record("host_class_not_implicit", Declaration, Severity::Error),
    record("host_class_package_invalid", Declaration, Severity::Error),
    record("host_class_qualified", Declaration, Severity::Error),
    record("host_class_r8_value", Declaration, Severity::Error),
    record("host_class_s4_old_class", Declaration, Severity::Error),
    record(
        "host_class_s4_package_missing",
        Declaration,
        Severity::Error,
    ),
    record("host_class_s4_unknown", Declaration, Severity::Error),
    record("host_class_s7_invalid", Declaration, Severity::Error),
    record("host_method_exists", Declaration, Severity::Error),
    record("host_method_missing", Declaration, Severity::Error),
    record("host_method_s4", Declaration, Severity::Error),
    record("impl_argument_not_dispatched", Declaration, Severity::Error),
    record("impl_argument_twice", Declaration, Severity::Error),
    record("impl_does_not_apply", Dispatch, Severity::Error),
    record("impl_method_missing", Declaration, Severity::Error),
    record("impl_method_without_return", Declaration, Severity::Error),
    record("impl_missing", Dispatch, Severity::Error),
    record("impl_signatures_differ", Declaration, Severity::Error),
    record("impl_target_for_several", Declaration, Severity::Error),
    record("impl_target_invalid", Declaration, Severity::Error),
    record("impl_targets_for_one", Declaration, Severity::Error),
    record("impl_targets_invalid", Declaration, Severity::Error),
    record("impl_trait_unregistered", Declaration, Severity::Error),
    record("impl_types_count", Declaration, Severity::Error),
    record("impl_without_type", Declaration, Severity::Error),
    record("implement_follows_dim", Declaration, Severity::Error),
    record("implement_generic_convert", Declaration, Severity::Error),
    record("implement_generic_invalid", Declaration, Severity::Error),
    record("implement_generic_refused", Declaration, Severity::Error),
    record("implement_generic_s4", Declaration, Severity::Error),
    record("implement_not_generic", Declaration, Severity::Error),
    record("implement_type_invalid", Declaration, Severity::Error),
    record("import_object_missing", Declaration, Severity::Error),
    record("inherited_field_changed", Declaration, Severity::Error),
    record("integer_invalid", Declaration, Severity::Error),
    record("length_bounds_reversed", Declaration, Severity::Error),
    record("level_repeated", Declaration, Severity::Error),
    record("levels_empty", Declaration, Severity::Error),
    record("file_format_invalid", Declaration, Severity::Error),
    record("secondary_file_invalid", Declaration, Severity::Error),
    record("directory_path_invalid", Declaration, Severity::Error),
    record("file_list_repeated", Declaration, Severity::Error),
    record("file_list_unordered", Declaration, Severity::Error),
    record("type_unknown", Declaration, Severity::Error),
    record("type_members_invalid", Declaration, Severity::Error),
    record("type_limit_unknown", Declaration, Severity::Error),
    record("type_limit_invalid", Declaration, Severity::Error),
    record("matrix_of_struct", Declaration, Severity::Error),
    record("members_named_twice", Declaration, Severity::Error),
    record("members_not_list", Declaration, Severity::Error),
    record("members_not_renderable", Declaration, Severity::Error),
    record("members_unnamed", Declaration, Severity::Error),
    record("method_default", Declaration, Severity::Error),
    record("method_formals", Declaration, Severity::Error),
    record("python_unbuilt", Declaration, Severity::Error),
    record("table_method_reserved", Declaration, Severity::Error),
    record("method_name_reserved", Declaration, Severity::Error),
    record("method_name_taken", Declaration, Severity::Error),
    record("method_not_function", Declaration, Severity::Error),
    record("method_not_trait_method", Declaration, Severity::Error),
    record("method_other_system", Declaration, Severity::Error),
    record("method_param_typed", Declaration, Severity::Error),
    record("method_return_type", Declaration, Severity::Error),
    record("method_verbosity", Declaration, Severity::Error),
    record("namespace_invalid", Declaration, Severity::Error),
    record("namespace_not_imported", Declaration, Severity::Error),
    record("namespace_option_invalid", Declaration, Severity::Error),
    record("namespace_owned", Declaration, Severity::Error),
    record("next_impl_missing", Dispatch, Severity::Error),
    record("next_impl_not_descendant", Dispatch, Severity::Error),
    record("next_impl_of_from", Dispatch, Severity::Error),
    record("next_impl_outside_impl", Dispatch, Severity::Error),
    record("next_impl_unregistered", Dispatch, Severity::Error),
    record("number_invalid", Declaration, Severity::Error),
    record("numbers_not_finite", Declaration, Severity::Error),
    record("object_altered_dispatch", Dispatch, Severity::Error),
    record("of_with_arguments", Declaration, Severity::Error),
    record("option_atomic", Declaration, Severity::Error),
    record("operator_of_value", Dispatch, Severity::Error),
    record(
        "package_declarations_disagree",
        Declaration,
        Severity::Error,
    ),
    record("package_loaded", Declaration, Severity::Error),
    record("param_arg_empty", Declaration, Severity::Error),
    record("param_arg_extra", Declaration, Severity::Error),
    record("param_arg_nested", Declaration, Severity::Error),
    record("param_arg_positional", Declaration, Severity::Error),
    record("param_arg_unmatched", Declaration, Severity::Error),
    record("param_columns_of_invalid", Declaration, Severity::Error),
    record("param_declared_twice", Declaration, Severity::Error),
    record("param_default_calls_arg", Declaration, Severity::Error),
    record("param_default_is_type", Declaration, Severity::Error),
    record("param_described_twice", Declaration, Severity::Error),
    record("param_description_invalid", Declaration, Severity::Error),
    record("param_evaluation_failed", Declaration, Severity::Error),
    record("param_name_invalid", Declaration, Severity::Error),
    record("param_name_quoted", Declaration, Severity::Error),
    record("param_name_reserved", Declaration, Severity::Error),
    record("param_name_reserved_prefix", Declaration, Severity::Error),
    record("param_type_invalid", Declaration, Severity::Error),
    record("param_type_is_declaration", Declaration, Severity::Error),
    record("param_type_trait", Declaration, Severity::Error),
    record("param_value_empty", Declaration, Severity::Error),
    record("params_argument_empty", Declaration, Severity::Error),
    record("params_argument_unnamed", Declaration, Severity::Error),
    record("params_boundary_both", Declaration, Severity::Error),
    record("params_boundary_last", Declaration, Severity::Error),
    record("params_boundary_twice", Declaration, Severity::Error),
    record("params_dots_bare", Declaration, Severity::Error),
    record("params_dots_typed", Declaration, Severity::Error),
    record("params_empty", Declaration, Severity::Error),
    record("params_first_not_name", Declaration, Severity::Error),
    record("params_invalid", Declaration, Severity::Error),
    record("path_not_file", File, Severity::Error),
    record("r8method_generic_invalid", Dispatch, Severity::Error),
    record("register_outside_onload", Declaration, Severity::Error),
    record("rendered_declarations_differ", Declaration, Severity::Error),
    record("replacement_generic_dispatch", Declaration, Severity::Error),
    record("replacement_generic_params", Declaration, Severity::Error),
    record("return_type_invalid", Declaration, Severity::Error),
    record("rule_array_na", Declaration, Severity::Error),
    record("rule_array_not_literal", Declaration, Severity::Error),
    record("rule_callee_invalid", Declaration, Severity::Error),
    record("rule_calls_typed_function", Declaration, Severity::Error),
    record("rule_compares_na", Declaration, Severity::Error),
    record("rule_constant_infinite", Declaration, Severity::Error),
    record("rule_constant_invalid", Declaration, Severity::Error),
    record("rule_constant_unspellable", Declaration, Severity::Error),
    record("rule_expression_failed", Declaration, Severity::Error),
    record("rule_id_invalid", Declaration, Severity::Error),
    record("rule_indexes_field", Declaration, Severity::Error),
    record(
        "rule_braces_not_one_expression",
        Declaration,
        Severity::Error,
    ),
    record("rule_invariant_string", Declaration, Severity::Error),
    record("rule_description_invalid", Declaration, Severity::Error),
    record("rule_na_rm", Declaration, Severity::Error),
    record("rule_not_writable", Declaration, Severity::Error),
    record("rule_operand_invalid", Declaration, Severity::Error),
    record("rule_operation", Declaration, Severity::Error),
    record("rule_operator", Declaration, Severity::Error),
    record("rule_truncated_remainder", Declaration, Severity::Error),
    record("rule_operands_form", Declaration, Severity::Error),
    record("rule_path", Declaration, Severity::Error),
    record("rule_closure", Declaration, Severity::Error),
    record("rule_number", Declaration, Severity::Error),
    record("rust_body_outside_package", Declaration, Severity::Error),
    record("rust_body_partial", Declaration, Severity::Error),
    record("rust_body_unregistered", Dispatch, Severity::Error),
    record("question_outside_workflow", Declaration, Severity::Error),
    record("rust_outside_function", Declaration, Severity::Error),
    record("s3_method_boundary", Declaration, Severity::Error),
    record("s3_method_dispatch", Declaration, Severity::Error),
    record("s3_method_formals", Declaration, Severity::Error),
    record("s3_method_orphan", Declaration, Severity::Error),
    record("s3_method_typed", Declaration, Severity::Error),
    record("s3_method_types", Declaration, Severity::Error),
    record("shared_object_missing", Declaration, Severity::Error),
    record("storage_differs", Declaration, Severity::Error),
    record("string_invalid", Declaration, Severity::Error),
    record("string_missing", Declaration, Severity::Error),
    record("strings_invalid", Declaration, Severity::Error),
    record("subtype_of_invalid", Declaration, Severity::Error),
    record("subtype_of_trait", Declaration, Severity::Error),
    record("table_fields_unnamed", Declaration, Severity::Error),
    record("table_of_struct", Declaration, Severity::Error),
    record("table_type_name_missing", Declaration, Severity::Error),
    record("table_type_not_writable", Declaration, Severity::Error),
    record("file_type_not_writable", Declaration, Severity::Error),
    record("trait_generic_s4", Declaration, Severity::Error),
    record("trait_name_invalid", Declaration, Severity::Error),
    record("trait_name_taken", Declaration, Severity::Error),
    record("trait_unregistered", Dispatch, Severity::Error),
    record("type_name_invalid", Declaration, Severity::Error),
    record("type_stale_declaration", Declaration, Severity::Error),
    record("type_stale_dispatch", Dispatch, Severity::Error),
    record("type_table_named", Declaration, Severity::Error),
    record("typed_invalid", Declaration, Severity::Error),
    record("unknown_arg_parameter", Declaration, Severity::Error),
    record("unknown_dispatch_argument", Declaration, Severity::Error),
    record("unknown_each_argument", Declaration, Severity::Error),
    record("unknown_impl_method", Declaration, Severity::Error),
    record("unknown_item", Dispatch, Severity::Error),
    record("unknown_rule_argument", Declaration, Severity::Error),
    record("unknown_rule_function", Declaration, Severity::Error),
    record("unknown_trait_method", Dispatch, Severity::Error),
    record("update_refused", OtherDeclaration, Severity::Error),
    record("val_arguments", Declaration, Severity::Error),
    record("val_nested", Declaration, Severity::Error),
    record("val_not_constant", Declaration, Severity::Error),
    record("types_without_vector", Declaration, Severity::Error),
    record("values_unnamed", Declaration, Severity::Error),
    record("variant_invalid", Declaration, Severity::Error),
    record("variant_name_not_string", Declaration, Severity::Error),
    record("variant_of_invalid", Declaration, Severity::Error),
    record("variant_of_with_fields", Declaration, Severity::Error),
    record("variant_of_with_rules", Declaration, Severity::Error),
    record("variant_rules_without_fields", Declaration, Severity::Error),
    record("variant_struct_foreign", Declaration, Severity::Error),
    record("variants_unnamed", Declaration, Severity::Error),
    record("word_ambiguous", Declaration, Severity::Error),
    record(
        "workflow_attributes_lost",
        OtherDeclaration,
        Severity::Error,
    ),
    record("workflow_changed", OtherDeclaration, Severity::Error),
    record("workflow_declared_again", OtherDeclaration, Severity::Error),
    record("workflow_not_run", Declaration, Severity::Error),
    record("compiled_against", Declaration, Severity::Warning),
    record("package_leaves_stale", Stale, Severity::Warning),
    record("text_roles_dropped", Kind::Text, Severity::Warning),
    record("print_implemented", Declaration, Severity::Info),
    record("workflow_rechecked", OtherDeclaration, Severity::Info),
    record("path_empty", Argument, Severity::Error),
    record("value_problems_option", Value, Severity::Error),
    record("column_exists", Argument, Severity::Error),
    record("name_repeated", Argument, Severity::Error),
    record("column_null", Argument, Severity::Error),
    record("by_without_aggregate", Argument, Severity::Error),
    record("by_of_items", Argument, Severity::Error),
    record("by_of_columns", Argument, Severity::Error),
    record("map_lengths", Result, Severity::Error),
    record("columns_of_no_table", Argument, Severity::Error),
    record("args_of_table", Argument, Severity::Error),
    record("not_ancestor", Type, Severity::Error),
    record("unknown_parameter", Argument, Severity::Error),
    record("argument_unnamed", Argument, Severity::Error),
    record("pattern_invalid", Argument, Severity::Error),
    record("zone_unknown", Argument, Severity::Error),
    record("zone_required", Argument, Severity::Error),
    record("zone_not_applicable", Argument, Severity::Error),
    record("reading_skipped", Argument, Severity::Error),
    record("reading_repeated", Argument, Severity::Error),
    record("reading_out_of_range", Argument, Severity::Error),
    record("civil_text_invalid", Argument, Severity::Error),
    record("factor_levels_missing", Argument, Severity::Error),
    record("not_mappable_function", Argument, Severity::Error),
    record("type_and_rules_null", Argument, Severity::Error),
    record("rule_id_repeated", Argument, Severity::Error),
    record("rule_name_invalid", Argument, Severity::Error),
    record("rule_named_with_id", Argument, Severity::Error),
    record("rule_with_when", Type, Severity::Error),
    record("package_not_installed", Type, Severity::Error),
    record("json_not_utf8", Type, Severity::Error),
    record("type_stale", Type, Severity::Error),
    record("type_object_not_loaded", Type, Severity::Error),
    record("unknown_type", Type, Severity::Error),
    record("document_types_unregistered", Value, Severity::Error),
    record("value_without_identity", Type, Severity::Error),
    record("explain_call", Argument, Severity::Error),
    record("function_not_documented", Type, Severity::Error),
    record("call_arguments_unmatched", Argument, Severity::Error),
    record("call_argument_missing", Argument, Severity::Error),
    record("rule_after_comma", Value, Severity::Error),
    record("cbind_of_table", Operation, Severity::Error),
    record("rbind_of_table", Operation, Severity::Error),
    record("transform_of_table", Operation, Severity::Error),
    record("aggregate_of_table", Operation, Severity::Error),
    record("sort_of_table", Operation, Severity::Error),
    record("subset_of_table", Operation, Severity::Error),
    record("merge_of_table", Operation, Severity::Error),
    record("stack_of_table", Operation, Severity::Error),
    record("unstack_of_table", Operation, Severity::Error),
    record("cells_set_of_table", Operation, Severity::Error),
    record("cells_value_length", Operation, Severity::Error),
    record("column_added_by_write", Operation, Severity::Error),
    record("column_removed_by_write", Operation, Severity::Error),
    record("drop_of_table", Operation, Severity::Error),
    record("at_of_value", Operation, Severity::Error),
    record("attr_set_of_value", Operation, Severity::Error),
    record("combine_of_value", Operation, Severity::Error),
    record("flatten_of_value", Operation, Severity::Error),
    record("in_place_write_of_field", Operation, Severity::Error),
    record("operator_of_rule", Operation, Severity::Error),
    record("operator_of_civil", Operation, Severity::Error),
    record("operator_of_file", Operation, Severity::Error),
    record("bench_nested", Operation, Severity::Error),
    record("calc_call_failed", Called, Severity::Error),
    record("map_item_failed", Called, Severity::Error),
    record("progress_hook_failed", Called, Severity::Error),
    record("condition_missing", Value, Severity::Error),
    record("programs_not_allowed", Operation, Severity::Error),
    record("programs_changed", Operation, Severity::Error),
    record("file_exists", File, Severity::Error),
    record("file_not_written", File, Severity::Error),
    // The codes of `r8d::R8dError`, of a `.r8d` file and of its descriptor.
    record("r8d_io", File, Severity::Error),
    record("r8d_not_file", File, Severity::Error),
    record("r8d_magic", File, Severity::Error),
    record("r8d_record", File, Severity::Error),
    record("r8d_version", File, Severity::Error),
    record("r8d_truncated", File, Severity::Error),
    record("r8d_checksum", File, Severity::Error),
    record("r8d_footer", File, Severity::Error),
    record("r8d_cells", File, Severity::Error),
    record("r8d_value", File, Severity::Error),
    record("r8d_host_only", File, Severity::Error),
    record("r8d_table_file", File, Severity::Error),
    record("r8d_page", File, Severity::Error),
    record("r8d_not_table", File, Severity::Error),
    record("descriptor_magic", File, Severity::Error),
    record("descriptor_rows", File, Severity::Error),
    record("descriptor_columns", File, Severity::Error),
    record("descriptor_cells", File, Severity::Error),
    record("descriptor_type", Argument, Severity::Error),
    record("context_unknown", Value, Severity::Error),
    record("unknown_field", Value, Severity::Error),
    record("member_out_of_order", Value, Severity::Error),
    record("member_repeated", Value, Severity::Error),
    record("holder_member_type_unsupported", Value, Severity::Error),
    record("values_count", Value, Severity::Error),
    record("values_names", Value, Severity::Error),
    record("class_undeclared", Value, Severity::Error),
    record("column_attribute", Value, Severity::Error),
    record("rename_pairs", Value, Severity::Error),
    record("function_not_text", Value, Severity::Error),
    record("return_type_missing", Argument, Severity::Error),
    record("return_type_of_text", Argument, Severity::Error),
    record("no_notebook", Value, Severity::Error),
    record("vec_map_items", Value, Severity::Error),
    record("columns_not_dict", Value, Severity::Error),
    record("tables_not_list", Value, Severity::Error),
    record("column_sensitive", Argument, Severity::Error),
    record("columns_sensitive", Argument, Severity::Error),
    record("field_not_sensitive", Value, Severity::Error),
    record("field_sensitive", Value, Severity::Error),
    record("hash_columns_sensitive", Value, Severity::Error),
    record("hash_field_sensitive", Value, Severity::Error),
    record("json_columns_sensitive", Value, Severity::Error),
    record("json_field_sensitive", Value, Severity::Error),
    record("enum_called", Value, Severity::Error),
    record("fields_unnamed", Value, Severity::Error),
    record("value_immutable", Value, Severity::Error),
    record("vec_equality", Argument, Severity::Error),
    record("vec_operator", Argument, Severity::Error),
    record("labels_equality", Argument, Severity::Error),
    record("labels_operator", Argument, Severity::Error),
    record("labels_array", Argument, Severity::Error),
    record("level_unknown", Argument, Severity::Error),
    record("levels_differ", Argument, Severity::Error),
    record("missing_operator", Argument, Severity::Error),
    record("missing_condition", Argument, Severity::Error),
    record("missing_items", Argument, Severity::Error),
    record("from_impl_result", Result, Severity::Error),
    record("column_name_unquoted", Argument, Severity::Error),
    record("column_name_from_variable", Argument, Severity::Info),
    record(
        "column_name_from_variable_repeated",
        Argument,
        Severity::Info,
    ),
    record("unknown_variant", Value, Severity::Error),
    record("rules_of_enum", Argument, Severity::Error),
    record("pending_fields", Value, Severity::Error),
    record("partial_cmp_result", Result, Severity::Error),
    record("replacement_type", Result, Severity::Error),
    record("report_invalid", Value, Severity::Error),
    record("rownames_refused", Value, Severity::Error),
    record("column_without_name", Value, Severity::Error),
    record("tabular_columns_result", Result, Severity::Error),
    record("format_line_result", Result, Severity::Error),
    record("dry_run_call", Argument, Severity::Error),
    record("value_problems", Value, Severity::Error),
    record("value_problems_argument", Argument, Severity::Error),
    record("value_problems_result", Result, Severity::Error),
    record("value_problems_file", File, Severity::Error),
    record("raven_one_list", Value, Severity::Error),
    record("raven_one_matrix", Value, Severity::Error),
    record("raven_one_table", Value, Severity::Error),
    record("raven_unnamed_column", Value, Severity::Error),
    record("list_of_records", Argument, Severity::Error),
    record("list_without_names", Argument, Severity::Error),
    record("unknown_column", Value, Severity::Error),
    record("not_by_name", Argument, Severity::Error),
    record("index_na", Argument, Severity::Error),
    record("index_not_whole", Argument, Severity::Error),
    record("index_out_of_range", Argument, Severity::Error),
    record("index_mixed_signs", Argument, Severity::Error),
    record("index_length", Argument, Severity::Error),
    record("index_repeated", Argument, Severity::Error),
    record("index_ambiguous", Argument, Severity::Error),
    record("expression_problems", Argument, Severity::Error),
    record("entry_problems", Argument, Severity::Error),
    record("selection_problems", Argument, Severity::Error),
    record("expression_no_value", Value, Severity::Error),
    record("bind_type", Value, Severity::Error),
    record("bind_columns", Value, Severity::Error),
    record("bind_column", Value, Severity::Error),
    record("bind_rules", Value, Severity::Error),
    record("row_limit", Value, Severity::Error),
    record("column_buffers", Argument, Severity::Error),
    record("rename_count", Argument, Severity::Error),
    record("rename_declared", Argument, Severity::Error),
    record("levels_declared", Argument, Severity::Error),
    record("levels_column_type", Argument, Severity::Error),
    record("levels_not_stated", Argument, Severity::Error),
    record("levels_none", Argument, Severity::Error),
    record("levels_repeated", Argument, Severity::Error),
    record("levels_count", Argument, Severity::Error),
    record("levels_unknown", Argument, Severity::Error),
    record("levels_taken", Argument, Severity::Error),
    record("levels_held", Argument, Severity::Error),
    record("column_name_invalid", Argument, Severity::Error),
    record("descending_not_in_by", Argument, Severity::Error),
    record("compared_columns", Argument, Severity::Error),
    record("correlation_column_type", Argument, Severity::Error),
    record("correlation_columns", Argument, Severity::Error),
    record("facts_of_declared", Argument, Severity::Error),
    record("unit_blank", Argument, Severity::Error),
    record("description_blank", Argument, Severity::Error),
    record("source_name_blank", Argument, Severity::Error),
    record("column_of", Argument, Severity::Error),
    record("key_unread", Argument, Severity::Error),
    record("unit_differs", Value, Severity::Error),
    record("sensitive_undeclared", Value, Severity::Error),
    record("join_by_empty", Argument, Severity::Error),
    record("join_by_count", Argument, Severity::Error),
    record("join_key_repeated", Argument, Severity::Error),
    record("join_key_unknown", Argument, Severity::Error),
    record("join_key_type", Argument, Severity::Error),
    record("join_key_kinds", Argument, Severity::Error),
    record("join_key_units", Argument, Severity::Error),
    record("join_outer_kinds", Argument, Severity::Error),
    record("join_outer_levels", Argument, Severity::Error),
    record("join_names", Argument, Severity::Error),
    record("join_suffix_names", Argument, Severity::Error),
    record("join_filtering", Argument, Severity::Error),
    record("join_by_none", Argument, Severity::Error),
    record("join_by_y_alone", Argument, Severity::Error),
    record("join_suffix_y_alone", Argument, Severity::Error),
    record("join_ordered_type", Argument, Severity::Error),
    record("join_ordered_kinds", Argument, Severity::Error),
    record("join_ordered_units", Argument, Severity::Error),
    record("join_overlap_sides", Argument, Severity::Error),
    record("join_endpoints_count", Argument, Severity::Error),
    record("join_bounds_missing", Argument, Severity::Error),
    record("join_max_distance", Argument, Severity::Error),
    record("join_key_unread", Value, Severity::Error),
    record("join_table_unread", Value, Severity::Error),
    record("join_relationship", Value, Severity::Error),
    record("join_must_match", Value, Severity::Error),
    record("join_rows", Value, Severity::Error),
    record("join_memory", Value, Severity::Error),
    record("join_endpoints_inverted", Value, Severity::Error),
    record("unpivot_columns_empty", Argument, Severity::Error),
    record("unpivot_column_unknown", Argument, Severity::Error),
    record("unpivot_column_repeated", Argument, Severity::Error),
    record("unpivot_column_type", Argument, Severity::Error),
    record("unpivot_entry_lengths", Argument, Severity::Error),
    record("unpivot_labels_required", Argument, Severity::Error),
    record("unpivot_labels_length", Argument, Severity::Error),
    record("unpivot_label_empty", Argument, Severity::Error),
    record("unpivot_labels_repeated", Argument, Severity::Error),
    record("unpivot_values_to_entries", Argument, Severity::Error),
    record("unpivot_column_name", Argument, Severity::Error),
    record("unpivot_names", Argument, Severity::Error),
    record("unpivot_kinds", Argument, Severity::Error),
    record("unpivot_units", Argument, Severity::Error),
    record("unpivot_zones", Argument, Severity::Error),
    record("unpivot_levels", Argument, Severity::Error),
    record("unpivot_column_unread", Value, Severity::Error),
    record("unpivot_table_unread", Value, Severity::Error),
    record("unpivot_rows", Value, Severity::Error),
    record("unpivot_memory", Value, Severity::Error),
    record("pivot_values_none", Argument, Severity::Error),
    record("pivot_values_both", Argument, Severity::Error),
    record("pivot_column_unknown", Argument, Severity::Error),
    record("pivot_column_repeated", Argument, Severity::Error),
    record("pivot_names_type", Argument, Severity::Error),
    record("pivot_names_sensitive", Argument, Severity::Error),
    record("pivot_value_type", Argument, Severity::Error),
    record("pivot_fill", Argument, Severity::Error),
    record("pivot_column_unread", Value, Severity::Error),
    record("pivot_table_unread", Value, Severity::Error),
    record("pivot_names_missing", Value, Severity::Error),
    record("pivot_columns", Value, Severity::Error),
    record("pivot_name", Value, Severity::Error),
    record("pivot_cells_repeated", Value, Severity::Error),
    record("pivot_rows", Value, Severity::Error),
    record("pivot_memory", Value, Severity::Error),
    record("summarize_memory", Value, Severity::Error),
    record("map_memory", Value, Severity::Error),
    record("set_memory", Value, Severity::Error),
    record("table_memory", Value, Severity::Error),
    record("object_altered", Value, Severity::Error),
    record("too_deep", Value, Severity::Error),
    record("record_version_differs", Value, Severity::Error),
    record("record_format", File, Severity::Error),
    record("record_writer_version", File, Severity::Error),
    record("record_damaged", File, Severity::Error),
    record("internal", Internal, Severity::Error),
    record("method_missing", Dispatch, Severity::Error),
    record("declaration_leaves_stale", Stale, Severity::Warning),
    record("abi_version_differs", Stale, Severity::Error),
    record("abi_size_differs", Stale, Severity::Error),
    record("codec_state_build_failed", Compiled, Severity::Error),
    record("codec_variant", Compiled, Severity::Error),
    record("host_call_failed", Called, Severity::Error),
    record("pointer_null", Internal, Severity::Error),
    record("node_kind_mismatch", Compiled, Severity::Error),
    record("node_block_out_of_range", Compiled, Severity::Error),
    record("node_absent", Compiled, Severity::Error),
    record("reader_value_kind_invalid", Compiled, Severity::Error),
    record("type_name_not_utf8", Compiled, Severity::Error),
    record("protocol_code_unhandled", Internal, Severity::Error),
    record("type_mismatch", Type, Severity::Error),
    record("thread_not_main", Compiled, Severity::Error),
    record("argument_count_differs", Compiled, Severity::Error),
    record("region_incomplete", Compiled, Severity::Error),
    record("string_length_exceeded", Compiled, Severity::Error),
    record("na_value", Compiled, Severity::Error),
    record("string_not_utf8", Compiled, Severity::Error),
    record("value_without_variant", Compiled, Severity::Error),
    record("api_unregistered", Compiled, Severity::Error),
    record("fields_not_list", Argument, Severity::Error),
    record("field_count_differs", Argument, Severity::Error),
    record("fields_not_named_list", Argument, Severity::Error),
    record("view_length_exceeded", Argument, Severity::Error),
    record("record_entry_not_type", Declaration, Severity::Error),
    record("module_unregistered", Declaration, Severity::Error),
    record("calc_host_function", Declaration, Severity::Error),
    record("table_of_table_type", Declaration, Severity::Error),
    record("converted", Conversion, Severity::Info),
    record("converted_repeated", Conversion, Severity::Info),
    record("names_cleaned", Conversion, Severity::Info),
    record("names_cleaned_repeated", Conversion, Severity::Info),
    record("rules_dropped", Rules, Severity::Info),
    record("rules_dropped_repeated", Rules, Severity::Info),
    record("join_rules", Rules, Severity::Info),
    record("join_rules_repeated", Rules, Severity::Info),
    record("join_types", Types, Severity::Info),
    record("types_repeated", Types, Severity::Info),
    record("unpivot_types", Types, Severity::Info),
    record("unique_not_kept", Types, Severity::Info),
    record("pivot_types", Types, Severity::Info),
    record("convert_replaced", Types, Severity::Info),
    record("levels_removed", Types, Severity::Info),
    record("type_changed", Types, Severity::Info),
    record("facts_dropped", Types, Severity::Info),
    record("texts_sensitive", Types, Severity::Info),
    record("join_by_default", Default, Severity::Info),
    record("pivot_by_default", Default, Severity::Info),
    record("by_default_repeated", Default, Severity::Info),
    record("calls_in_host", Cost, Severity::Info),
    record("calls_in_host_repeated", Cost, Severity::Info),
    record("memory_share", Cost, Severity::Info),
    record("memory_share_repeated", Cost, Severity::Info),
    record("join_endpoints_missing", MISSING_VALUES, Severity::Info),
    record(
        "join_endpoints_missing_repeated",
        MISSING_VALUES,
        Severity::Info,
    ),
    record("rule_aggregate_na", MISSING_VALUES, Severity::Info),
    record("rule_aggregate_na_repeated", MISSING_VALUES, Severity::Info),
    record("rule_items_missing", MISSING_VALUES, Severity::Info),
    record("rule_rows_missing", MISSING_VALUES, Severity::Info),
    record("rule_rows_missing_repeated", MISSING_VALUES, Severity::Info),
    record("descriptor_large", Cost, Severity::Info),
    record("descriptor_large_repeated", Cost, Severity::Info),
    record("descriptor_kept", Cost, Severity::Info),
    record("descriptor_kept_repeated", Cost, Severity::Info),
    record("join_sort_memory", Cost, Severity::Info),
    record("join_sort_memory_repeated", Cost, Severity::Info),
    record("setting_value", Setting, Severity::Info),
    record("updated", OtherDeclaration, Severity::Info),
    record("file_read", Progress, Severity::Info),
    record("file_written", Progress, Severity::Info),
    record("file_copied", Progress, Severity::Info),
    record("types_inferred", Progress, Severity::Info),
    record("texts_missing", Progress, Severity::Info),
    record("rows_read", Progress, Severity::Info),
    record("delimiter_found", Progress, Severity::Info),
    record("header_only", Progress, Severity::Info),
    record("answer_not_kept", Operation, Severity::Info),
    record("read_as_text", Progress, Severity::Info),
    record("levels_of_file", Progress, Severity::Info),
    record("format_from_name", Progress, Severity::Info),
    record("format_differs", Progress, Severity::Info),
    record("secondary_file_older", Progress, Severity::Info),
    record("entries_left_out", Progress, Severity::Info),
    record("map_started", Progress, Severity::Info),
    record("map_completed", Progress, Severity::Info),
    record("map_completed_repeated", Progress, Severity::Info),
];

/// The keys of the dispatcher whose messages are records of typed facts, each
/// with the codes that its facts give.
pub static RECORD_KEYS: &[(&str, &[&str])] = &[
    (
        "raven_input",
        &[
            "raven_one_table",
            "raven_one_list",
            "raven_one_matrix",
            "raven_unnamed_column",
        ],
    ),
    ("path_empty", &["path_empty"]),
    ("value_problems_option", &["value_problems_option"]),
    ("column_exists", &["column_exists"]),
    ("name_repeated", &["name_repeated"]),
    ("column_null", &["column_null"]),
    ("by_without_aggregate", &["by_without_aggregate"]),
    ("by_of_items", &["by_of_items"]),
    ("args_of_table", &["args_of_table"]),
    ("unknown_parameter", &["unknown_parameter"]),
    ("not_mappable_function", &["not_mappable_function"]),
    ("type_and_rules_null", &["type_and_rules_null"]),
    ("rule_id_repeated", &["rule_id_repeated"]),
    ("rule_name_invalid", &["rule_name_invalid"]),
    ("rule_named_with_id", &["rule_named_with_id"]),
    ("rule_with_when", &["rule_with_when"]),
    ("package_not_installed", &["package_not_installed"]),
    ("json_not_utf8", &["json_not_utf8"]),
    ("not_ancestor", &["not_ancestor"]),
    ("type_stale", &["type_stale"]),
    ("type_object_not_loaded", &["type_object_not_loaded"]),
    ("value_without_identity", &["value_without_identity"]),
    ("explain_call", &["explain_call"]),
    ("function_not_documented", &["function_not_documented"]),
    ("call_arguments_unmatched", &["call_arguments_unmatched"]),
    ("rule_after_comma", &["rule_after_comma"]),
    ("cbind_of_table", &["cbind_of_table"]),
    ("rbind_of_table", &["rbind_of_table"]),
    ("transform_of_table", &["transform_of_table"]),
    ("aggregate_of_table", &["aggregate_of_table"]),
    ("sort_of_table", &["sort_of_table"]),
    ("subset_of_table", &["subset_of_table"]),
    ("merge_of_table", &["merge_of_table"]),
    ("stack_of_table", &["stack_of_table"]),
    ("unstack_of_table", &["unstack_of_table"]),
    ("cells_set_of_table", &["cells_set_of_table"]),
    ("cells_value_length", &["cells_value_length"]),
    ("column_added_by_write", &["column_added_by_write"]),
    ("column_removed_by_write", &["column_removed_by_write"]),
    ("drop_of_table", &["drop_of_table"]),
    ("at_of_value", &["at_of_value"]),
    ("attr_set_of_value", &["attr_set_of_value"]),
    ("combine_of_value", &["combine_of_value"]),
    ("flatten_of_value", &["flatten_of_value"]),
    ("in_place_write_of_field", &["in_place_write_of_field"]),
    ("operator_of_rule", &["operator_of_rule"]),
    ("operator_of_civil", &["operator_of_civil"]),
    ("operator_of_file", &["operator_of_file"]),
    ("bench_nested", &["bench_nested"]),
    ("calc_call_failed", &["calc_call_failed"]),
    ("map_item_failed", &["map_item_failed"]),
    ("progress_hook_failed", &["progress_hook_failed"]),
    ("condition_missing", &["condition_missing"]),
    ("context_unknown", &["context_unknown"]),
    ("unknown_field", &["unknown_field"]),
    ("values_count", &["values_count"]),
    ("values_names", &["values_names"]),
    ("from_impl_result", &["from_impl_result"]),
    ("column_name_unquoted", &["column_name_unquoted"]),
    ("unknown_variant", &["unknown_variant"]),
    ("rules_of_enum", &["rules_of_enum"]),
    ("pending_fields", &["pending_fields"]),
    ("partial_cmp_result", &["partial_cmp_result"]),
    ("replacement_type", &["replacement_type"]),
    ("report_invalid", &["report_invalid"]),
    ("rownames_refused", &["rownames_refused"]),
    ("column_without_name", &["column_without_name"]),
    ("tabular_columns_result", &["tabular_columns_result"]),
    ("format_line_result", &["format_line_result"]),
    ("r8dry_run_call", &["dry_run_call"]),
    ("value_problems", &["value_problems"]),
    ("value_problems_argument", &["value_problems_argument"]),
    ("value_problems_result", &["value_problems_result"]),
    ("value_problems_file", &["value_problems_file"]),
    ("unknown_column", &["unknown_column"]),
    ("not_by_name", &["not_by_name"]),
    ("expression_no_value", &["expression_no_value"]),
    ("internal_result", &["internal"]),
    ("internal_c_arguments", &["internal"]),
    ("internal_status", &["internal"]),
    ("internal_unwound", &["internal"]),
    ("internal_state", &["internal"]),
    ("internal_companion", &["internal"]),
    ("internal_companion_returned", &["internal"]),
    ("internal_companion_language", &["internal"]),
    ("object_altered_serialized", &["object_altered"]),
    ("too_deep", &["too_deep"]),
    (
        "warn_declaration_leaves_stale",
        &["declaration_leaves_stale"],
    ),
    ("calc_host_function", &["calc_host_function"]),
];

/// The messages of table files (`rtemis_r8_io::records`), each the code of a
/// record that `rtemis-r8-io` builds; [`entries()`] gives them after [`ENTRIES`].
pub static IO_ENTRIES: &[Entry] = &[
    record("no_columns", Argument, Severity::Error),
    record("column_not_vector", Argument, Severity::Error),
    record("factor_no_levels", Argument, Severity::Error),
    record("levels_reversed", Argument, Severity::Error),
    record("recode_missing", Argument, Severity::Error),
    record("recode_not_admitted", Argument, Severity::Error),
    record("format_unknown", Argument, Severity::Error),
    record("argument_of_delimited", Argument, Severity::Error),
    record("parquet_compressed", Argument, Severity::Error),
    record("delimited_compressed", Argument, Severity::Error),
    record("delimiter_invalid", Argument, Severity::Error),
    record("descriptor_option", Argument, Severity::Error),
    record("descriptor_delimiter", Argument, Severity::Error),
    record("descriptor_invalid", Argument, Severity::Error),
    record("categorical_without_inference", Argument, Severity::Error),
    record("keep_text_closed", Argument, Severity::Error),
    record("column_not_read", Argument, Severity::Error),
    record("recode_undeclared", Argument, Severity::Error),
    record("recode_twice", Argument, Severity::Error),
    record("recode_of_missing", Argument, Severity::Error),
    record("recode_reads", Argument, Severity::Error),
    record("recode_of_another_type", Argument, Severity::Error),
    record("limits_undeclared", Argument, Severity::Error),
    record("limits_nowhere", Argument, Severity::Error),
    record("limits_factor", Argument, Severity::Error),
    record("cells_unread", Value, Severity::Error),
    record("read_memory", Value, Severity::Error),
    record("file_missing", File, Severity::Error),
    record("directory_missing", File, Severity::Error),
    record("file_changed", File, Severity::Error),
    record("file_unreadable", File, Severity::Error),
    record("file_not_decompressed", File, Severity::Error),
    record("delimiter_unclear", File, Severity::Error),
    record("header_unclear", File, Severity::Error),
    record("header_unnamed", File, Severity::Error),
    record("header_repeated", File, Severity::Error),
    record("file_too_many_rows", File, Severity::Error),
    record("lines_unequal", File, Severity::Error),
];

/// The messages of r8's statements (`rtemis_r8_lang`), each the code of a
/// refusal of a text's form; [`entries()`] gives them after [`IO_ENTRIES`]. A
/// refusal of an expression within a statement has the code that the parser
/// gives the same mistake in a declaration, of the kind `syntax`.
pub static LANG_ENTRIES: &[Entry] = &[
    record("argument_positional_after_named", Syntax, Severity::Error),
    record("argument_repeated", Syntax, Severity::Error),
    record("binding_arrow", Syntax, Severity::Error),
    record("binding_target", Syntax, Severity::Error),
    record("call_as_operand", Syntax, Severity::Error),
    record("entry_backticks_required", Syntax, Severity::Error),
    record("entry_backticks_unnecessary", Syntax, Severity::Error),
    record("entry_name", Syntax, Severity::Error),
    record("entry_repeated", Syntax, Severity::Error),
    record("metadata_not_first", Syntax, Severity::Error),
    record("metadata_value", Syntax, Severity::Error),
    record("name_not_identifier", Syntax, Severity::Error),
    record("namespace_not_first", Syntax, Severity::Error),
    record("operator_at_start", Syntax, Severity::Error),
    record("parameter_repeated", Syntax, Severity::Error),
    record("pipe_without_call", Syntax, Severity::Error),
    record("pipeline_misplaced", Syntax, Severity::Error),
    record("rule_bound", Syntax, Severity::Error),
    record("token_unexpected", Syntax, Severity::Error),
    record("workflow_nested", Syntax, Severity::Error),
];

/// The messages of a session of r8 (`rtemis_r8_shell`): the refusals of a
/// statement whose form is right, which mark its place in the text as those of
/// [`LANG_ENTRIES`] do; the warnings of code that runs and is a mistake; and the line of
/// a binding. [`entries()`] gives them after [`LANG_ENTRIES`].
pub static SHELL_ENTRIES: &[Entry] = &[
    record("argument_form", Syntax, Severity::Error),
    record("branch_unreached", Syntax, Severity::Warning),
    record("chart_arguments", Argument, Severity::Error),
    record("chart_column_sensitive", Argument, Severity::Error),
    record("chart_column_type", Argument, Severity::Error),
    record("chart_fit", Argument, Severity::Error),
    record("chart_groups", Argument, Severity::Error),
    record("chart_no_points", Argument, Severity::Error),
    record("chart_option", Argument, Severity::Error),
    record("chart_points", Argument, Severity::Error),
    record("chart_points_missing", MISSING_VALUES, Severity::Info),
    record("chart_rows", Argument, Severity::Error),
    record("condition_impossible", Syntax, Severity::Warning),
    record("extreme_column_type", Argument, Severity::Error),
    record("function_unknown", Syntax, Severity::Error),
    record("item_repeated", Syntax, Severity::Warning),
    record("operands_equal", Syntax, Severity::Warning),
    record("rank_column_type", Argument, Severity::Error),
    record("statement_unsupported", Syntax, Severity::Error),
    record("value_bound", Progress, Severity::Info),
    record("value_over_column", Syntax, Severity::Warning),
    record("value_removed", Progress, Severity::Info),
];

/// The messages of the run of a workflow ([`super::workflow_step`]), in the order of their
/// codes. [`entries()`] gives them last.
pub static RUN_ENTRIES: &[Entry] = &[
    record("input_changed", File, Severity::Error),
    record("program_changed", File, Severity::Error),
    record("program_failed", Operation, Severity::Error),
    record("program_missing", File, Severity::Error),
    record("program_not_executable", File, Severity::Error),
    record("result_missing", File, Severity::Error),
    record("result_type_differs", Operation, Severity::Error),
    record("run_folder", Progress, Severity::Info),
    record("step_condition_undecided", Operation, Severity::Error),
    record("step_ended", Progress, Severity::Info),
    record("step_rerun", Progress, Severity::Info),
    record("step_stopped", Operation, Severity::Error),
    record("step_system", Operation, Severity::Error),
    record("step_unsupported", Operation, Severity::Error),
    record("step_value_absent", Operation, Severity::Error),
    record("variable_unset", Operation, Severity::Error),
];

/// The code of each problem that the validator finds in the block `metadata` of a script
/// ([`crate::script`]), in code-point order. A session of r8 refuses the text by it, as a
/// syntax error.
pub const METADATA_CODES: &[&str] = &[
    "missing_field",
    "pattern_mismatch",
    "rule_violation",
    "type_mismatch",
    "unknown_field",
];

/// Every entry of the catalog: [`ENTRIES`], [`IO_ENTRIES`], [`LANG_ENTRIES`],
/// [`SHELL_ENTRIES`], then [`RUN_ENTRIES`].
pub fn entries() -> impl Iterator<Item = &'static Entry> {
    ENTRIES
        .iter()
        .chain(IO_ENTRIES)
        .chain(LANG_ENTRIES)
        .chain(SHELL_ENTRIES)
        .chain(RUN_ENTRIES)
}

/// The entries of the family of refusals of an argument of the wrong kind of
/// object ([`super::facts::WrongKind`]): one record for each [`Takes`], of the
/// kind of what the function takes.
pub fn refusals() -> Vec<(String, Kind)> {
    Takes::ALL.iter().map(|t| (t.code(), t.kind())).collect()
}

/// The entry of the record of the code `code`, an error.
pub fn record_entry(code: &str) -> Option<&'static Entry> {
    entries().find(|e| e.code == code && e.severity == Severity::Error)
}

/// The entry of the message of the key `key`: the code of an error, the code
/// of a warning after `warn_`, or the code of information after `info_`.
pub fn record_by_key(key: &str) -> Option<&'static Entry> {
    let (code, severity) = if let Some(c) = key.strip_prefix("warn_") {
        (c, Severity::Warning)
    } else if let Some(c) = key.strip_prefix("info_") {
        (c, Severity::Info)
    } else {
        (key, Severity::Error)
    };
    entries().find(|e| e.code == code && e.severity == severity)
}

/// The catalog's kind of the code `code` at the severity `severity`: its
/// entry's, or, for an error of the family of refusals of an argument of the
/// wrong kind of object, its [`Takes`]'s; `None` where the catalog holds no
/// message of that code and severity. Read by the check of each record in a
/// build with debug assertions (`Diagnostic::checked()`), and by the crate's
/// tests in every profile.
#[cfg(any(debug_assertions, test))]
pub(crate) fn kind_of(code: &str, severity: Severity) -> Option<Kind> {
    let entry = entries().find(|e| e.code == code && e.severity == severity);
    match entry {
        Some(e) => Some(e.kind),
        None if severity == Severity::Error => Takes::from_code(code).map(Takes::kind),
        None => None,
    }
}

/// The kind and the severity of the code `code`, of an entry or of the family
/// of refusals.
pub fn of_code(code: &str) -> Option<(Kind, Severity)> {
    if let Some(e) = entries().find(|e| e.code == code) {
        return Some((e.kind, e.severity));
    }
    refusals()
        .into_iter()
        .find(|(c, _)| c == code)
        .map(|(_, k)| (k, Severity::Error))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn is_code(c: &str) -> bool {
        let mut chars = c.chars();
        chars.next().is_some_and(|f| f.is_ascii_lowercase())
            && chars.all(|ch| ch.is_ascii_lowercase() || ch.is_ascii_digit() || ch == '_')
    }

    /// Every code is `[a-z][a-z0-9_]*` and names one message.
    #[test]
    fn each_code_is_a_name_of_one_message() {
        let mut seen = std::collections::HashSet::new();
        for e in entries() {
            assert!(is_code(e.code), "the code `{}`", e.code);
            assert!(
                seen.insert(e.code.to_string()),
                "the code `{}` repeats",
                e.code
            );
        }
        for (c, _) in refusals() {
            assert!(is_code(&c), "the code `{c}`");
            assert!(seen.insert(c.clone()), "the code `{c}` repeats");
        }
    }

    /// No code is another code with `_invalid` appended, so that each code
    /// names a condition of its own.
    #[test]
    fn no_code_is_another_code_marked_invalid() {
        let codes: std::collections::HashSet<String> = entries()
            .map(|e| e.code.to_string())
            .chain(refusals().into_iter().map(|(c, _)| c))
            .collect();
        for c in &codes {
            if let Some(base) = c.strip_suffix("_invalid") {
                assert!(!codes.contains(base), "`{base}` and `{c}`");
            }
        }
    }

    /// Each code of a rule's problems is `[a-z][a-z0-9_]*`, once, in
    /// code-point order, and each code of the parser's refusals is an entry of
    /// the catalog or of [`RULE_CODES`].
    #[test]
    fn the_codes_of_a_rules_problems_are_listed() {
        assert!(RULE_CODES.iter().all(|c| is_code(c)));
        assert!(RULE_CODES.windows(2).all(|w| w[0] < w[1]));
        for c in rtemis_r8_parser::ParseErrorKind::CODES {
            assert!(
                RULE_CODES.contains(c) || entries().any(|e| e.code == *c),
                "`{c}`"
            );
        }
    }

    /// The codes of the records of typed facts are entries of the catalog.
    #[test]
    fn the_codes_of_records_are_entries() {
        for (key, codes) in RECORD_KEYS {
            for c in *codes {
                assert!(entries().any(|e| e.code == *c), "`{c}` of `{key}`");
            }
        }
    }
}
