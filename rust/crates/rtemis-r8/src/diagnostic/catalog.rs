//! The catalog of R8's messages: each code with its kind and severity.
//!
//! A code is the stable key of a message, `[a-z][a-z0-9_]*`. The host's
//! dispatcher names a message by its key: the code of an error, and the code
//! of a warning after `warn_`. An entry of the form [`Form::Text`] is worded
//! by the dispatcher as text, which is the headline of its record
//! ([`super::Diagnostic::text`]); an entry of the form [`Form::Record`] is
//! worded from its typed facts ([`super::facts`]). The family of refusals of
//! an argument of the wrong kind has one code for each pair of
//! [`Takes`] and [`super::Object`] ([`refusals`]).
//!
//! Where the call sites of one message raise it as errors of different kinds,
//! each kind has its own code: the key for the kind of most sites, and the key
//! followed by `_` and the kind's name for each other, such as `refused_period` and
//! `refused_period_type`. A compiled error carries the code that the compiled
//! code returned ([`COMPILED`]).
//!
//! spec: R8/class-system#declaring-types-in-r

use super::facts::Takes;
use super::{Kind, Severity};

/// How a message is worded.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Form {
    /// As text by the host's dispatcher, the text the headline.
    Text,
    /// As a record from typed facts.
    Record,
}

/// A message of the catalog.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Entry {
    /// The code.
    pub code: &'static str,
    /// What the message is about.
    pub kind: Kind,
    /// Error, warning, or information.
    pub severity: Severity,
    /// How the message is worded.
    pub form: Form,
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
    Argument, Called, CodecMissing, Compiled, Conversion, Cost, Declaration, Dispatch, File,
    Internal, Operation, OtherDeclaration, OtherDeclarationDispatch, Panic, Result, Rules, Setting,
    Stale, Type, Value,
};

const fn error(code: &'static str, kind: Kind) -> Entry {
    Entry {
        code,
        kind,
        severity: Severity::Error,
        form: Form::Text,
    }
}

const fn warning(code: &'static str, kind: Kind) -> Entry {
    Entry {
        code,
        kind,
        severity: Severity::Warning,
        form: Form::Text,
    }
}

const fn record(code: &'static str, kind: Kind, severity: Severity) -> Entry {
    Entry {
        code,
        kind,
        severity,
        form: Form::Record,
    }
}

/// The keys of a compiled error and of a panic of compiled code, whose code is
/// the one that the compiled code returned.
pub const COMPILED: [&str; 2] = ["compiled_error", "compiled_panic"];

/// The messages that the dispatcher names by key, in the order of their codes,
/// and the records of typed facts.
pub static ENTRIES: &[Entry] = &[
    error("aggregates_by", Declaration),
    error("aggregates_calc", Declaration),
    error("arg_default_arg_and_its", Declaration),
    error("as_host_class", Declaration),
    error("build_trait", Declaration),
    error("build_trait_method_method_s3_method", Declaration),
    error("build_trait_method_method_trait_method", Declaration),
    error("build_trait_trait_has_named", Declaration),
    error("by_calc", Declaration),
    error("calc_argument", Declaration),
    error("calc_refused", Declaration),
    error("calcs_calc", Declaration),
    error("calcs_empty", Declaration),
    error("calcs_none", Declaration),
    error("calcs_option", Declaration),
    error("calcs_splice", Declaration),
    error("calcs_stored", Declaration),
    error("check_base_names", Declaration),
    error("check_dispatch_dispatch_names_arguments", Declaration),
    error("check_dispatch_dispatches_on_at", Declaration),
    error("check_dispatch_dispatches_on_which", Declaration),
    error("check_dispatch_replacement_generic", Declaration),
    error("check_generic_trait_generics", Declaration),
    error("check_members", Declaration),
    error("check_members_every_member_of", Declaration),
    error(
        "check_method_formals_method_of_method_declares_with",
        Declaration,
    ),
    error(
        "check_method_formals_method_of_method_function",
        Declaration,
    ),
    error("check_s4_class", Declaration),
    error("classify_generic", Declaration),
    error("classify_generic_conversion_is_method", Declaration),
    error("classify_generic_implement_does_not", Declaration),
    error("classify_generic_implement_takes_generic", Declaration),
    error("classify_generic_nrow_and_ncol", Declaration),
    error("classify_generic_this_function_is", Declaration),
    error("codec_missing", CodecMissing),
    error("compiled_error", Compiled),
    error("compiled_method_trait", Declaration),
    error("compiled_panic", Panic),
    error("converter_method_class", Declaration),
    error("copied_parts", Declaration),
    error("declaration_failed", Declaration),
    error("declarations_cycle", Declaration),
    error("declarations_differ_exports", Declaration),
    error("declare_s3_method_method_of", Declaration),
    error("declares_untaken", Declaration),
    error("declaring_namespace_option_r8_namespace", Declaration),
    error("declaring_namespace_package", Declaration),
    error("default_mixes_kinds", Declaration),
    error("dispatch_ambiguous", Dispatch),
    error("dispatch_names", Declaration),
    error("dispatch_unknown_arguments", Declaration),
    error("dispatched_position_class", Declaration),
    error("dispatched_position_kind", Declaration),
    error("dispatched_position_null", Declaration),
    error("dispatched_position_type", Declaration),
    error("dyn_dyn_takes_trait", Declaration),
    error("dyn_generic_dispatch", Declaration),
    error("dyn_of_enum", Declaration),
    error("dyn_of_struct", Declaration),
    error("each_named", Declaration),
    error("elementwise_error", Declaration),
    error("foreign_refs", Declaration),
    error("foreign_refs_package", Declaration),
    error("from_reserved", Declaration),
    error("function_not_registered", Dispatch),
    error("function_undocumented", Dispatch),
    error("function_unregistered_not_registered_and", Dispatch),
    error("function_unregistered_not_registered_load", Dispatch),
    error("generic_function_name_generic", Declaration),
    error("generic_generic_s_name", Declaration),
    error("generic_no_method", Dispatch),
    error("generic_of_package", Declaration),
    error("generic_replacement_generic_takes", Declaration),
    error("generic_reserved_for_and", Declaration),
    error("generic_trait_unregistered", Declaration),
    error("host_class_class_is_class", Declaration),
    error("host_class_host_class_names", Declaration),
    error("host_class_implicit_class_belongs", Declaration),
    error("host_class_implicit_class_host", Declaration),
    error("host_class_package_is_package", Declaration),
    error("host_class_position_that_matches", Declaration),
    error("host_class_s4_class_names", Declaration),
    error("host_class_written_as_type", Declaration),
    error("host_method_exists", Declaration),
    error("host_methods", Declaration),
    error("impl_declare_impl_of", Declaration),
    error("impl_does_not_apply", Dispatch),
    error("impl_method_impl_method_gives", Declaration),
    error("impl_names_a_type", Declaration),
    error("impl_signatures_differ", Declaration),
    error("impl_target", Declaration),
    error("impl_targets", Declaration),
    error("impl_trait_unregistered", Declaration),
    error("impl_type_per_dispatch", Declaration),
    error("impl_types_count", Declaration),
    error("impl_unknown_methods", Declaration),
    error("implement_converter_s_method", Declaration),
    error("implement_method_of_this", Declaration),
    error("implement_type_is_r8", Declaration),
    error("implicit_classes", Declaration),
    error("inherited_field_changed", Declaration),
    error("int64_text_is_decimal", Declaration),
    error("json_ir_text_is_one", Declaration),
    error("json_ir_text_of_json", Declaration),
    error("mapped_generic", Declaration),
    error("matrix_of_struct", Declaration),
    error("members_named_twice", Declaration),
    error("method_default", Declaration),
    error("method_formals", Declaration),
    error("method_name_reserved", Declaration),
    error("method_other_system", Declaration),
    error("method_return_type", Declaration),
    error("method_verbosity", Declaration),
    error("namespace_owned", Declaration),
    error("new_enum_enum_has_named", Declaration),
    error("new_enum_type_name_is", Declaration),
    error("new_function_description_is_one", Declaration),
    error("new_function_function_s_name", Declaration),
    error("new_function_function_whose_body", Declaration),
    error("new_function_typed_is_mixed", Declaration),
    error("new_struct_defaults_of", Declaration),
    error("new_struct_extends_of", Declaration),
    error("new_struct_type_name_is", Declaration),
    error("new_table_type_first_argument_of", Declaration),
    error("new_table_type_type_name_is", Declaration),
    error("new_trait", Declaration),
    error("new_trait_trait_name_is", Declaration),
    error("next_in_chain_r8next_impl_continues", Dispatch),
    error("no_from_impl", Dispatch),
    error("no_next_impl", Dispatch),
    error("not_an_item", Dispatch),
    error("ops_r8_value_compares_two_values", Dispatch),
    error("ops_r8_value_not_defined_for", Dispatch),
    error("other_abort_was", OtherDeclaration),
    error("other_abort_was_dispatch", OtherDeclarationDispatch),
    error("package_declarations_disagree", Declaration),
    error("param_arg_alone", Declaration),
    error("param_arg_empty", Declaration),
    error("param_bare_name", Declaration),
    error("param_default_calls_arg", Declaration),
    error("param_default_is_type", Declaration),
    error("param_columns_of_name", Declaration),
    error("param_description", Declaration),
    error("param_failed", Declaration),
    error("param_name_argument", Declaration),
    error("param_name_not_parameter_s", Declaration),
    error("param_name_params_takes_as", Declaration),
    error("param_name_params_takes_parameter", Declaration),
    error("param_name_reserved_body_typed", Declaration),
    error("param_name_reserved_names_that", Declaration),
    error("param_name_takes_no_type", Declaration),
    error("param_positional", Declaration),
    error("param_trait_dyn", Declaration),
    error("param_type_declares", Declaration),
    error("param_type_kind", Declaration),
    error("params_form", Declaration),
    error("params_unnamed", Declaration),
    error("r8_trait", Dispatch),
    error("r8document_rust_differs_from_declarations", Declaration),
    error("r8document_rust_package", Declaration),
    error("r8document_rust_r8document_rust_runs", Declaration),
    error("r8document_rust_shared_object", Declaration),
    error("r8equal_value_that_is", OtherDeclaration),
    error("r8method_has_no_conversion", Dispatch),
    error("r8method_has_no_method", Dispatch),
    error("r8method_r8method_takes_generic", Dispatch),
    error("r8next_impl_from_impl_has", Dispatch),
    error("r8next_impl_r8next_impl_is", Dispatch),
    error("r8rd_roclet_r8rd_needs", Declaration),
    error("r8read_rds_damaged_its_content", File),
    error("r8read_rds_has_no_checksum", File),
    error("r8read_rds_not_file", File),
    error("r8register_r8register_is_called", Declaration),
    error("read_params_boundary_dots", Declaration),
    error("read_params_boundary_last", Declaration),
    error("read_params_boundary_twice", Declaration),
    error("read_params_first_parameter_is", Declaration),
    error("read_params_parameter", Declaration),
    error("read_params_params_declares_at", Declaration),
    error("refuse_described", Declaration),
    error("render_enum_variant", Declaration),
    error("render_type_field_type", Declaration),
    error("rendered_declarations_differ", Declaration),
    error("return_type_kind", Declaration),
    error("rule_expression_failed", Declaration),
    error("rule_refused", Declaration),
    error("rule_rule_s_first", Declaration),
    error("rust_body_rust_is_whole", Declaration),
    error("rust_body_unregistered", Dispatch),
    error("rust_functions_differ", Declaration),
    error("rust_rust_is_body", Declaration),
    error("s7_host_class_s7_type_is", Declaration),
    error("select_tuple_argument_of_call", Dispatch),
    error("stale_abort_declaration", Declaration),
    error("stale_abort_dispatch", Dispatch),
    error("storage_same", Declaration),
    error("struct_columns_of_takes_its", Declaration),
    error("subtype_of_struct", Declaration),
    error("subtype_of_trait", Declaration),
    error("summarize_dots_calc", Declaration),
    error("table_of_struct", Declaration),
    error("trait_no_impl_for", Dispatch),
    error("trait_s3_boundary", Declaration),
    error("trait_s3_formals", Declaration),
    error("trait_unregistered", Dispatch),
    error("type_ref", Declaration),
    error("type_table_every_field_of", Declaration),
    error("type_table_type_table_declares", Declaration),
    error("typed_call_takes_expression_calc", Declaration),
    error("typed_call_typed_function_which", Declaration),
    error("update_refused", OtherDeclaration),
    error("val_value_not_constant_rule", Declaration),
    error("val_value_val_does_not", Declaration),
    error("val_value_val_takes_one", Declaration),
    error("values_unnamed", Declaration),
    error("variant_parts", Declaration),
    warning("compiled_against", Declaration),
    warning("package_leaves_stale", Stale),
    record("path_empty", Argument, Severity::Error),
    record("value_problems_option", Value, Severity::Error),
    record("column_exists", Argument, Severity::Error),
    record("name_repeated", Argument, Severity::Error),
    record("column_null", Argument, Severity::Error),
    record("by_without_aggregate", Argument, Severity::Error),
    record("by_of_items", Argument, Severity::Error),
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
    record("value_without_identity", Type, Severity::Error),
    record("explain_call", Argument, Severity::Error),
    record("function_not_documented", Type, Severity::Error),
    record("call_arguments_unmatched", Argument, Severity::Error),
    record("rule_after_comma", Value, Severity::Error),
    record("cbind_of_table", Operation, Severity::Error),
    record("rbind_of_table", Operation, Severity::Error),
    record("transform_of_table", Operation, Severity::Error),
    record("aggregate_of_table", Operation, Severity::Error),
    record("sort_of_table", Operation, Severity::Error),
    record("subset_of_table", Operation, Severity::Error),
    record("cells_set_of_table", Operation, Severity::Error),
    record("column_added_by_write", Operation, Severity::Error),
    record("column_removed_by_write", Operation, Severity::Error),
    record("drop_of_table", Operation, Severity::Error),
    record("at_of_value", Operation, Severity::Error),
    record("attr_set_of_value", Operation, Severity::Error),
    record("operator_of_rule", Operation, Severity::Error),
    record("operator_of_civil", Operation, Severity::Error),
    record("bench_nested", Operation, Severity::Error),
    record("calc_call_failed", Called, Severity::Error),
    record("map_item_failed", Called, Severity::Error),
    record("progress_hook_failed", Called, Severity::Error),
    record("condition_missing", Value, Severity::Error),
    record("context_unknown", Value, Severity::Error),
    record("unknown_field", Value, Severity::Error),
    record("values_count", Value, Severity::Error),
    record("values_names", Value, Severity::Error),
    record("from_impl_result", Result, Severity::Error),
    record("index_reads_column", Value, Severity::Error),
    record("unknown_variant", Value, Severity::Error),
    record("pending_fields", Value, Severity::Error),
    record("partial_cmp_result", Result, Severity::Error),
    record("replacement_type", Result, Severity::Error),
    record("report_invalid", Value, Severity::Error),
    record("rownames_refused", Value, Severity::Error),
    record("column_without_name", Value, Severity::Error),
    record("tabular_columns_result", Result, Severity::Error),
    record("explain_ended", Called, Severity::Error),
    record("dry_run_call", Argument, Severity::Error),
    record("value_problems", Value, Severity::Error),
    record("value_problems_argument", Argument, Severity::Error),
    record("value_problems_result", Result, Severity::Error),
    record("value_problems_file", File, Severity::Error),
    record("raven_one_list", Value, Severity::Error),
    record("raven_one_matrix", Value, Severity::Error),
    record("raven_one_table", Value, Severity::Error),
    record("raven_unnamed_column", Value, Severity::Error),
    record("unknown_column", Value, Severity::Error),
    record("not_by_name", Argument, Severity::Error),
    record("index_na", Argument, Severity::Error),
    record("index_not_whole", Argument, Severity::Error),
    record("index_out_of_range", Argument, Severity::Error),
    record("index_mixed_signs", Argument, Severity::Error),
    record("index_length", Argument, Severity::Error),
    record("index_repeated", Argument, Severity::Error),
    record("expression_problems", Argument, Severity::Error),
    record("entry_problems", Argument, Severity::Error),
    record("selection_problems", Argument, Severity::Error),
    record("expression_no_value", Value, Severity::Error),
    record("bind_type", Value, Severity::Error),
    record("bind_columns", Value, Severity::Error),
    record("bind_column", Value, Severity::Error),
    record("bind_rules", Value, Severity::Error),
    record("row_limit", Value, Severity::Error),
    record("rename_count", Argument, Severity::Error),
    record("column_name_invalid", Argument, Severity::Error),
    record("descending_not_in_by", Argument, Severity::Error),
    record("facts_of_declared", Argument, Severity::Error),
    record("unit_blank", Argument, Severity::Error),
    record("description_blank", Argument, Severity::Error),
    record("source_name_blank", Argument, Severity::Error),
    record("column_of", Argument, Severity::Error),
    record("key_unread", Argument, Severity::Error),
    record("table_has_rules", Argument, Severity::Error),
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
    record("join_key_unread", Value, Severity::Error),
    record("join_table_unread", Value, Severity::Error),
    record("join_relationship", Value, Severity::Error),
    record("join_must_match", Value, Severity::Error),
    record("join_rows", Value, Severity::Error),
    record("object_altered", Value, Severity::Error),
    record("too_deep", Value, Severity::Error),
    record("internal", Internal, Severity::Error),
    record("no_method", Dispatch, Severity::Error),
    record("declaration_leaves_stale", Stale, Severity::Warning),
    record("calc_r_function", Declaration, Severity::Error),
    record("converted", Conversion, Severity::Info),
    record("converted_repeated", Conversion, Severity::Info),
    record("rules_dropped", Rules, Severity::Info),
    record("rules_dropped_repeated", Rules, Severity::Info),
    record("calls_in_host", Cost, Severity::Info),
    record("calls_in_host_repeated", Cost, Severity::Info),
    record("setting_value", Setting, Severity::Info),
    record("updated", OtherDeclaration, Severity::Info),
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
    ("cells_set_of_table", &["cells_set_of_table"]),
    ("column_added_by_write", &["column_added_by_write"]),
    ("column_removed_by_write", &["column_removed_by_write"]),
    ("drop_of_table", &["drop_of_table"]),
    ("at_of_value", &["at_of_value"]),
    ("attr_set_of_value", &["attr_set_of_value"]),
    ("operator_of_rule", &["operator_of_rule"]),
    ("operator_of_civil", &["operator_of_civil"]),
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
    ("index_reads_column", &["index_reads_column"]),
    ("unknown_variant", &["unknown_variant"]),
    ("pending_fields", &["pending_fields"]),
    ("partial_cmp_result", &["partial_cmp_result"]),
    ("replacement_type", &["replacement_type"]),
    ("report_invalid", &["report_invalid"]),
    ("rownames_refused", &["rownames_refused"]),
    ("column_without_name", &["column_without_name"]),
    ("tabular_columns_result", &["tabular_columns_result"]),
    ("explain_ended", &["explain_ended"]),
    ("r8dry_run_call", &["dry_run_call"]),
    ("value_problems", &["value_problems"]),
    ("value_problems_argument", &["value_problems_argument"]),
    ("value_problems_result", &["value_problems_result"]),
    ("value_problems_file", &["value_problems_file"]),
    ("unknown_column", &["unknown_column"]),
    ("not_by_name", &["not_by_name"]),
    ("expression_no_value", &["expression_no_value"]),
    ("internal_result", &["internal"]),
    (
        "warn_declaration_leaves_stale",
        &["declaration_leaves_stale"],
    ),
    ("calc_r_function", &["calc_r_function"]),
];

/// The entries of the family of refusals of an argument of the wrong kind of
/// object ([`super::facts::WrongKind`]): one record for each [`Takes`], of the
/// kind of what the function takes.
pub fn refusals() -> Vec<(String, Kind, Form)> {
    Takes::ALL
        .iter()
        .map(|t| (t.code(), t.kind(), Form::Record))
        .collect()
}

/// The entry of the record of the code `code`, an error.
pub fn record_entry(code: &str) -> Option<&'static Entry> {
    ENTRIES
        .iter()
        .find(|e| e.code == code && e.severity == Severity::Error && e.form == Form::Record)
}

/// The entry of the message that a host's dispatcher names by `key`, of the
/// form [`Form::Text`].
pub fn by_key(key: &str) -> Option<&'static Entry> {
    let (code, severity) = match key.strip_prefix("warn_") {
        Some(c) => (c, Severity::Warning),
        None => (key, Severity::Error),
    };
    ENTRIES
        .iter()
        .find(|e| e.code == code && e.severity == severity && e.form == Form::Text)
}

/// The kind and the severity of the code `code`, of an entry or of the family
/// of refusals.
pub fn of_code(code: &str) -> Option<(Kind, Severity)> {
    if let Some(e) = ENTRIES.iter().find(|e| e.code == code) {
        return Some((e.kind, e.severity));
    }
    refusals()
        .into_iter()
        .find(|(c, _, _)| c == code)
        .map(|(_, k, _)| (k, Severity::Error))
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
        for e in ENTRIES {
            assert!(is_code(e.code), "the code `{}`", e.code);
            assert!(
                seen.insert(e.code.to_string()),
                "the code `{}` repeats",
                e.code
            );
        }
        for (c, _, _) in refusals() {
            assert!(is_code(&c), "the code `{c}`");
            assert!(seen.insert(c.clone()), "the code `{c}` repeats");
        }
    }

    /// The codes of the records of typed facts are entries of the form
    /// [`Form::Record`].
    #[test]
    fn the_codes_of_records_are_entries() {
        for (key, codes) in RECORD_KEYS {
            assert!(
                by_key(key).is_none(),
                "`{key}` is a key of text and of a record"
            );
            for c in *codes {
                let e = ENTRIES.iter().find(|e| e.code == *c);
                assert!(
                    e.is_some_and(|e| e.form == Form::Record),
                    "`{c}` of `{key}`"
                );
            }
        }
    }

    /// The entries of an argument error or a value error that the dispatcher
    /// words as text, which a later step words as records with Expected and
    /// Received: a record of these kinds holds both lines by its facts
    /// ([`super::super::Refusal`]), and this count falls as messages become
    /// records.
    #[test]
    fn the_messages_of_arguments_and_values_worded_as_text() {
        let texts = ENTRIES
            .iter()
            .filter(|e| e.form == Form::Text && e.kind.requires_pair())
            .count();
        assert_eq!(
            texts, UNMIGRATED_PAIRS,
            "the entries of text of argument and value errors"
        );
    }

    /// The number of entries of argument and value errors worded as text.
    const UNMIGRATED_PAIRS: usize = 0;
}
