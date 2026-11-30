//! The catalog of R8's messages: each code with its kind and severity.
//!
//! A code is the stable key of a message, `[a-z][a-z0-9_]*`. The host's
//! dispatcher names a message by its key: the code of an error, and the code
//! of a warning after `warn_`. An entry of the form [`Form::Text`] is worded
//! by the dispatcher as text, which is the headline of its record
//! ([`super::Diagnostic::text`]); an entry of the form [`Form::Record`] is
//! worded from its typed facts ([`super::facts`]). The family of refusals of
//! an argument of the wrong kind has one code for each pair of
//! [`Takes`] and [`Object`] ([`refusals`]).
//!
//! Where the call sites of one message raise it as errors of different kinds,
//! each kind has its own code: the key for the kind of most sites, and the key
//! followed by `_` and the kind's name for each other, such as `check_flag` and
//! `check_flag_argument`. A compiled error carries the code that the compiled
//! code returned ([`COMPILED`]).
//!
//! spec: R8/class-system#declaring-types-in-r

use super::facts::{Takes, TypeTakes, refused_code};
use super::{Kind, Object, Severity};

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
    /// Error or warning.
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
    /// error, and `warn_` and the code of a warning.
    pub fn key(&self) -> String {
        match self.severity {
            Severity::Error => self.code.to_string(),
            Severity::Warning => format!("warn_{}", self.code),
        }
    }
}

use Kind::{
    Argument, CodecMissing, Compiled, Declaration, Dispatch, File, OtherDeclaration,
    OtherDeclarationDispatch, Panic, Result, Stale, Text, Type, Value,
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
    error("aggregate_r8_table_r8summarize_x_list", Value),
    error("arg_default_arg_and_its", Declaration),
    error("as_host_class", Declaration),
    error("as_rules_name_of_rule", Declaration),
    error("as_rules_name_of_rule_argument", Argument),
    error("as_rules_not_rule", Declaration),
    error("as_rules_not_rule_argument", Argument),
    error("as_rules_one_rule", Declaration),
    error("as_rules_one_rule_argument", Argument),
    error("as_rules_rule_named", Declaration),
    error("as_rules_rule_named_argument", Argument),
    error("as_rules_rule_or_list", Declaration),
    error("as_rules_rule_or_list_argument", Argument),
    error("build_trait", Declaration),
    error("build_trait_method_method_s3_method", Declaration),
    error("build_trait_method_method_trait_method", Declaration),
    error("build_trait_trait_has_named", Declaration),
    error("calc_argument", Declaration),
    error("calc_r_function", Declaration),
    error("calc_refused", Declaration),
    error("call_arguments_invalid", Argument),
    error("cbind_r8_table_r8set_x_list", Value),
    error("check_base_names", Declaration),
    error("check_calcs_columns_is_named", Argument),
    error("check_dispatch_dispatch_names_arguments", Declaration),
    error("check_dispatch_dispatches_on_at", Declaration),
    error("check_dispatch_dispatches_on_which", Declaration),
    error("check_dispatch_replacement_generic", Declaration),
    error("check_flag", Declaration),
    error("check_flag_argument", Argument),
    error("check_flag_type", Type),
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
    error("check_output_type_output_type_is", Text),
    error("check_path_file_is_one", Type),
    error("check_s4_class", Declaration),
    error("check_table", Argument),
    error("checked_against_nothing", Argument),
    error("checked_against_two_rules_of", Argument),
    error("classify_generic", Declaration),
    error("classify_generic_conversion_is_method", Declaration),
    error("classify_generic_implement_does_not", Declaration),
    error("classify_generic_implement_takes_generic", Declaration),
    error("classify_generic_nrow_and_ncol", Declaration),
    error("classify_generic_this_function_is", Declaration),
    error("codec_missing", CodecMissing),
    error("col_argument", Declaration),
    error("col_name", Declaration),
    error("column_facts_shape", Argument),
    error("compiled_error", Compiled),
    error("compiled_method_trait", Declaration),
    error("compiled_panic", Panic),
    error("condition_missing", Value),
    error("context_unknown", Value),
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
    error("determine_html_style_html_style_applies", Text),
    error("determine_html_style_html_style_is", Text),
    error("dispatch_ambiguous", Dispatch),
    error("dispatch_names", Declaration),
    error("dispatch_unknown_arguments", Declaration),
    error("dispatched_position_class", Declaration),
    error("dispatched_position_null", Declaration),
    error("document_parameters", Type),
    error("document_text_json_is_not", Type),
    error("document_text_json_is_text", Type),
    error("dyn_dyn_takes_trait", Declaration),
    error("dyn_generic_dispatch", Declaration),
    error("dyn_of_enum", Declaration),
    error("dyn_of_struct", Declaration),
    error("elementwise_error", Declaration),
    error("enum_value_required", Type),
    error("explain_other_function", Argument),
    error("field_replaced_twice", Value),
    error("field_set", Value),
    error("field_type_refused", Declaration),
    error("fields_by_name", Value),
    error("fields_plain_list", Value),
    error("fields_values_count", Value),
    error("fields_values_names", Value),
    error("foreign_refs", Declaration),
    error("foreign_refs_package", Declaration),
    error("from_impl_result", Result),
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
    error("guard", Value),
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
    error("index_no_variable", Value),
    error("index_rule_before_comma", Value),
    error("inherited_field_changed", Declaration),
    error("int64_text_is_decimal", Declaration),
    error("json_ir_text_is_one", Declaration),
    error("json_ir_text_of_json", Declaration),
    error("key_columns_by_names_each", Argument),
    error("load_packages_load_names_packages", Type),
    error("load_packages_package", Type),
    error("map_args_values", Argument),
    error("map_calc_args_are_constant", Argument),
    error("map_columns", Argument),
    error("map_function_r8map_maps_typed", Value),
    error("map_hook_option_r8_progress", Argument),
    error("map_item_failed", Value),
    error("map_items_calc_calc_maps_over", Value),
    error("map_items_columns_by", Argument),
    error("map_no_parameter", Argument),
    error("map_refused_input", Argument),
    error("map_signature", Argument),
    error("map_signature_args_is_named", Argument),
    error("map_signature_args_names", Argument),
    error("map_signature_args_of_r8map", Argument),
    error("map_signature_r8map_collects_results", Argument),
    error("map_signature_r8map_gives_each", Argument),
    error("map_typed_map_over_columns", Value),
    error("mapped_generic", Declaration),
    error("matrix_of_struct", Declaration),
    error("members_named_twice", Declaration),
    error("method_default", Declaration),
    error("method_formals", Declaration),
    error("method_name_reserved", Declaration),
    error("method_other_system", Declaration),
    error("method_return_type", Declaration),
    error("namespace_owned", Declaration),
    error("new_dgc_sparse_matrix_field", Value),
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
    error("not_a_variant", Value),
    error("not_an_item", Dispatch),
    error("not_ancestor", Type),
    error("not_by_name", Value),
    error("ops_r8_rule_makes_rule_two", Type),
    error("ops_r8_rule_not_operation_on", Type),
    error("ops_r8_rule_takes_rules_without", Type),
    error("ops_r8_value_compares_two_values", Dispatch),
    error("ops_r8_value_not_defined_for", Dispatch),
    error("other_abort_was", OtherDeclaration),
    error("other_abort_was_dispatch", OtherDeclarationDispatch),
    error("other_variant_variant_is_name", Type),
    error("package_declarations_disagree", Declaration),
    error("param_arg_alone", Declaration),
    error("param_arg_empty", Declaration),
    error("param_bare_name", Declaration),
    error("param_default_calls_arg", Declaration),
    error("param_default_is_type", Declaration),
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
    error("partial_cmp_result", Result),
    error("pending_fields", Value),
    error("r8_find_impl", Dispatch),
    error("r8_table_cells_of_table", Value),
    error("r8_table_x", Value),
    error("r8_table_x_i_j", Value),
    error("r8_table_x_type", Type),
    error("r8_trait", Dispatch),
    error("r8_value_reads_items_of", Value),
    error("r8bench_gc_is_true", Argument),
    error("r8bench_r8bench_measures_one", Argument),
    error("r8call_to_json_first_argument_without", Type),
    error("r8css_theme_is_r8", Text),
    error("r8document_rust_differs_from_declarations", Declaration),
    error("r8document_rust_package", Declaration),
    error("r8document_rust_r8document_rust_runs", Declaration),
    error("r8document_rust_shared_object", Declaration),
    error("r8equal_value_that_is", OtherDeclaration),
    error("r8equal_x_and_y", Type),
    error("r8explain_r8explain_call_of", Value),
    error("r8explain_r8explain_takes_call", Argument),
    error("r8from_json_declaration_is_registered", Type),
    error("r8layout_head_is_one", Text),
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
    error("r8rename_to_holds_names", Argument),
    error("r8set_by_groups_rows", Argument),
    error("r8set_column", Argument),
    error("r8set_two_entries_of", Argument),
    error("r8span_text_holds_line", Text),
    error("r8span_text_is_one", Text),
    error("r8theme_each_argument_of", Text),
    error("rbind_r8_table_rbind_of_table", Value),
    error("read_params_first_parameter_is", Declaration),
    error("read_params_parameter", Declaration),
    error("read_params_params_declares_at", Declaration),
    error("refuse_described", Declaration),
    error("refused_period", Value),
    error("refused_period_type", Type),
    error("refused_sentence", Argument),
    error("refused_sentence_value", Value),
    error("render_enum_variant", Declaration),
    error("render_type_field_type", Declaration),
    error("rendered_declarations_differ", Declaration),
    error("replacement_type", Result),
    error("report_invalid", Value),
    error("result_refused", Result),
    error("return_type_kind", Declaration),
    error("role_one_of", Text),
    error("rownames_both", Argument),
    error("rownames_exists", Argument),
    error("rownames_refused", Value),
    error("rownames_types", Argument),
    error("rule_expression_failed", Declaration),
    error("rule_refused", Declaration),
    error("rule_rule_s_first", Declaration),
    error("rust_body_rust_is_whole", Declaration),
    error("rust_body_unregistered", Dispatch),
    error("rust_functions_differ", Declaration),
    error("rust_rust_is_body", Declaration),
    error("s7_host_class_s7_type_is", Declaration),
    error("select_tuple_argument_of_call", Dispatch),
    error("sort_r8_table_r8sort_x_by", Value),
    error("stale_abort", Type),
    error("stale_abort_declaration", Declaration),
    error("stale_abort_dispatch", Dispatch),
    error("stale_abort_value", Value),
    error("storage_same", Declaration),
    error("struct_columns_of_takes_its", Declaration),
    error("subset_r8_table_r8filter_x_rule", Value),
    error("subtype_of_struct", Declaration),
    error("subtype_of_trait", Declaration),
    error("summary_table_summary", Argument),
    error("sync_math_option_r8_math", Argument),
    error("table_calc_call_failed", Value),
    error("table_calc_progress_hook", Value),
    error("table_columns_arg", Argument),
    error("table_columns_every_column_of", Value),
    error("table_columns_positions", Argument),
    error("table_of_struct", Declaration),
    error("table_style_style_of_table", Argument),
    error("tabular_columns_result", Result),
    error("threads_of_n_threads_is", Argument),
    error("trait_no_impl", Dispatch),
    error("trait_no_impl_for", Dispatch),
    error("trait_s3_formals", Declaration),
    error("trait_unregistered", Dispatch),
    error("transform_r8_table_r8set_x_list", Value),
    error("type_object_type_object_of", Type),
    error("type_ref", Declaration),
    error("type_table_every_field_of", Declaration),
    error("type_table_type_table_declares", Declaration),
    error("typed_call_takes_expression_calc", Declaration),
    error("typed_call_typed_function_which", Declaration),
    error("unknown_field", Value),
    error("update_refused", OtherDeclaration),
    error("update_refused_value", Value),
    error("val_value_not_constant_rule", Declaration),
    error("val_value_val_does_not", Declaration),
    error("val_value_val_takes_one", Declaration),
    error("variant_parts", Declaration),
    error("verbosity_of_verbosity_is_whole", Argument),
    warning("compiled_against", Declaration),
    warning("package_leaves_stale", Stale),
    record("clean_names_style", Argument, Severity::Error),
    record("preview_call", Argument, Severity::Error),
    record("value_problems", Value, Severity::Error),
    record("value_problems_argument", Argument, Severity::Error),
    record("value_problems_result", Result, Severity::Error),
    record("raven_one_list", Value, Severity::Error),
    record("raven_one_matrix", Value, Severity::Error),
    record("raven_one_table", Value, Severity::Error),
    record("raven_unnamed_column", Value, Severity::Error),
    record("unknown_column", Value, Severity::Error),
    record("declaration_leaves_stale", Stale, Severity::Warning),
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
    ("r8clean_names_style", &["clean_names_style"]),
    ("r8preview_call", &["preview_call"]),
    ("value_problems", &["value_problems"]),
    ("value_problems_argument", &["value_problems_argument"]),
    ("value_problems_result", &["value_problems_result"]),
    ("unknown_column", &["unknown_column"]),
    (
        "warn_declaration_leaves_stale",
        &["declaration_leaves_stale"],
    ),
];

/// The entries of the family of refusals of an argument of the wrong kind: one
/// for each [`Takes`] and [`Object`], of the kind of what the function takes;
/// a value where a type object is taken is a record ([`super::facts::ValueForType`]).
pub fn refusals() -> Vec<(String, Kind, Form)> {
    let mut out = Vec::new();
    for t in Takes::ALL {
        for o in Object::ALL {
            let form = if TypeTakes::of(t).is_some() && o == Object::Value {
                Form::Record
            } else {
                Form::Text
            };
            out.push((refused_code(t, o), t.kind(), form));
        }
    }
    out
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
        let refused = refusals()
            .iter()
            .filter(|(_, k, f)| *f == Form::Text && k.requires_pair())
            .count();
        assert_eq!(
            texts, UNMIGRATED_PAIRS,
            "the entries of text of argument and value errors"
        );
        assert_eq!(refused, UNMIGRATED_REFUSALS, "the refusals worded as text");
    }

    /// The number of entries of argument and value errors worded as text.
    const UNMIGRATED_PAIRS: usize = 110;
    /// The number of refusals of argument and type errors worded as text.
    const UNMIGRATED_REFUSALS: usize = 322;
}
