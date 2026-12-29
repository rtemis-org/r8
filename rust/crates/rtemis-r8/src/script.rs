//! The types of the block `metadata` at the start of a script of r8.
//!
//! `R8::ScriptMetadata` declares what a script says of itself, and `R8::DataSource` one
//! source of its data. A script's block is a record of the first type, whose fields are
//! constants, and every host validates it under [`declarations()`]:
//!
//! ```text
//! metadata {
//!   title: "Labs cleaning",
//!   date_started: "2026-12-12",
//!   data_sources: [{name: "Trial laboratory export", version: "3.1"}],
//!   custom: {protocol: "B-114"},
//! }
//! ```
//!
//! The name in each entry of `custom` is the script's own. The type holds `custom` as a
//! value of `type_semi_structured()`, and `rtemis_r8_lang` admits in it texts, numbers,
//! `true`, `false`, and lists of one kind of them.

use std::sync::LazyLock;

use crate::ir::{FieldDef, FieldType, IR_VERSION, IrDocument, StructDef, TypeDef, build};
use crate::name::{Name, QualifiedName};
use crate::rules::{ExprPlace, NoSession, parse};

/// The name of the type of a source of data.
const DATA_SOURCE: &str = "DataSource";

/// The name of the type of the block.
const SCRIPT_METADATA: &str = "ScriptMetadata";

/// The pattern of a text: a character that is no space, and no control character.
const TEXT: &str = r"^[^\p{Cc}]*[^\p{Cc}\s][^\p{Cc}]*$";

/// The ID of the rule that a script states `question` or `goal`, and not both.
pub const QUESTION_OR_GOAL: &str = "QUESTION_OR_GOAL";

/// The ID of the rule that `date_updated` is on or after `date_started`.
pub const DATES_IN_ORDER: &str = "DATES_IN_ORDER";

/// The declarations of `R8::ScriptMetadata` and `R8::DataSource`.
///
/// Every field of a script's metadata is optional. A text holds a character that is no
/// space, and no control character. A date is a value of `type_date()`, which a script
/// writes as the text `"2026-12-26"`.
pub fn declarations() -> &'static IrDocument {
    static DECLARATIONS: LazyLock<IrDocument> = LazyLock::new(|| IrDocument {
        ir_version: IR_VERSION,
        namespace: name("R8"),
        types: vec![data_source(), script_metadata()],
        traits: Vec::new(),
        impls: Vec::new(),
        functions: Vec::new(),
        workflows: Vec::new(),
    });
    &DECLARATIONS
}

/// The name `R8::ScriptMetadata`.
pub fn metadata_type() -> QualifiedName {
    qualified(SCRIPT_METADATA)
}

/// The fields of `ty`, a type of [`declarations()`], in their order; none for another
/// type.
pub fn fields(ty: &QualifiedName) -> &'static [FieldDef] {
    let types = declarations().types.iter();
    let mut structs = types.filter_map(|t| match t {
        TypeDef::Struct(def) if qualified(def.name.as_str()) == *ty => Some(&def.fields[..]),
        _ => None,
    });
    structs.next().unwrap_or_default()
}

fn data_source() -> TypeDef {
    let mut source_name = optional(
        "name",
        text(),
        "The name of the source, a string. Each source has one.",
    );
    source_name.ty = text();
    source_name.default = None;
    let fields = vec![
        source_name,
        optional(
            "version",
            text(),
            "The version of the data, such as \"3.1\".",
        ),
        optional(
            "identifier",
            text(),
            "The identifier of the source, such as a DOI or an address.",
        ),
        optional("citation", text(), "The citation of the source, a string."),
    ];
    structure(DATA_SOURCE, "A source of the data of a script.", fields, [])
}

fn script_metadata() -> TypeDef {
    let sources = build::vec(build::named_type(qualified(DATA_SOURCE)), None, None, false);
    let fields = vec![
        optional("title", text(), "The title of the script, a string."),
        optional(
            "question",
            text(),
            "The question that the script answers, a string. A block states a question or a goal.",
        ),
        optional(
            "goal",
            text(),
            "The goal of the script, a string. A block states a question or a goal.",
        ),
        optional(
            "date_started",
            FieldType::Date,
            "The date on which the work began, such as \"2026-12-26\".",
        ),
        optional(
            "date_updated",
            FieldType::Date,
            "The date of the last change, such as \"2026-12-26\".",
        ),
        optional(
            "data_sources",
            sources.expect("a list without limits"),
            "The sources of the data, such as [{name: \"Trial laboratory export\"}].",
        ),
        optional(
            "custom",
            FieldType::SemiStructured,
            "Entries under names of the script's own, such as {protocol: \"B-114\"}.",
        ),
    ];
    let rules = [
        (
            QUESTION_OR_GOAL,
            "is_missing(question) || is_missing(goal)",
            "A script states `question` or `goal`, and not both.",
        ),
        (
            DATES_IN_ORDER,
            "is_missing(date_started) || is_missing(date_updated) || date_updated >= date_started",
            "`date_updated` is on or after `date_started`.",
        ),
    ];
    let about = "What a script says of itself.";
    structure(SCRIPT_METADATA, about, fields, rules)
}

/// The struct `of` with `fields` and `rules`, each an ID, a rule text, and a description.
fn structure<const N: usize>(
    of: &str,
    description: &str,
    fields: Vec<FieldDef>,
    rules: [(&str, &str, &str); N],
) -> TypeDef {
    let rule = |(id, rule, about): (&str, &str, &str)| {
        let invariant = parse(rule, ExprPlace::Rule, &NoSession).expect("a rule of the dialect");
        build::rule(invariant, None, Some(about), Some(id)).expect("a rule with an ID")
    };
    TypeDef::Struct(StructDef {
        name: name(of),
        description: description.into(),
        version: 1,
        fields,
        extends: None,
        rules: rules.map(rule).into(),
        extensions: Default::default(),
    })
}

/// The field `field` of the type `ty`, which a value can leave out.
fn optional(field: &str, ty: FieldType, description: &str) -> FieldDef {
    let ty = FieldType::of_option(ty);
    FieldDef {
        name: name(field),
        default: Some(Box::new(ty.no_value())),
        ty,
        description: description.into(),
        sensitive: false,
        unit: None,
        resolve: None,
        inherited_from: None,
        extensions: None,
    }
}

fn text() -> FieldType {
    build::character(Some(TEXT), None).expect("a pattern of the dialect")
}

fn name(n: &str) -> Name {
    Name::new(n).expect("a name")
}

fn qualified(n: &str) -> QualifiedName {
    QualifiedName {
        namespace: name("R8"),
        name: name(n),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::{Literal, LiteralRef};
    use crate::validate::{RuleCache, validate_access};

    /// The codes of the problems of a block with `members`.
    fn codes(members: &[(&str, Literal)]) -> Vec<&'static str> {
        let members = members.iter().map(|(n, x)| (Box::from(*n), x.clone()));
        let block = Literal::Record(members.collect());
        let errors = validate_access(
            LiteralRef::new(&block),
            &metadata_type(),
            declarations(),
            &mut RuleCache::new(),
        );
        errors.iter().map(|e| e.code).collect()
    }

    #[test]
    fn the_declarations_are_valid() {
        for n in 0..declarations().types.len() {
            let errors = crate::ir::check_type(declarations(), n);
            assert!(errors.is_empty(), "{errors:?}");
        }
        assert_eq!(fields(&metadata_type()).len(), 7);
        assert!(fields(&qualified("Other")).is_empty());
    }

    #[test]
    fn a_block_states_one_purpose_and_dates_in_order() {
        let text = |s: &str| Literal::Character(s.into());
        assert!(codes(&[]).is_empty());
        assert!(codes(&[("goal", text("a"))]).is_empty());
        let both = [("question", text("a")), ("goal", text("b"))];
        assert_eq!(codes(&both), ["rule_violation"]);
        let dates = |a, b| {
            let of = |d| Literal::Date(d);
            codes(&[("date_started", of(a)), ("date_updated", of(b))])
        };
        assert!(dates(5, 5).is_empty());
        assert_eq!(dates(6, 5), ["rule_violation"]);
    }

    #[test]
    fn a_text_has_a_character_and_no_control_character() {
        for refused in ["", "  ", "a\nb", "\t"] {
            let title = Literal::Character(refused.into());
            assert_eq!(codes(&[("title", title)]), ["pattern_mismatch"]);
        }
        assert!(codes(&[("title", Literal::Character(" é ".into()))]).is_empty());
    }
}
