//! The types of what R8's functions give: the changes of a dry run, the record
//! of an error, the reports of a check and of a file, the columns of a table,
//! the settings, the styles of text, and the record of a workflow run, which
//! [`crate::value::workflow_run`] declares.

use std::collections::BTreeMap;

use super::Own;
use crate::diagnostic::{Kind, Object};
use crate::ir::build::{
    DoubleSpec, character, double, host_class, integer, logical, named_type, option, vec,
    with_missing,
};
use crate::ir::{ClassSystem, ColumnDef, FieldDef, FieldType, Literal, StructDef, TableDef};
use crate::metadata::ColumnKind;
use crate::name::Name;
use crate::report::LineKind;

/// Declares the types, each after those that it names.
pub(super) fn declare(own: &mut Own) {
    raven(own);
    report(own);
    file_report(own);
    columns(own);
    style(own);
    diagnostic(own);
    changes(own);
    settings(own);
    for def in crate::value::workflow_run::declarations() {
        own.put_type(def);
    }
}

fn text() -> FieldType {
    character(None, None).expect("a type")
}

/// A text of one of `values`.
fn one_of<S: Into<String>>(values: impl IntoIterator<Item = S>) -> FieldType {
    let values = values.into_iter().map(Into::into).collect();
    character(None, Some(values)).expect("a type")
}

/// An integer from `min`.
fn whole(min: f64) -> FieldType {
    integer(Some(min), None, None, false).expect("a type")
}

/// A number of rows or of cells.
fn count() -> FieldType {
    whole(0.0)
}

/// A finite number from `min`, up to `max` where it is given; `integers` for a whole
/// one.
fn number(min: f64, max: Option<f64>, integers: bool) -> FieldType {
    let spec = DoubleSpec {
        min: Some(min),
        max,
        exclusive_max: max.is_none().then_some(f64::INFINITY),
        integers,
        ..DoubleSpec::default()
    };
    double(spec).expect("a type")
}

/// `ty` with its missing value.
fn na(ty: FieldType) -> FieldType {
    with_missing(ty, true)
}

/// A value of `ty`, or none.
fn maybe(ty: FieldType) -> FieldType {
    option(ty).expect("a type")
}

/// Any number of texts.
fn texts() -> FieldType {
    many(text())
}

fn many(element: FieldType) -> FieldType {
    vec(element, None, None, false).expect("a type")
}

/// A list of the host.
fn host_list() -> FieldType {
    maybe(host_class("list", "", ClassSystem::Implicit))
}

/// R8's own type `name`.
fn of(name: &str) -> FieldType {
    named_type(super::own(name))
}

/// A field that every value gives.
fn field(name: &str, ty: FieldType) -> FieldDef {
    FieldDef::new(Name::new(name).expect("a name"), ty)
}

/// A field whose default is the missing value of its type `ty`.
fn missing(name: &str, ty: FieldType) -> FieldDef {
    FieldDef {
        default: Some(Box::new(Literal::Missing)),
        ..field(name, na(ty))
    }
}

/// A column that every value has.
fn column(name: &str, ty: FieldType) -> ColumnDef {
    ColumnDef::new(FieldDef::new(Name::column(name).expect("a name"), ty))
}

/// A column that a value may lack: the caller of a function that gives the
/// table can drop it and keep the type.
fn result(name: &str, ty: FieldType) -> ColumnDef {
    ColumnDef {
        required: false,
        ..column(name, ty)
    }
}

/// [`result`] with a description.
fn described(name: &str, ty: FieldType, description: &str) -> ColumnDef {
    let mut c = result(name, ty);
    c.field.description = description.into();
    c
}

/// A closed table type without rules.
fn table(name: &str, description: &str, columns: Vec<ColumnDef>) -> TableDef {
    TableDef {
        name: Name::new(name).expect("a name"),
        description: description.into(),
        version: 1,
        columns,
        open: false,
        rules: Vec::new(),
        extensions: BTreeMap::new(),
    }
}

/// A struct type without rules, whose fields are its own.
fn structure(name: &str, description: &str, fields: Vec<FieldDef>) -> StructDef {
    StructDef {
        name: Name::new(name).expect("a name"),
        description: description.into(),
        version: 1,
        fields,
        extends: None,
        rules: Vec::new(),
        extensions: BTreeMap::new(),
    }
}

/// The type of the tables without declared columns.
fn raven(own: &mut Own) {
    let mut raven = table(
        "Raven",
        "R8's data frame: each column has one type, which R8 checks.",
        Vec::new(),
    );
    raven.open = true;
    own.put_type(raven);
}

/// The report of a check of a table.
fn report(own: &mut Own) {
    own.put_type(table(
        "ReportRules",
        "The rules of a report, with the rows by what each is in them.",
        vec![
            result("rule", text()),
            result(LineKind::COLUMN, text()),
            result("requirement", text()),
            result("description", na(text())),
            result("checked", count()),
            result("failed", count()),
            result("missing", count()),
            result("errors", count()),
        ],
    ));
    own.put_type(table(
        "ReportProblems",
        "The problems of a report, by rule and row.",
        vec![
            result("rule", text()),
            result(LineKind::COLUMN, text()),
            result("row", na(whole(1.0))),
            result("columns", text()),
            result("found", text()),
            result("code", text()),
            result("message", text()),
        ],
    ));
    own.put_struct(structure(
        "Report",
        "What a check of a table found.",
        vec![
            missing("type", text()),
            field("rows", count()),
            field("rules", of("ReportRules")),
            field("problems", of("ReportProblems")),
        ],
    ));
}

/// The reports of a file: what R8 reports of its columns and rows, and what
/// does not read.
fn file_report(own: &mut Own) {
    own.put_type(table(
        "Unread",
        "The texts of a file that do not read; a missing text stands for the others of its column, or for all of them where they are withheld.",
        vec![
            column("column", text()),
            column("text", na(text())),
            column("cells", count()),
            column("first_row", whole(1.0)),
        ],
    ));
    own.put_type(table(
        "Recoded",
        "The texts of a file that read as given values.",
        vec![
            column("column", text()),
            column("text", text()),
            column("value", text()),
            column("cells", count()),
        ],
    ));
    let reasons = ["missing code", "missing by smart", "limit", "recoded"];
    own.put_type(table(
        "Replaced",
        "The texts that were read as missing cells or as other values: a missing value is a missing cell, and a missing text stands for those of its reason, which are withheld.",
        vec![
            column("column", text()),
            column("text", na(text())),
            column("value", na(text())),
            column("cells", count()),
            column("first_row", whole(1.0)),
            column("why", one_of(reasons)),
        ],
    ));
    let bases = [
        "declared",
        "inferred",
        "kept",
        "few cells",
        "text again",
        "identifiers",
        "few values",
    ];
    own.put_type(table(
        "ColumnProfiles",
        "The type of each column, the basis of the type, its cells that are not missing, its missing cells, the share of its cells that fit the type where samples decided it, and its distinct values that are not missing.",
        vec![
            column("column", text()),
            column("type", text()),
            column("type_basis", one_of(bases)),
            column("cells", count()),
            column("missing", count()),
            column("fits", na(number(0.0, Some(1.0), false))),
            column("distinct", count()),
        ],
    ));
    // The bounds that `Limits::new()` of `rtemis-r8-io` checks.
    own.put_struct(structure(
        "Limits",
        "The factors of the limits of a column of numbers: `<0.3` reads as 0.3 times `below`, from 0 to 1, and `>1000` as 1000 times `above`, finite and 1 or more, so that a limit reads as a value on its side.",
        vec![
            missing("below", number(0.0, Some(1.0), false)),
            missing("above", number(1.0, None, false)),
        ],
    ));
    own.put_type(table(
        "Lines",
        "The lines of a file that have another number of cells than the header.",
        vec![
            column("line", number(1.0, None, false)),
            column("cells", count()),
        ],
    ));
    own.put_child(
        structure(
            "FileReport",
            "What a check of a file found.",
            vec![
                field("file", text()),
                field("unread", of("Unread")),
                field("recoded", of("Recoded")),
                field("lines", of("Lines")),
                field("other_lines", number(0.0, None, false)),
                field("columns", of("ColumnProfiles")),
                field("replaced", of("Replaced")),
            ],
        ),
        "R8::Report",
    );
    own.put_struct(structure(
        "InferenceReport",
        "The types of a table decided by `r8infer()`: the named list of column types, the basis of each, the texts read as missing or as other values, the texts with a digit that do not read, and the texts that `\"smart\"` made missing, by column.",
        vec![
            field("rows", count()),
            field("types", host_list()),
            field("columns", of("ColumnProfiles")),
            field("replaced", of("Replaced")),
            field("unread", of("Unread")),
            field("missing_strings_in", host_list()),
        ],
    ));
}

/// The columns of a table, which `r8columns()` gives
/// ([`crate::table::columns`]).
fn columns(own: &mut Own) {
    own.put_type(table(
        "Columns",
        "The columns of a table, one row for each.",
        vec![
            described("name", text(), "The column's name."),
            described(
                "base_type",
                one_of(ColumnKind::BASE_TYPES),
                "The column's base type: its type without its constraints and without `allow_missing = TRUE`.",
            ),
            described("type", text(), "The text of the column's type."),
            described("unit", na(text()), "The column's unit."),
            described("description", na(text()), "The column's description."),
            described(
                "of",
                na(text()),
                "The column whose original texts the column holds.",
            ),
            described(
                "source_name",
                na(text()),
                "The column's name before a cleaning of names.",
            ),
            described(
                "sensitive",
                logical(),
                "Whether the column is sensitive, so that no print and no message shows its cells.",
            ),
            described(
                "unique",
                logical(),
                "Whether the column is unique, so that no two of its present cells are equal.",
            ),
            described(
                "declared",
                logical(),
                "Whether the table's type declares the column.",
            ),
        ],
    ));
}

fn style(own: &mut Own) {
    let color = character(Some("^#[0-9A-Fa-f]{6}$"), None).expect("a type");
    own.put_struct(structure(
        "Style",
        "The style of a role of R8's text: a color as a hex code, bold, and italic.",
        vec![
            missing("color", color),
            missing("bold", logical()),
            missing("italic", logical()),
        ],
    ));
}

/// The record of an error or a warning.
fn diagnostic(own: &mut Own) {
    // A size of an object, which passes R8's integers for a long vector.
    let size = || number(0.0, None, true);
    own.put_struct(structure(
        "DiagnosticReceived",
        "The object that a call received, as a record describes it: its kind, class, and sizes, a whole number each; its text; and the position of one element in its argument.",
        vec![
            field("kind", one_of(Object::ALL.map(Object::name))),
            missing("class", text()),
            missing("length", size()),
            missing("rows", size()),
            missing("columns", size()),
            missing("text", text()),
            missing("at", FieldType::Position),
        ],
    ));
    own.put_struct(structure(
        "DiagnosticSuggestion",
        "An action of a record: its call as the line of the host that wrote it, missing for an action in words, and its gloss.",
        vec![missing("call", text()), field("gloss", text())],
    ));
    own.put_struct(structure(
        "DiagnosticCause",
        "The error that caused an error of a function that R8 called.",
        vec![missing("code", text()), field("headline", text())],
    ));
    own.put_type(table(
        "DiagnosticProblems",
        "The problems of a value, by code, path, rule, and sentence.",
        vec![
            column("code", text()),
            column("path", text()),
            column("rule", na(text())),
            column("rule_index", na(count())),
            column("message", text()),
            column("suggestion", na(text())),
        ],
    ));
    own.put_struct(structure(
        "Diagnostic",
        "The record of an R8 error or warning, as its JSON form holds it.",
        vec![
            field("code", text()),
            field("kind", one_of(Kind::ALL.iter().map(|k| k.name()))),
            field("severity", one_of(["error", "warning"])),
            missing("function_name", text()),
            field("headline", text()),
            missing("detail", text()),
            missing("expected", text()),
            field("received", maybe(of("DiagnosticReceived"))),
            field("suggestions", many(of("DiagnosticSuggestion"))),
            field("cause", maybe(of("DiagnosticCause"))),
            field("problems", of("DiagnosticProblems")),
        ],
    ));
}

/// What a dry run gives.
fn changes(own: &mut Own) {
    let changes = [
        "kept", "renamed", "added", "replaced", "dropped", "retyped", "merged", "stacked", "names",
        "spread", "read",
    ];
    own.put_type(table(
        "ChangedColumns",
        "The columns of a table before and after a call.",
        vec![
            result("table", na(one_of(["x", "y"]))),
            result("column", na(text())),
            result("to", na(text())),
            result("change", one_of(changes)),
            result("type", na(text())),
            result("type_to", na(text())),
        ],
    ));
    own.put_type(table(
        "Selections",
        "The columns that each each() of a call considers, whether it selects each, and the argument of each() that leaves a column out, or \"key\".",
        vec![
            result("entry", na(whole(1.0))),
            result("each", text()),
            result("column", text()),
            result("selected", logical()),
            result("left_out", na(text())),
        ],
    ));
    own.put_type(table(
        "ChangedFacts",
        "The facts of columns that a call changes, each before and after.",
        vec![
            result("column", text()),
            result(
                "fact",
                one_of([
                    "unit",
                    "description",
                    "of",
                    "source_name",
                    "sensitive",
                    "unique",
                ]),
            ),
            result("from", na(text())),
            result("to", na(text())),
        ],
    ));
    own.put_type(table(
        "JoinKeys",
        "The keys of a join: each key of `x`, the key of `y` that it pairs with, and their types.",
        vec![
            result("x", text()),
            result("y", text()),
            result("type_x", text()),
            result("type_y", text()),
        ],
    ));
    own.put_type(table(
        "JoinRules",
        "The rules of the tables of a join, each with whether the result keeps it.",
        vec![
            result("table", one_of(["x", "y"])),
            result("position", whole(1.0)),
            result("id", na(text())),
            result("kept", logical()),
            described("id_to", na(text()), "The rule's ID in the result."),
            described(
                "equal_to",
                na(whole(1.0)),
                "The position of the rule of `x` as which the result holds a rule of `y`.",
            ),
        ],
    ));
    own.put_type(table(
        "KeptRules",
        "The rules of the table of a reshape, each with whether the result keeps it.",
        vec![
            result("position", whole(1.0)),
            result("id", na(text())),
            result("kept", logical()),
        ],
    ));
    own.put_struct(structure(
        "UnpivotChanges",
        "What an unpivot would give: the levels of its names column, and its rules.",
        vec![field("levels", texts()), field("rules", of("KeptRules"))],
    ));
    own.put_struct(structure(
        "PivotChanges",
        "What a pivot would give: the names of its new columns, its cells and those that no row gives, whether it took its id columns by default, and its rules.",
        vec![
            field("names", texts()),
            field("cells", number(0.0, None, false)),
            field("cells_absent", number(0.0, None, false)),
            field("by_default", logical()),
            field("rules", of("KeptRules")),
        ],
    ));
    own.put_struct(structure(
        "FilterChanges",
        "The rows that a filter would leave out because its condition is missing in them, and the columns that are missing there.",
        vec![field("rows_missing", count()), field("columns", texts())],
    ));
    join_changes(own);
    own.put_struct(structure(
        "Changes",
        "What a call of a table function would change.",
        vec![
            field("call", text()),
            field("rows", count()),
            missing("rows_after", count()),
            field("columns", of("ChangedColumns")),
            field("selections", maybe(of("Selections"))),
            field("facts", maybe(of("ChangedFacts"))),
            field("filter", maybe(of("FilterChanges"))),
            field("join", maybe(of("JoinChanges"))),
            field("unpivot", maybe(of("UnpivotChanges"))),
            field("pivot", maybe(of("PivotChanges"))),
        ],
    ));
}

/// What a join would give.
fn join_changes(own: &mut Own) {
    own.put_struct(structure(
        "OrderedJoinChanges",
        "The ordered match of an as-of or an overlap join: the ordered columns of `x` and of `y`, the match, its greatest distance, and the rows of each table that hold a missing ordered value.",
        vec![
            field("x", texts()),
            field("y", texts()),
            field("condition", text()),
            missing("max_distance", text()),
            field("x_missing", count()),
            field("y_missing", count()),
        ],
    ));
    let relationships = ["one_to_one", "many_to_one", "one_to_many", "many_to_many"];
    own.put_struct(structure(
        "JoinChanges",
        "What a join would give: its keys, its matches, its result's type, its rules, and the ordered match of an as-of or an overlap join.",
        vec![
            field("keys", of("JoinKeys")),
            field("by_default", logical()),
            field("rows_y", count()),
            field("x_unmatched", count()),
            field("x_several", count()),
            field("y_unmatched", count()),
            field("y_several", count()),
            field("relationship_found", one_of(relationships)),
            field("result_type", text()),
            field("rules", of("JoinRules")),
            field("ordered", maybe(of("OrderedJoinChanges"))),
        ],
    ));
}

fn settings(own: &mut Own) {
    own.put_type(table(
        "Settings",
        "R8's settings, one row for each.",
        vec![
            described("key", text(), "The setting's key."),
            described(
                "type",
                text(),
                "The notation of the declared type of its value.",
            ),
            described(
                "value",
                text(),
                "The value that a call takes when the table is made.",
            ),
            described("source", text(), "The source of the value."),
            described("rule", text(), "The sources, in the order R8 reads them."),
        ],
    ));
}
