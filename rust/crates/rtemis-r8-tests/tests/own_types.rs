//! Each struct of the core that is a row or a value of one of R8's own types
//! has that type's members, and a field of these types has no default but its
//! missing value.

use rtemis_r8::diagnostic::{Cause, Diagnostic, ProblemRow, Received, Suggestion};
use rtemis_r8::ir::{Literal, TypeDef};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::registry::Registry;
use rtemis_r8::report::{Line, LineText, Problem, ProblemText};
use rtemis_r8::rules::{MissingRows, TypeLookup};
use rtemis_r8::table::changes::text::{
    Changes, ColumnChange, FactChange, JoinKey, JoinPart, OrderedPart, PivotPart, RuleKept,
    Selection, UnpivotPart,
};

/// `struct { field, field => "member", field => "" } -> members`: the names
/// under which a type holds the fields of a struct, `""` for a field that it
/// does not hold. A field that the list lacks does not compile.
macro_rules! members {
    ($s:ident { $($f:ident $(=> $member:literal)?),* $(,)? }) => {{
        let _every_field = |x: &$s| {
            let $s { $($f: _),* } = x;
        };
        let mut names: Vec<&str> = Vec::new();
        $(names.push([$($member,)? stringify!($f)][0]);)*
        names.retain(|n| !n.is_empty());
        names
    }};
}

/// `R8`'s own type `name`, which every registry holds.
fn declared(name: &str) -> TypeDef {
    let name = QualifiedName::parse(&format!("R8::{name}")).unwrap();
    let snapshot = Registry::new().snapshot();
    snapshot.find(&name).unwrap().clone()
}

/// `R8`'s own type `name` has the members `expected`, in any order.
fn holds(name: &str, expected: &[Vec<&str>]) {
    let declared = declared(name);
    let mut members: Vec<&str> = match &declared {
        TypeDef::Struct(s) => s.fields.iter().map(|f| f.name.as_str()).collect(),
        TypeDef::Table(t) => t.columns.iter().map(|c| c.field.name.as_str()).collect(),
        TypeDef::Enum(_) => panic!("{name}"),
    };
    let mut expected = expected.concat();
    members.sort_unstable();
    expected.sort_unstable();
    assert_eq!(members, expected, "{name}");
}

/// A host shows the default of a field in the signature of the constructor that
/// it makes, and R makes the constructors of these types from the fields alone,
/// whose formals hold no other default (`r8_own_types()`).
#[test]
fn a_field_of_an_own_struct_has_no_default_but_its_missing_value() {
    let snapshot = Registry::new().snapshot();
    let types = snapshot.documents().iter().flat_map(|d| &d.types);
    let mut fields = 0;
    for t in types {
        let TypeDef::Struct(s) = t else { continue };
        for f in &s.fields {
            fields += 1;
            let held = matches!(
                f.default.as_deref(),
                None | Some(Literal::Null | Literal::Missing)
            );
            assert!(held, "{}: {}", s.name, f.name);
        }
    }
    assert!(fields > 0);
}

#[test]
fn the_types_of_a_dry_run_have_the_members_of_the_core_s_structs() {
    let column =
        members!(ColumnChange { table, column, to, change, ty => "type", ty_to => "type_to" });
    holds("ChangedColumns", &[column]);
    let selection = members!(Selection {
        entry,
        each,
        column,
        selected,
        left_out
    });
    holds("Selections", &[selection]);
    let fact = members!(FactChange {
        column,
        fact,
        from,
        to
    });
    holds("ChangedFacts", &[fact]);
    let rule = members!(RuleKept {
        table,
        position,
        id,
        kept,
        id_to,
        equal_to
    });
    holds("JoinRules", &[rule]);
    // A reshape reads one table, whose rules keep their IDs.
    let rule = members!(RuleKept { table => "", position, id, kept, id_to => "", equal_to => "" });
    holds("KeptRules", &[rule]);
    let key = members!(JoinKey {
        x,
        y,
        type_x,
        type_y
    });
    holds("JoinKeys", &[key]);
    let join = members!(JoinPart {
        keys,
        by_default,
        rows_y,
        x_unmatched,
        x_several,
        y_unmatched,
        y_several,
        relationship_found,
        result_type,
        rules,
        ordered
    });
    holds("JoinChanges", &[join]);
    // The host fills the ordered columns, which the text of `condition` names.
    let ordered = members!(OrderedPart {
        condition,
        max_distance,
        x_missing,
        y_missing
    });
    holds("OrderedJoinChanges", &[ordered, vec!["x", "y"]]);
    holds("UnpivotChanges", &[members!(UnpivotPart { levels, rules })]);
    let pivot = members!(PivotPart {
        names,
        cells,
        cells_absent,
        by_default,
        rules
    });
    holds("PivotChanges", &[pivot]);
    let filter = members!(MissingRows {
        count => "rows_missing", columns, nan => "", calculated_nan => "",
    });
    holds("FilterChanges", &[filter]);
    let changes = members!(Changes {
        call,
        rows,
        rows_after,
        columns,
        selections,
        facts,
        filter,
        join,
        unpivot,
        pivot
    });
    holds("Changes", &[changes]);
}

#[test]
fn the_types_of_a_record_have_the_members_of_the_core_s_structs() {
    let diagnostic = members!(Diagnostic {
        code, kind, severity, function => "function_name", argument => "", headline, detail, expected, received,
        suggestions, problems, cause,
    });
    holds("Diagnostic", &[diagnostic]);
    let received = members!(Received { object => "kind", class, length, rows, columns, text, at });
    holds("DiagnosticReceived", &[received]);
    // `call` holds the host's line of a call and of a host's action.
    let suggestion = members!(Suggestion { call, action => "", gloss });
    holds("DiagnosticSuggestion", &[suggestion]);
    holds("DiagnosticCause", &[members!(Cause { code, headline })]);
    let problem = members!(ProblemRow {
        code, path, rule, rule_index, message, neutral_message => "", expected => "",
        place => "", suggestion, hint => "", diagnosis => "", hidden => "",
    });
    holds("DiagnosticProblems", &[problem]);
}

#[test]
fn the_types_of_a_report_have_the_members_of_the_core_s_structs() {
    let text = members!(LineText {
        rule,
        kind,
        requirement,
        description
    });
    let line = members!(Line { of => "", checked, failed, missing, errors, problems => "" });
    holds("ReportRules", &[text, line]);
    let text = members!(ProblemText {
        rule,
        kind,
        columns,
        found,
        code,
        message
    });
    let problem = members!(Problem { row, columns => "", kind => "" });
    holds("ReportProblems", &[text, problem]);
}

#[test]
fn the_type_of_a_table_s_columns_has_the_names_that_the_core_states() {
    let names = rtemis_r8::table::columns::COLUMN_NAMES;
    let TypeDef::Table(t) = declared("Columns") else {
        panic!("a table type")
    };
    let held: Vec<&str> = t.columns.iter().map(|c| c.field.name.as_str()).collect();
    assert_eq!(held, names);
    assert!(t.columns.iter().all(|c| !c.required));
}
