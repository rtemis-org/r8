use super::*;
use crate::ir::build::body::tests::{beside, both};
use crate::rules::DocumentSet;

/// [`docs_of`] a closed table type.
fn docs(n: usize, steps: &str) -> DocumentSet {
    docs_of(false, n, steps)
}

/// The declarations of `demo`: the table type `Trial` of `n` columns beside
/// `id`, `open` or closed, and the workflow `w` over `trial` of the steps
/// `steps`.
fn docs_of(open: bool, n: usize, steps: &str) -> DocumentSet {
    let columns: Vec<String> = (0..n)
        .map(|i| {
            format!(r#", {{"name": "c{i}", "type": {{"kind": "double"}}, "required": false}}"#)
        })
        .collect();
    let text = format!(
        r#"{{"$ir": 1, "namespace": "demo",
            "types": [{{"kind": "table", "name": "Trial", "version": 1, "open": {open}, "columns": [
                {{"name": "id", "type": {{"kind": "character"}}}}{}]}}],
            "workflows": [{{"name": "w", "params": [
                {{"name": "trial", "type": {{"kind": "named", "name": "demo::Trial"}}}}],
                "steps": [{steps}]}}]}}"#,
        columns.concat()
    );
    DocumentSet::from_json(&[&text], &both()).unwrap()
}

/// `R8::{verb}(x, columns = {names})`.
fn verb(verb: &str, x: &str, names: &str) -> String {
    format!(
        r#"{{"kind": "call", "callee": {{"kind": "generic", "name": "R8::{verb}"}}, "args": [
            {{"name": "x", "value": {{"kind": "source", "path": ["{x}"]}}}},
            {{"name": "columns", "value": {{"kind": "constant", "constant": {{"kind": "value",
                "type": {{"kind": "vec", "element": {{"kind": "character"}}}}, "value": {names}}}}}}}]}}"#
    )
}

fn step(name: &str, value: &str) -> String {
    format!(r#"{{"name": "{name}", "value": {value}}}"#)
}

/// `if (TRUE) then else otherwise`.
fn either(then: &str, otherwise: &str) -> String {
    format!(r#"{{"kind": "if", "condition": true, "then": {then}, "otherwise": {otherwise}}}"#)
}

fn earlier(name: &str) -> String {
    format!(r#"{{"kind": "earlier", "path": ["{name}"]}}"#)
}

/// `k` steps `s1` to `s{k}`, each of which selects the column of its number or
/// gives the step before it, so that the last has `k` values.
fn chain(k: usize) -> Vec<String> {
    let select = |i: usize| verb("select", "trial", &format!(r#"["c{i}"]"#));
    (1..=k)
        .map(|i| {
            let value = match i {
                1 => select(i),
                _ => either(&select(i), &earlier(&format!("s{}", i - 1))),
            };
            step(&format!("s{i}"), &value)
        })
        .collect()
}

/// A step holds the facts of up to [`MAX_SIDES`] values, and those of a step
/// with one more are unknown.
#[test]
fn a_step_with_too_many_values_is_unknown() {
    let set = docs(MAX_SIDES + 2, &chain(MAX_SIDES + 1).join(", "));
    let all = beside(set.clone());
    let facts = step_facts(&set.documents()[0].workflows[0], &all);
    assert_eq!(facts[MAX_SIDES - 1].1.sides.len(), MAX_SIDES);
    assert_eq!(facts[MAX_SIDES].1.sides, [Side::default()]);
    assert!(!facts[MAX_SIDES].1.sides[0].columns.is_known());
}

/// The values of a table type, and the steps that keep the columns of a table,
/// share one list.
#[test]
fn the_steps_share_the_columns_that_they_keep() {
    let filter = r#"{"kind": "call", "callee": {"kind": "function", "name": "R8::filter"}, "args": [
        {"name": "x", "value": {"kind": "source", "path": ["trial"]}},
        {"name": "rule", "value": {"kind": "constant", "constant": {"kind": "rule", "rule": {"invariant": true}}}}]}"#;
    let ask = r#"{"kind": "question", "type": {"kind": "named", "name": "demo::Trial"}}"#;
    let steps = [
        step("a", filter),
        step("b", ask),
        step("c", &either(&earlier("a"), &earlier("b"))),
    ];
    let set = docs(3, &steps.join(", "));
    let all = beside(set.clone());
    let facts = step_facts(&set.documents()[0].workflows[0], &all);
    let list = |i: usize| &facts[i].1.sides[0].columns.listed;
    assert!(Arc::ptr_eq(list(0), list(1)));
    assert!(Arc::ptr_eq(list(0), list(2)));
    assert_eq!(facts[2].1.sides.len(), 1);
    assert_eq!(list(0).items.len(), 4);
}

/// Each verb over tables states a rule of its result, and another function of
/// R8 and one of another namespace of the same name has the declared type.
#[test]
fn the_rule_of_a_result_is_that_of_r8s_own_verb() {
    use crate::registry::result_rule;
    let rule = |q: &str| result_rule(&QualifiedName::parse(q).unwrap());
    assert_eq!(rule("R8::filter"), ResultRule::OfX);
    assert_eq!(rule("R8::sort"), ResultRule::OfX);
    assert_eq!(rule("R8::select"), ResultRule::Selected);
    assert_eq!(rule("R8::drop"), ResultRule::Dropped);
    assert_eq!(rule("R8::map"), ResultRule::Mapped);
    assert_eq!(rule("R8::map_columns"), ResultRule::Mapped);
    assert_eq!(rule("R8::conform"), ResultRule::OfType);
    assert_eq!(rule("R8::update"), ResultRule::SameAsX);
    assert_eq!(rule("R8::set_types"), ResultRule::Declared);
    assert_eq!(rule("R8::read_table"), ResultRule::Read);
    assert_eq!(rule("R8::write_table"), ResultRule::Declared);
    assert_eq!(rule("R8::to_raven"), ResultRule::AsRaven);
    assert_eq!(rule("R8::join"), ResultRule::Declared);
    assert_eq!(rule("demo::filter"), ResultRule::Declared);
}

/// A selection that keeps the type of an open table lists the declared columns
/// in declared order and then the others in the order asked, also from a table
/// that a selection gave.
#[test]
fn a_selection_of_an_open_table_puts_the_declared_columns_first() {
    let steps = [
        step(
            "a",
            &verb("select", "trial", r#"["y", "c1", "x", "id", "c0"]"#),
        ),
        step("b", &verb("select", "a", r#"["x", "c1", "y", "id"]"#)),
        step("c", &verb("select", "b", r#"["x", "c1"]"#)),
    ];
    let set = docs_of(true, 3, &steps.join(", "));
    let all = beside(set.clone());
    let facts = step_facts(&set.documents()[0].workflows[0], &all);
    let names = |i: usize| -> Vec<String> {
        (facts[i].1.sides[0].columns.names())
            .map(String::from)
            .collect()
    };
    assert_eq!(names(0), ["id", "c0", "c1", "y", "x"]);
    assert_eq!(names(1), ["id", "c1", "x", "y"]);
    // Without the required `id`, a raven in the order asked.
    assert_eq!(names(2), ["x", "c1"]);
}
