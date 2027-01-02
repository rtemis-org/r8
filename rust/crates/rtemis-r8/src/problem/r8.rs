//! The syntax of r8's text, for a host that reads and writes it, such as the
//! shell.

use super::{Lit, Neutral, Notation, Segment, Syntax, action, found_phrase};
use crate::diagnostic::call::{CallExpr, Writer, listed, short_name};
use crate::duration::DurationUnit;
use crate::ir::Operator;
use crate::rules::Shown;
use crate::rules::spelling::Form;

/// The syntax of r8's text: a column by its name, `missing` and `nothing`,
/// positions from 1, and calls, literals, and lists that r8's parser reads.
/// [`Neutral`] writes for logs, with JSON Pointers and JSON's literals.
#[derive(Debug)]
pub struct R8Syntax;

impl Syntax for R8Syntax {
    fn pipes_programs(&self) -> bool {
        true
    }
    fn shows_place(&self) -> bool {
        true
    }
    /// `limits.low`, `crp` at row 4, and `m["site"]`: the names joined by
    /// periods, and the last element of a column or of a vector in words.
    fn path(&self, segments: &[Segment]) -> String {
        let (names, last) = match segments {
            [names @ .., last @ Segment::Element(..)] if !names.is_empty() => (names, Some(last)),
            names => (names, None),
        };
        let mut code = String::new();
        for s in names {
            match s {
                Segment::Field(n) | Segment::Column(n) => {
                    if !code.is_empty() {
                        code.push('.');
                    }
                    code.push_str(&crate::text::escape_controls(n));
                }
                Segment::Key(k, _) => code.push_str(&format!("[{}]", Syntax::string(self, k))),
                Segment::Element(i, _) => code.push_str(&format!("[{}]", i + self.base())),
                Segment::Form(suffix) => code.push_str(&suffix.replace('/', ".")),
            }
        }
        let Some(Segment::Element(i, _)) = last else {
            return format!("`{code}`");
        };
        let part = match names.last() {
            Some(Segment::Column(_)) => "row",
            _ => "position",
        };
        format!("`{code}` at {part} {}", i + self.base())
    }
    fn lit(&self, x: &Lit) -> String {
        match x {
            Lit::Num(_) => Neutral.lit(x),
            Lit::Str(t) => Syntax::string(self, t),
        }
    }
    fn shown(&self, x: &Shown) -> String {
        match x {
            Shown::Position(p) => (p + self.base() as i64).to_string(),
            Shown::String { text, cut } => {
                let q = Syntax::string(self, text);
                match cut {
                    true => format!("{}...\"", &q[..q.len() - 1]),
                    false => q,
                }
            }
            Shown::Absent => "nothing".to_string(),
            Shown::Missing => "missing".to_string(),
            Shown::MissingName(p) => {
                format!("a list whose name {} is missing", p + self.base() as i64)
            }
            Shown::ColumnType(t) => crate::ir::notation::column_notation(&t.0, t.1, self),
            Shown::Values(x) => x.0.column_in(self).to_string(),
            Shown::Zone(_) | Shown::Zones(_) | Shown::Unit(_) => found_phrase(x, self),
            _ => Neutral.shown(x),
        }
    }
    fn name(&self, n: &str) -> String {
        Neutral.name(n)
    }
    fn base(&self) -> u64 {
        1
    }
    fn argument(&self, name: &str, value: &CallExpr) -> String {
        let value = match COLUMNS.contains(&name) {
            true => bare(value.clone()),
            false => value.clone(),
        };
        let name = Writer::symbol(self, name);
        format!("{name} = {}", Syntax::call(self, &value))
    }
    /// `cutoff: double`.
    fn parameter(&self, name: &str, ty: &crate::ir::FieldType) -> String {
        let ty = crate::ir::type_text::print(ty).unwrap_or_else(|| "...".to_string());
        format!("{}: {ty}", Writer::symbol(self, name))
    }
    fn call(&self, e: &CallExpr) -> String {
        Writer::write(self, &translated(e))
    }
    fn call_line(&self, e: &CallExpr) -> String {
        Writer::write_line(self, &translated(e))
    }
    fn function(&self, qualified: &str) -> String {
        format!("{}()", short_name(qualified))
    }
    fn integer(&self, i: i32) -> String {
        Syntax::integer(&Neutral, i)
    }
    fn double(&self, x: f64) -> String {
        Neutral.double(x)
    }
    fn string(&self, s: &str) -> String {
        Syntax::string(&Neutral, s)
    }
    fn is_identifier(&self, name: &str) -> bool {
        Neutral.is_identifier(name)
    }
    fn spelling(&self, op: Operator, form: Form) -> Option<&'static str> {
        Neutral.spelling(op, form)
    }
    fn notation(&self) -> Notation {
        Notation::R8
    }
    /// The text of r8 writes an expression where another host calls `calc()`,
    /// converts no table, and gives a text of a file no value but the missing one.
    fn has(&self, qualified: &str) -> bool {
        !matches!(
            qualified,
            "R8::calc"
                | "R8::calcs"
                | "R8::to_raven"
                | "R8::set_types"
                | "R8::read_table(recode_in)"
        )
    }
    fn logical_noun(&self) -> &'static str {
        "true or false"
    }
    fn has_type_text(&self) -> bool {
        true
    }
    fn vector_of(&self, items: &str) -> String {
        format!("array of {items}")
    }
    fn missing_value(&self) -> &'static str {
        "missing"
    }
    fn host(&self) -> &'static str {
        "r8"
    }
    fn function_example(&self) -> Option<&'static str> {
        None
    }
    fn action(&self, a: &action::HostAction) -> Option<String> {
        Neutral.action(a)
    }
}

/// `e` with each function that holds expressions in a host's own code in the
/// form of r8's text: `val(x)` as `@x`, `calc(e)` without a type as `e`, and
/// `calcs()` and `list()` of named entries as a record; and the call of a type as the type,
/// `R8::double()` as `double`.
fn translated(e: &CallExpr) -> CallExpr {
    let named = |items: &[(String, CallExpr)]| -> Vec<(String, CallExpr)> {
        let of = |(k, v): &(String, CallExpr)| (k.clone(), translated(v));
        items.iter().map(of).collect()
    };
    if let CallExpr::Call {
        function,
        arguments,
    } = e
        && let Some(ty) = type_of(function, arguments)
    {
        return ty;
    }
    match e {
        CallExpr::Call {
            function,
            arguments,
        } => match (&**function, &arguments[..]) {
            ("R8::val", [(_, CallExpr::Reference(n))]) => {
                CallExpr::Source(format!("@{}", Writer::symbol(&R8Syntax, n)))
            }
            ("R8::calc", [(k, x)]) if k.is_empty() => translated(x),
            ("R8::calcs" | "calcs" | "list", [_, ..])
                if arguments.iter().all(|(k, _)| !k.is_empty()) =>
            {
                CallExpr::Record {
                    members: named(arguments),
                    more: false,
                }
            }
            _ => {
                let of_r8 = function.starts_with("R8::");
                let written = |a| match argument(a) {
                    (name, value) if of_r8 && COLUMNS.contains(&&*name) => (name, bare(value)),
                    a => a,
                };
                CallExpr::Call {
                    function: function.clone(),
                    arguments: named(arguments).into_iter().map(written).collect(),
                }
            }
        },
        CallExpr::Vector(items) => CallExpr::Vector(items.iter().map(translated).collect()),
        CallExpr::Record { members, more } => CallExpr::Record {
            members: named(members),
            more: *more,
        },
        e => e.clone(),
    }
}

/// The type of a column in r8's text whose constructor `function` takes `arguments`;
/// `None` for another function.
fn type_of(function: &str, arguments: &[(String, CallExpr)]) -> Option<CallExpr> {
    let is_ordered = arguments.iter().any(|(k, _)| k == "ordered");
    let name = match function {
        "R8::logical" => "logical",
        "R8::integer" => "integer",
        "R8::double" => "double",
        "R8::character" => "string",
        "R8::date" => "date",
        "R8::factor" | "R8::factor_open" if is_ordered => "ordinal",
        "R8::factor" | "R8::factor_open" => "categorical",
        _ => return None,
    };
    let limits = arguments.iter().filter(|(k, _)| k != "ordered");
    let limits: Vec<_> = limits.cloned().collect();
    Some(match limits.is_empty() {
        true => CallExpr::Source(name.to_string()),
        false => CallExpr::Call {
            function: name.to_string(),
            arguments: limits,
        },
    })
}

/// The parameters of R8's functions on tables that take names of columns, which r8's text
/// writes bare: `by = site`. `from` of `rename()` takes strings.
const COLUMNS: [&str; 14] = [
    "asof",
    "asof_y",
    "by",
    "by_y",
    "column",
    "columns",
    "descending",
    "endpoints",
    "endpoints_y",
    "keep_text_in",
    "names_from",
    "point",
    "point_y",
    "values_from",
];

/// The names of columns `value` without their quotes.
fn bare(value: CallExpr) -> CallExpr {
    match value {
        CallExpr::Text(name) => CallExpr::Reference(name),
        CallExpr::Vector(items) => CallExpr::Vector(items.into_iter().map(bare).collect()),
        value => value,
    }
}

/// An argument of a call as r8's text writes it: a list of one string is the string,
/// which every parameter that takes a list takes as well.
pub(super) fn argument((name, value): (String, CallExpr)) -> (String, CallExpr) {
    match value {
        CallExpr::Vector(mut items) if matches!(items[..], [CallExpr::Text(_)]) => {
            (name, items.remove(0))
        }
        value => (name, value),
    }
}

/// The calls of r8's text. A hole, code left out, a spliced list, a member, a
/// duration, and a declaration have no form that r8's parser reads; they are
/// written as [`Neutral`] writes them.
impl Writer for R8Syntax {
    fn function(&self, qualified: &str) -> String {
        short_name(qualified).to_string()
    }
    /// A name, in backticks where it is no identifier or is a word of r8.
    fn symbol(&self, name: &str) -> String {
        crate::rules::text::name(name, self)
    }
    fn string(&self, s: &str) -> String {
        Syntax::string(self, s)
    }
    /// A double always with a fraction or an exponent, since `10` is an
    /// integer.
    fn number(&self, x: f64) -> String {
        Syntax::double(self, x)
    }
    fn integer(&self, n: i64) -> String {
        n.to_string()
    }
    fn boolean(&self, b: bool) -> String {
        b.to_string()
    }
    fn nothing(&self) -> String {
        "nothing".to_string()
    }
    fn hole(&self, what: &str) -> String {
        Neutral.hole(what)
    }
    fn duration(&self, value: f64, unit: DurationUnit) -> String {
        Neutral.duration(value, unit)
    }
    fn array(&self, items: &[CallExpr], line: bool) -> String {
        let items = listed(items, line, |v| self.written(v, line));
        format!("[{}]", items.join(", "))
    }
    fn record(&self, members: &[(String, CallExpr)], more: bool, line: bool) -> String {
        let of = |(k, v): &(String, CallExpr)| {
            format!("{}: {}", Writer::symbol(self, k), self.written(v, line))
        };
        let mut items: Vec<String> = members.iter().map(of).collect();
        items.extend(more.then(|| self.elided()));
        format!("{{{}}}", items.join(", "))
    }
    fn splice(&self, function: &str, list: &str) -> String {
        Neutral.splice(function, list)
    }
    fn member(&self, object: &str, name: &str) -> String {
        Neutral.member(object, name)
    }
    fn function_literal(&self, parameters: &[(String, Option<String>)], body: &str) -> String {
        Neutral.function_literal(parameters, body)
    }
    fn method(&self, generic: &str, types: &[String], function: &str) -> String {
        Neutral.method(generic, types, function)
    }
    fn assign(&self, name: &str, value: &str) -> String {
        format!("{} = {value}", Writer::symbol(self, name))
    }
    fn typed_function(
        &self,
        name: &str,
        parameters: &[(String, String, Option<String>)],
        body: &str,
        return_type: &str,
    ) -> String {
        Neutral.typed_function(name, parameters, body, return_type)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::call::{call, expression, reference};
    use crate::problem::Held;

    fn mean_crp() -> crate::ir::Logic {
        use crate::rules::{ExprPlace, NoSession, parse};
        parse("mean(crp)", ExprPlace::Rule, &NoSession).expect("a calculation")
    }

    #[test]
    fn a_path_names_a_column_a_field_and_a_place() {
        let column = || Segment::Column("crp".into());
        let field = |n: &str| Segment::Field(n.into());
        let element = |i| Segment::Element(i, Held::Unboxed);
        for (path, text) in [
            (vec![column()], "`crp`"),
            (vec![Segment::Column("mean crp".into())], "`mean crp`"),
            (vec![column(), element(3)], "`crp` at row 4"),
            (vec![field("limits"), field("low")], "`limits.low`"),
            (vec![field("w"), element(0)], "`w` at position 1"),
            (vec![field("ps"), element(1), field("n")], "`ps[2].n`"),
            (
                vec![field("m"), Segment::Key("site".into(), None)],
                "`m[\"site\"]`",
            ),
            (
                vec![field("dose"), Segment::Form("/levels".into())],
                "`dose.levels`",
            ),
        ] {
            assert_eq!(R8Syntax.path(&path), text);
        }
    }

    #[test]
    fn a_requirement_names_the_values_and_the_type_as_r8_writes_them() {
        use crate::ir::FieldType;
        use crate::problem::present_text;
        for (ty, text) in [
            (
                FieldType::Logical,
                "true or false in every row, as logical requires",
            ),
            (
                FieldType::Double(Default::default()),
                "a number in every row, as double requires",
            ),
        ] {
            assert_eq!(present_text(&ty, None, Some("row"), &R8Syntax), text);
        }
    }

    #[test]
    fn a_value_is_written_as_r8_s_text_writes_it() {
        for (x, text) in [
            (Shown::Missing, "missing"),
            (Shown::Absent, "nothing"),
            (Shown::number(10.0), "10"),
            (Shown::Position(3), "4"),
            (Shown::string("a\u{1}"), "\"a\\u{1}\""),
            (Shown::Bool(true), "true"),
            (Shown::Length(3), "length 3"),
            (Shown::Sensitive, "<sensitive>"),
        ] {
            assert_eq!(R8Syntax.shown(&x), text);
        }
        assert_eq!(Syntax::function(&R8Syntax, "R8::filter"), "filter()");
    }

    /// [`COLUMNS`] holds each parameter of a function on tables that names their columns.
    #[test]
    fn every_parameter_of_columns_is_written_bare() {
        use crate::ir::ParamDef;
        use crate::name::QualifiedName;
        use crate::rules::TypeLookup;
        let declarations = crate::registry::Registry::new().snapshot();
        let functions = [
            "deduplicate",
            "drop",
            "join",
            "join_asof",
            "join_overlap",
            "nan_to_missing",
            "omit_missing",
            "pairwise_cor",
            "pivot",
            "rename",
            "rename_levels",
            "require_nonmissing",
            "select",
            "set",
            "set_levels",
            "sort",
            "summarize",
            "unpivot",
        ];
        let names = functions.iter().flat_map(|f| {
            let q = QualifiedName::parse(&format!("R8::{f}")).expect("a name");
            let params = match declarations.function_of(&q) {
                Some(f) => &f.params,
                None => &declarations.trait_of(&q).expect("a generic").methods[0].params,
            };
            params.iter().filter_map(|p| match p {
                ParamDef::Full(p) if p.columns_of.is_some() && p.ty.is_some() => Some(&*p.name),
                _ => None,
            })
        });
        for name in names.filter(|n| *n != "from") {
            assert!(COLUMNS.contains(&name), "{name}");
        }
    }

    /// Each call reads back in r8's text: its lists, records, constants, and the
    /// forms of `val()`, `calc()`, `calcs()`, and `list()`.
    #[test]
    fn a_call_is_written_in_r8_s_text() {
        let x = || ("x", reference("labs"));
        let mean = || expression(&mean_crp());
        for (e, text) in [
            (
                call("R8::drop", &[x(), ("columns", CallExpr::from(vec!["a"]))]),
                "drop(labs, columns = a)",
            ),
            (
                call("R8::sort", &[x(), ("by", vec!["site", "mean crp"].into())]),
                "sort(labs, by = [site, `mean crp`])",
            ),
            (
                call("R8::rename", &[x(), ("from", "a".into())]),
                "rename(labs, from = \"a\")",
            ),
            (
                call(
                    "R8::set",
                    &[
                        x(),
                        ("unit", CallExpr::record([("mean crp", "mg/L".into())])),
                    ],
                ),
                "set(labs, unit = {`mean crp`: \"mg/L\"})",
            ),
            (
                call(
                    "R8::set",
                    &[("", 10.0.into()), ("", 10.into()), ("", CallExpr::Nothing)],
                ),
                "set(10.0, 10, nothing)",
            ),
            (call("R8::val", &[("x", reference("cutoff"))]), "@cutoff"),
            (
                call(
                    "R8::summarize",
                    &[x(), ("aggregates", call("calcs", &[("m", mean())]))],
                ),
                "summarize(labs, aggregates = {m: mean(crp)})",
            ),
            (
                CallExpr::record([("m", call("R8::calc", &[("", mean())]))]),
                "{m: mean(crp)}",
            ),
        ] {
            assert_eq!(R8Syntax.call(&e), text);
        }
        let typed = call(
            "R8::calc",
            &[("", mean()), ("type", call("R8::double", &[]))],
        );
        assert_eq!(R8Syntax.call(&typed), "calc(mean(crp), type = double)");
    }
}
