//! The syntax of Python ([`PythonSyntax`]), and Python's words for the kinds of
//! value that its view reads (`python/src/view.rs`): the noun of each kind in
//! a Python object.

use super::kind::{ValueKind, dims_noun};
use super::{Lit, Neutral, Notation, Segment, Syntax, action, found_phrase};
use crate::diagnostic::call::{CallExpr, Writer, listed};
use crate::diagnostic::{Diagnostic, Kind, Severity, Suggestion};
use crate::duration::DurationUnit;
use crate::ir::{FieldType, Logic, Operator, TypeDef};
use crate::rules::spelling::Form;
use crate::rules::{Shown, TypeLookup};
use std::borrow::Cow;

/// The syntax of Python: a path as Python reads the value, `weights[1]`, with
/// positions from 0; `True`, `False`, `None`, and `missing`; and calls of the
/// module `r8`. An expression of a rule or of a calculation is r8's text, which
/// Python's code holds in a string, so [`Syntax::string`] and the other parts
/// of an expression are r8's, and [`Writer::string`] is Python's.
#[derive(Debug)]
pub struct PythonSyntax;

/// The functions of a table that Python has as methods of `r8.Table`: `x.filter(t"n > 1")`.
const METHODS: [&str; 18] = [
    "R8::deduplicate",
    "R8::drop",
    "R8::filter",
    "R8::join",
    "R8::join_asof",
    "R8::join_overlap",
    "R8::omit_missing",
    "R8::pairwise_cor",
    "R8::pivot",
    "R8::rename",
    "R8::rename_levels",
    "R8::require_nonmissing",
    "R8::select",
    "R8::set",
    "R8::set_levels",
    "R8::sort",
    "R8::summarize",
    "R8::unpivot",
];

/// `text -> literal`: `text` as a string literal of Python in double quotes. A
/// character that a shown text escapes ([`crate::text::is_escaped`]) is `\n`,
/// `\r`, `\t`, `\x1b`, or `\u202e`, and every other one is as it is.
fn python_string(text: &str) -> String {
    let mut out = String::with_capacity(text.len() + 2);
    out.push('"');
    for c in text.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            c if crate::text::is_escaped(c) => {
                let n = u32::from(c);
                out.push_str(&match n {
                    0..=0xff => format!("\\x{n:02x}"),
                    _ => format!("\\u{n:04x}"),
                });
            }
            c => out.push(c),
        }
    }
    out.push('"');
    out
}

impl Syntax for PythonSyntax {
    /// `limits.low`, `ps[1].n`, `m["site"]`, and `crp[3]`: the names joined by
    /// periods, and an element or an entry in brackets.
    fn path(&self, segments: &[Segment]) -> String {
        let mut code = String::new();
        for s in segments {
            match s {
                Segment::Field(n) | Segment::Column(n) => {
                    if !code.is_empty() {
                        code.push('.');
                    }
                    code.push_str(&crate::text::escape_controls(n));
                }
                Segment::Key(k, _) => code.push_str(&format!("[{}]", python_string(k))),
                Segment::Element(i, _) => code.push_str(&format!("[{}]", i + self.base())),
                Segment::Form(suffix) => code.push_str(&suffix.replace('/', ".")),
            }
        }
        format!("`{code}`")
    }
    fn lit(&self, x: &Lit) -> String {
        match x {
            Lit::Num(_) => Neutral.lit(x),
            Lit::Str(t) => python_string(t),
        }
    }
    fn shown(&self, x: &Shown) -> String {
        match x {
            Shown::Bool(b) => Writer::boolean(self, *b),
            Shown::Number(t) => match &**t {
                "NaN" => "nan",
                "Inf" => "inf",
                "-Inf" => "-inf",
                t => t,
            }
            .to_string(),
            Shown::String { text, cut } => {
                let q = python_string(text);
                match cut {
                    true => format!("{}...\"", &q[..q.len() - 1]),
                    false => q,
                }
            }
            Shown::Absent => "None".to_string(),
            Shown::Missing => Syntax::missing_value(self).to_string(),
            Shown::ColumnType(t) => crate::ir::notation::column_notation(&t.0, t.1, self),
            Shown::Zone(_) | Shown::Zones(_) | Shown::Unit(_) => found_phrase(x, self),
            _ => Neutral.shown(x),
        }
    }
    fn name(&self, n: &str) -> String {
        Neutral.name(n)
    }
    fn base(&self) -> u64 {
        0
    }
    fn call(&self, e: &CallExpr) -> String {
        Writer::write(self, &translated(e))
    }
    fn argument(&self, name: &str, value: &CallExpr) -> String {
        Writer::named(self, name, &Syntax::call(self, value))
    }
    fn call_line(&self, e: &CallExpr) -> String {
        Writer::write_line(self, &translated(e))
    }
    fn function(&self, qualified: &str) -> String {
        format!("{}()", Writer::function(self, qualified))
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
    /// r8's, the notation of the text of an expression.
    fn notation(&self) -> Notation {
        Notation::R8
    }
    /// The text of r8 writes an expression where R calls `calc()`; the module
    /// converts no table by `to_raven()`, reads no text file, declares no typed function, selects no columns by `each()`, and
    /// has no function of the settings, each of which is an argument of a call. A class
    /// declares each type, and is the type of its values.
    fn has(&self, qualified: &str) -> bool {
        !matches!(
            qualified,
            "R8::calc"
                | "R8::calcs"
                | "R8::distribution"
                | "R8::each"
                | "R8::new_function"
                | "R8::schema"
                | "R8::to_raven"
                | "R8::update"
                | "R8::read_table(recode_in)"
                | "R8::setting"
        )
    }
    /// The module converts no table by `to_raven()`, lists no rules, and its expressions read no value from outside.
    fn runs(&self, call: &CallExpr) -> bool {
        let each = |m: &[(String, CallExpr)]| m.iter().all(|(_, e)| self.runs(e));
        match call {
            CallExpr::Call {
                function: f,
                arguments: a,
            } => {
                let lacks = ["R8::to_raven", "R8::val", "R8::rules"];
                !lacks.contains(&&**f) && each(a)
            }
            CallExpr::Record { members, .. } => each(members),
            CallExpr::Vector(items) => items.iter().all(|e| self.runs(e)),
            _ => true,
        }
    }
    /// `t"sbp > {limit}"`, where a brace of r8's text is doubled.
    fn template(&self, literals: &[String], values: &[String]) -> Option<String> {
        let mut out = "t\"".to_string();
        for (i, text) in literals.iter().enumerate() {
            let text = python_string(&text.replace('{', "{{").replace('}', "}}"));
            out.push_str(&text[1..text.len() - 1]);
            if let Some(value) = values.get(i) {
                out.push_str(&format!("{{{value}}}"));
            }
        }
        Some(out + "\"")
    }
    fn vector_of(&self, items: &str) -> String {
        match items {
            "character" => "list of strings".to_string(),
            items => format!("list of {items}"),
        }
    }
    fn missing_value(&self) -> &'static str {
        "missing"
    }
    fn missing_code(&self) -> &'static str {
        "r8.missing"
    }
    fn logical_noun(&self) -> &'static str {
        "True or False"
    }
    fn host(&self) -> &'static str {
        "Python"
    }
    fn function_example(&self) -> Option<&'static str> {
        None
    }
    fn in_zone(&self, t: &str, zone: Option<&str>) -> Option<String> {
        let zone = match zone {
            Some(z) => format!("ZoneInfo({})", python_string(z)),
            None => self.unset_zone()?.to_string(),
        };
        Some(format!("{t}.astimezone({zone})"))
    }
    fn unset_zone(&self) -> Option<&'static str> {
        Some("timezone.utc")
    }
    fn action(&self, a: &action::HostAction) -> Option<String> {
        use action::HostAction as A;
        match a {
            A::VectorAsList { .. } => Some("list()".to_string()),
            A::IntegerAsDouble { .. } => Some("float()".to_string()),
            A::MapOverGroups
            | A::RemoveAttributes { .. }
            | A::ParquetReadExcept { .. }
            | A::FactorLabels
            | A::Unorder
            | A::Order
            | A::PlainDataFrame
            | A::FactorOfLevels { .. }
            | A::OneZone
            | A::RoundMicroseconds
            | A::IndexByNames { .. }
            | A::ColumnNamesAt { .. } => None,
        }
    }
}

/// The annotation of a field in Python.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Annotation {
    /// A class by its name: `int`, `datetime.date`, `None`, or, for a declared type,
    /// its qualified name.
    Class(String),
    /// `r8.Vec[T]` of one annotation, or of another number, which no type reads as.
    Vec(Vec<Annotation>),
    /// `A | B`, without an order.
    Union(Vec<Annotation>),
    /// A name that is not defined.
    Undefined(String),
}

impl Annotation {
    /// The first name within the annotation that is not defined.
    pub fn undefined(&self) -> Option<&str> {
        match self {
            Annotation::Class(_) => None,
            Annotation::Undefined(name) => Some(name),
            Annotation::Vec(parts) | Annotation::Union(parts) => {
                parts.iter().find_map(Annotation::undefined)
            }
        }
    }

    /// Whether the two annotations state one type: equal ones, whatever the order of
    /// the parts of a union.
    pub fn states(&self, other: &Annotation) -> bool {
        let each = |a: &[Annotation], b: &[Annotation]| {
            a.len() == b.len() && a.iter().zip(b).all(|(x, y)| x.states(y))
        };
        match (self, other) {
            (Annotation::Vec(a), Annotation::Vec(b)) => each(a, b),
            (Annotation::Union(a), Annotation::Union(b)) => {
                a.len() == b.len() && a.iter().all(|x| b.iter().any(|y| x.states(y)))
            }
            _ => self == other,
        }
    }
}

/// The annotation as Python writes it, `None` last in a union.
impl std::fmt::Display for Annotation {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let texts = |parts: &[Annotation]| parts.iter().map(ToString::to_string).collect();
        match self {
            Annotation::Class(name) | Annotation::Undefined(name) => f.write_str(name),
            Annotation::Vec(parts) => {
                let parts: Vec<String> = texts(parts);
                write!(f, "r8.Vec[{}]", parts.join(", "))
            }
            Annotation::Union(parts) => {
                let mut parts: Vec<String> = texts(parts);
                parts.sort_by_key(|t| t == "None");
                f.write_str(&parts.join(" | "))
            }
        }
    }
}

/// `name -> column_type`: the refusal of the column `name`, given as a list without items to
/// an open table whose class does not declare it.
pub fn untyped_column(name: &str) -> Diagnostic {
    let name = PythonSyntax.name(name);
    let headline =
        format!("{name} must be a column that states the type of its values, not an empty list.");
    let mut d = Diagnostic::new("column_type", Kind::Value, Severity::Error, headline);
    d.suggestions = vec![Suggestion::words(format!(
        "declare {name} in the class, or give an array with a dtype, such as `np.array([], dtype=float)`"
    ))];
    d
}

/// `(name, variant) -> name`: the class of the declared type `name` as code names it,
/// `GBM`, or `Kernel.Rbf` for a variant of an enum.
pub fn class_name(name: &dyn std::fmt::Display, variant: Option<&str>) -> String {
    match variant {
        Some(v) => format!("{name}.{v}"),
        None => name.to_string(),
    }
}

/// `type -> annotation`: the Python type as which a value of the field type `ty`
/// reads, as the annotation of its field states it: `int`, `r8.Vec[float]`,
/// `float | r8.Missing`, `demo::Interval | None`, or `demo::Kernel.Value` for an enum of `lookup`, the union of
/// the classes of its variants. A file reads as an `r8.File`, and a directory as an
/// `r8.Directory`. A factor reads as one object, `r8.Categorical`, or
/// `r8.Ordinal` where its levels have an order. `None` for a type whose values have no
/// Python type yet: a map, a matrix, an array, a table without a type name, a
/// semi-structured value, and a vector of factors.
pub fn annotation(ty: &FieldType, lookup: &dyn TypeLookup) -> Option<Annotation> {
    let name = match ty {
        FieldType::Logical => "bool",
        FieldType::Integer(_) | FieldType::Position => "int",
        FieldType::Double(_) => "float",
        FieldType::Character(_) => "str",
        FieldType::Raw => "bytes",
        FieldType::Date => "datetime.date",
        FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } | FieldType::CivilDatetime => {
            "datetime.datetime"
        }
        FieldType::Factor { ordered, .. } | FieldType::FactorOpen { ordered, .. } => {
            labels_class(*ordered)
        }
        FieldType::File { .. } => "r8.File",
        FieldType::Directory { .. } => "r8.Directory",
        FieldType::Vec { element, .. } if is_labels(element) => return None,
        FieldType::Vec { element, .. } => {
            return Some(Annotation::Vec(vec![annotation(element, lookup)?]));
        }
        // The codes of a factor hold its missing values.
        FieldType::AllowMissing { inner } if inner.is_factor() => return annotation(inner, lookup),
        // A single value that is missing reads as `r8.missing`, and an absent whole object
        // as `None`.
        FieldType::Option { inner } | FieldType::AllowMissing { inner } => {
            let other = match ty.is_missing_whole() {
                true => "r8.Missing",
                false => "None",
            };
            let other = Annotation::Class(other.to_string());
            // An optional value that can be missing is of one union of three parts.
            let mut parts = match annotation(inner, lookup)? {
                Annotation::Union(parts) => parts,
                one => vec![one],
            };
            parts.push(other);
            return Some(Annotation::Union(parts));
        }
        FieldType::Named { name } => {
            let value = match lookup.find(name) {
                Some(TypeDef::Enum(_)) => ".Value",
                _ => "",
            };
            return Some(Annotation::Class(format!("{name}{value}")));
        }
        _ => return None,
    };
    Some(Annotation::Class(name.to_string()))
}

/// `type -> annotation`: the annotation of a column whose cells are of the type `ty`: that
/// of the one object of a factor, and otherwise a `Vec` of the reading of a cell
/// ([`annotation()`]).
pub fn column_annotation(ty: &FieldType, lookup: &dyn TypeLookup) -> Option<Annotation> {
    let cell = annotation(ty, lookup)?;
    Some(match is_labels(ty) {
        true => cell,
        false => Annotation::Vec(vec![cell]),
    })
}

/// `ordered -> class`: the class of the values of a factor, as an annotation names it.
fn labels_class(ordered: bool) -> &'static str {
    if ordered {
        "r8.Ordinal"
    } else {
        "r8.Categorical"
    }
}

/// Whether `ty` is a factor, or an option of one.
fn is_labels(ty: &FieldType) -> bool {
    match ty {
        FieldType::Option { inner } | FieldType::AllowMissing { inner } => is_labels(inner),
        ty => ty.factor_parts().is_some(),
    }
}

/// `e` with each function that holds an expression in R's code in Python's form:
/// `val(x)` as `@x` of r8's text, `calc(e)` without a type as the template string of `e`,
/// the code within `rule()` as a template string, `calcs()` and `list()` of named entries
/// as a dictionary, and an argument that is a list of one string as the string. A
/// function of a table is a method of its first argument ([`METHODS`]).
fn translated(e: &CallExpr) -> CallExpr {
    let named = |items: &[(String, CallExpr)]| -> Vec<(String, CallExpr)> {
        let of = |(k, v): &(String, CallExpr)| (k.clone(), translated(v));
        items.iter().map(of).collect()
    };
    let text = |x: &CallExpr| match x {
        CallExpr::Source(t) => CallExpr::Source(crate::rules::text::as_code(t, &PythonSyntax)),
        x => translated(x),
    };
    match e {
        CallExpr::Call {
            function,
            arguments,
        } => match (&**function, &arguments[..]) {
            (f, [(k, x), rest @ ..]) if METHODS.contains(&f) && matches!(&**k, "x" | "") => {
                let argument = |(k, v): (String, CallExpr)| match (f, v) {
                    // `from` is a word of Python, so that `rename()` names no argument.
                    ("R8::rename", v) => (String::new(), v),
                    ("R8::rename_levels", v) if k != "column" => (String::new(), v),
                    ("R8::rename_levels" | "R8::set_levels", v) if k == "column" => {
                        (String::new(), v)
                    }
                    // A condition is r8's text.
                    (
                        "R8::filter",
                        CallExpr::Call {
                            function,
                            mut arguments,
                        },
                    ) if function == "R8::rule" && arguments.len() == 1 => {
                        (k, arguments.remove(0).1)
                    }
                    (_, v) => (k, v),
                };
                let rest = named(rest).into_iter().map(super::r8::argument);
                CallExpr::Call {
                    function: format!(
                        "{}.{}",
                        Syntax::call(&PythonSyntax, x),
                        Writer::function(&PythonSyntax, f)
                    ),
                    arguments: rest.map(argument).collect(),
                }
            }
            ("R8::val", [(_, CallExpr::Reference(n) | CallExpr::Variable(n))]) => {
                CallExpr::Source(format!("@{}", crate::rules::text::name(n, &PythonSyntax)))
            }
            ("R8::calc", [(k, x)]) if k.is_empty() => text(x),
            ("R8::rule", [(k, x), rest @ ..]) if k.is_empty() => CallExpr::Call {
                function: function.clone(),
                arguments: std::iter::once((k.clone(), text(x)))
                    .chain(named(rest))
                    .collect(),
            },
            ("R8::calcs" | "calcs" | "list", [_, ..])
                if arguments.iter().all(|(k, _)| !k.is_empty()) =>
            {
                CallExpr::Record {
                    members: named(arguments),
                    more: false,
                }
            }
            _ => CallExpr::Call {
                function: function.clone(),
                arguments: (named(arguments).into_iter())
                    .map(super::r8::argument)
                    .collect(),
            },
        },
        CallExpr::Vector(items) => CallExpr::Vector(items.iter().map(translated).collect()),
        CallExpr::Record { members, more } => CallExpr::Record {
            members: named(members),
            more: *more,
        },
        e => e.clone(),
    }
}

/// The calls of Python. The declaration of a method and that of a typed function
/// have no form in Python; they are written as [`Neutral`] writes them.
impl Writer for PythonSyntax {
    /// `r8.read`, `r8.type_double`, and `r8.optional`: a function of R8 by R's
    /// name of it without the prefix `r8`, as a member of the module `r8`; a method of a
    /// table, `filter`, and another function by its name.
    fn function(&self, qualified: &str) -> String {
        if METHODS.contains(&qualified) {
            return qualified["R8::".len()..].to_string();
        }
        // A method and its table, as [`translated()`] writes them.
        if let Some((_, method)) = qualified.rsplit_once('.')
            && METHODS.iter().any(|m| m["R8::".len()..] == *method)
        {
            return qualified.to_string();
        }
        // Each is a class, whose name R writes in lower case.
        if let Some(name) = qualified.strip_prefix("R8::")
            && super::r::FILE_VALUES.contains(&name)
        {
            return format!("r8.{name}");
        }
        let name = super::r::r_function(qualified);
        match qualified.starts_with("R8::") {
            true => format!("r8.{}", name.strip_prefix("r8").unwrap_or(&name)),
            false => name,
        }
    }
    fn symbol(&self, name: &str) -> String {
        Writer::symbol(&Neutral, name)
    }
    fn named(&self, name: &str, value: &str) -> String {
        format!("{}={value}", Writer::symbol(self, name))
    }
    fn string(&self, s: &str) -> String {
        python_string(s)
    }
    /// A `float` always with a fraction or an exponent, since `10` is an `int`.
    fn number(&self, x: f64) -> String {
        match x.is_finite() {
            true => Syntax::double(self, x),
            false if x.is_nan() => "float(\"nan\")".to_string(),
            false if x > 0.0 => "float(\"inf\")".to_string(),
            false => "float(\"-inf\")".to_string(),
        }
    }
    fn integer(&self, n: i64) -> String {
        n.to_string()
    }
    fn boolean(&self, b: bool) -> String {
        if b { "True" } else { "False" }.to_string()
    }
    fn nothing(&self) -> String {
        "None".to_string()
    }
    /// r8's text of the expression, in a string.
    fn expression(&self, e: &Logic) -> String {
        crate::rules::text::as_code(&crate::rules::text::text(e), self)
    }
    fn hole(&self, _what: &str) -> String {
        "...".to_string()
    }
    /// `timedelta(hours=1.5)`, of the module `datetime`.
    fn duration(&self, value: f64, unit: DurationUnit) -> String {
        let value = crate::emit::number_text(value);
        format!("timedelta({}={value})", unit.name())
    }
    fn array(&self, items: &[CallExpr], line: bool) -> String {
        let items = listed(items, line, |v| self.written(v, line));
        format!("[{}]", items.join(", "))
    }
    fn record(&self, members: &[(String, CallExpr)], more: bool, line: bool) -> String {
        let of = |(k, v): &(String, CallExpr)| {
            format!("{}: {}", python_string(k), self.written(v, line))
        };
        let mut items: Vec<String> = members.iter().map(of).collect();
        items.extend(more.then(|| self.elided()));
        format!("{{{}}}", items.join(", "))
    }
    fn splice(&self, function: &str, list: &str) -> String {
        match function {
            // It takes a list of tables.
            "r8.bind" => format!("{function}({list})"),
            _ => format!("{function}(*{list})"),
        }
    }
    fn member(&self, object: &str, name: &str) -> String {
        format!("{object}[{}]", python_string(name))
    }
    fn function_literal(&self, parameters: &[(String, Option<String>)], body: &str) -> String {
        let parameters: Vec<String> = parameters
            .iter()
            .map(|(p, d)| match d {
                Some(d) => self.named(p, d),
                None => Writer::symbol(self, p),
            })
            .collect();
        match parameters.is_empty() {
            true => format!("lambda: {body}"),
            false => format!("lambda {}: {body}", parameters.join(", ")),
        }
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

/// The noun of `kind` in a Python object, `None` for a kind that Python's view
/// does not read.
pub(super) fn form_noun(kind: ValueKind) -> Option<Cow<'static, str>> {
    Some(Cow::Borrowed(match kind {
        ValueKind::Logical => "a logical",
        ValueKind::Integer => "an integer",
        ValueKind::Double => "a number",
        ValueKind::Character => "a string",
        ValueKind::Date => "a date",
        ValueKind::Datetime { .. } => "a date-time with a zone",
        ValueKind::CivilDatetime { .. } => "a date-time without a zone",
        ValueKind::Raw => "bytes",
        ValueKind::Vec => "a sequence",
        ValueKind::Factor { ordered: None } => "a sequence of labels",
        ValueKind::Factor {
            ordered: Some(false),
        } => "an `r8.Categorical`, as `r8.Categorical(labels, levels=[...])` makes it",
        ValueKind::Factor {
            ordered: Some(true),
        } => "an `r8.Ordinal`, as `r8.Ordinal(labels, levels=[...])` makes it",
        ValueKind::Map { .. } => "a dictionary",
        ValueKind::DenseItems => "an array of the type's items",
        ValueKind::Cells => "a sequence of `bool`, `int`, `float`, `str`, `date`, or `datetime`",
        ValueKind::DenseDims(n) => return Some(dims_noun(n)),
        ValueKind::Position
        | ValueKind::Column(_)
        | ValueKind::ZoneAttribute
        | ValueKind::Atomic
        | ValueKind::SemiStructured
        | ValueKind::UnnamedList
        | ValueKind::NamedList
        | ValueKind::MapKey
        | ValueKind::Level
        | ValueKind::Dense
        | ValueKind::Sparse
        | ValueKind::Table
        | ValueKind::Record
        | ValueKind::Value
        | ValueKind::Extensions => return None,
    }))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::call::{
        call, expression, function_literal, hole, member, reference, source, splice, variable,
    };
    use crate::problem::{Held, action::HostAction};

    fn mean_crp() -> Logic {
        use crate::rules::{ExprPlace, NoSession, parse};
        parse("mean(crp)", ExprPlace::Rule, &NoSession).expect("a calculation")
    }

    #[test]
    fn a_factor_reads_as_one_object() {
        let docs = crate::rules::DocumentSet::default();
        let factor = |ordered| FieldType::FactorOpen { ordered };
        let option = |inner| FieldType::Option {
            inner: Box::new(inner),
        };
        let text = |a: Option<Annotation>| a.map(|a| a.to_string());
        let nominal = "r8.Categorical".to_string();
        assert_eq!(
            text(annotation(&factor(true), &docs)).as_deref(),
            Some("r8.Ordinal")
        );
        assert_eq!(
            text(annotation(&option(factor(false)), &docs)),
            Some(format!("{nominal} | None"))
        );
        assert_eq!(
            text(column_annotation(&factor(false), &docs)),
            Some(nominal)
        );
        assert_eq!(
            text(column_annotation(&FieldType::Date, &docs)).as_deref(),
            Some("r8.Vec[datetime.date]")
        );
        let vector = FieldType::Vec {
            element: Box::new(factor(false)),
            min_length: None,
            max_length: None,
            unique: false,
        };
        assert_eq!(annotation(&vector, &docs), None);
    }

    #[test]
    fn a_path_is_the_code_that_reads_the_place() {
        let column = || Segment::Column("crp".into());
        let field = |n: &str| Segment::Field(n.into());
        let element = |i| Segment::Element(i, Held::Unboxed);
        for (path, text) in [
            (vec![column()], "`crp`"),
            (vec![Segment::Column("mean crp".into())], "`mean crp`"),
            (vec![column(), element(3)], "`crp[3]`"),
            (vec![field("weights"), element(1)], "`weights[1]`"),
            (vec![field("limits"), field("low")], "`limits.low`"),
            (vec![field("ps"), element(1), field("n")], "`ps[1].n`"),
            (
                vec![field("m"), Segment::Key("a\"b".into(), None)],
                r#"`m["a\"b"]`"#,
            ),
            (
                vec![field("dose"), Segment::Form("/levels".into())],
                "`dose.levels`",
            ),
        ] {
            assert_eq!(PythonSyntax.path(&path), text);
        }
    }

    #[test]
    fn a_value_is_written_as_python_writes_it() {
        for (x, text) in [
            (Shown::Missing, "missing"),
            (Shown::Absent, "None"),
            (Shown::Bool(true), "True"),
            (Shown::Bool(false), "False"),
            (Shown::Position(3), "3"),
            (Shown::number(f64::NAN), "nan"),
            (Shown::number(f64::NEG_INFINITY), "-inf"),
            (Shown::string("a\u{1b}\u{202e}\n"), r#""a\x1b\u202e\n""#),
            (Shown::Length(3), "length 3"),
            (Shown::Sensitive, "<sensitive>"),
        ] {
            assert_eq!(PythonSyntax.shown(&x), text);
        }
        // An expression is r8's text, whose escapes are r8's.
        assert_eq!(Syntax::string(&PythonSyntax, "a\u{1b}"), r#""a\u{1b}""#);
    }

    #[test]
    fn a_call_of_a_fact_or_of_a_raven_does_not_run() {
        let x = ("x", variable("labs"));
        let set = |k| {
            call(
                "R8::set",
                &[x.clone(), (k, CallExpr::record([("a", 1.into())]))],
            )
        };
        assert!(PythonSyntax.runs(&set("values")));
        assert!(PythonSyntax.runs(&set("unit")));
        let raven = call("R8::to_raven", std::slice::from_ref(&x));
        assert!(!PythonSyntax.runs(&call("R8::drop", &[("x", raven)])));
    }

    #[test]
    fn a_function_is_a_member_of_the_module() {
        for (function, text) in [
            ("R8::filter", "filter()"),
            ("R8::bind", "r8.bind()"),
            ("R8::double", "r8.type_double()"),
            ("R8::option", "r8.optional()"),
            ("R8::field", "r8.field()"),
            ("R8::File", "r8.File()"),
            ("R8::Directory", "r8.Directory()"),
            ("stats::median", "median()"),
        ] {
            assert_eq!(Syntax::function(&PythonSyntax, function), text);
        }
    }

    #[test]
    fn a_call_is_python_s_code() {
        let x = || ("x", reference("labs"));
        let mean = || expression(&mean_crp());
        for (e, text) in [
            (
                call("R8::drop", &[x(), ("columns", CallExpr::from(vec!["a"]))]),
                r#"labs.drop(columns="a")"#,
            ),
            (
                call(
                    "R8::drop",
                    &[
                        ("x", call("R8::convert", &[x()])),
                        ("columns", "a::b".into()),
                    ],
                ),
                r#"r8.convert(labs).drop(columns="a::b")"#,
            ),
            (
                call(
                    "R8::rename",
                    &[x(), ("from", "a".into()), ("to", "b".into())],
                ),
                r#"labs.rename("a", "b")"#,
            ),
            (
                call(
                    "R8::filter",
                    &[x(), ("rule", call("R8::rule", &[("", mean())]))],
                ),
                r#"labs.filter(rule=t"mean(crp)")"#,
            ),
            (
                call(
                    "R8::set",
                    &[
                        x(),
                        ("unit", CallExpr::record([("mean crp", "mg/L".into())])),
                    ],
                ),
                r#"labs.set(unit={"mean crp": "mg/L"})"#,
            ),
            (
                call(
                    "f",
                    &[
                        ("", 10.0.into()),
                        ("", 10.into()),
                        ("", true.into()),
                        ("", CallExpr::Nothing),
                        ("", f64::INFINITY.into()),
                        ("", hole("type")),
                    ],
                ),
                r#"f(10.0, 10, True, None, float("inf"), ...)"#,
            ),
            (call("R8::val", &[("x", reference("cutoff"))]), "@cutoff"),
            (
                call(
                    "R8::summarize",
                    &[x(), ("aggregates", call("calcs", &[("m", mean())]))],
                ),
                r#"labs.summarize(aggregates={"m": t"mean(crp)"})"#,
            ),
            (
                call("R8::rule", &[("", source("crp > 1"))]),
                r#"r8.rule(t"crp > 1")"#,
            ),
            (
                call("list", &[("m", call("R8::calc", &[("", source("n()"))]))]),
                r#"{"m": t"n()"}"#,
            ),
            (
                CallExpr::Duration {
                    value: 1.5,
                    unit: DurationUnit::Hours,
                },
                "timedelta(hours=1.5)",
            ),
            (splice("R8::bind", variable("tables")), "r8.bind(tables)"),
            (member(variable("tys"), "site"), r#"tys["site"]"#),
            (
                function_literal(&[("x", None), ("n", Some(1.into()))], variable("x")),
                "lambda x, n=1: x",
            ),
            (crate::diagnostic::call::assign("y", variable("x")), "y = x"),
        ] {
            assert_eq!(PythonSyntax.call(&e), text);
        }
    }

    #[test]
    fn an_action_with_a_function_of_python_names_it() {
        let path = vec![Segment::Field("k".into())];
        assert_eq!(
            HostAction::IntegerAsDouble { path: path.clone() }.text(&PythonSyntax),
            "give `k` as a double, with `float()`"
        );
        assert_eq!(
            HostAction::VectorAsList { path }.text(&PythonSyntax),
            "give `k` as a list of its items, with `list()`"
        );
    }
}
