//! The messages of the class statement by which Python declares a struct
//! (`class GBM(r8.Struct, namespace="demo")`): the annotation of a field, its type,
//! and the header of the class.

use super::{ReceivedClause, Requirement, messages};
use crate::diagnostic::call::type_text;
use crate::diagnostic::{Diagnostic, Kind, Severity, Suggestion, one_line};
use crate::ir::FieldType;
use crate::problem::Syntax;
use crate::rules::ParseFault;

messages! {
    /// The annotation of a field differs from the Python type as which its R8 type
    /// reads.
    FieldAnnotation = "field_annotation" {
        /// The field's name.
        name: String,
        /// The annotation as which the type reads.
        expected: String,
        /// The annotation given.
        given: String,
    }
    |m, s| {
        let (expected, given) = shown(&m.expected, &m.given);
        Requirement {
            subject: format!("The annotation of {}", s.name(&m.name)),
            ..Requirement::must_be(s, "", format!("`{expected}`"))
        }
        .with_clause(ReceivedClause::Words(format!("`{given}`")))
    };

    /// A field has a type and no annotation.
    FieldAnnotationMissing = "field_annotation_missing" {
        /// The field's name.
        name: String,
        /// The annotation as which the type reads.
        expected: String,
        /// The code of the type.
        code: String,
        /// The field is given by `r8.field()`, which states more than the type.
        of_field: bool,
    }
    |m, s| format!("The field {} must have an annotation.", s.name(&m.name)),
    suggests [{
        let value = match m.of_field {
            true => format!("r8.field({}, ...)", m.code),
            false => m.code.clone(),
        };
        format!("write `{}: {} = {value}`", m.name, shown(&m.expected, "").0)
    }];

    /// A field has an annotation, or a default, and no R8 type.
    FieldTypeMissing = "field_type_missing" {
        /// The field's name.
        name: String,
        /// The annotation given.
        given: String,
        /// The code of the value given in place of a type, where it is short.
        value: Option<String>,
    }
    |m, s| format!("The field {} must state its R8 type after `=`.", s.name(&m.name)),
    suggests [{
        let ty = type_of_annotation(&m.given);
        match (&m.value, ty) {
            (Some(v), Some(ty)) => format!("write `{}: {} = r8.field({ty}, default={v})`", m.name, m.given),
            (None, Some(ty)) => format!("write `{}: {} = {ty}`", m.name, m.given),
            (_, None) => format!("write a call such as `{}: int = r8.type_integer()`", m.name),
        }
    }];

    /// An annotation names something that is not defined.
    AnnotationUndefined = "annotation_undefined" {
        /// The field's name.
        name: String,
        /// The name that is not defined.
        undefined: String,
    }
    |m, s| format!(
        "The annotation of {} must name classes that are defined before the class statement, and `{}` is not defined.",
        s.name(&m.name), m.undefined
    ),
    suggests [format!("define or import `{}` before the class", m.undefined)];

    /// The class of a script or a notebook states no namespace.
    ClassNamespaceMissing = "class_namespace_missing" {
        /// The class's name.
        name: String,
    }
    |m, s| format!(
        "The class `{}` must state its namespace, because its module belongs to no package that gives one.",
        m.name
    ),
    suggests [format!("write `class {}(r8.Struct, namespace=\"demo\")`, with a name of your choice", m.name)];

    /// The rules of a class are of another kind.
    ClassRules = "class_rules" {
        /// The place of the element of a list that is no rule, from 0.
        element: Option<u64>,
    }
    |m, s| match m.element {
        None => Requirement::must_be(s, "rules", "a rule of `r8.rule()`, or a list of such rules"),
        Some(i) => Requirement {
            subject: s.name(&format!("rules[{i}]")),
            ..Requirement::must_be(s, "", "a rule of `r8.rule()`")
        },
    };
}

/// Two annotations as a message shows them: each class of R8 by its name, and by its
/// qualified name where the names of both are equal.
fn shown(expected: &str, given: &str) -> (String, String) {
    let short = |t: &str| {
        let mut out = String::new();
        let mut rest = t;
        while let Some(at) = rest.find("::") {
            let start = rest[..at]
                .rfind(|c: char| !(c.is_alphanumeric() || c == '_'))
                .map_or(0, |i| i + 1);
            out.push_str(&rest[..start]);
            rest = &rest[at + 2..];
        }
        out + rest
    };
    match (short(expected), short(given)) {
        (e, g) if e == g => (expected.to_string(), given.to_string()),
        shown => shown,
    }
}

/// The call of the type whose values read as the annotation `text`, for a
/// suggestion; `None` for another annotation.
fn type_of_annotation(text: &str) -> Option<&'static str> {
    Some(match text {
        "bool" => "r8.type_logical()",
        "int" => "r8.type_integer()",
        "float" => "r8.type_double()",
        "str" => "r8.type_character()",
        "bytes" => "r8.type_raw()",
        "datetime.date" => "r8.type_date()",
        "datetime.datetime" => "r8.type_posixct()",
        _ => return None,
    })
}

/// `(argument, text, fault, syntax) -> record`: the refusal of the rule text `text`,
/// given to `r8.rule()` as `argument`, under the code of its fault, with the text.
pub fn rule_text(argument: &str, text: &str, fault: &ParseFault, s: &dyn Syntax) -> Diagnostic {
    let mut d = Diagnostic::new(
        fault.code.to_string(),
        Kind::Declaration,
        Severity::Error,
        format!(
            "{} must be an expression of r8; {}.",
            s.name(argument),
            one_line(fault.fault.sentence(s))
        ),
    );
    d.detail = Some(format!("  in `{}`", one_line(text.to_string())));
    d
}

/// A part of the class statement that Python's binding does not build.
#[derive(Debug, Clone, Copy)]
pub enum Unbuilt<'a> {
    /// The field `name` of the type `ty`, a valid type whose values have no Python
    /// type yet.
    Field {
        /// The field's name.
        name: &'a str,
        /// Its type.
        ty: &'a FieldType,
    },
    /// The class `name`, a subclass of the declared struct `parent`.
    Subclass {
        /// The class's name.
        name: &'a str,
        /// The struct's name.
        parent: &'a str,
    },
    /// A value of the class `name`.
    Value {
        /// The class's name.
        name: &'a str,
    },
    /// The value `@name` in the text of a rule.
    Outside {
        /// The name.
        name: &'a str,
    },
}

/// `(part, syntax) -> record`: the refusal `python_unbuilt` of a part of the class
/// statement.
pub fn unbuilt(part: Unbuilt<'_>, s: &dyn Syntax) -> Diagnostic {
    let (text, instead) = match part {
        Unbuilt::Field { name, ty } => (
            format!(
                "The field {} is of the type `{}`, whose values Python does not build yet.",
                s.name(name),
                type_text(ty, s)
            ),
            Some("declare the struct in R, or leave the field out until then".to_string()),
        ),
        Unbuilt::Subclass { name, parent } => (
            format!(
                "The class `{name}` extends the struct `{parent}`, which Python does not build yet."
            ),
            Some(format!(
                "write `class {name}(r8.Struct)` with each of its fields"
            )),
        ),
        Unbuilt::Value { name } => (
            format!("Python does not build values of the class `{name}` yet."),
            Some("build the value in R until then".to_string()),
        ),
        Unbuilt::Outside { name } => (
            format!(
                "The rule reads `@{name}`, a value from outside the rule, which Python does not build yet."
            ),
            Some("write the value itself in the rule".to_string()),
        ),
    };
    let mut d = Diagnostic::new(
        "python_unbuilt".to_string(),
        Kind::Declaration,
        Severity::Error,
        text,
    );
    d.suggestions = instead.into_iter().map(Suggestion::from).collect();
    d
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::PythonSyntax;

    /// The classes of two namespaces are told apart where their names are equal.
    #[test]
    fn an_annotation_shows_the_namespace_where_the_names_are_equal() {
        let text = |expected: &str, given: &str| {
            let m = FieldAnnotation {
                name: "a".into(),
                expected: expected.into(),
                given: given.into(),
            };
            Diagnostic::message(&m, &PythonSyntax).headline
        };
        assert_eq!(
            text("r8.Vec[demo::A] | None", "r8.Vec[demo::B]"),
            "The annotation of `a` must be `r8.Vec[A] | None`, not `r8.Vec[B]`."
        );
        assert_eq!(
            text("demo::A", "other::A"),
            "The annotation of `a` must be `demo::A`, not `other::A`."
        );
    }
}
