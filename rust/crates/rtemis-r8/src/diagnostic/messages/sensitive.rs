//! The messages of a read of a `sensitive` field or column, and what decides them. A
//! sensitive field is read by `R8::expose()` alone, and the cells of a sensitive column
//! by no call. A JSON document, which is plain text, holds neither, unless the call states
//! that it takes the content of the fields.

use super::messages;
use crate::diagnostic::call::{CallExpr, call, logical, variable};
use crate::diagnostic::relations::Relation;
use crate::diagnostic::{Diagnostic, Object, Received};
use crate::emit::Sensitive;
use crate::ir::FieldDef;
use crate::problem::{Segment, Syntax, and_list, listed_names};

messages! {
    /// A sensitive field is read as every other field is.
    FieldSensitive = "field_sensitive" {
        /// The type of the value, by its qualified name, and its variant after `@`.
        type_name: String,
        /// The field's name.
        name: String,
    }
    |m, s| format!(
        "The field {} of `{}` is sensitive, and must be read by `{}`.",
        s.name(&m.name), m.type_name, s.function("R8::expose")
    ),
    suggests [{
        let name = CallExpr::Text(m.name.clone());
        format!("write `{}`", s.call(&call("R8::expose", &[("", variable("x")), ("", name)])))
    }];

    /// `R8::expose()` is given the name of a field that is not sensitive.
    FieldNotSensitive = "field_not_sensitive" {
        /// The type of the value, by its qualified name, and its variant after `@`.
        type_name: String,
        /// The field's name.
        name: String,
    }
    |m, s| format!(
        "{} must be the name of a sensitive field, and {} of `{}` is not sensitive.",
        s.name("name"), s.name(&m.name), m.type_name
    ),
    suggests [{
        let read = [Segment::Field("x".into()), Segment::Field(m.name.as_str().into())];
        format!("write {}", s.path(&read))
    }];

    /// The cells of a sensitive column are read.
    ColumnSensitive = "column_sensitive" {
        /// The column's name.
        name: String,
    }
    |m, s| format!("The column {} is sensitive, and its cells are withheld.", s.name(&m.name)),
    suggests [format!(
        "declare the column without `{}` where code and prints may show its cells",
        s.argument("sensitive", &logical(true))
    )];

    /// `R8::to_json()` is given a value that holds a sensitive field, at any depth.
    JsonFieldSensitive = "json_field_sensitive" {
        /// The type of the value, by its qualified name, and its variant after `@`.
        type_name: String,
        /// The field's name.
        name: String,
    }
    |m, s| format!(
        "`x` must have no sensitive field to be written as JSON, which is plain text, and {} \
         of `{}` is sensitive.",
        s.name(&m.name), m.type_name
    ),
    suggests [{
        let sensitive = ("sensitive", CallExpr::Text("write".to_string()));
        format!(
            "write `{}` to put the content of its sensitive fields into the JSON",
            s.call(&call("R8::to_json", &[("", variable("x")), sensitive]))
        )
    }];

    /// `R8::to_json()` is given a table that has a sensitive column, or a value that holds
    /// one.
    JsonColumnsSensitive = "json_columns_sensitive" {
        /// The names of the columns.
        columns: Vec<String>,
    }
    |m, s| format!(
        "`x` must have no sensitive column to be written as JSON, which is plain text, and {} {} \
         sensitive.",
        and_list(&listed_names(&m.columns, s)),
        if m.columns.len() == 1 { "is" } else { "are" }
    ),
    suggests [{
        let file = CallExpr::Text("x.r8d".to_string());
        format!(
            "write `{}` to save the cells and their mark in a `.r8d` file",
            s.call(&call("R8::write", &[("", variable("x")), ("", file)]))
        )
    }];
}

/// `(content, syntax) -> refusal`: why a value with the sensitive content `x` is not
/// written as JSON.
pub fn json_refusal(x: &Sensitive, s: &dyn Syntax) -> Diagnostic {
    match &x.field {
        Some((type_name, name)) if x.columns.is_empty() => {
            let (type_name, name) = (type_name.clone(), name.clone());
            Diagnostic::message(&JsonFieldSensitive { type_name, name }, s)
        }
        _ => {
            let columns = x.columns.clone();
            Diagnostic::message(&JsonColumnsSensitive { columns }, s)
        }
    }
}

/// `(type, field, syntax) -> refusal`: why a read of the field `field` of a value of
/// `type_name` other than by `R8::expose()` is refused; `None` for a field that is not
/// sensitive.
pub fn read_refusal(type_name: &str, field: &FieldDef, s: &dyn Syntax) -> Option<Diagnostic> {
    let m = FieldSensitive {
        type_name: type_name.to_string(),
        name: field.name.to_string(),
    };
    field.sensitive.then(|| Diagnostic::message(&m, s))
}

/// `(type, fields, name, syntax) -> place`: the place among `fields`, those of a value of
/// `type_name`, of the sensitive field `name`, whose content `R8::expose()` gives; or the
/// refusal of a name that no field has (`unknown_field`) and of a field that is not
/// sensitive (`field_not_sensitive`), which a plain read gives.
pub fn exposed_field(
    type_name: &str,
    fields: &[FieldDef],
    name: &str,
    s: &dyn Syntax,
) -> Result<usize, Box<Diagnostic>> {
    let Some(at) = fields.iter().position(|f| f.name.as_str() == name) else {
        let relation = Relation::UnknownField {
            type_name: type_name.to_string(),
            name: name.to_string(),
            fields: fields.iter().map(|f| f.name.to_string()).collect(),
            received: Received {
                text: Some(name.to_string()),
                ..Received::of(Object::Text)
            },
        };
        return Err(Box::new(Diagnostic::refusal(&relation, s)));
    };
    if fields[at].sensitive {
        return Ok(at);
    }
    let m = FieldNotSensitive {
        type_name: type_name.to_string(),
        name: name.to_string(),
    };
    Err(Box::new(Diagnostic::message(&m, s)))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::FieldType;
    use crate::name::Name;
    use crate::problem::{PythonSyntax, RSyntax};

    fn fields() -> Vec<FieldDef> {
        let field = |name: &str| FieldDef::new(Name::new(name).unwrap(), FieldType::Logical);
        let token = FieldDef {
            sensitive: true,
            ..field("token")
        };
        vec![field("rate"), token]
    }

    #[test]
    fn a_sensitive_field_is_read_by_its_own_call() {
        let fields = fields();
        assert!(read_refusal("demo::Login", &fields[0], &PythonSyntax).is_none());
        let text = |s: &dyn Syntax| {
            read_refusal("demo::Login", &fields[1], s)
                .unwrap()
                .render(s)
        };
        assert_eq!(
            text(&PythonSyntax),
            "The field `token` of `demo::Login` is sensitive, and must be read by `r8.expose()`. \
             [field_sensitive]\n  Suggestion: write `r8.expose(x, \"token\")`"
        );
        assert_eq!(
            text(&RSyntax),
            "The field `token` of `demo::Login` is sensitive, and must be read by `r8expose()`. \
             [field_sensitive]\n  Suggestion: write `r8expose(x, \"token\")`"
        );
    }

    #[test]
    fn the_call_takes_a_sensitive_field_alone() {
        let fields = fields();
        let at = |name: &str, s: &dyn Syntax| {
            exposed_field("demo::Login", &fields, name, s).map_err(|d| d.render(s))
        };
        assert_eq!(at("token", &PythonSyntax), Ok(1));
        let plain = |read: &str| {
            Err(format!(
                "`name` must be the name of a sensitive field, and `rate` of `demo::Login` is \
                 not sensitive. [field_not_sensitive]\n  Suggestion: write `{read}`"
            ))
        };
        assert_eq!(at("rate", &PythonSyntax), plain("x.rate"));
        assert_eq!(at("rate", &RSyntax), plain("x$rate"));
        let unknown = at("tokn", &PythonSyntax).unwrap_err();
        assert!(
            unknown.contains("[unknown_field]") && unknown.contains("use `token`"),
            "{unknown}"
        );
    }

    #[test]
    fn json_withholds_sensitive_content() {
        let mut x = Sensitive {
            field: Some(("demo::Login".to_string(), "token".to_string())),
            columns: Vec::new(),
        };
        assert_eq!(
            json_refusal(&x, &RSyntax).render(&RSyntax),
            "`x` must have no sensitive field to be written as JSON, which is plain text, and \
             `token` of `demo::Login` is sensitive. [json_field_sensitive]\n  Suggestion: write \
             `r8to_json(x, sensitive = \"write\")` to put the content of its sensitive fields \
             into the JSON"
        );
        x.columns = vec!["mrn".to_string(), "dob".to_string()];
        assert_eq!(
            json_refusal(&x, &PythonSyntax).render(&PythonSyntax),
            "`x` must have no sensitive column to be written as JSON, which is plain text, and \
             `mrn` and `dob` are sensitive. [json_columns_sensitive]\n  Suggestion: write \
             `r8.write(x, \"x.r8d\")` to save the cells and their mark in a `.r8d` file"
        );
    }
}
