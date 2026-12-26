//! The messages of a read of a `sensitive` field, and what decides them; those of a
//! sensitive column are in `diagnostic::exits`. A sensitive field is read by `R8::expose()`
//! alone, and the cells of a sensitive column by no call. A JSON document, which is plain text, holds neither, unless the call states
//! that it takes the content of the fields, and a content hash reads neither, unless the
//! call includes them.

use super::messages;
use crate::diagnostic::call::{CallExpr, call, variable};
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

    /// `R8::to_json()` is given a value that holds a sensitive field, at any depth, or
    /// `R8::call_to_json()` an argument that holds one.
    JsonFieldSensitive = "json_field_sensitive" {
        /// The function whose call is written, by its qualified name.
        function: Option<String>,
        /// The argument that holds the content.
        argument: String,
        /// The type of the value, by its qualified name, and its variant after `@`.
        type_name: String,
        /// The field's name.
        name: String,
    }
    |m, s| format!(
        "{} must have no sensitive field to be written as JSON, which is plain text, and {} \
         of `{}` is sensitive.",
        s.name(&m.argument), s.name(&m.name), m.type_name
    ),
    suggests [{
        let write = CallExpr::Text("write".to_string());
        let to_write = match &m.function {
            Some(_) => format!("add `{}` to the call", s.argument("sensitive", &write)),
            None => {
                let of = [("", variable("x")), ("sensitive", write)];
                format!("write `{}`", s.call(&call("R8::to_json", &of)))
            }
        };
        format!("{to_write} to put the content of its sensitive fields into the JSON")
    }];

    /// `R8::to_json()` is given a table that has a sensitive column, or a value that holds
    /// one, or `R8::call_to_json()` such an argument.
    JsonColumnsSensitive = "json_columns_sensitive" {
        /// The function whose call is written, by its qualified name.
        function: Option<String>,
        /// The argument that holds the content.
        argument: String,
        /// The names of the columns.
        columns: Vec<String>,
    }
    |m, s| format!(
        "{} must have no sensitive column to be written as JSON, which is plain text, and {} {} \
         sensitive.",
        s.name(&m.argument),
        and_list(&listed_names(&m.columns, s)),
        if m.columns.len() == 1 { "is" } else { "are" }
    ),
    suggests [match &m.function {
        Some(function) => format!(
            "call `{function}` directly, since a call takes a sensitive column and a JSON \
             document of the call does not"
        ),
        None => {
            let file = CallExpr::Text("x.r8d".to_string());
            format!(
                "write `{}` to save it in a `.r8d` file, which keeps the cells and marks them \
                 as sensitive",
                s.call(&call("R8::write", &[("", variable("x")), ("", file)]))
            )
        }
    }];

    /// `R8::hash()` is given a value that holds a sensitive field, at any depth, without
    /// what it does with the field.
    HashFieldSensitive = "hash_field_sensitive" {
        /// The type of the value, by its qualified name, and its variant after `@`.
        type_name: String,
        /// The field's name.
        name: String,
    }
    |m, s| format!(
        "{} must have no sensitive field to be hashed, since a guess of the field can be \
         checked against the hash, and {} of `{}` is sensitive.",
        s.name("x"), s.name(&m.name), m.type_name
    ),
    suggests [include_suggestion("fields", s)];

    /// `R8::hash()` is given a table that has a sensitive column, or a value that holds
    /// one, without what it does with the column.
    HashColumnsSensitive = "hash_columns_sensitive" {
        /// The names of the columns.
        columns: Vec<String>,
    }
    |m, s| format!(
        "{} must have no sensitive column to be hashed, since a guess of its values can be \
         checked against the hash, and {} {} sensitive.",
        s.name("x"),
        and_list(&listed_names(&m.columns, s)),
        if m.columns.len() == 1 { "is" } else { "are" }
    ),
    suggests [include_suggestion("columns", s)];
}

/// The suggestion of a refused hash of a value with sensitive `content`, its fields or
/// its columns.
fn include_suggestion(content: &str, s: &dyn Syntax) -> String {
    let include = CallExpr::Text("include".to_string());
    let of = [("", variable("x")), ("sensitive", include)];
    format!(
        "write `{}` to hash it with its sensitive {content}, and share the hash only with \
         those who may see them",
        s.call(&call("R8::hash", &of))
    )
}

/// `(content, syntax) -> refusal`: why a value with the sensitive content `x` is not hashed
/// ([`crate::hash::SensitiveMode::Refuse`]).
pub fn hash_refusal(x: &Sensitive, s: &dyn Syntax) -> Diagnostic {
    match &x.field {
        Some((type_name, name)) if x.columns.is_empty() => {
            let (type_name, name) = (type_name.clone(), name.clone());
            Diagnostic::message(&HashFieldSensitive { type_name, name }, s)
        }
        _ => {
            let columns = x.columns.clone();
            Diagnostic::message(&HashColumnsSensitive { columns }, s)
        }
    }
}

/// `(content, call, syntax) -> refusal`: why a value with the sensitive content `x` is not
/// written as JSON; `of_call` is the function and the parameter of an argument of a call.
pub fn json_refusal(x: &Sensitive, of_call: Option<(&str, &str)>, s: &dyn Syntax) -> Diagnostic {
    let function = of_call.map(|(f, _)| f.to_string());
    let argument = of_call.map_or("x", |(_, parameter)| parameter).to_string();
    match &x.field {
        Some((type_name, name)) if x.columns.is_empty() => {
            let (type_name, name) = (type_name.clone(), name.clone());
            let m = JsonFieldSensitive {
                function,
                argument,
                type_name,
                name,
            };
            Diagnostic::message(&m, s)
        }
        _ => {
            let columns = x.columns.clone();
            let m = JsonColumnsSensitive {
                function,
                argument,
                columns,
            };
            Diagnostic::message(&m, s)
        }
    }
}

/// `quoted name -> line`: that the sensitive content under a name of two values differs, in
/// the form of a line of R's `all.equal()`, and nothing about how much. The name has the
/// quotes that R writes under its settings.
pub fn differs_line(quoted: &str) -> String {
    format!("Component {quoted}: The sensitive values differ")
}

/// `bytes -> mark`: the text that stands for sensitive content in a comparison of two
/// values: `<sensitive>` and an identifier of the content, 8 hexadecimal digits. The
/// identifier depends on a number that each process draws, so that it does not give away
/// content of few possible values.
pub fn compared_mark(bytes: &[u8]) -> String {
    use std::hash::{BuildHasher, RandomState};
    static KEYS: std::sync::OnceLock<[u64; 4]> = std::sync::OnceLock::new();
    let keys = KEYS.get_or_init(|| [(); 4].map(|()| RandomState::new().hash_one(0)));
    let mut keyed: Vec<u8> = keys.iter().flat_map(|k| k.to_le_bytes()).collect();
    keyed.extend_from_slice(bytes);
    let id = crate::canonical::sha256(&keyed);
    let digits: String = id[..4].iter().map(|b| format!("{b:02x}")).collect();
    format!("<sensitive> {digits}")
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
    fn a_comparison_says_that_sensitive_content_differs_and_no_more() {
        assert_eq!(
            differs_line("\u{201c}crp\u{201d}"),
            "Component \u{201c}crp\u{201d}: The sensitive values differ"
        );
        let mark = compared_mark(b"4.5");
        assert_eq!(mark, compared_mark(b"4.5"));
        assert_ne!(mark, compared_mark(b"4.6"));
        assert_eq!(mark.len(), "<sensitive> 01234567".len());
        // The identifier is no digest that another program can compute.
        let plain = crate::canonical::sha256(b"4.5");
        let digits: String = plain[..4].iter().map(|b| format!("{b:02x}")).collect();
        assert_ne!(mark, format!("<sensitive> {digits}"));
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
    fn a_hash_withholds_sensitive_content() {
        let mut x = Sensitive {
            field: Some(("demo::Login".to_string(), "token".to_string())),
            columns: Vec::new(),
        };
        assert_eq!(
            hash_refusal(&x, &RSyntax).render(&RSyntax),
            "`x` must have no sensitive field to be hashed, since a guess of the field can be \
             checked against the hash, and `token` of `demo::Login` is sensitive. \
             [hash_field_sensitive]\n  Suggestion: write `r8hash(x, sensitive = \"include\")` \
             to hash it with its sensitive fields, and share the hash only with those who may \
             see them"
        );
        x.columns = vec!["mrn".to_string(), "dob".to_string()];
        assert_eq!(
            hash_refusal(&x, &PythonSyntax).render(&PythonSyntax),
            "`x` must have no sensitive column to be hashed, since a guess of its values can be \
             checked against the hash, and `mrn` and `dob` are sensitive. \
             [hash_columns_sensitive]\n  Suggestion: write `r8.hash(x, sensitive=\"include\")` \
             to hash it with its sensitive columns, and share the hash only with those who may \
             see them"
        );
    }

    #[test]
    fn json_withholds_sensitive_content() {
        let mut x = Sensitive {
            field: Some(("demo::Login".to_string(), "token".to_string())),
            columns: Vec::new(),
        };
        assert_eq!(
            json_refusal(&x, None, &RSyntax).render(&RSyntax),
            "`x` must have no sensitive field to be written as JSON, which is plain text, and \
             `token` of `demo::Login` is sensitive. [json_field_sensitive]\n  Suggestion: write \
             `r8to_json(x, sensitive = \"write\")` to put the content of its sensitive fields \
             into the JSON"
        );
        let argument = Some(("demo::visit", "who"));
        assert_eq!(
            json_refusal(&x, argument, &RSyntax).render(&RSyntax),
            "`who` must have no sensitive field to be written as JSON, which is plain text, and \
             `token` of `demo::Login` is sensitive. [json_field_sensitive]\n  Suggestion: add \
             `sensitive = \"write\"` to the call to put the content of its sensitive fields \
             into the JSON"
        );
        x.columns = vec!["mrn".to_string(), "dob".to_string()];
        assert_eq!(
            json_refusal(&x, None, &PythonSyntax).render(&PythonSyntax),
            "`x` must have no sensitive column to be written as JSON, which is plain text, and \
             `mrn` and `dob` are sensitive. [json_columns_sensitive]\n  Suggestion: write \
             `r8.write(x, \"x.r8d\")` to save it in a `.r8d` file, which keeps the \
             cells and marks them as sensitive"
        );
        assert_eq!(
            json_refusal(&x, argument, &RSyntax).render(&RSyntax),
            "`who` must have no sensitive column to be written as JSON, which is plain text, and \
             `mrn` and `dob` are sensitive. [json_columns_sensitive]\n  Suggestion: call \
             `demo::visit` directly, since a call takes a sensitive column and a JSON document \
             of the call does not"
        );
    }
}
