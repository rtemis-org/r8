//! The R source of a package's declarations, which R's generator writes into
//! `R/r8-types.R`: each default through R's literals
//! ([`crate::problem::r::RSyntax`], whose doubles [`crate::problem::r::r_double`]
//! writes). Each writer is fallible: a part without R source is refused, and
//! the generation writes no file.
//! spec: R8/cleanup#the-r-source-that-the-core-writes

use crate::diagnostic::Diagnostic;
use crate::diagnostic::messages::r_package::DefaultNotWritable;
use crate::ir::{FieldType, Literal};
use crate::problem::Syntax;
use crate::problem::r::RSyntax;

/// Where a default stands in R's source, which decides the reader that reads
/// it back: a field's `default =`, an inherited field's entry of
/// `defaults =`, and a parameter's default in `arg()`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DefaultContext {
    /// A field's or a column's `default =`.
    Field,
    /// An entry of a child's `defaults =`, which changes an inherited
    /// field's default.
    Inherited,
    /// A typed parameter's default, `arg(type, default)`.
    Parameter,
}

impl DefaultContext {
    /// `name -> context`: the context that a host names `field`,
    /// `inherited`, or `parameter`; the sentence of the refusal for another
    /// name.
    pub fn from_name(name: &str) -> Result<DefaultContext, String> {
        match name {
            "field" => Ok(DefaultContext::Field),
            "inherited" => Ok(DefaultContext::Inherited),
            "parameter" => Ok(DefaultContext::Parameter),
            other => Err(format!(
                "`{other}` is none of the contexts of a default: field, inherited, and parameter"
            )),
        }
    }
}

/// Why a default has no R source.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DefaultUnwritable {
    /// The default's type has no R literal of the value, such as a raw value
    /// or a map.
    NoLiteral,
    /// R does not parse or evaluate the literal that the core writes.
    NotEvaluated,
    /// R's reader of the default's context reads the literal back as another
    /// value, or refuses it.
    ReadsOther,
}

impl DefaultUnwritable {
    /// `cause -> clause`: the cause as the predicate of a sentence about the
    /// default.
    pub fn clause(self) -> &'static str {
        match self {
            DefaultUnwritable::NoLiteral => "has no R literal",
            DefaultUnwritable::NotEvaluated => "has an R literal that R does not evaluate",
            DefaultUnwritable::ReadsOther => "has an R literal that R8 reads back as another value",
        }
    }
}

/// A part of a declaration that has no R source, which the generation of
/// `R/r8-types.R` refuses.
#[derive(Debug, Clone, PartialEq)]
pub enum SourceError {
    /// A default without R source.
    Default {
        /// The qualified name of the type or the function that declares it,
        /// where the caller names one.
        q: Option<String>,
        /// The name of its field or parameter, where the caller names one.
        name: Option<String>,
        /// Its type.
        ty: FieldType,
        /// Why it has no R source.
        cause: DefaultUnwritable,
    },
}

impl SourceError {
    /// `refusal -> record`: the catalog's record of the refusal, worded in
    /// the syntax `s` (`default_not_writable`).
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        match self {
            SourceError::Default { q, name, ty, cause } => Diagnostic::message(
                &DefaultNotWritable {
                    q: q.clone(),
                    name: name.clone(),
                    ty: crate::ir::notation::notation(ty),
                    clause: cause.clause().to_string(),
                },
                s,
            ),
        }
    }
}

/// `(default, type, context) -> source`: the R literal of the default `l` of
/// a field or a parameter of type `ty`, which R reads back as `l`: R's
/// literal of a scalar, a vector, a factor, a date, or a date-time
/// ([`crate::problem::r::RSyntax`], its doubles by
/// [`crate::problem::r::r_double`]), and `NULL`, a parameter's absent value,
/// for `null` of a parameter of an optional type. A default without an R
/// literal is refused ([`DefaultUnwritable::NoLiteral`]). The binding reads
/// the text back through R's reader of the context and refuses it where the
/// value differs.
/// spec: R8/cleanup#the-r-source-that-the-core-writes
pub fn default_source(
    l: &Literal,
    ty: &FieldType,
    context: DefaultContext,
) -> Result<String, DefaultUnwritable> {
    match (context, l, ty) {
        (DefaultContext::Parameter, Literal::Null, FieldType::Option { .. }) => {
            Ok("NULL".to_string())
        }
        _ => RSyntax.literal(l, ty).ok_or(DefaultUnwritable::NoLiteral),
    }
}

#[cfg(test)]
mod tests {
    use super::{DefaultContext, DefaultUnwritable, SourceError, default_source};
    use crate::ir::{Double, FieldType, Literal};
    use crate::problem::r::RSyntax;

    fn ty(j: serde_json::Value) -> FieldType {
        serde_json::from_value(j).unwrap()
    }

    /// Each default with an R literal is that literal in every context, a
    /// double by `r_double()`; `null` of a parameter of an optional type is
    /// `NULL`; a default without an R literal is refused.
    #[test]
    fn a_default_is_its_r_literal() {
        use DefaultContext::{Field, Inherited, Parameter};
        use serde_json::json;
        let double = ty(json!({"kind": "double"}));
        let third = Literal::Double(Double::value(1.0 / 3.0));
        for context in [Field, Inherited, Parameter] {
            assert_eq!(
                default_source(&third, &double, context).as_deref(),
                Ok("0x1.5555555555555p-2")
            );
            assert_eq!(
                default_source(
                    &Literal::Integer(10),
                    &ty(json!({"kind": "integer"})),
                    context
                )
                .as_deref(),
                Ok("10L")
            );
        }
        let names = ty(json!({"kind": "vec", "element": {"kind": "character"}}));
        let ab = Literal::List(
            vec![
                Literal::Character("a".into()),
                Literal::Character("b".into()),
            ]
            .into(),
        );
        assert_eq!(
            default_source(&ab, &names, Field).as_deref(),
            Ok("c(\"a\", \"b\")")
        );
        let optional = ty(json!({"kind": "option", "inner": names}));
        assert_eq!(
            default_source(&Literal::Null, &optional, Parameter).as_deref(),
            Ok("NULL")
        );
        assert_eq!(
            default_source(
                &Literal::Raw(vec![1].into()),
                &ty(json!({"kind": "raw"})),
                Field
            ),
            Err(DefaultUnwritable::NoLiteral)
        );
    }

    /// A host names each context, and another name is refused.
    #[test]
    fn a_context_reads_from_its_name() {
        for (name, context) in [
            ("field", DefaultContext::Field),
            ("inherited", DefaultContext::Inherited),
            ("parameter", DefaultContext::Parameter),
        ] {
            assert_eq!(DefaultContext::from_name(name), Ok(context));
        }
        assert_eq!(
            DefaultContext::from_name("column"),
            Err(
                "`column` is none of the contexts of a default: field, inherited, and parameter"
                    .to_string()
            )
        );
    }

    /// The refusal is `default_not_writable`, which names the field and its
    /// type where the caller names them, and the type alone otherwise.
    #[test]
    fn a_default_without_r_source_is_default_not_writable() {
        let e = |q: Option<&str>, name: Option<&str>, cause| SourceError::Default {
            q: q.map(str::to_string),
            name: name.map(str::to_string),
            ty: FieldType::Raw,
            cause,
        };
        let d = e(Some("ns::S"), Some("bytes"), DefaultUnwritable::NoLiteral).record(&RSyntax);
        assert_eq!(
            (d.code.as_str(), d.headline.as_str()),
            (
                "default_not_writable",
                "The default of `bytes` of `ns::S` (raw) has no R literal; the declaration reads from its record."
            )
        );
        assert_eq!(
            e(None, None, DefaultUnwritable::NotEvaluated)
                .record(&RSyntax)
                .headline,
            "A default (raw) has an R literal that R does not evaluate; the declaration reads from its record."
        );
        assert_eq!(
            e(Some("ns::f"), None, DefaultUnwritable::ReadsOther)
                .record(&RSyntax)
                .headline,
            "A default of `ns::f` (raw) has an R literal that R8 reads back as another value; the declaration reads from its record."
        );
    }
}
