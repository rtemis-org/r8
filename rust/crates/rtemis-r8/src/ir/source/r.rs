//! The R source of a package's declarations, which R's generator writes into
//! `R/r8-types.R`: each field type as its constructor's call
//! ([`type_source`]), each named type or trait by its object
//! ([`References`]), and each default through R's literals
//! ([`crate::problem::r::RSyntax`], whose doubles [`crate::problem::r::r_double`]
//! writes). Each writer is fallible: a part without R source is refused, and
//! the generation writes no file.
//! spec: R8/cleanup#the-r-source-that-the-core-writes

use std::collections::HashMap;

use crate::diagnostic::Diagnostic;
use crate::diagnostic::messages::r_package::{DefaultNotWritable, NamespaceNotImported};
use crate::ir::{CharacterType, ClassSystem, FieldType, Literal};
use crate::name::{Name, QualifiedName};
use crate::problem::Syntax;
use crate::problem::r::{RSyntax, r_double, r_name, r_string};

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
    /// A name of a namespace that no package of the package's imports owns.
    NamespaceNotImported {
        /// The qualified name.
        q: QualifiedName,
    },
    /// A table type that declares its columns or its rules, whose source
    /// the writer of a column and a rule gives.
    TableColumns,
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
            SourceError::NamespaceNotImported { q } => Diagnostic::message(
                &NamespaceNotImported {
                    q: q.to_string(),
                    ns: q.namespace.to_string(),
                },
                s,
            ),
            SourceError::TableColumns => Diagnostic::message(
                &crate::diagnostic::messages::r_package::FieldTypeNotRenderable {
                    kind: "table".to_string(),
                },
                s,
            ),
        }
    }
}

/// How R's source names a type or a trait and R8's functions.
#[derive(Debug, Clone, Copy)]
pub enum References<'a> {
    /// The source of the package whose namespace is `namespace`: a name of
    /// that namespace is the object that the file defines, by its bare name;
    /// a name of another namespace is the object that `bindings` gives,
    /// `r8resample::Resampler`, found among the package's imports; and R8's
    /// functions are qualified, `R8::type_double()`.
    Package {
        /// The package's namespace.
        namespace: &'a Name,
        /// The object of each name of another namespace.
        bindings: &'a HashMap<QualifiedName, String>,
    },
    /// Every name by its bare name and R8's functions unqualified, the text
    /// that `check_signatures()` compares with a signature's.
    Bare,
}

impl References<'_> {
    /// `name -> source`: the object of the type or the trait `q`, by the
    /// precedence of [`References`]; a name of another namespace without a
    /// binding is refused ([`SourceError::NamespaceNotImported`]).
    pub fn type_ref(&self, q: &QualifiedName) -> Result<String, SourceError> {
        match self {
            References::Bare => Ok(r_name(q.name.as_str())),
            References::Package {
                namespace,
                bindings,
            } => match bindings.get(q) {
                Some(b) => Ok(b.clone()),
                None if q.namespace == **namespace => Ok(r_name(q.name.as_str())),
                None => Err(SourceError::NamespaceNotImported { q: q.clone() }),
            },
        }
    }

    /// `function -> head`: R8's function `f` as the head of a call,
    /// `R8::type_double` in a package's source and `type_double` bare.
    fn head(&self, f: &str) -> String {
        match self {
            References::Bare => f.to_string(),
            References::Package { .. } => format!("R8::{f}"),
        }
    }
}

/// `(field type, references) -> source`: the call of R8's constructor that
/// declares `t`, as R's generator writes it: its arguments by name in the
/// constructor's order and only where they differ from its default
/// (`R8::type_double(min = 0, exclusive_max = 1)`), an integer as `0L`, a
/// double by [`r_double`], a string by [`r_string`], several values as
/// `c(...)`, each named type and trait by [`References::type_ref`], and
/// `R8::type_civil_datetime()`. A table type that declares its columns or its
/// rules is refused ([`SourceError::TableColumns`]).
/// spec: R8/cleanup#the-r-source-that-the-core-writes
pub fn type_source(t: &FieldType, refs: &References) -> Result<String, SourceError> {
    let call = |f: &str, args: Vec<Option<String>>| {
        let args: Vec<String> = args.into_iter().flatten().collect();
        format!("{}({})", refs.head(f), args.join(", "))
    };
    let arg = |name: &str, value: Option<String>| value.map(|v| format!("{name} = {v}"));
    let flag = |name: &str, on: bool| on.then(|| format!("{name} = TRUE"));
    let int = |x: i64| format!("{x}L");
    Ok(match t {
        FieldType::Logical => call("type_logical", vec![]),
        FieldType::Raw => call("type_raw", vec![]),
        FieldType::Date => call("type_date", vec![]),
        FieldType::Position => call("type_position", vec![]),
        FieldType::CivilDatetime => call("type_civil_datetime", vec![]),
        FieldType::SemiStructured => call("type_semi_structured", vec![]),
        FieldType::Posixct {
            zone,
            round_to_microsecond,
        } => call(
            "type_posixct",
            vec![
                arg("zone", zone.as_deref().map(r_string)),
                flag("round_to_microsecond", *round_to_microsecond),
            ],
        ),
        FieldType::PosixctOpen {
            round_to_microsecond,
        } => call(
            "type_posixct_open",
            vec![flag("round_to_microsecond", *round_to_microsecond)],
        ),
        FieldType::Integer(i) => call(
            "type_integer",
            vec![
                arg("min", i.min.map(|x| int(x.into()))),
                arg("max", i.max.map(|x| int(x.into()))),
                arg(
                    "values",
                    i.values
                        .as_deref()
                        .map(|v| vector(v.iter().map(|&x| int(x.into())))),
                ),
                flag("whole_doubles", i.whole_doubles),
            ],
        ),
        FieldType::Double(d) => call(
            "type_double",
            vec![
                arg("min", d.min().map(r_double)),
                arg("max", d.max().map(r_double)),
                arg("exclusive_min", d.exclusive_min().map(r_double)),
                arg("exclusive_max", d.exclusive_max().map(r_double)),
                flag("infinite", d.infinite),
                flag("nan", d.nan),
                arg(
                    "values",
                    d.values
                        .as_deref()
                        .map(|v| vector(v.iter().map(|&x| r_double(x)))),
                ),
                flag("integers", d.integers),
            ],
        ),
        FieldType::Character(c) => call("type_character", character_args(c)),
        FieldType::Factor {
            levels,
            ordered,
            missing,
        } => call(
            "type_factor",
            vec![
                arg("levels", Some(vector(levels.iter().map(|l| r_string(l))))),
                flag("ordered", *ordered),
                flag("missing", *missing),
            ],
        ),
        FieldType::FactorOpen { ordered, missing } => call(
            "type_factor_open",
            vec![flag("ordered", *ordered), flag("missing", *missing)],
        ),
        FieldType::HostClass {
            package,
            class,
            system,
            ..
        } => call(
            "host_class",
            vec![
                Some(r_string(class)),
                (!package.is_empty()).then(|| format!("package = {}", r_string(package))),
                match system {
                    ClassSystem::S3 => None,
                    ClassSystem::S4 => Some("system = \"s4\"".to_string()),
                    ClassSystem::Implicit => Some("system = \"implicit\"".to_string()),
                    ClassSystem::S7 => Some("system = \"s7\"".to_string()),
                },
            ],
        ),
        FieldType::Vec {
            element,
            min_length,
            max_length,
            unique,
        } => call(
            "type_vec",
            vec![
                Some(type_source(element, refs)?),
                arg("min_length", min_length.map(|x| format!("{x}L"))),
                arg("max_length", max_length.map(|x| format!("{x}L"))),
                flag("unique", *unique),
            ],
        ),
        FieldType::Option { inner } => call("type_option", vec![Some(type_source(inner, refs)?)]),
        FieldType::BtreeMap { value, keys } | FieldType::IndexMap { value, keys } => call(
            match t {
                FieldType::BtreeMap { .. } => "type_btree_map",
                _ => "type_index_map",
            },
            vec![
                Some(type_source(value, refs)?),
                arg(
                    "keys",
                    (*keys != CharacterType::default())
                        .then(|| call("type_character", character_args(keys))),
                ),
            ],
        ),
        FieldType::Named { name } => refs.type_ref(name)?,
        FieldType::Subtype { of } => call("type_subtype", vec![Some(refs.type_ref(of)?)]),
        FieldType::Dyn { r#trait } => call("type_dyn", vec![Some(refs.type_ref(r#trait)?)]),
        FieldType::Matrix {
            element,
            nrow,
            ncol,
        }
        | FieldType::SparseMatrix {
            element,
            nrow,
            ncol,
        } => call(
            match t {
                FieldType::Matrix { .. } => "type_matrix",
                _ => "type_sparse_matrix",
            },
            vec![
                arg("type", Some(type_source(element, refs)?)),
                arg("nrow", nrow.map(|x| format!("{x}L"))),
                arg("ncol", ncol.map(|x| format!("{x}L"))),
            ],
        ),
        FieldType::MatrixOf { of } => {
            call("type_matrix", vec![arg("of", Some(refs.type_ref(of)?))])
        }
        FieldType::Array { element, dim } => call(
            "type_array",
            vec![
                arg("type", Some(type_source(element, refs)?)),
                arg(
                    "dim",
                    dim.as_deref()
                        .map(|d| vector(d.iter().map(|x| format!("{x}L")))),
                ),
            ],
        ),
        FieldType::Table {
            columns,
            open,
            rules,
        } => {
            if !columns.is_empty() || !rules.is_empty() {
                return Err(SourceError::TableColumns);
            }
            call(
                "type_table",
                vec![Some("columns = list()".to_string()), flag("open", *open)],
            )
        }
        FieldType::TableOf { of } => call("type_table", vec![arg("of", Some(refs.type_ref(of)?))]),
    })
}

/// `values -> source`: one value as itself, and several or none as `c(...)`.
fn vector(items: impl Iterator<Item = String>) -> String {
    let items: Vec<String> = items.collect();
    match &items[..] {
        [one] => one.clone(),
        _ => format!("c({})", items.join(", ")),
    }
}

/// `character type -> arguments`: `pattern =` and `values =` of
/// `type_character()`, where the type states them.
fn character_args(c: &CharacterType) -> Vec<Option<String>> {
    vec![
        c.pattern_text()
            .map(|p| format!("pattern = {}", r_string(p))),
        c.values
            .as_deref()
            .map(|v| format!("values = {}", vector(v.iter().map(|x| r_string(x))))),
    ]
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
    use super::{
        DefaultContext, DefaultUnwritable, References, SourceError, default_source, type_source,
    };
    use crate::ir::{Double, FieldType, Literal};
    use crate::name::{Name, QualifiedName};
    use crate::problem::r::RSyntax;
    use std::collections::HashMap;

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

    fn q(s: &str) -> QualifiedName {
        QualifiedName::parse(s).unwrap()
    }

    /// Each kind of field type is the call of its constructor, R8's functions
    /// qualified in a package's source, each argument by name where it differs
    /// from the constructor's default.
    #[test]
    fn a_field_type_is_its_constructors_call() {
        use serde_json::json;
        let ns = Name::new("pkg").unwrap();
        let bindings = HashMap::new();
        let refs = References::Package {
            namespace: &ns,
            bindings: &bindings,
        };
        let cases = [
            (json!({"kind": "logical"}), "R8::type_logical()"),
            (json!({"kind": "raw"}), "R8::type_raw()"),
            (json!({"kind": "date"}), "R8::type_date()"),
            (json!({"kind": "position"}), "R8::type_position()"),
            (
                json!({"kind": "civil_datetime"}),
                "R8::type_civil_datetime()",
            ),
            (
                json!({"kind": "semi_structured"}),
                "R8::type_semi_structured()",
            ),
            (
                json!({"kind": "posixct", "zone": "UTC", "round_to_microsecond": true}),
                r#"R8::type_posixct(zone = "UTC", round_to_microsecond = TRUE)"#,
            ),
            (json!({"kind": "posixct_open"}), "R8::type_posixct_open()"),
            (
                json!({"kind": "integer", "min": -1, "max": 10, "whole_doubles": true}),
                "R8::type_integer(min = -1L, max = 10L, whole_doubles = TRUE)",
            ),
            (
                json!({"kind": "integer", "values": [1, 2]}),
                "R8::type_integer(values = c(1L, 2L))",
            ),
            (
                json!({"kind": "double", "min": 0.1, "exclusive_max": 1, "nan": true}),
                "R8::type_double(min = 0.1, exclusive_max = 1, nan = TRUE)",
            ),
            (
                json!({"kind": "double", "exclusive_min": 0, "infinite": true, "integers": true}),
                "R8::type_double(exclusive_min = 0, infinite = TRUE, integers = TRUE)",
            ),
            (
                json!({"kind": "double", "values": [0.5]}),
                "R8::type_double(values = 0.5)",
            ),
            (
                json!({"kind": "character", "pattern": "^a", "values": ["a\"b", "ab"]}),
                r#"R8::type_character(pattern = "^a", values = c("a\"b", "ab"))"#,
            ),
            (
                json!({"kind": "factor", "levels": ["lo", "hi"], "ordered": true}),
                r#"R8::type_factor(levels = c("lo", "hi"), ordered = TRUE)"#,
            ),
            (
                json!({"kind": "factor_open", "missing": true}),
                "R8::type_factor_open(missing = TRUE)",
            ),
            (
                json!({"kind": "host_class", "host": "r", "package": "", "class": "lm", "system": "s3"}),
                r#"R8::host_class("lm")"#,
            ),
            (
                json!({"kind": "host_class", "host": "r", "package": "Matrix", "class": "dgCMatrix", "system": "s4"}),
                r#"R8::host_class("dgCMatrix", package = "Matrix", system = "s4")"#,
            ),
            (
                json!({"kind": "host_class", "host": "r", "package": "", "class": "matrix", "system": "implicit"}),
                r#"R8::host_class("matrix", system = "implicit")"#,
            ),
            (
                json!({"kind": "vec", "element": {"kind": "logical"}, "min_length": 1, "unique": true}),
                "R8::type_vec(R8::type_logical(), min_length = 1L, unique = TRUE)",
            ),
            (
                json!({"kind": "option", "inner": {"kind": "date"}}),
                "R8::type_option(R8::type_date())",
            ),
            (
                json!({"kind": "btree_map", "value": {"kind": "raw"}}),
                "R8::type_btree_map(R8::type_raw())",
            ),
            (
                json!({"kind": "index_map", "value": {"kind": "raw"}, "keys": {"values": ["a"]}}),
                r#"R8::type_index_map(R8::type_raw(), keys = R8::type_character(values = "a"))"#,
            ),
            (
                json!({"kind": "matrix", "element": {"kind": "logical"}, "nrow": 2}),
                "R8::type_matrix(type = R8::type_logical(), nrow = 2L)",
            ),
            (
                json!({"kind": "sparse_matrix", "element": {"kind": "logical"}, "ncol": 3}),
                "R8::type_sparse_matrix(type = R8::type_logical(), ncol = 3L)",
            ),
            (
                json!({"kind": "array", "element": {"kind": "raw"}, "dim": [2, 3]}),
                "R8::type_array(type = R8::type_raw(), dim = c(2L, 3L))",
            ),
            (
                json!({"kind": "table", "columns": [], "open": true}),
                "R8::type_table(columns = list(), open = TRUE)",
            ),
            (json!({"kind": "named", "name": "pkg::Point"}), "Point"),
            (
                json!({"kind": "subtype", "of": "pkg::Shape"}),
                "R8::type_subtype(Shape)",
            ),
            (
                json!({"kind": "dyn", "trait": "pkg::Area"}),
                "R8::type_dyn(Area)",
            ),
            (
                json!({"kind": "matrix_of", "of": "pkg::Grid"}),
                "R8::type_matrix(of = Grid)",
            ),
            (
                json!({"kind": "table_of", "of": "pkg::Visits"}),
                "R8::type_table(of = Visits)",
            ),
        ];
        for (t, expected) in cases {
            assert_eq!(type_source(&ty(t), &refs).as_deref(), Ok(expected));
        }
    }

    /// A name of the package's namespace is its bare name, a name of another
    /// namespace is its binding, and a name of another namespace without one
    /// is refused; in `Bare`, every name is bare and R8's functions are
    /// unqualified.
    #[test]
    fn a_name_is_its_object_by_its_references() {
        use serde_json::json;
        let ns = Name::new("pkg").unwrap();
        let mut bindings = HashMap::new();
        bindings.insert(q("other::Shape"), "other::Shape".to_string());
        let refs = References::Package {
            namespace: &ns,
            bindings: &bindings,
        };
        assert_eq!(refs.type_ref(&q("pkg::Point")).as_deref(), Ok("Point"));
        assert_eq!(refs.type_ref(&q("pkg::Point_2")).as_deref(), Ok("Point_2"));
        assert_eq!(
            refs.type_ref(&q("other::Shape")).as_deref(),
            Ok("other::Shape")
        );
        let refused = refs.type_ref(&q("third::Shape")).unwrap_err();
        assert!(matches!(
            &refused,
            SourceError::NamespaceNotImported { q: n } if *n == q("third::Shape")
        ));
        assert_eq!(refused.record(&RSyntax).code, "namespace_not_imported");
        let t = ty(json!({"kind": "vec", "element": {"kind": "named", "name": "other::Shape"}}));
        assert_eq!(
            type_source(&t, &References::Bare).as_deref(),
            Ok("type_vec(Shape)")
        );
    }

    /// A table type that declares its columns or its rules is refused.
    #[test]
    fn a_table_with_columns_is_refused() {
        use serde_json::json;
        let t = ty(json!({
            "kind": "table",
            "columns": [{"name": "a", "type": {"kind": "logical"}}]
        }));
        assert!(matches!(
            type_source(&t, &References::Bare),
            Err(SourceError::TableColumns)
        ));
    }
}
