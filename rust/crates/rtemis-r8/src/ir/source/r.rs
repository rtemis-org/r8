//! The R source of a package's declarations, which R's generator writes into
//! `R/r8-types.R`: each struct and enum as the lines of its declaration
//! ([`struct_source`], [`enum_source`]), each field and column as its field
//! type or its `field()` or `column()` call ([`field_source`],
//! [`column_source`]), each list of rules as its `rule()` calls
//! ([`rules_source`]), each field type as its constructor's call
//! ([`type_source`]), each named type or trait by its object
//! ([`References`]), and each default through R's literals
//! ([`crate::problem::r::RSyntax`], whose doubles [`crate::problem::r::r_double`]
//! writes). Each writer is fallible: a part without R source is refused, and
//! the generation writes no file.
//! spec: R8/cleanup#the-r-source-that-the-core-writes

use std::collections::HashMap;

use crate::diagnostic::Diagnostic;
use crate::diagnostic::messages::declaration::VariantStructForeign;
use crate::diagnostic::messages::r_package::{
    DefaultNotWritable, ExtensionNotWritable, InheritedFieldChanged, MembersNotRenderable,
    NamespaceNotImported, RuleNotWritable,
};
use crate::ir::{
    CharacterType, ClassSystem, ColumnDef, EnumDef, FieldDef, FieldType, Literal, Resolve, RuleDef,
    StructDef, VariantKind, VariantValue,
};
use crate::name::{Name, QualifiedName};
use crate::problem::Syntax;
use crate::problem::r::{RSyntax, r_double, r_name, r_string};
use crate::rules::text::{SourceRefusal, source_in};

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
    /// A rule's or a computed field's expression with a part that R's rule
    /// text reads back to no rule.
    Rule {
        /// The qualified name of the declaration, where the caller names one.
        q: Option<String>,
        /// The refused part.
        refusal: SourceRefusal,
    },
    /// Members of a declaration or a field that R's declaration calls do not
    /// take: a declaration's extensions, and a field's `inherited_from`.
    Members {
        /// The qualified name of the declaration, where the members are its
        /// own.
        declaration: Option<String>,
        /// The field's name, where the members are a field's.
        field: Option<String>,
        /// The members present.
        present: Vec<String>,
    },
    /// An inherited field whose description or `sensitive` differs from the
    /// parent's, which a child's declaration in R does not change.
    InheritedFieldChanged {
        /// The child's namespace.
        ns: String,
        /// The child's name.
        name: String,
        /// The members that change.
        changed: Vec<String>,
        /// The field's name.
        field: String,
    },
    /// A newtype variant of a struct of another namespace than its enum's.
    VariantStructForeign {
        /// The variant's name.
        name: String,
        /// The enum's qualified name.
        qname: String,
        /// The struct's qualified name.
        of: String,
    },
    /// An extension of a field whose value has no R literal.
    Extension {
        /// The qualified name of the declaration, where the caller names one.
        q: Option<String>,
        /// The field's name.
        name: Option<String>,
        /// The extension's key.
        key: String,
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
            SourceError::NamespaceNotImported { q } => Diagnostic::message(
                &NamespaceNotImported {
                    q: q.to_string(),
                    ns: q.namespace.to_string(),
                },
                s,
            ),
            SourceError::Rule { q, refusal } => Diagnostic::message(
                &RuleNotWritable {
                    q: q.clone(),
                    at: refusal.at.clone(),
                    part: refusal.cause.noun(s),
                },
                s,
            ),
            SourceError::Members {
                declaration,
                field,
                present,
            } => Diagnostic::message(
                &MembersNotRenderable {
                    declaration: declaration.clone(),
                    field: field.clone(),
                    present: present.clone(),
                },
                s,
            ),
            SourceError::InheritedFieldChanged {
                ns,
                name,
                changed,
                field,
            } => Diagnostic::message(
                &InheritedFieldChanged {
                    ns: ns.clone(),
                    name: name.clone(),
                    changed: changed.clone(),
                    field: field.clone(),
                },
                s,
            ),
            SourceError::VariantStructForeign { name, qname, of } => Diagnostic::message(
                &VariantStructForeign {
                    name: name.clone(),
                    qname: qname.clone(),
                    of: of.clone(),
                },
                s,
            ),
            SourceError::Extension { q, name, key } => Diagnostic::message(
                &ExtensionNotWritable {
                    q: q.clone(),
                    name: name.clone(),
                    key: key.clone(),
                },
                s,
            ),
        }
    }
}

/// `(default, its type, its context, its text) -> check`: the host's
/// read-back of a default's text, which R's binding runs through R's parser
/// and the reader of the context; a text that does not read back to the
/// default is refused with its cause.
pub type DefaultCheck<'a> =
    dyn Fn(&Literal, &FieldType, DefaultContext, &str) -> Result<(), DefaultUnwritable> + 'a;

/// What every writer of a declaration's parts reads: how names are written,
/// the host's read-back of each default, and the declaration whose parts are
/// written, which a refusal names.
#[derive(Clone, Copy)]
pub struct SourceContext<'a> {
    /// How names of types, traits, and R8's functions are written.
    pub refs: References<'a>,
    /// The read-back of each default's text.
    pub check: &'a DefaultCheck<'a>,
    /// The qualified name of the declaration written, where there is one.
    pub q: Option<&'a str>,
}

impl SourceContext<'_> {
    /// `(default, type, context, name) -> source`: the default's text, a unit
    /// variant of an enum as `Type@variant`, and every other default by
    /// [`default_source`], checked by its read-back.
    fn default_text(
        &self,
        l: &Literal,
        ty: &FieldType,
        context: DefaultContext,
        name: &str,
    ) -> Result<String, SourceError> {
        let base = match ty {
            FieldType::Option { inner } => inner,
            t => t,
        };
        if let (
            FieldType::Named { name: tn },
            Literal::Variant {
                name: v,
                value: VariantValue::Unit,
            },
        ) = (base, l)
        {
            return Ok(format!("{}@{}", self.refs.type_ref(tn)?, r_name(v)));
        }
        let refused = |cause| SourceError::Default {
            q: self.q.map(str::to_string),
            name: Some(name.to_string()),
            ty: ty.clone(),
            cause,
        };
        let text = default_source(l, ty, context).map_err(refused)?;
        (self.check)(l, ty, context, &text).map_err(refused)?;
        Ok(text)
    }

    /// `expression -> source`: a rule's expression by
    /// [`crate::rules::text::source_in`].
    fn logic(&self, e: &crate::ir::Logic) -> Result<String, SourceError> {
        source_in(e, &RSyntax).map_err(|refusal| SourceError::Rule {
            q: self.q.map(str::to_string),
            refusal,
        })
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

/// `(field type, context) -> source`: the call of R8's constructor that
/// declares `t`, as R's generator writes it: its arguments by name in the
/// constructor's order and only where they differ from its default
/// (`R8::type_double(min = 0, exclusive_max = 1)`), an integer as `0L`, a
/// double by [`r_double`], a string by [`r_string`], several values as
/// `c(...)`, each named type and trait by [`References::type_ref`], and
/// `R8::type_civil_datetime()`. A table type writes each column by
/// [`column_source`] and its rules by [`rules_source`].
/// spec: R8/cleanup#the-r-source-that-the-core-writes
pub fn type_source(t: &FieldType, cx: &SourceContext) -> Result<String, SourceError> {
    let refs = &cx.refs;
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
                Some(type_source(element, cx)?),
                arg("min_length", min_length.map(|x| format!("{x}L"))),
                arg("max_length", max_length.map(|x| format!("{x}L"))),
                flag("unique", *unique),
            ],
        ),
        FieldType::Option { inner } => call("type_option", vec![Some(type_source(inner, cx)?)]),
        FieldType::BtreeMap { value, keys } | FieldType::IndexMap { value, keys } => call(
            match t {
                FieldType::BtreeMap { .. } => "type_btree_map",
                _ => "type_index_map",
            },
            vec![
                Some(type_source(value, cx)?),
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
                arg("type", Some(type_source(element, cx)?)),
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
                arg("type", Some(type_source(element, cx)?)),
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
            let columns = (columns.iter())
                .map(|c| {
                    Ok(format!(
                        "{} = {}",
                        r_name(c.field.name.as_str()),
                        column_source(c, cx)?
                    ))
                })
                .collect::<Result<Vec<_>, SourceError>>()?;
            call(
                "type_table",
                vec![
                    Some(format!("columns = list({})", columns.join(", "))),
                    flag("open", *open),
                    (!rules.is_empty())
                        .then(|| rules_source(rules, "", cx))
                        .transpose()?
                        .map(|r| format!("rules = {r}")),
                ],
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

/// `(rules, indentation, context) -> source`: the R list of `rule()` calls,
/// each its invariant's source with `when =`, `description =`, and `id =`
/// where the rule declares them; one item a line below `indent` where
/// `indent` is not empty, and on one line otherwise.
/// spec: R8/cleanup#the-r-source-that-the-core-writes
pub fn rules_source(
    rules: &[RuleDef],
    indent: &str,
    cx: &SourceContext,
) -> Result<String, SourceError> {
    let items = (rules.iter())
        .map(|r| {
            let mut args = vec![cx.logic(&r.invariant)?];
            if let Some(w) = &r.when {
                args.push(format!("when = {}", cx.logic(w)?));
            }
            if let Some(d) = &r.description {
                args.push(format!("description = {}", r_string(d)));
            }
            if let Some(id) = &r.id {
                args.push(format!("id = {}", r_string(id.as_str())));
            }
            Ok(format!("{}({})", cx.refs.head("rule"), args.join(", ")))
        })
        .collect::<Result<Vec<_>, SourceError>>()?;
    Ok(listed(&items, indent))
}

/// `(items, indentation) -> source`: `list(...)` of `items`, one a line
/// below `indent` where `indent` is not empty, and on one line otherwise.
fn listed(items: &[String], indent: &str) -> String {
    if indent.is_empty() {
        return format!("list({})", items.join(", "));
    }
    let lines: Vec<String> = items.iter().map(|x| format!("{indent}  {x}")).collect();
    format!("list(\n{}\n{indent})", lines.join(",\n"))
}

/// `(field, context) -> source`: the field as its bare type where it declares
/// nothing else, and otherwise as `field(type, ...)` with `default =`,
/// `description =`, `sensitive =`, `unit =`, `compute = calc(...)` or
/// `context = TRUE`, and `extensions =`, in that order, where the field
/// declares them. A field that `inherited_from` marks is refused
/// (`members_not_renderable`): a child's declaration lists its own fields.
/// spec: R8/cleanup#the-r-source-that-the-core-writes
pub fn field_source(f: &FieldDef, cx: &SourceContext) -> Result<String, SourceError> {
    member_source(f, true, false, cx)
}

/// `(column, context) -> source`: a column as [`field_source`] writes a
/// field, with `unique = TRUE` and `required = FALSE` where the column
/// declares them, under `column()` in place of `field()`.
/// spec: R8/cleanup#the-r-source-that-the-core-writes
pub fn column_source(c: &ColumnDef, cx: &SourceContext) -> Result<String, SourceError> {
    member_source(&c.field, c.required, c.unique, cx)
}

/// `(field, required, unique, context) -> source`: the writer of
/// [`field_source`] and [`column_source`].
fn member_source(
    f: &FieldDef,
    required: bool,
    unique: bool,
    cx: &SourceContext,
) -> Result<String, SourceError> {
    if f.inherited_from.is_some() {
        return Err(SourceError::Members {
            declaration: None,
            field: Some(f.name.to_string()),
            present: vec!["inherited_from".to_string()],
        });
    }
    let mut args = vec![type_source(&f.ty, cx)?];
    if let Some(d) = &f.default {
        let text = cx.default_text(d, &f.ty, DefaultContext::Field, f.name.as_str())?;
        args.push(format!("default = {text}"));
    }
    if !f.description.is_empty() {
        args.push(format!("description = {}", r_string(&f.description)));
    }
    if f.sensitive {
        args.push("sensitive = TRUE".to_string());
    }
    if let Some(u) = &f.unit {
        args.push(format!("unit = {}", r_string(u)));
    }
    match &f.resolve {
        Some(Resolve::Computed { expr }) => {
            args.push(format!(
                "compute = {}({})",
                cx.refs.head("calc"),
                cx.logic(expr)?
            ));
        }
        Some(Resolve::Context) => args.push("context = TRUE".to_string()),
        None => {}
    }
    if unique {
        args.push("unique = TRUE".to_string());
    }
    if !required {
        args.push("required = FALSE".to_string());
    }
    if let Some(ext) = f.extensions.as_deref().filter(|e| !e.is_empty()) {
        let items = (ext.iter())
            .map(|(k, v)| {
                let text = untyped_literal(v).ok_or_else(|| SourceError::Extension {
                    q: cx.q.map(str::to_string),
                    name: Some(f.name.to_string()),
                    key: k.clone(),
                })?;
                Ok(format!("{} = {text}", r_name(k)))
            })
            .collect::<Result<Vec<_>, SourceError>>()?;
        args.push(format!("extensions = list({})", items.join(", ")));
    }
    if args.len() == 1 {
        return Ok(args.remove(0));
    }
    let function = if unique || !required {
        "column"
    } else {
        "field"
    };
    Ok(format!("{}({})", cx.refs.head(function), args.join(", ")))
}

/// `value -> source`: an extension's value without a type, as R reads it
/// back: `NULL`, `TRUE`, `1L`, a double by [`r_double`], a string by
/// [`r_string`], and a list or a map as `list(...)` of its items; `None` for
/// a value of another kind.
fn untyped_literal(l: &Literal) -> Option<String> {
    Some(match l {
        Literal::Null => "NULL".to_string(),
        Literal::Logical(b) => if *b { "TRUE" } else { "FALSE" }.to_string(),
        Literal::Integer(i) => format!("{i}L"),
        Literal::Double(x) => r_double(x.get()),
        Literal::Character(t) => r_string(t),
        Literal::List(items) => {
            let items = items
                .iter()
                .map(untyped_literal)
                .collect::<Option<Vec<_>>>()?;
            format!("list({})", items.join(", "))
        }
        Literal::Map(members) | Literal::Record(members) => {
            let items = (members.iter())
                .map(|(k, v)| Some(format!("{} = {}", r_name(k), untyped_literal(v)?)))
                .collect::<Option<Vec<_>>>()?;
            format!("list({})", items.join(", "))
        }
        _ => return None,
    })
}

/// `(fields, indentation, context) -> source`: the R list of fields by name,
/// one a line below `indent`, each by [`field_source`]; `list()` for none.
fn fields_source(
    fields: &[&FieldDef],
    indent: &str,
    cx: &SourceContext,
) -> Result<String, SourceError> {
    if fields.is_empty() {
        return Ok("list()".to_string());
    }
    let items = (fields.iter())
        .map(|f| {
            Ok(format!(
                "{} = {}",
                r_name(f.name.as_str()),
                field_source(f, cx)?
            ))
        })
        .collect::<Result<Vec<_>, SourceError>>()?;
    Ok(listed(&items, indent))
}

/// `(name, description, kind, qualified name) -> lines`: the head of a
/// declaration's roxygen block: its name, its description with Rd's `%`
/// escaped, and the sentence that names its kind.
fn roxygen_head(name: &str, description: &str, kind: &str, q: &str) -> Vec<String> {
    let mut lines = vec![format!("#' {name}"), "#'".to_string()];
    if !description.is_empty() {
        lines.extend(
            roxygen_text(description)
                .split('\n')
                .map(|l| format!("#' {l}")),
        );
        lines.push("#'".to_string());
    }
    lines.push(format!("#' The {kind} `{q}`, declared in Rust."));
    lines.push("#'".to_string());
    lines
}

/// `text -> text`: the text with Rd's `%` escaped, for a roxygen comment.
fn roxygen_text(x: &str) -> String {
    x.replace('%', "\\%")
}

/// `(head, arguments) -> lines`: the call `head` with one argument a line,
/// indented by two spaces, and its closing parenthesis.
fn declaring_call(head: String, args: &[String]) -> Vec<String> {
    let mut lines = vec![head];
    let last = args.len().saturating_sub(1);
    lines.extend(
        (args.iter().enumerate()).map(|(i, a)| format!("  {a}{}", if i < last { "," } else { "" })),
    );
    lines.push(")".to_string());
    lines
}

/// `lines -> lines`: each line that holds line breaks as the lines it holds,
/// as a file writes them.
fn split_lines(lines: Vec<String>) -> Vec<String> {
    (lines.iter())
        .flat_map(|l| l.split('\n').map(str::to_string))
        .collect()
}

/// `(struct, its parent, its codec, namespace, context) -> lines`: the lines
/// of a struct's declaration in `R/r8-types.R`: its roxygen block with a
/// `@param` of each field, and `Name <- R8::new_struct(...)` with its own
/// fields and rules, its description, its version, `extends =` with
/// `defaults =` of each inherited field whose default differs from the
/// parent's, and `storage = "rust"` where the type has a codec (`rust_stored`).
/// `parent` is the declaration that `t.extends` names; without it, every
/// inherited field's default is written. A struct with extensions is refused
/// (`members_not_renderable`), and so is an inherited field whose description
/// or `sensitive` differs from the parent's (`inherited_field_changed`).
/// spec: R8/cleanup#the-r-source-that-the-core-writes
pub fn struct_source(
    t: &StructDef,
    parent: Option<&StructDef>,
    rust_stored: bool,
    ns: &Name,
    cx: &SourceContext,
) -> Result<Vec<String>, SourceError> {
    let q = format!("{ns}::{}", t.name);
    let cx = &SourceContext { q: Some(&q), ..*cx };
    if !t.extensions.is_empty() {
        return Err(SourceError::Members {
            declaration: Some(q.clone()),
            field: None,
            present: vec!["extensions".to_string()],
        });
    }
    let own: Vec<&FieldDef> = (t.fields.iter())
        .filter(|f| f.inherited_from.is_none())
        .collect();
    let rules: Vec<RuleDef> = (t.rules.iter())
        .filter(|r| r.inherited_from.is_none())
        .cloned()
        .collect();
    let mut args = vec![
        r_string(t.name.as_str()),
        format!("fields = {}", fields_source(&own, "  ", cx)?),
    ];
    if !t.description.is_empty() {
        args.push(format!("description = {}", r_string(&t.description)));
    }
    args.push(format!("version = {}L", t.version));
    if !rules.is_empty() {
        args.push(format!("rules = {}", rules_source(&rules, "  ", cx)?));
    }
    if let Some(of) = &t.extends {
        args.push(format!("extends = {}", cx.refs.type_ref(of)?));
        let defaults = inherited_defaults(t, parent, ns, cx)?;
        if !defaults.is_empty() {
            args.push(format!("defaults = list({})", defaults.join(", ")));
        }
    }
    if rust_stored {
        args.push("storage = \"rust\"".to_string());
    }
    let mut lines = roxygen_head(t.name.as_str(), &t.description, "struct", &q);
    for f in &t.fields {
        let text = match &*f.description {
            "" => format!("The field `{}`.", f.name),
            d => roxygen_text(d),
        };
        lines.push(format!("#' @param {} {text}", f.name));
    }
    lines.push(format!("#' @return A `{q}` value."));
    lines.push("#' @export".to_string());
    let head = format!("{} <- {}(", t.name, cx.refs.head("new_struct"));
    lines.extend(declaring_call(head, &args));
    Ok(split_lines(lines))
}

/// `(child, parent, namespace, context) -> entries`: `name = default` of
/// each inherited field of `t` whose default differs from the parent's by
/// `==` of the typed literals, `NULL` where the child declares none; every
/// inherited field's where `parent` is absent.
fn inherited_defaults(
    t: &StructDef,
    parent: Option<&StructDef>,
    ns: &Name,
    cx: &SourceContext,
) -> Result<Vec<String>, SourceError> {
    let mut out = Vec::new();
    for f in t.fields.iter().filter(|f| f.inherited_from.is_some()) {
        let p = parent.and_then(|p| p.fields.iter().find(|x| x.name == f.name));
        if let Some(p) = p {
            let changed: Vec<String> = [
                (f.sensitive != p.sensitive).then_some("sensitive"),
                (f.description != p.description).then_some("description"),
            ]
            .into_iter()
            .flatten()
            .map(str::to_string)
            .collect();
            if !changed.is_empty() {
                return Err(SourceError::InheritedFieldChanged {
                    ns: ns.to_string(),
                    name: t.name.to_string(),
                    changed,
                    field: f.name.to_string(),
                });
            }
            if f.default == p.default {
                continue;
            }
        }
        let text = match &f.default {
            None => "NULL".to_string(),
            Some(d) => cx.default_text(d, &f.ty, DefaultContext::Inherited, f.name.as_str())?,
        };
        out.push(format!("{} = {text}", r_name(f.name.as_str())));
    }
    Ok(out)
}

/// `(enum, its codec, namespace, context) -> lines`: the lines of an enum's
/// declaration in `R/r8-types.R`: its roxygen block, and
/// `Name <- R8::new_enum(...)` with each variant as `variant()` (a struct
/// variant's fields and rules, a newtype variant's struct as `of =`, and its
/// description), the enum's description, its tag, its version, and
/// `storage = "rust"` where the type has a codec. An enum with extensions is
/// refused (`members_not_renderable`), and so is a newtype variant of a struct
/// of another namespace (`variant_struct_foreign`).
/// spec: R8/cleanup#the-r-source-that-the-core-writes
pub fn enum_source(
    t: &EnumDef,
    rust_stored: bool,
    ns: &Name,
    cx: &SourceContext,
) -> Result<Vec<String>, SourceError> {
    let q = format!("{ns}::{}", t.name);
    let cx = &SourceContext { q: Some(&q), ..*cx };
    if !t.extensions.is_empty() {
        return Err(SourceError::Members {
            declaration: Some(q.clone()),
            field: None,
            present: vec!["extensions".to_string()],
        });
    }
    let variants = (t.variants.iter())
        .map(|v| {
            let mut args = match &v.kind {
                VariantKind::Unit => Vec::new(),
                VariantKind::Struct { fields, rules } => {
                    let fields: Vec<&FieldDef> = fields.iter().collect();
                    let mut a = vec![format!(
                        "fields = {}",
                        fields_source(&fields, "      ", cx)?
                    )];
                    if !rules.is_empty() {
                        a.push(format!("rules = {}", rules_source(rules, "      ", cx)?));
                    }
                    a
                }
                VariantKind::Newtype { of } => {
                    if of.namespace != *ns {
                        return Err(SourceError::VariantStructForeign {
                            name: v.name.to_string(),
                            qname: q.clone(),
                            of: of.to_string(),
                        });
                    }
                    vec![format!("of = {}", cx.refs.type_ref(of)?)]
                }
            };
            if !v.description.is_empty() {
                args.push(format!("description = {}", r_string(&v.description)));
            }
            Ok(format!(
                "{} = {}({})",
                r_name(v.name.as_str()),
                cx.refs.head("variant"),
                args.join(", ")
            ))
        })
        .collect::<Result<Vec<_>, SourceError>>()?;
    let mut args = vec![
        r_string(t.name.as_str()),
        format!("variants = list(\n    {}\n  )", variants.join(",\n    ")),
    ];
    if !t.description.is_empty() {
        args.push(format!("description = {}", r_string(&t.description)));
    }
    args.push(format!("tag = {}", r_string(t.tag.as_str())));
    args.push(format!("version = {}L", t.version));
    if rust_stored {
        args.push("storage = \"rust\"".to_string());
    }
    let mut lines = roxygen_head(t.name.as_str(), &t.description, "enum", &q);
    lines.push(format!("#' @return The type object of `{q}`."));
    lines.push("#' @export".to_string());
    let head = format!("{} <- {}(", t.name, cx.refs.head("new_enum"));
    lines.extend(declaring_call(head, &args));
    Ok(split_lines(lines))
}

#[cfg(test)]
mod tests {
    use super::{
        DefaultContext, DefaultUnwritable, References, Resolve, SourceContext, SourceError,
        VariantKind, column_source, default_source, enum_source, field_source, struct_source,
        type_source,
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
            let cx = SourceContext {
                refs,
                check: &no_check,
                q: None,
            };
            assert_eq!(type_source(&ty(t), &cx).as_deref(), Ok(expected));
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
        assert_eq!(type_source(&t, &bare()).as_deref(), Ok("type_vec(Shape)"));
    }

    /// A table type writes each column by `column_source()`, `unique` and
    /// `required` under `column()`, and its rules on one line.
    #[test]
    fn a_table_type_writes_its_columns_and_rules() {
        use serde_json::json;
        let t = ty(json!({
            "kind": "table",
            "columns": [
                {"name": "a", "type": {"kind": "logical"}, "unique": true},
                {"name": "b", "type": {"kind": "double"}, "required": false}
            ],
            "open": true,
            "rules": [{"invariant": {"<": [{"val": ["b"]}, 1]}}]
        }));
        assert_eq!(
            type_source(&t, &bare()).as_deref(),
            Ok(concat!(
                "type_table(columns = list(a = column(type_logical(), unique = TRUE), ",
                "b = column(type_double(), required = FALSE)), open = TRUE, ",
                "rules = list(rule(b < 1)))"
            ))
        );
    }

    fn bare() -> SourceContext<'static> {
        SourceContext {
            refs: References::Bare,
            check: &no_check,
            q: None,
        }
    }

    fn no_check(
        _: &Literal,
        _: &FieldType,
        _: DefaultContext,
        _: &str,
    ) -> Result<(), DefaultUnwritable> {
        Ok(())
    }

    /// A package's declarations: a struct with rules and a default of each
    /// kind that R writes, its child, an enum of each kind of variant, and
    /// the struct of its newtype variant.
    const DOC: &str = r#"{"$ir": 1, "namespace": "ns", "types": [
        {"kind": "struct", "name": "P", "version": 1, "description": "A point, 50% of it.",
         "fields": [
            {"name": "x", "type": {"kind": "double"}, "default": 0.5, "description": "The x."},
            {"name": "y", "type": {"kind": "integer"}, "sensitive": true},
            {"name": "c", "type": {"kind": "named", "name": "ns::Color"}, "default": {"type": "Red"}}],
         "rules": [{"invariant": {"<": [{"val": ["x"]}, 10]}, "id": "small"}]},
        {"kind": "struct", "name": "C", "version": 2, "extends": "ns::P", "fields": [
            {"name": "x", "type": {"kind": "double"}, "default": 1.5, "description": "The x.",
             "inherited_from": "ns::P"},
            {"name": "y", "type": {"kind": "integer"}, "sensitive": true,
             "inherited_from": "ns::P"},
            {"name": "c", "type": {"kind": "named", "name": "ns::Color"}, "default": {"type": "Red"},
             "inherited_from": "ns::P"},
            {"name": "z", "type": {"kind": "double"}, "unit": "kg"}]},
        {"kind": "struct", "name": "Q", "version": 1, "fields": [
            {"name": "v", "type": {"kind": "logical"}}]},
        {"kind": "enum", "name": "Color", "tag": "type", "version": 1, "variants": [
            {"name": "Red", "kind": "unit"},
            {"name": "Rgb", "kind": "struct", "fields": [
                {"name": "r", "type": {"kind": "integer"}}]},
            {"name": "W", "kind": "newtype", "of": "ns::Q", "description": "Wrapped."}]}]}"#;

    fn declarations() -> (Name, Vec<crate::ir::TypeDef>) {
        let doc =
            crate::ir::IrDocument::from_json(DOC, &crate::rules::NoLookup).expect("a document");
        (doc.namespace.clone(), doc.types.clone())
    }

    fn structure(types: &[crate::ir::TypeDef], name: &str) -> crate::ir::StructDef {
        types
            .iter()
            .find_map(|t| match t {
                crate::ir::TypeDef::Struct(s) if s.name.as_str() == name => Some(s.clone()),
                _ => None,
            })
            .expect("the struct")
    }

    fn enumeration(types: &[crate::ir::TypeDef]) -> crate::ir::EnumDef {
        types
            .iter()
            .find_map(|t| match t {
                crate::ir::TypeDef::Enum(e) => Some(e.clone()),
                _ => None,
            })
            .expect("the enum")
    }

    /// A struct, its child, and an enum are the lines of their declarations,
    /// as R's generator writes them.
    #[test]
    fn a_declaration_is_its_lines() {
        let (ns, types) = declarations();
        let bindings = HashMap::new();
        let cx = SourceContext {
            refs: References::Package {
                namespace: &ns,
                bindings: &bindings,
            },
            check: &no_check,
            q: None,
        };
        let p = structure(&types, "P");
        let lines = struct_source(&p, None, true, &ns, &cx).unwrap();
        assert_eq!(
            lines,
            [
                "#' P",
                "#'",
                "#' A point, 50\\% of it.",
                "#'",
                "#' The struct `ns::P`, declared in Rust.",
                "#'",
                "#' @param x The x.",
                "#' @param y The field `y`.",
                "#' @param c The field `c`.",
                "#' @return A `ns::P` value.",
                "#' @export",
                "P <- R8::new_struct(",
                "  \"P\",",
                "  fields = list(",
                "    x = R8::field(R8::type_double(), default = 0.5, description = \"The x.\"),",
                "    y = R8::field(R8::type_integer(), sensitive = TRUE),",
                "    c = R8::field(Color, default = Color@Red)",
                "  ),",
                "  description = \"A point, 50% of it.\",",
                "  version = 1L,",
                "  rules = list(",
                "    R8::rule(x < 10, id = \"small\")",
                "  ),",
                "  storage = \"rust\"",
                ")",
            ]
        );
        let c = structure(&types, "C");
        assert_eq!(
            struct_source(&c, Some(&p), false, &ns, &cx).unwrap()[10..],
            [
                "C <- R8::new_struct(",
                "  \"C\",",
                "  fields = list(",
                "    z = R8::field(R8::type_double(), unit = \"kg\")",
                "  ),",
                "  version = 2L,",
                "  extends = P,",
                "  defaults = list(x = 1.5)",
                ")",
            ]
        );
        assert_eq!(
            enum_source(&enumeration(&types), false, &ns, &cx).unwrap(),
            [
                "#' Color",
                "#'",
                "#' The enum `ns::Color`, declared in Rust.",
                "#'",
                "#' @return The type object of `ns::Color`.",
                "#' @export",
                "Color <- R8::new_enum(",
                "  \"Color\",",
                "  variants = list(",
                "    Red = R8::variant(),",
                "    Rgb = R8::variant(fields = list(",
                "        r = R8::type_integer()",
                "      )),",
                "    W = R8::variant(of = Q, description = \"Wrapped.\")",
                "  ),",
                "  tag = \"type\",",
                "  version = 1L",
                ")",
            ]
        );
    }

    /// A field writes its unit, `context = TRUE`, a computed expression, and
    /// its extensions; a column takes `column()`.
    #[test]
    fn a_field_is_its_type_or_its_call() {
        let (_, types) = declarations();
        let p = structure(&types, "P");
        let mut f = p.fields[0].clone();
        f.default = None;
        f.description = "".into();
        assert_eq!(field_source(&f, &bare()).as_deref(), Ok("type_double()"));
        f.resolve = Some(Resolve::Context);
        f.extensions = Some(Box::new(std::collections::BTreeMap::from([(
            "k".to_string(),
            Literal::List(Box::new([
                Literal::Integer(1),
                Literal::Character("a".into()),
            ])),
        )])));
        assert_eq!(
            field_source(&f, &bare()).as_deref(),
            Ok("field(type_double(), context = TRUE, extensions = list(k = list(1L, \"a\")))")
        );
        f.extensions = None;
        f.resolve = Some(Resolve::Computed {
            expr: p.rules[0].invariant.clone(),
        });
        assert_eq!(
            field_source(&f, &bare()).as_deref(),
            Ok("field(type_double(), compute = calc(x < 10))")
        );
        let mut c = crate::ir::ColumnDef::new(p.fields[1].clone());
        c.required = false;
        assert_eq!(
            column_source(&c, &bare()).as_deref(),
            Ok("column(type_integer(), sensitive = TRUE, required = FALSE)")
        );
    }

    /// Each part without R source is refused with its record: an inherited
    /// field written alone, an extension without an R literal, a default
    /// that the host's check refuses, a rule that R reads back to no rule,
    /// a declaration's extensions, an inherited field that changes its
    /// description, and a newtype variant of another namespace's struct.
    #[test]
    fn a_part_without_r_source_is_refused() {
        let (ns, types) = declarations();
        let code = |e: SourceError| e.record(&RSyntax).code;
        let p = structure(&types, "P");
        let c = structure(&types, "C");
        assert_eq!(
            code(field_source(&c.fields[0], &bare()).unwrap_err()),
            "members_not_renderable"
        );
        let mut f = p.fields[1].clone();
        f.extensions = Some(Box::new(std::collections::BTreeMap::from([(
            "k".to_string(),
            Literal::Raw(Box::new([1])),
        )])));
        let e = field_source(&f, &bare()).unwrap_err();
        assert_eq!(
            e.record(&RSyntax).headline,
            "The extension `k` of `y` has no R literal; the declaration reads from its record."
        );
        let refuse = |_: &Literal, _: &FieldType, _: DefaultContext, _: &str| {
            Err(DefaultUnwritable::ReadsOther)
        };
        let checked = SourceContext {
            refs: References::Bare,
            check: &refuse,
            q: Some("ns::P"),
        };
        let e = field_source(&p.fields[0], &checked).unwrap_err();
        assert_eq!(
            e.record(&RSyntax).headline,
            "The default of `x` of `ns::P` (double) has an R literal that R8 reads back as \
             another value; the declaration reads from its record."
        );
        let mut s = p.clone();
        s.rules[0].invariant =
            serde_json::from_value(serde_json::json!({"<": [{"val": ["x"]}, 1, 2]}))
                .expect("an expression");
        assert_eq!(
            code(struct_source(&s, None, false, &ns, &bare()).unwrap_err()),
            "rule_not_writable"
        );
        let mut s = p.clone();
        s.extensions.insert("k".to_string(), Literal::Integer(1));
        assert_eq!(
            code(struct_source(&s, None, false, &ns, &bare()).unwrap_err()),
            "members_not_renderable"
        );
        let mut child = c.clone();
        child.fields[0].description = "Another x.".into();
        assert_eq!(
            code(struct_source(&child, Some(&p), false, &ns, &bare()).unwrap_err()),
            "inherited_field_changed"
        );
        let mut e = enumeration(&types);
        e.variants[2].kind = VariantKind::Newtype { of: q("other::Q") };
        assert_eq!(
            code(enum_source(&e, false, &ns, &bare()).unwrap_err()),
            "variant_struct_foreign"
        );
    }
}
