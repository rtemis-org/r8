//! The R source of a package's declarations, which R's generator writes into
//! `R/r8-types.R`: the file ([`document_source`]), each struct, enum, and
//! trait as the lines of its declaration ([`struct_source`], [`enum_source`],
//! [`trait_source`]), each method's parameters as `params()`
//! ([`params_source`]), each field and column as its field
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
use crate::diagnostic::messages::declaration::{DeclarationsCycle, VariantStructForeign};
use crate::diagnostic::messages::r_package::{
    DefaultNotWritable, ExtensionNotWritable, InheritedFieldChanged, MembersNotRenderable,
    NamespaceNotImported, RuleNotWritable, TableTypeNotWritable,
};
use crate::ir::{
    CharacterType, ClassSystem, ColumnDef, EnumDef, FieldDef, FieldType, IrDocument, Literal,
    MethodDef, Param, ParamDef, Resolve, ReturnType, RuleDef, StructDef, TraitDef, TypeDef,
    VariantKind, VariantValue,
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
    /// `cause -> clause`: the cause as a clause about the default, where R has
    /// a literal of it.
    pub fn clause(self) -> Option<&'static str> {
        match self {
            DefaultUnwritable::NoLiteral => None,
            DefaultUnwritable::NotEvaluated => Some("whose literal R does not evaluate"),
            DefaultUnwritable::ReadsOther => Some("whose literal R8 reads back as another value"),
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
    /// Members of a declaration, a field, a method, or a parameter that R's
    /// declaration calls do not take: a declaration's extensions or
    /// supertraits, a field's `inherited_from`, a method's rules,
    /// `stochastic`, and `has_default_impl`, and a parameter's
    /// `host_default`, `decided_default`, `compute`, and `columns_of`.
    Members {
        /// The qualified name of the declaration.
        declaration: Option<String>,
        /// The field's name, where the members are a field's.
        field: Option<String>,
        /// The method's name, where the members are a method's or one of its
        /// parameters'.
        method: Option<String>,
        /// The parameter's name, where the members are a parameter's.
        param: Option<String>,
        /// The members present.
        present: Vec<String>,
    },
    /// A table type, which R's generator does not write.
    TableType {
        /// The table type's qualified name.
        q: String,
    },
    /// Declarations of the file that name each other in a cycle.
    Cycle {
        /// The names of the cycle, its first repeated at its end.
        path: Vec<String>,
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
                    ty: crate::ir::notation::notation(ty, s),
                    clause: cause.clause().map(str::to_string),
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
                method,
                param,
                present,
            } => Diagnostic::message(
                &MembersNotRenderable {
                    declaration: declaration.clone(),
                    field: field.clone(),
                    method: method.clone(),
                    param: param.clone(),
                    present: present.clone(),
                },
                s,
            ),
            SourceError::TableType { q } => {
                Diagnostic::message(&TableTypeNotWritable { q: q.clone() }, s)
            }
            SourceError::Cycle { path } => {
                Diagnostic::message(&DeclarationsCycle { path: path.clone() }, s)
            }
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
    /// variant of an enum as `Type@variant`, a missing value of an atomic type
    /// as `NA`, and every other default by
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
        // R's `NA` is the missing value of every atomic type.
        if base.is_scalar() && matches!(l, Literal::Null) {
            return Ok("NA".to_string());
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
/// `R8::type_civil_datetime()`. An option of an atomic type is the type's call
/// with `na = TRUE`, as is a factor type whose codes may be missing, and an
/// option of any other type is `R8::optional()` of its call. A table type
/// writes each column by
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
    // The constructor's argument `na`, the last of its call.
    let (t, na) = match t {
        FieldType::Option { inner } if inner.is_scalar() => (&**inner, flag("na", true)),
        t => (t, flag("na", t.factor_missing())),
    };
    Ok(match t {
        FieldType::Logical => call("type_logical", vec![na]),
        FieldType::Raw => call("type_raw", vec![]),
        FieldType::Date => call("type_date", vec![na]),
        FieldType::Position => call("type_position", vec![na]),
        FieldType::CivilDatetime => call("type_civil_datetime", vec![na]),
        FieldType::SemiStructured => call("type_semi_structured", vec![]),
        FieldType::Posixct {
            zone,
            round_to_microsecond,
        } => call(
            "type_posixct",
            vec![
                arg("zone", zone.as_deref().map(r_string)),
                flag("round_to_microsecond", *round_to_microsecond),
                na,
            ],
        ),
        FieldType::PosixctOpen {
            round_to_microsecond,
        } => call(
            "type_posixct_open",
            vec![flag("round_to_microsecond", *round_to_microsecond), na],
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
                na,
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
                na,
            ],
        ),
        FieldType::Character(c) => {
            let mut args = character_args(c);
            args.push(na);
            call("type_character", args)
        }
        FieldType::Factor {
            levels, ordered, ..
        } => call(
            "type_factor",
            vec![
                arg("levels", Some(vector(levels.iter().map(|l| r_string(l))))),
                flag("ordered", *ordered),
                na,
            ],
        ),
        FieldType::FactorOpen { ordered, .. } => {
            call("type_factor_open", vec![flag("ordered", *ordered), na])
        }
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
                arg("min_length", min_length.map(count)),
                arg("max_length", max_length.map(count)),
                flag("unique", *unique),
            ],
        ),
        FieldType::Option { inner } => call("optional", vec![Some(type_source(inner, cx)?)]),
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
                arg("nrow", nrow.map(count)),
                arg("ncol", ncol.map(count)),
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
                    dim.as_deref().map(|d| vector(d.iter().copied().map(count))),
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

/// `count -> source`: an R integer, and from 2^31, which no R integer holds, a
/// whole double, which R8 reads as the count.
fn count(n: u32) -> String {
    match i32::try_from(n) {
        Ok(_) => format!("{n}L"),
        Err(_) => n.to_string(),
    }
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
    member_source(f, &f.ty, true, false, cx)
}

/// `(column, context) -> source`: a column as [`field_source`] writes a
/// field, with `unique = TRUE` and `required = FALSE` where the column
/// declares them, under `column()` in place of `field()`.
/// spec: R8/cleanup#the-r-source-that-the-core-writes
pub fn column_source(c: &ColumnDef, cx: &SourceContext) -> Result<String, SourceError> {
    member_source(&c.field, &c.field.ty, c.required, c.unique, cx)
}

/// `(field, type, required, unique, context) -> source`: the writer of
/// [`field_source`] and [`column_source`]; `ty`, the field's type as the host
/// declares it.
fn member_source(
    f: &FieldDef,
    ty: &FieldType,
    required: bool,
    unique: bool,
    cx: &SourceContext,
) -> Result<String, SourceError> {
    if f.inherited_from.is_some() {
        return Err(SourceError::Members {
            declaration: cx.q.map(str::to_string),
            field: Some(f.name.to_string()),
            method: None,
            param: None,
            present: vec!["inherited_from".to_string()],
        });
    }
    let mut args = vec![type_source(ty, cx)?];
    if let Some(d) = &f.default {
        let text = cx.default_text(d, ty, DefaultContext::Field, f.name.as_str())?;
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
            method: None,
            param: None,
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
    args.push(format!("version = {}", count(t.version)));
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
            method: None,
            param: None,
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
    args.push(format!("version = {}", count(t.version)));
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

/// `(method, declaration, its parameters alone) -> check`: the refusal of
/// the first member of `m`, or of one of its parameters, that R's
/// declaration calls do not take: a method's rules, its `ensures`,
/// `stochastic`, and `has_default_impl`, unless `params_only`, and a parameter's
/// `host_default`, `decided_default`, `compute`, and `columns_of`
/// (`members_not_renderable`, naming the method and the parameter).
fn method_members(m: &MethodDef, q: &str, params_only: bool) -> Result<(), SourceError> {
    let refused = |param: Option<&str>, present: Vec<&str>| SourceError::Members {
        declaration: Some(q.to_string()),
        field: None,
        method: Some(m.name.to_string()),
        param: param.map(str::to_string),
        present: present.into_iter().map(str::to_string).collect(),
    };
    let own: Vec<&str> = [
        (!m.rules.is_empty()).then_some("rules"),
        (!m.ensures.is_empty()).then_some("ensures"),
        m.stochastic.then_some("stochastic"),
        m.has_default_impl.then_some("has_default_impl"),
    ]
    .into_iter()
    .flatten()
    .collect();
    if !own.is_empty() && !params_only {
        return Err(refused(None, own));
    }
    for p in &m.params {
        let ParamDef::Full(p) = p else { continue };
        let present: Vec<&str> = [
            p.host_default.is_some().then_some("host_default"),
            p.decided_default.then_some("decided_default"),
            p.compute.is_some().then_some("compute"),
            p.columns_of.is_some().then_some("columns_of"),
        ]
        .into_iter()
        .flatten()
        .collect();
        if !present.is_empty() {
            return Err(refused(Some(p.name.as_str()), present));
        }
    }
    Ok(())
}

/// A parameter in the order of R's formals: one of the method's, or `"*"`,
/// the empty `...` that ends the positional parameters.
enum Formal<'a> {
    /// A parameter of the method.
    Param(&'a ParamDef),
    /// The empty `...` that `params()` writes as `"*"`.
    Boundary,
}

impl Formal<'_> {
    /// `formal -> name`: the parameter's name, `"*"` for the boundary.
    fn name(&self) -> &str {
        match self {
            Formal::Param(p) => p.name(),
            Formal::Boundary => "*",
        }
    }
}

/// `method -> formals`: the parameters of `m` in the order of R's formals:
/// the IR holds `...` last and the number of positional parameters in
/// `positional`, and R's formals hold `...`, or `"*"` where the method has
/// none, after the positional parameters.
fn formals(m: &MethodDef) -> Vec<Formal<'_>> {
    let Some(k) = m.positional else {
        return m.params.iter().map(Formal::Param).collect();
    };
    let (dots, rest): (Vec<&ParamDef>, Vec<&ParamDef>) =
        m.params.iter().partition(|p| p.name() == "...");
    let boundary = match dots.first() {
        Some(&d) => Formal::Param(d),
        None => Formal::Boundary,
    };
    let k = k.min(rest.len());
    (rest[..k].iter().copied().map(Formal::Param))
        .chain(std::iter::once(boundary))
        .chain(rest[k..].iter().copied().map(Formal::Param))
        .collect()
}

/// `(method, context) -> source`: the parameters of `m` as `params()`, in the
/// order of R's formals: `...` and `"*"` as strings, a typed parameter as
/// `name = arg(type, default)` with its default checked by the host's
/// read-back, and every other parameter by its name. A member of a parameter
/// that R's declaration calls do not take is refused
/// (`members_not_renderable`); the method's own members are its declaration's
/// ([`trait_source`]).
/// spec: R8/cleanup#the-r-source-that-the-core-writes
pub fn params_source(m: &MethodDef, cx: &SourceContext) -> Result<String, SourceError> {
    method_members(m, cx.q.unwrap_or_default(), true)?;
    let args = (formals(m).iter())
        .map(|f| {
            let name = f.name();
            match f {
                _ if name == "..." || name == "*" => Ok(format!("\"{name}\"")),
                Formal::Param(ParamDef::Full(p)) if p.ty.is_some() => {
                    Ok(format!("{} = {}", r_name(name), param_source(p, cx)?))
                }
                _ => Ok(r_name(name)),
            }
        })
        .collect::<Result<Vec<_>, SourceError>>()?;
    Ok(format!("{}({})", cx.refs.head("params"), args.join(", ")))
}

/// `(typed parameter, context) -> source`: `arg(type)`, or `arg(type,
/// default)` with the default's text checked by the host's read-back.
fn param_source(p: &Param, cx: &SourceContext) -> Result<String, SourceError> {
    let Some(ty) = &p.ty else {
        return Ok(r_name(&p.name));
    };
    let mut args = vec![type_source(ty, cx)?];
    if let Some(d) = &p.default {
        args.push(cx.default_text(d, ty, DefaultContext::Parameter, &p.name)?);
    }
    Ok(format!("{}({})", cx.refs.head("arg"), args.join(", ")))
}

/// `(method, context) -> arguments`: the arguments of `generic()` and
/// `trait_method()` that `m` states: its parameters, its description, the
/// parameters it dispatches on where it marks them, and its return type.
fn method_args(m: &MethodDef, cx: &SourceContext) -> Result<Vec<String>, SourceError> {
    method_members(m, cx.q.unwrap_or_default(), false)?;
    let mut args = vec![params_source(m, cx)?];
    if !m.description.is_empty() {
        args.push(format!("description = {}", r_string(&m.description)));
    }
    let marked: Vec<String> = (m.params.iter())
        .filter(|p| p.is_dispatch())
        .map(|p| r_string(p.name()))
        .collect();
    if !marked.is_empty() {
        args.push(format!("dispatch = {}", vector(marked.into_iter())));
    }
    match &m.return_type {
        Some(ReturnType::SelfType(_)) => args.push("return_type = \"Self\"".to_string()),
        Some(ReturnType::Type(t)) => args.push(format!("return_type = {}", type_source(t, cx)?)),
        None => {}
    }
    Ok(args)
}

/// `(method, sentence) -> lines`: the roxygen block of a generic: its name,
/// its description, the sentence `what`, a `@param` of each formal, its
/// `@return`, and `@export`. A parameter without a description is
/// documented by its role: `...` as the method's arguments, the empty `...`
/// that ends the positional parameters as such, a dispatched parameter as
/// the value whose type selects the method.
fn generic_roxygen(m: &MethodDef, description: &str, what: &str) -> Vec<String> {
    let first = m.params.first().map(ParamDef::name);
    let marked: Vec<&str> = (m.params.iter())
        .filter(|p| p.is_dispatch())
        .map(ParamDef::name)
        .collect();
    let dispatched: Vec<&str> = if marked.is_empty() {
        first.into_iter().collect()
    } else {
        marked
    };
    let mut lines = vec![format!("#' {}", m.name), "#'".to_string()];
    if !description.is_empty() {
        lines.extend(
            roxygen_text(description)
                .split('\n')
                .map(|l| format!("#' {l}")),
        );
        lines.push("#'".to_string());
    }
    lines.push(format!("#' {what}"));
    lines.push("#'".to_string());
    for f in formals(m) {
        let own = match &f {
            Formal::Param(ParamDef::Full(p)) => &*p.description,
            _ => "",
        };
        let (name, text) = match f.name() {
            "*" => (
                "...",
                "Must be empty. Marks the end of the positional parameters: every parameter \
                 after it is passed by its full name; an entry here is refused, naming the \
                 parameter to use."
                    .to_string(),
            ),
            n if !own.is_empty() => (n, own.to_string()),
            "..." => ("...", "Arguments of the method.".to_string()),
            n if dispatched.contains(&n) => {
                (n, "A value, whose type selects the method.".to_string())
            }
            n => (n, format!("The parameter `{n}`.")),
        };
        lines.push(format!("#' @param {name} {}", roxygen_text(&text)));
    }
    let value = match &m.return_type {
        _ if m.name.as_str().ends_with("<-") => {
            "The value with the replacement, of its type.".to_string()
        }
        None => "The result of the method.".to_string(),
        Some(ReturnType::SelfType(_)) => format!(
            "A value of the type of `{}`.",
            dispatched.first().copied().unwrap_or_default()
        ),
        Some(ReturnType::Type(t)) => format!(
            "The result of the method: {}.",
            crate::ir::notation::notation(t, &crate::problem::RSyntax).replace('`', "")
        ),
    };
    lines.push(format!("#' @return {value}"));
    lines.push("#' @export".to_string());
    lines
}

/// `(binding, function, arguments) -> lines`: `binding <- function(` with
/// one argument a line, indented by two spaces, and its closing parenthesis.
fn binding_call(binding: &str, f: &str, args: &[String], cx: &SourceContext) -> Vec<String> {
    declaring_call(format!("{} <- {}(", r_name(binding), cx.refs.head(f)), args)
}

/// `(trait, namespace, host's generics, context) -> lines`: the lines of a
/// trait's declaration in `R/r8-types.R`. The trait of a generic is
/// `name <- R8::generic(...)` with the roxygen block of the generic, whose
/// description is its method's, or else the trait's. Any other trait is
/// `Name <- R8::new_trait(...)` with each method as `trait_method()`, its
/// description, its tag, and its required fields, and then, for each method
/// whose name `s3_generic` does not mark as a generic of the host that the
/// method extends, the binding `name <- Name@name` with its roxygen block. A
/// trait with supertraits, and a method or a parameter with a member that R's
/// declaration calls do not take, is refused (`members_not_renderable`).
/// spec: R8/cleanup#the-r-source-that-the-core-writes
pub fn trait_source(
    t: &TraitDef,
    ns: &Name,
    s3_generic: &dyn Fn(&str) -> bool,
    cx: &SourceContext,
) -> Result<Vec<String>, SourceError> {
    let q = format!("{ns}::{}", t.name);
    let cx = &SourceContext { q: Some(&q), ..*cx };
    if !t.supertraits.is_empty() {
        return Err(SourceError::Members {
            declaration: Some(q.clone()),
            field: None,
            method: None,
            param: None,
            present: vec!["supertraits".to_string()],
        });
    }
    if let (true, Some(m)) = (t.generic, t.methods.first()) {
        let description = match m.description.as_str() {
            "" => t.description.as_str(),
            d => d,
        };
        let mut m = m.clone();
        m.description = description.to_string();
        let mut args = vec![r_string(m.name.as_str())];
        args.extend(method_args(&m, cx)?);
        let what = format!("The generic `{q}`, declared in Rust.");
        let mut lines = generic_roxygen(&m, description, &what);
        lines.extend(binding_call(m.name.as_str(), "generic", &args, cx));
        return Ok(split_lines(lines));
    }
    let methods = (t.methods.iter())
        .map(|m| {
            Ok(format!(
                "{} = {}({})",
                r_name(m.name.as_str()),
                cx.refs.head("trait_method"),
                method_args(m, cx)?.join(", ")
            ))
        })
        .collect::<Result<Vec<_>, SourceError>>()?;
    let mut args = vec![
        r_string(t.name.as_str()),
        format!("methods = list(\n    {}\n  )", methods.join(",\n    ")),
    ];
    if !t.description.is_empty() {
        args.push(format!("description = {}", r_string(&t.description)));
    }
    if let Some(tag) = &t.tag {
        args.push(format!("tag = {}", r_string(tag.as_str())));
    }
    if !t.required_fields.is_empty() {
        let required = (t.required_fields.iter())
            .map(|f| {
                let ty = type_source(&f.ty, cx)?;
                let field = match &*f.description {
                    "" => ty,
                    d => format!(
                        "{}({ty}, description = {})",
                        cx.refs.head("field"),
                        r_string(d)
                    ),
                };
                Ok(format!("{} = {field}", r_name(f.name.as_str())))
            })
            .collect::<Result<Vec<_>, SourceError>>()?;
        args.push(format!("required_fields = list({})", required.join(", ")));
    }
    let mut lines = roxygen_head(t.name.as_str(), &t.description, "trait", &q);
    lines.push("#' @return The trait object.".to_string());
    lines.push("#' @export".to_string());
    lines.extend(binding_call(t.name.as_str(), "new_trait", &args, cx));
    let what = format!("A generic of the trait `{q}`.");
    for m in t.methods.iter().filter(|m| !s3_generic(m.name.as_str())) {
        lines.push(String::new());
        lines.extend(generic_roxygen(m, &m.description, &what));
        lines.push(format!(
            "{} <- {}@{}",
            r_name(m.name.as_str()),
            r_name(t.name.as_str()),
            r_name(m.name.as_str())
        ));
    }
    Ok(split_lines(lines))
}

/// `(field type, names) -> names`: the names of the types and the traits
/// that `t` refers to, in the order of its members.
fn type_refs<'a>(t: &'a FieldType, out: &mut Vec<&'a QualifiedName>) {
    match t {
        FieldType::Named { name } => out.push(name),
        FieldType::Dyn { r#trait } => out.push(r#trait),
        FieldType::Subtype { of } | FieldType::MatrixOf { of } | FieldType::TableOf { of } => {
            out.push(of)
        }
        FieldType::Vec { element, .. }
        | FieldType::Matrix { element, .. }
        | FieldType::SparseMatrix { element, .. }
        | FieldType::Array { element, .. } => type_refs(element, out),
        FieldType::Option { inner } => type_refs(inner, out),
        FieldType::BtreeMap { value, .. } | FieldType::IndexMap { value, .. } => {
            type_refs(value, out)
        }
        FieldType::Table { columns, .. } => {
            for c in columns.iter() {
                type_refs(&c.field.ty, out);
            }
        }
        _ => {}
    }
}

/// A declaration of the file: a type or a trait.
#[derive(Clone, Copy)]
enum Declared<'a> {
    /// A struct, an enum, or a table type.
    Type(&'a TypeDef),
    /// A trait.
    Trait(&'a TraitDef),
}

impl<'a> Declared<'a> {
    /// `declaration -> name`.
    fn name(&self) -> &'a Name {
        match *self {
            Declared::Type(t) => t.name(),
            Declared::Trait(t) => &t.name,
        }
    }

    /// `declaration -> names`: the names that the declaration refers to: a
    /// struct's parent, then the types of its fields; each variant's struct
    /// or fields; and each method's parameter and return types, then the
    /// types of the required fields.
    fn refs(&self) -> Vec<&'a QualifiedName> {
        let mut out = Vec::new();
        match *self {
            Declared::Type(TypeDef::Struct(s)) => {
                out.extend(s.extends.as_ref());
                for f in &s.fields {
                    type_refs(&f.ty, &mut out);
                }
            }
            Declared::Type(TypeDef::Enum(e)) => {
                for v in &e.variants {
                    match &v.kind {
                        VariantKind::Unit => {}
                        VariantKind::Newtype { of } => out.push(of),
                        VariantKind::Struct { fields, .. } => {
                            for f in fields {
                                type_refs(&f.ty, &mut out);
                            }
                        }
                    }
                }
            }
            Declared::Type(TypeDef::Table(t)) => {
                for c in t.columns.iter() {
                    type_refs(&c.field.ty, &mut out);
                }
            }
            Declared::Trait(t) => {
                for m in &t.methods {
                    for p in m.params.iter().filter_map(ParamDef::ty) {
                        type_refs(p, &mut out);
                    }
                    if let Some(ReturnType::Type(r)) = &m.return_type {
                        type_refs(r, &mut out);
                    }
                }
                for f in &t.required_fields {
                    type_refs(&f.ty, &mut out);
                }
            }
        }
        out
    }
}

/// `(declarations, namespace) -> declarations`: the declarations in an
/// order that declares each after the declarations of `ns` that it names,
/// by a depth-first walk in the order given; declarations that name each
/// other in a cycle are refused (`declarations_cycle`).
fn declaration_order<'a>(
    declared: &[Declared<'a>],
    ns: &Name,
) -> Result<Vec<Declared<'a>>, SourceError> {
    let names: Vec<&str> = declared.iter().map(|d| d.name().as_str()).collect();
    let deps: Vec<Vec<usize>> = (declared.iter())
        .map(|d| {
            let mut out: Vec<usize> = Vec::new();
            for q in d.refs().into_iter().filter(|q| q.namespace == *ns) {
                let i = names.iter().position(|n| *n == q.name.as_str());
                if let Some(i) = i.filter(|i| !out.contains(i)) {
                    out.push(i);
                }
            }
            out
        })
        .collect();
    fn visit(
        i: usize,
        path: &mut Vec<usize>,
        deps: &[Vec<usize>],
        names: &[&str],
        out: &mut Vec<usize>,
    ) -> Result<(), SourceError> {
        if out.contains(&i) {
            return Ok(());
        }
        if path.contains(&i) {
            let cycle = path.iter().chain(std::iter::once(&i));
            return Err(SourceError::Cycle {
                path: cycle.map(|&j| names[j].to_string()).collect(),
            });
        }
        path.push(i);
        for &d in &deps[i] {
            visit(d, path, deps, names, out)?;
        }
        path.pop();
        out.push(i);
        Ok(())
    }
    let mut out = Vec::new();
    for i in 0..declared.len() {
        visit(i, &mut Vec::new(), &deps, &names, &mut out)?;
    }
    Ok(out.into_iter().map(|i| declared[i]).collect())
}

/// What [`document_source`] reads beside the document: the host's facts and
/// the declarations of other namespaces.
pub struct DocumentFacts<'a> {
    /// The package.
    pub package: &'a str,
    /// Whether a type of the document has a codec, which `storage = "rust"`
    /// states.
    pub rust_stored: &'a dyn Fn(&QualifiedName) -> bool,
    /// Whether a method's name is a generic of the host that the method
    /// extends, which the file binds no generic of.
    pub s3_generic: &'a dyn Fn(&str) -> bool,
    /// The struct that a struct of the document extends, of any namespace.
    pub parent: &'a dyn Fn(&QualifiedName) -> Option<&'a StructDef>,
}

/// `(document, facts, context) -> lines`: the lines of `R/r8-types.R`: its
/// header, which names the package and the generator, and each type and
/// trait of `doc` after the declarations it names ([`struct_source`],
/// [`enum_source`], [`trait_source`]), each block after an empty line. A
/// table type is refused (`table_type_not_writable`), and so is a part
/// without R source.
/// spec: R8/cleanup#the-r-source-that-the-core-writes
pub fn document_source(
    doc: &IrDocument,
    facts: &DocumentFacts,
    cx: &SourceContext,
) -> Result<Vec<String>, SourceError> {
    let ns = &doc.namespace;
    let declared: Vec<Declared> = (doc.types.iter().map(Declared::Type))
        .chain(doc.traits.iter().map(Declared::Trait))
        .collect();
    let mut lines = vec![
        "# r8-types.R".to_string(),
        format!("# ::{}::", facts.package),
        "# R8::r8document_rust() writes this file from the R8 declarations in".to_string(),
        "# the package's Rust code, and replaces it when they change.".to_string(),
    ];
    for d in declaration_order(&declared, ns)? {
        let q = QualifiedName::new(ns.clone(), d.name().clone());
        let block = match d {
            Declared::Type(TypeDef::Struct(s)) => {
                let parent = s.extends.as_ref().and_then(|p| (facts.parent)(p));
                struct_source(s, parent, (facts.rust_stored)(&q), ns, cx)?
            }
            Declared::Type(TypeDef::Enum(e)) => enum_source(e, (facts.rust_stored)(&q), ns, cx)?,
            Declared::Type(TypeDef::Table(_)) => {
                return Err(SourceError::TableType { q: q.to_string() });
            }
            Declared::Trait(t) => trait_source(t, ns, facts.s3_generic, cx)?,
        };
        lines.push(String::new());
        lines.extend(block);
    }
    Ok(lines)
}

#[cfg(test)]
mod tests {
    use super::{
        DefaultContext, DefaultUnwritable, DocumentFacts, ParamDef, References, Resolve,
        SourceContext, SourceError, VariantKind, column_source, default_source, document_source,
        enum_source, field_source, params_source, struct_source, trait_source, type_source,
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
                "R code cannot write the default of `bytes` in `ns::S` (raw); R8 reads the declaration from its record."
            )
        );
        assert_eq!(
            e(None, None, DefaultUnwritable::NotEvaluated)
                .record(&RSyntax)
                .headline,
            "R code cannot write a default (raw), whose literal R does not evaluate; R8 reads the declaration from its record."
        );
        assert_eq!(
            e(Some("ns::f"), None, DefaultUnwritable::ReadsOther)
                .record(&RSyntax)
                .headline,
            "R code cannot write a default in `ns::f` (raw), whose literal R8 reads back as another value; R8 reads the declaration from its record."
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
                "R8::type_factor_open(na = TRUE)",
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
                "R8::type_date(na = TRUE)",
            ),
            (
                json!({"kind": "option", "inner": {"kind": "logical"}}),
                "R8::type_logical(na = TRUE)",
            ),
            (
                json!({"kind": "option", "inner": {"kind": "position"}}),
                "R8::type_position(na = TRUE)",
            ),
            (
                json!({"kind": "option", "inner": {"kind": "civil_datetime"}}),
                "R8::type_civil_datetime(na = TRUE)",
            ),
            (
                json!({"kind": "option", "inner": {"kind": "posixct", "zone": "UTC"}}),
                r#"R8::type_posixct(zone = "UTC", na = TRUE)"#,
            ),
            (
                json!({"kind": "option", "inner": {"kind": "posixct_open"}}),
                "R8::type_posixct_open(na = TRUE)",
            ),
            (
                json!({"kind": "option", "inner": {"kind": "integer", "min": 0, "whole_doubles": true}}),
                "R8::type_integer(min = 0L, whole_doubles = TRUE, na = TRUE)",
            ),
            (
                json!({"kind": "option", "inner": {"kind": "double", "nan": true}}),
                "R8::type_double(nan = TRUE, na = TRUE)",
            ),
            (
                json!({"kind": "option", "inner": {"kind": "character", "pattern": "^a"}}),
                r#"R8::type_character(pattern = "^a", na = TRUE)"#,
            ),
            // A factor whose codes may be missing, and an absent factor.
            (
                json!({"kind": "option", "inner": {"kind": "factor", "levels": ["a", "b"], "missing": true}}),
                r#"R8::optional(R8::type_factor(levels = c("a", "b"), na = TRUE))"#,
            ),
            (
                json!({"kind": "option", "inner": {"kind": "raw"}}),
                "R8::optional(R8::type_raw())",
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
            // A count that no R integer holds is a double.
            (
                json!({"kind": "array", "element": {"kind": "raw"}, "dim": [2_147_483_647, 2_147_483_648_u32]}),
                "R8::type_array(type = R8::type_raw(), dim = c(2147483647L, 2147483648))",
            ),
            (
                json!({"kind": "vec", "element": {"kind": "raw"}, "max_length": u32::MAX}),
                "R8::type_vec(R8::type_raw(), max_length = 4294967295)",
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
                {"name": "b", "type": {"kind": "double"}, "required": false},
                {"name": "g", "type": {"kind": "factor_open", "missing": true}}
            ],
            "open": true,
            "rules": [{"invariant": {"<": [{"val": ["b"]}, 1]}}]
        }));
        assert_eq!(
            type_source(&t, &bare()).as_deref(),
            Ok(concat!(
                "type_table(columns = list(a = column(type_logical(), unique = TRUE), ",
                "b = column(type_double(), required = FALSE), ",
                "g = type_factor_open(na = TRUE)), open = TRUE, ",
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
            "R code cannot write the extension `k` of `y`; R8 reads the declaration from its record."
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
            "R code cannot write the default of `x` in `ns::P` (double), whose literal R8 reads \
             back as another value; R8 reads the declaration from its record."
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

    /// A package's traits: one with methods, a description, a tag, and
    /// required fields, and generics with a typed parameter of each default,
    /// marked dispatch, the boundary of the positional parameters, and a
    /// replacement method.
    const TRAITS: &str = r#"{"$ir": 1, "namespace": "ns", "types": [
        {"kind": "struct", "name": "P", "version": 1, "fields": [
            {"name": "a", "type": {"kind": "double"}}]}],
     "traits": [
        {"name": "Figure", "description": "A figure.", "tag": "kind", "methods": [
            {"name": "area", "description": "The area.", "params": ["x"],
             "return_type": {"kind": "double"}},
            {"name": "scaled", "params": ["x",
                {"name": "by", "type": {"kind": "double", "min": 0}, "default": 1,
                 "description": "The factor."}, "..."],
             "return_type": "Self"},
            {"name": "format", "params": ["x", "..."]}],
         "required_fields": [
            {"name": "name", "type": {"kind": "character"}},
            {"name": "size", "type": {"kind": "option", "inner": {"kind": "integer"}},
             "description": "The size."}]},
        {"name": "tune", "description": "Tunes a model.", "generic": true, "methods": [
            {"name": "tune", "params": ["object",
                {"name": "p", "type": {"kind": "named", "name": "ns::P"}},
                {"name": "q", "type": {"kind": "option", "inner": {"kind": "named", "name": "ns::P"}},
                 "default": null}]}]},
        {"name": "near", "generic": true, "methods": [
            {"name": "near", "params": [{"name": "x", "dispatch": true},
                {"name": "y", "dispatch": true}, "by"]}]},
        {"name": "fit", "generic": true, "methods": [
            {"name": "fit", "params": ["x", {"name": "n", "type": {"kind": "integer"}, "default": 1}],
             "positional": 1}]},
        {"name": "with_size", "generic": true, "methods": [
            {"name": "size<-", "params": ["x",
                {"name": "value", "type": {"kind": "integer", "min": 1}}]}]}]}"#;

    fn traits() -> crate::ir::IrDocument {
        crate::ir::IrDocument::from_json(TRAITS, &crate::rules::NoLookup).expect("a document")
    }

    fn declared_trait(doc: &crate::ir::IrDocument, name: &str) -> crate::ir::TraitDef {
        (doc.traits.iter())
            .find(|t| t.name.as_str() == name)
            .cloned()
            .expect("the trait")
    }

    /// A method's parameters are `params()` in the order of R's formals:
    /// `...` and the boundary `"*"` as strings, a typed parameter as `arg()`
    /// with its default, `NULL` of an optional type included, and R8's
    /// functions and the names of types bare in the text that
    /// `check_signatures()` compares.
    #[test]
    fn a_methods_parameters_are_params() {
        let doc = traits();
        let bindings = HashMap::new();
        let cx = SourceContext {
            refs: References::Package {
                namespace: &doc.namespace,
                bindings: &bindings,
            },
            check: &no_check,
            q: None,
        };
        let method = |t: &str, i: usize| declared_trait(&doc, t).methods[i].clone();
        assert_eq!(
            params_source(&method("Figure", 1), &cx).as_deref(),
            Ok(r#"R8::params(x, by = R8::arg(R8::type_double(min = 0), 1), "...")"#)
        );
        assert_eq!(
            params_source(&method("fit", 0), &cx).as_deref(),
            Ok(r#"R8::params(x, "*", n = R8::arg(R8::type_integer(), 1L))"#)
        );
        assert_eq!(
            params_source(&method("tune", 0), &cx).as_deref(),
            Ok("R8::params(object, p = R8::arg(P), q = R8::arg(R8::optional(P), NULL))")
        );
        assert_eq!(
            params_source(&method("tune", 0), &bare()).as_deref(),
            Ok("params(object, p = arg(P), q = arg(optional(P), NULL))")
        );
        assert_eq!(
            params_source(&method("near", 0), &bare()).as_deref(),
            Ok("params(x, y, by)")
        );
        // A method's own members are its declaration's: the parameters of a
        // stochastic method are written.
        let mut stochastic = method("near", 0);
        stochastic.stochastic = true;
        assert_eq!(
            params_source(&stochastic, &bare()).as_deref(),
            Ok("params(x, y, by)")
        );
    }

    /// A trait is `new_trait()` with each method as `trait_method()`, and a
    /// binding of each generic that the host does not hold; the trait of a
    /// generic is `generic()`, with the trait's description where its method
    /// has none.
    #[test]
    fn a_trait_is_its_lines() {
        let doc = traits();
        let ns = &doc.namespace;
        let bindings = HashMap::new();
        let cx = SourceContext {
            refs: References::Package {
                namespace: ns,
                bindings: &bindings,
            },
            check: &no_check,
            q: None,
        };
        let s3 = |n: &str| n == "format";
        let lines = trait_source(&declared_trait(&doc, "Figure"), ns, &s3, &cx).unwrap();
        assert_eq!(
            lines,
            [
                "#' Figure",
                "#'",
                "#' A figure.",
                "#'",
                "#' The trait `ns::Figure`, declared in Rust.",
                "#'",
                "#' @return The trait object.",
                "#' @export",
                "Figure <- R8::new_trait(",
                "  \"Figure\",",
                "  methods = list(",
                "    area = R8::trait_method(R8::params(x), description = \"The area.\", \
                 return_type = R8::type_double()),",
                "    scaled = R8::trait_method(R8::params(x, by = R8::arg(R8::type_double(min = 0), \
                 1), \"...\"), return_type = \"Self\"),",
                "    format = R8::trait_method(R8::params(x, \"...\"))",
                "  ),",
                "  description = \"A figure.\",",
                "  tag = \"kind\",",
                "  required_fields = list(name = R8::type_character(), size = \
                 R8::field(R8::type_integer(na = TRUE), description = \"The size.\"))",
                ")",
                "",
                "#' area",
                "#'",
                "#' The area.",
                "#'",
                "#' A generic of the trait `ns::Figure`.",
                "#'",
                "#' @param x A value, whose type selects the method.",
                "#' @return The result of the method: double.",
                "#' @export",
                "area <- Figure@area",
                "",
                "#' scaled",
                "#'",
                "#' A generic of the trait `ns::Figure`.",
                "#'",
                "#' @param x A value, whose type selects the method.",
                "#' @param by The factor.",
                "#' @param ... Arguments of the method.",
                "#' @return A value of the type of `x`.",
                "#' @export",
                "scaled <- Figure@scaled",
            ]
        );
        let none = |_: &str| false;
        assert_eq!(
            trait_source(&declared_trait(&doc, "tune"), ns, &none, &cx).unwrap(),
            [
                "#' tune",
                "#'",
                "#' Tunes a model.",
                "#'",
                "#' The generic `ns::tune`, declared in Rust.",
                "#'",
                "#' @param object A value, whose type selects the method.",
                "#' @param p The parameter `p`.",
                "#' @param q The parameter `q`.",
                "#' @return The result of the method.",
                "#' @export",
                "tune <- R8::generic(",
                "  \"tune\",",
                "  R8::params(object, p = R8::arg(P), q = R8::arg(R8::optional(P), NULL)),",
                "  description = \"Tunes a model.\"",
                ")",
            ]
        );
        let near = trait_source(&declared_trait(&doc, "near"), ns, &none, &cx).unwrap();
        assert_eq!(
            near[4..],
            [
                "#' @param x A value, whose type selects the method.",
                "#' @param y A value, whose type selects the method.",
                "#' @param by The parameter `by`.",
                "#' @return The result of the method.",
                "#' @export",
                "near <- R8::generic(",
                "  \"near\",",
                "  R8::params(x, y, by),",
                "  dispatch = c(\"x\", \"y\")",
                ")",
            ]
        );
        let fit = trait_source(&declared_trait(&doc, "fit"), ns, &none, &cx).unwrap();
        assert_eq!(
            fit[5],
            "#' @param ... Must be empty. Marks the end of the positional parameters: every \
             parameter after it is passed by its full name; an entry here is refused, naming the \
             parameter to use."
        );
        let size = trait_source(&declared_trait(&doc, "with_size"), ns, &none, &cx).unwrap();
        assert_eq!(size[0], "#' size<-");
        assert_eq!(
            size[6..],
            [
                "#' @return The value with the replacement, of its type.",
                "#' @export",
                "`size<-` <- R8::generic(",
                "  \"size<-\",",
                "  R8::params(x, value = R8::arg(R8::type_integer(min = 1L)))",
                ")",
            ]
        );
    }

    /// A member that R's declaration calls do not take is refused, naming
    /// the field, the method, or the parameter of the method that declares
    /// it, and the declaration's supertraits are refused by its name.
    #[test]
    fn a_member_without_r_source_names_its_place() {
        let doc = traits();
        let ns = &doc.namespace;
        let none = |_: &str| false;
        let headline = |t: &crate::ir::TraitDef| {
            trait_source(t, ns, &none, &bare())
                .unwrap_err()
                .record(&RSyntax)
                .headline
        };
        let figure = declared_trait(&doc, "Figure");
        let mut t = figure.clone();
        t.methods[1].stochastic = true;
        assert_eq!(
            headline(&t),
            "The method `scaled` of `ns::Figure` declares `stochastic`, which the R declaration \
             calls do not take."
        );
        let mut t = figure.clone();
        t.methods[1].rules = structure(&declarations().1, "P").rules;
        t.methods[1].ensures = t.methods[1].rules.clone();
        t.methods[1].has_default_impl = true;
        assert_eq!(
            headline(&t),
            "The method `scaled` of `ns::Figure` declares `rules`, `ensures`, `has_default_impl`, which \
             the R declaration calls do not take."
        );
        for (member, set) in [
            ("host_default", 0),
            ("decided_default", 1),
            ("columns_of", 2),
        ] {
            let mut t = figure.clone();
            let ParamDef::Full(p) = &mut t.methods[1].params[1] else {
                panic!("a typed parameter")
            };
            match set {
                0 => {
                    p.host_default = Some(crate::ir::HostDefault {
                        host: "r".into(),
                        text: "1".into(),
                    })
                }
                1 => p.decided_default = true,
                _ => p.columns_of = Some("x".into()),
            }
            assert_eq!(
                headline(&t),
                format!(
                    "The parameter `by` of `scaled` of `ns::Figure` declares `{member}`, which \
                     the R declaration calls do not take."
                )
            );
        }
        let mut t = figure.clone();
        t.supertraits.push(q("ns::Shape"));
        assert_eq!(
            headline(&t),
            "`ns::Figure` declares `supertraits`, which the R declaration calls do not take."
        );
        let (_, types) = declarations();
        let c = structure(&types, "C");
        assert_eq!(
            field_source(&c.fields[0], &bare())
                .unwrap_err()
                .record(&RSyntax)
                .headline,
            "The field `x` declares `inherited_from`, which the R declaration calls do not take."
        );
    }

    /// A package's declarations in the order of the file: each after the
    /// declarations of its namespace that it names.
    const ORDERED: &str = r#"{"$ir": 1, "namespace": "ns", "types": [
        {"kind": "struct", "name": "C", "version": 1, "extends": "ns::A", "fields": [
            {"name": "e", "type": {"kind": "named", "name": "ns::E"}}]},
        {"kind": "struct", "name": "A", "version": 1, "fields": []},
        {"kind": "enum", "name": "E", "tag": "type", "version": 1, "variants": [
            {"name": "One", "kind": "unit"}]}],
     "traits": [
        {"name": "g", "generic": true, "methods": [
            {"name": "g", "params": [{"name": "x", "type": {"kind": "named", "name": "ns::C"}}]}]}]}"#;

    /// The file is its header and each declaration after those it names,
    /// each block after an empty line; declarations that name each other in
    /// a cycle, and a table type, are refused.
    #[test]
    fn a_document_is_its_declarations_in_order() {
        let doc =
            crate::ir::IrDocument::from_json(ORDERED, &crate::rules::NoLookup).expect("a document");
        let ns = &doc.namespace;
        let bindings = HashMap::new();
        let cx = SourceContext {
            refs: References::Package {
                namespace: ns,
                bindings: &bindings,
            },
            check: &no_check,
            q: None,
        };
        let stored = |q: &QualifiedName| q.name.as_str() == "E";
        let none = |_: &str| false;
        let types = doc.types.clone();
        let parent = |q: &QualifiedName| {
            types.iter().find_map(|t| match t {
                crate::ir::TypeDef::Struct(s) if s.name == q.name => Some(s),
                _ => None,
            })
        };
        let facts = DocumentFacts {
            package: "pkg",
            rust_stored: &stored,
            s3_generic: &none,
            parent: &parent,
        };
        let lines = document_source(&doc, &facts, &cx).unwrap();
        assert_eq!(
            lines[..5],
            [
                "# r8-types.R",
                "# ::pkg::",
                "# R8::r8document_rust() writes this file from the R8 declarations in",
                "# the package's Rust code, and replaces it when they change.",
                "",
            ]
        );
        let heads: Vec<&str> = (lines.iter())
            .filter(|l| l.contains(" <- R8::"))
            .map(|l| l.split(' ').next().unwrap_or_default())
            .collect();
        assert_eq!(heads, ["A", "E", "C", "g"]);
        assert!(lines.contains(&"  storage = \"rust\"".to_string()));
        assert_eq!(lines.iter().filter(|l| l.is_empty()).count(), 4);
        let mut cyclic = doc.clone();
        if let crate::ir::TypeDef::Struct(a) = &mut cyclic.types[1] {
            let mut f = structure(&doc.types, "C").fields[0].clone();
            f.name = Name::new("c").unwrap();
            f.ty = FieldType::Named { name: q("ns::C") };
            a.fields.push(f);
        }
        let e = document_source(&cyclic, &facts, &cx).unwrap_err();
        assert_eq!(
            e.record(&RSyntax).headline,
            "The declarations `C` -> `A` -> `C` name each other in a cycle."
        );
        let table = crate::ir::IrDocument::from_json(
            r#"{"$ir": 1, "namespace": "ns", "types": [{"kind": "table", "name": "T",
                "version": 1, "columns": [{"name": "a", "type": {"kind": "double"}}]}]}"#,
            &crate::rules::NoLookup,
        )
        .expect("a document");
        let e = document_source(&table, &facts, &cx).unwrap_err();
        let d = e.record(&RSyntax);
        assert_eq!(d.code, "table_type_not_writable");
        assert!(d.headline.starts_with("`ns::T` is a table type, which "));
    }
}
