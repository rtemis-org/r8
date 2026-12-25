//! The declaration of a struct or an enum, read from the objects the user
//! passes to `new_struct()` and `new_enum()`, and declared in one crossing.
//!
//! A field is read from its name and its object: an `r8_field` from
//! `field()`, an `r8_field_type`, or an R8 type object. A default becomes
//! its JSON form here, through `rtemis_r8::ir::build`. A problem of reading
//! has a code, a JSON Pointer path, and a message, as the declaration check's
//! problems do.
//! spec: R8/class-system#declaring-types-in-r

use std::collections::{BTreeMap, HashMap, HashSet};

use extendr_api::prelude::*;
use extendr_ffi::{SEXP, SEXPTYPE, VECTOR_ELT};
use rtemis_r8::diagnostic::Object;
use rtemis_r8::ir::build::{
    BuildError, Members, ParentSpec, TypeCall, check_parent, check_type_members,
};
use rtemis_r8::ir::{
    DeclError, EnumDef, FieldDef, FieldType, Literal, RuleDef, StructDef, TableDef, TypeDef,
    VariantDef,
};
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::rules::TypeLookup;

use crate::diagnostic::given_of;
use crate::fieldtype::field_type;
use crate::rview::{
    attr, attr_string, inherits, is_null, sexptype, string_elt, sym_names, sym_r8_name,
    sym_r8_storage, xlen,
};

/// A problem of reading a declaration, worded by the core in R's syntax
/// ([`DeclError::message_in`]). spec: R8/cleanup#typed-messages
pub(crate) type Read<T> = std::result::Result<T, DeclError>;

/// The name `s` of a declared column ([`Name::column`]).
fn column_name(s: &str, path: &str) -> Read<Name> {
    Name::column(s).map_err(|e| DeclError::of_name(path, e))
}

fn name(s: &str, path: &str) -> Read<Name> {
    Name::new(s).map_err(|e| DeclError::of_name(path, e))
}

fn read<T: serde::de::DeserializeOwned>(x: SEXP, path: &str) -> Read<T> {
    crate::irde::from_r(x).map_err(|e| e.problem_at(path))
}

/// The member `key` of a named list, or `NULL`, which a list without names
/// and an object that is no list give too.
pub(crate) fn member(x: SEXP, key: &str) -> SEXP {
    crate::rview::list_member(x, key).unwrap_or_else(crate::rview::nil)
}

/// The names and elements of a list: `""` for an element without a name; the
/// elements of another vector are `NULL`.
pub(crate) fn entries(x: SEXP) -> Vec<(String, SEXP)> {
    let names = attr(x, sym_names());
    let named = !is_null(names);
    (0..xlen(x))
        .map(|i| {
            (
                named
                    .then(|| string_elt(names, i))
                    .flatten()
                    .map(|s| s.into_owned())
                    .unwrap_or_default(),
                crate::rview::list_elt(x, i),
            )
        })
        .collect()
}

pub(crate) fn is_true(x: SEXP) -> bool {
    sexptype(x) == SEXPTYPE::LGLSXP && xlen(x) == 1 && unsafe { *extendr_ffi::LOGICAL(x) } == 1
}

pub(crate) fn one_string(x: SEXP) -> Option<String> {
    (sexptype(x) == SEXPTYPE::STRSXP && xlen(x) == 1)
        .then(|| string_elt(x, 0).map(|s| s.into_owned()))
        .flatten()
}

/// `character -> names`: the elements of a character vector, an `NA` as an
/// empty name; none for another object.
pub(crate) fn names_of(x: SEXP) -> Vec<String> {
    let all = crate::rview::strings(x).into_iter();
    all.map(|s| s.map(|s| s.into_owned()).unwrap_or_default())
        .collect()
}

/// The default `x` of `name`, a field or parameter of type `ty`, as the
/// literal of its type (`rtemis_r8::ir::Literal::of()`): an R value of the
/// type, read through the value-access trait after validation.
/// At an option, `NULL` and, for a scalar type, its missing value, R's
/// `NA` of any type included, are [`Literal::Null`].
/// spec: R8/class-system#typed-literals
pub(crate) fn default_value(
    x: SEXP,
    ty: &FieldType,
    lookup: &(impl TypeLookup + Sized),
    path: &str,
    name: &str,
) -> Read<Literal> {
    match ty {
        FieldType::Option { inner }
            if is_null(x) || (inner.is_scalar() && crate::rview::missing_one(x, inner)) =>
        {
            Ok(Literal::Null)
        }
        FieldType::Option { inner, .. } => {
            default_value(x, inner, lookup, path, name).map_err(DeclError::of_option)
        }
        // A list, each item read by the element's type.
        FieldType::Vec { element, .. } if sexptype(x) == SEXPTYPE::VECSXP => (0..xlen(x))
            .map(|i| {
                let e = unsafe { VECTOR_ELT(x, i as isize) };
                default_value(e, element, lookup, &format!("{path}/{i}"), name)
                    .map_err(|e| e.of_item(i as u64))
            })
            .collect::<Read<Vec<_>>>()
            .map(|v| Literal::List(v.into_boxed_slice())),
        FieldType::Named { name: ty } if !crate::value::is_value(x) => {
            Err(DeclError::default_not_value(path, name, ty).with_received(given_of(x)))
        }
        FieldType::HostClass { .. } => Err(DeclError::default_host_class(path, name, ty)),
        _ => {
            let lookup: &dyn TypeLookup = lookup;
            let view = crate::rview::RView::Whole(x);
            let errors = crate::construct::with_cache(|cache| {
                crate::checks::validate_field_access(view, ty, lookup, cache)
            });
            match errors.into_iter().find(|e| !e.is_unknown_type()) {
                Some(e) if xlen(x) == 1 => {
                    Err(DeclError::default_refused(path, name, e).of_one_value())
                }
                Some(e) => Err(DeclError::default_refused(path, name, e)),
                None => Literal::of(view, ty, lookup)
                    .map_err(|e| DeclError::default_unwritten(path, name, e)),
            }
        }
    }
}

/// The field type or the R8 type `x` at `path`, or its refusal, which states
/// what `x` is and, for a function of R8 that builds a type, its call.
fn type_at(x: SEXP, path: &str) -> Read<FieldType> {
    field_type(x).map_err(|e| {
        let mut given = given_of(x);
        if matches!(given.object, Object::Function) {
            let call = lang!("type_call_of", unsafe { Robj::from_sexp(x) });
            given.text = evaluated("asNamespace(\"R8\")")
                .and_then(|ns| crate::params::try_eval(unsafe { call.get() }, unsafe { ns.get() }))
                .and_then(|text| one_string(unsafe { text.get() }));
        }
        DeclError::of_build(path, e).with_received(given)
    })
}

/// A field from its name and the user's object; `column` admits a
/// `column()`, whose own members the caller reads.
fn field_def(
    n: &str,
    x: SEXP,
    lookup: &impl TypeLookup,
    path: &str,
    column: bool,
    in_table: bool,
) -> Read<FieldDef> {
    if !column && inherits(x, "r8_column") {
        return Err(DeclError::of_build(path, BuildError::ColumnOutsideTable));
    }
    let n = if in_table {
        column_name(n, &format!("{path}/name"))?
    } else {
        name(n, &format!("{path}/name"))?
    };
    let type_path = format!("{path}/type");
    if !inherits(x, "r8_field") {
        return Ok(FieldDef::new(n, type_at(x, &type_path)?));
    }
    let ty = type_at(member(x, "type"), &type_path)?;
    let d = member(x, "default");
    // `NA` is the default of a field of an option of a scalar type; `NULL`
    // is no default of a type that admits it, and refused at another
    // (`rtemis_r8::ir::field_default_null()`).
    let default = if is_true(member(x, "has_default")) {
        let at = format!("{path}/default");
        if !is_null(d) {
            let d = default_value(d, &ty, lookup, &at, n.as_str())?;
            rtemis_r8::ir::field_default(Some(Box::new(d)), &ty)
        } else if let Some(e) = rtemis_r8::ir::field_default_null(&ty, n.as_str(), &at, in_table) {
            return Err(e);
        } else {
            None
        }
    } else {
        None
    };
    // Each value of an extension is a value of `type_semi_structured()`, validated as
    // one and read through the typed view: R's integer is an integer, its
    // double a double, and a named list a map.
    // spec: R8/class-system#free-form-values
    let ext = member(x, "extensions");
    let extensions = if is_null(ext) {
        None
    } else {
        let at = format!("{path}/extensions");
        let view = crate::rview::RView::Whole(ext);
        let read = rtemis_r8::semi_structured::host_extensions(view, &at, lookup, &RSyntax)?;
        Some(Box::new(read))
    };
    Ok(FieldDef {
        name: n,
        ty,
        default,
        description: one_string(member(x, "description"))
            .unwrap_or_default()
            .into_boxed_str(),
        sensitive: is_true(member(x, "sensitive")),
        unit: one_string(member(x, "unit")).map(String::into_boxed_str),
        resolve: {
            let r = member(x, "resolve");
            if is_null(r) {
                None
            } else {
                Some(read::<rtemis_r8::ir::Resolve>(
                    r,
                    &format!("{path}/resolve"),
                )?)
            }
        },
        inherited_from: None,
        extensions: extensions.filter(|m| !m.is_empty()),
    })
}

/// The fields of a named list of field objects; `new_struct()` refuses a
/// type object given as `fields` before the declaration
/// (`r8_copied_parts_problem()`). spec: R8/class-system#declaring-types-in-r
pub(crate) fn fields(x: SEXP, lookup: &impl TypeLookup, path: &str) -> Read<Vec<FieldDef>> {
    // Sized exactly: the registry keeps the vector for the session, and a
    // collect through `Result` grows it by doubling.
    let mut out = Vec::with_capacity(xlen(x));
    for (_, f) in field_members(x, lookup, path) {
        out.push(f?);
    }
    Ok(out)
}

/// The fields of the named list `x` at `path`, each with its name as given and
/// as [`field_def`] reads it.
fn field_members(
    x: SEXP,
    lookup: &impl TypeLookup,
    path: &str,
) -> impl Iterator<Item = (String, Read<FieldDef>)> {
    entries(x).into_iter().enumerate().map(move |(i, (n, f))| {
        let field = field_def(&n, f, lookup, &format!("{path}/{i}"), false, false)
            .map_err(|e| e.of_member(&n));
        (n, field)
    })
}

/// `list -> members`: the required fields of `new_trait()`, for the core's
/// builder of traits; none for `NULL`.
/// spec: R8/class-system#required-fields-of-traits
pub(crate) fn required_fields(x: SEXP, lookup: &impl TypeLookup) -> Members<Read<FieldDef>> {
    if is_null(x) {
        return Members::List(Vec::new());
    }
    if sexptype(x) != SEXPTYPE::VECSXP {
        return Members::NotList;
    }
    let read = field_members(x, lookup, "/required_fields");
    Members::List(read.map(|(n, f)| (Some(n), f)).collect())
}

/// `list -> members`: the names of the members of a type or of a variant, for
/// the core's check of them.
/// spec: R8/class-system#declaring-types-in-r
pub(crate) fn member_names(x: SEXP) -> Members<()> {
    if sexptype(x) != SEXPTYPE::VECSXP {
        return Members::NotList;
    }
    Members::List(entries(x).into_iter().map(|(n, _)| (Some(n), ())).collect())
}

/// [`member_names`] of an argument that may be left out: an empty vector of any
/// type, `NULL` included, holds no member.
fn optional_names(x: SEXP) -> Members<()> {
    if xlen(x) == 0 {
        return Members::List(Vec::new());
    }
    member_names(x)
}

/// The checks of a call that declares a type which precede the reading of its
/// members: the names of the members, then, for a struct, its parent and the
/// defaults of inherited fields.
/// spec: R8/class-system#declaring-types-in-r
fn check_parts(
    kind: &str,
    name: &str,
    members: SEXP,
    extends: SEXP,
    defaults: SEXP,
    rust_stored: bool,
) -> Read<()> {
    let call = crate::traits::type_call(kind);
    let members = match call {
        TypeCall::Table if inherits(members, "r8_like_columns") => member(members, "columns"),
        _ => members,
    };
    let refuse = |e| {
        let [m, extends, defaults] =
            [members, extends, defaults].map(|x| unsafe { Robj::from_sexp(x) });
        let call: Robj = list!(
            fields = &m,
            variants = &m,
            columns = &m,
            extends = extends,
            defaults = defaults
        )
        .into();
        crate::builders::described(e, &[unsafe { call.get() }])
    };
    let names = match call {
        TypeCall::Table => optional_names(members),
        TypeCall::Struct | TypeCall::Enum => member_names(members),
    };
    check_type_members(call, name, names).map_err(refuse)?;
    let parent = (!is_null(extends)).then(|| match type_object_name(extends) {
        Some(parent) if inherits(extends, "r8_struct_type") => ParentSpec::Struct {
            name: parent.to_string(),
            rust_stored: attr_string(extends, sym_r8_storage()).as_deref() == Some("rust"),
        },
        _ => ParentSpec::Other,
    });
    check_parent(name, rust_stored, parent.as_ref(), optional_names(defaults)).map_err(refuse)
}

/// The columns of `type_table(columns = )` and of `new_table_type()`, a named
/// list: each a field type, a `field()`, or a `column()`, which adds `unique`
/// and `required`. `new_table_type(like = )` gives the list of `like` and
/// `columns` (`r8_like_columns`): the columns of `like`, a table type object,
/// first, then those of `columns`, each at its position among the
/// declaration's columns; `r8_copied_parts_problem()` refuses a name of both
/// before the declaration. R refuses a type object given as `columns` before
/// the declaration (`r8_columns_refusal()`, `r8_copied_parts_problem()`).
/// spec: R8/class-system#declaring-types-in-r
pub(crate) fn columns(
    x: SEXP,
    lookup: &impl TypeLookup,
    path: &str,
) -> Read<Vec<rtemis_r8::ir::ColumnDef>> {
    // `like`: a field type object, a type object by its name, or another
    // object, whose table type's columns come first (`like_columns()`).
    let (mut out, x) = if inherits(x, "r8_like_columns") {
        let like = member(x, "like");
        let ty = if inherits(like, "r8_field_type") {
            Some(crate::irde::from_r::<FieldType>(like).map_err(|e| e.problem_at(path))?)
        } else {
            type_object_name(like).map(|name| FieldType::Named { name })
        };
        (
            rtemis_r8::ir::like_columns(ty.as_ref(), lookup, path)?,
            member(x, "columns"),
        )
    } else {
        (Vec::new(), x)
    };
    let first = out.len();
    let items = entries(x);
    out.reserve_exact(items.len());
    for (i, (n, c)) in items.into_iter().enumerate() {
        let p = format!("{path}/{}", first + i);
        let column = inherits(c, "r8_column");
        let named = |e: DeclError| e.of_member(&n);
        let field = field_def(&n, c, lookup, &p, column, true).map_err(named)?;
        out.push(rtemis_r8::ir::ColumnDef::from_field(
            field,
            column && is_true(member(c, "unique")),
            !column || is_true(member(c, "required")),
            &p,
        )?);
    }
    Ok(out)
}

/// The qualified name of an R8 type object, or `None` for another object.
pub(crate) fn type_object_name(x: SEXP) -> Option<QualifiedName> {
    if !inherits(x, "r8_type") {
        return None;
    }
    attr_string(x, sym_r8_name()).and_then(|n| QualifiedName::parse(&n).ok())
}

/// The rules of a list of `rule()` objects.
pub(crate) fn rules(x: SEXP, path: &str) -> Read<Vec<RuleDef>> {
    if is_null(x) || xlen(x) == 0 {
        return Ok(Vec::new());
    }
    read(x, path)
}

/// The variants of a named list of `variant()` objects.
fn variants(x: SEXP, lookup: &impl TypeLookup) -> Read<Vec<VariantDef>> {
    let items = entries(x);
    let n_items = items.len();
    let mut out: Vec<VariantDef> = items
        .into_iter()
        .enumerate()
        .map(|(i, (n, v))| {
            let path = format!("/variants/{i}");
            if !inherits(v, "r8_variant") {
                let e = BuildError::NotVariant { name: n };
                return Err(DeclError::of_build(path, e).with_received(given_of(v)));
            }
            let named = |e: DeclError| e.of_member(&n);
            let of = member(v, "of");
            let of = if is_null(of) {
                None
            } else {
                Some(
                    attr_string(of, sym_r8_name())
                        .and_then(|q| QualifiedName::parse(&q).ok())
                        .ok_or_else(|| {
                            named(DeclError::of_build(
                                format!("{path}/of"),
                                BuildError::VariantOf,
                            ))
                            .with_received(given_of(of))
                        })?,
                )
            };
            let kind = rtemis_r8::ir::build::variant_kind(
                fields(member(v, "fields"), lookup, &format!("{path}/fields")).map_err(named)?,
                rules(member(v, "rules"), &format!("{path}/rules")).map_err(named)?,
                of,
            )
            .map_err(|e| named(DeclError::of_build(path.as_str(), e)))?;
            Ok(VariantDef {
                name: name(&n, &format!("{path}/name"))?,
                description: one_string(member(v, "description")).unwrap_or_default(),
                kind,
            })
        })
        .collect::<Read<Vec<_>>>()?;
    out.shrink_to(n_items);
    Ok(out)
}

/// Declares a struct or an enum from the user's objects: checks the
/// namespace's owner, reads the declaration, checks it, registers it with the
/// claim of the namespace, and writes its record. A declaration refused
/// claims no namespace.
/// spec: R8/class-system#registry
///
/// @param kind Character: `"struct"` or `"enum"`.
/// @param name Character: The type name.
/// @param description Character: The type's description.
/// @param version Integer: The type's version.
/// @param tag Character: An enum's tag member.
/// @param members List: A struct's fields or an enum's variants, as given.
/// @param rules List: A struct's rules.
/// @param namespace Character: The namespace.
/// @param package Character: The declaring package, or `""`.
/// @param extends The struct's parent, a registered struct type; another object,
///   which the core refuses; or `NULL`.
/// @param defaults List: The child's defaults of inherited fields, by name.
/// @param parent_formals List: The parent constructor's formals.
/// @param rust_stored Logical: Compiled code stores the type's values.
/// @return List: `refusal`, the `r8_refused` list of `declaration_failed` for
///   the declaration's problems, each in a rule showing its expression,
///   otherwise `NULL`; `record`, the record when the declaration registers,
///   otherwise `NULL`; and `required`, the names of a struct's required
///   fields; or the `r8_refused` list of the registry's refusal, that of a
///   namespace of another package included, or of a description or a tag that
///   is not one string.
/// @keywords internal
/// @noRd
#[extendr]
#[allow(clippy::too_many_arguments)]
fn r8_declare(
    kind: crate::utf8::Utf8,
    name: crate::utf8::Utf8,
    description: Robj,
    version: i32,
    tag: Robj,
    members: Robj,
    rules: Robj,
    namespace: crate::utf8::Utf8,
    package: crate::utf8::Utf8,
    extends: Robj,
    defaults: Robj,
    parent_formals: Robj,
    rust_stored: bool,
) -> extendr_api::Result<List> {
    let kind: &str = &kind;
    let name: &str = &name;
    for (x, arg) in [(&description, "description"), (&tag, "tag")] {
        if let Some(r) = crate::fieldtype::text_refusal(x, arg) {
            return List::try_from(r);
        }
    }
    let description = &*crate::utf8::Utf8::try_from(&description)?;
    let tag = &*crate::utf8::Utf8::try_from(&tag)?;
    let namespace: &str = &namespace;
    let package: &str = &package;
    // `r8_check_declared()` has read both names before the members.
    let part = |s: &str| Name::new(s).map_err(|e| extendr_api::Error::Other(e.to_string()));
    let q = QualifiedName::new(part(namespace)?, part(name)?);
    let qname = &q.to_string();
    let parent = unsafe { extends.get() };
    crate::declare::ok_or_return!(
        crate::declare::registry().check_owner(namespace, package),
        crate::declare::refused
    );
    let snapshot = crate::declare::snapshot()?;
    let lookup = &*snapshot;
    let def = (|| -> Read<TypeDef> {
        check_parts(
            kind,
            name,
            unsafe { members.get() },
            parent,
            unsafe { defaults.get() },
            rust_stored,
        )?;
        let n = q.name.clone();
        // A negative version is read as 0, which the check of the declaration
        // refuses as `version_zero`.
        let version = u32::try_from(version).unwrap_or(0);
        let m = unsafe { members.get() };
        Ok(if kind == "enum" {
            TypeDef::Enum(EnumDef {
                name: n,
                description: description.to_string(),
                tag: self::name(tag, "/tag")?,
                version,
                variants: variants(m, lookup)?,
                extensions: BTreeMap::new(),
            })
        } else if kind == "table" || kind == "open_table" {
            TypeDef::Table(TableDef {
                name: n,
                description: description.to_string(),
                version,
                columns: columns(m, lookup, "/columns")?,
                open: kind == "open_table",
                rules: self::rules(unsafe { rules.get() }, "/rules")?,
                extensions: BTreeMap::new(),
            })
        } else {
            TypeDef::Struct(StructDef {
                name: n,
                description: description.to_string(),
                version,
                fields: fields(m, lookup, "/fields")?,
                extends: None,
                rules: self::rules(unsafe { rules.get() }, "/rules")?,
                extensions: BTreeMap::new(),
            })
        })
    })();
    let def = def.and_then(|d| match d {
        TypeDef::Struct(s) if !is_null(parent) => {
            let parent = attr_string(parent, sym_r8_name()).unwrap_or_default();
            extend(s, &parent, unsafe { defaults.get() }, lookup).map(|r| r.map(TypeDef::Struct))
        }
        d => Ok(Ok::<_, Vec<rtemis_r8::ir::DeclError>>(d)),
    });
    drop(snapshot);
    let def = match def {
        Ok(Ok(d)) => d,
        Ok(Err(errors)) => {
            return Ok(list!(
                refusal = crate::declare::declaration_refused(qname, &errors),
                record = (),
                formals = (),
                required = Vec::<bool>::new()
            ));
        }
        Err(p) => {
            return Ok(list!(
                refusal = declaration_problem(&p, qname),
                record = (),
                formals = (),
                required = Vec::<bool>::new()
            ));
        }
    };
    let (formals, required) = match &def {
        TypeDef::Struct(s) => struct_formals(
            unsafe { members.get() },
            unsafe { defaults.get() },
            unsafe { parent_formals.get() },
            s,
            &*crate::declare::registry().snapshot(),
        ),
        _ => (Robj::from(()), Vec::new()),
    };
    let declared = crate::declare::declare_type(def, namespace, Some(package))?;
    let (refusal, stale) = crate::declare::ok_or_return!(declared, |r| r);
    let failed = !refusal.is_null();
    let record = if failed {
        Robj::from(())
    } else {
        Robj::from(crate::declare::type_record(&q)?.as_slice())
    };
    Ok(list!(
        refusal = refusal,
        record = record,
        formals = formals,
        required = required,
        stale = stale
    ))
}

/// `() -> what R binds`: R8's own types, which the core declares, as R makes
/// their type objects. The formals show a field's missing value and no other
/// default (`variant_formals()`), and the core's test `tests/own_types.rs`
/// holds each field of these types to that.
/// spec: R8/class-system#registry
///
/// @return List by the types' names: `qname`, the qualified name; `class`, the
///   type object's class; `formals`, the formals of a struct's constructor, and
///   none for another type; and `required`, whether each is required.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_own_types() -> extendr_api::Result<Robj> {
    let snapshot = crate::declare::snapshot()?;
    let own = snapshot.documents().iter();
    let own = own.filter(|d| d.namespace.as_str() == "R8");
    let mut out = Vec::new();
    let mut names = Vec::new();
    for (d, t) in own.flat_map(|d| d.types.iter().map(move |t| (d, t))) {
        let (namespace, name) = (d.namespace.clone(), t.name().clone());
        names.push(name.to_string());
        let qname = QualifiedName { namespace, name }.to_string();
        let class = match t {
            TypeDef::Struct(_) => "r8_struct_type",
            TypeDef::Enum(_) => "r8_enum_type",
            TypeDef::Table(_) => "r8_table_type",
        };
        let fields = match t {
            TypeDef::Struct(s) => &s.fields[..],
            _ => &[],
        };
        let required: Vec<bool> = fields.iter().map(FieldDef::is_required).collect();
        out.push(list!(
            qname = qname,
            class = class,
            formals = variant_formals(fields),
            required = required
        ));
    }
    let mut out = List::from_values(out);
    out.set_names(names)?;
    Ok(out.into())
}

/// The constructor formals of a struct, from the fields as given, and which
/// fields are required. A required field has no default argument; a field
/// with a default takes it in its stored form, so that a construction that
/// takes the default converts nothing (a whole double of an integer field is
/// the integer, a text that names a level of a factor field the factor); a
/// field of a scalar type whose default is `NA`, or that `compute` or
/// `context` fills, shows its missing value ([`missing_shown()`]); any other
/// field takes `NULL`. An inherited field takes the child's default from
/// `defaults`, or else the parent constructor's formal. Each default has been
/// checked against its type by [`fields()`].
/// spec: R8/class-system#validation
fn struct_formals(
    members: SEXP,
    defaults: SEXP,
    parent_formals: SEXP,
    def: &StructDef,
    lookup: &dyn TypeLookup,
) -> (Robj, Vec<bool>) {
    let mut b = crate::irser::Builder::with_capacity(def.fields.len());
    let mut required = Vec::with_capacity(def.fields.len());
    // The formals made here, kept until the list holds them.
    let mut made: Vec<Robj> = Vec::new();
    let own = entries(members);
    let parent = entries(parent_formals);
    let given = entries(defaults);
    for f in &def.fields {
        let n = f.name.as_str();
        let r = f.is_required();
        required.push(r);
        let value = if r {
            unsafe { extendr_ffi::R_MissingArg }
        } else if let Some(r) = missing_shown(f) {
            let s = unsafe { r.get() };
            made.push(r);
            s
        } else if f.inherited_from.is_some() {
            match given.iter().find(|(k, _)| k == n) {
                Some((_, d)) => *d,
                None => parent
                    .iter()
                    .find(|(k, _)| k == n)
                    .map_or_else(crate::rview::nil, |(_, d)| *d),
            }
        } else {
            let x = own
                .iter()
                .find(|(k, _)| k == n)
                .map_or_else(crate::rview::nil, |(_, x)| *x);
            let d = member(x, "default");
            if inherits(x, "r8_field") && is_true(member(x, "has_default")) && !is_null(d) {
                match crate::construct::normalize(d, &f.ty, lookup) {
                    Ok(Some(r)) => {
                        let s = unsafe { r.get() };
                        made.push(r);
                        s
                    }
                    _ => d,
                }
            } else {
                crate::rview::nil()
            }
        };
        b.object(n, value);
    }
    (b.list(), required)
}

/// The formal of a field of an option of a scalar type that is not required
/// and has no default other than its missing value: that value as R writes it
/// in a signature, such as `NA_real_`. `None` for another field.
fn missing_shown(f: &FieldDef) -> Option<Robj> {
    use rtemis_r8::ir::Literal;
    match (&f.ty, f.default.as_deref()) {
        (FieldType::Option { inner }, None | Some(Literal::Null))
            if inner.is_scalar() && !f.is_required() =>
        {
            Some(crate::construct::missing_formal(inner))
        }
        _ => None,
    }
}

/// `fields -> formals`: the formals of a variant's constructor. A required
/// field has no default argument, a field whose omitted value is `NA` shows it
/// ([`missing_shown()`]), and any other field takes `NULL`, which construction
/// reads as the field's default, or as its null where it has none.
/// spec: R8/class-system#validation
pub(crate) fn variant_formals(fields: &[FieldDef]) -> Robj {
    let mut b = crate::irser::Builder::with_capacity(fields.len());
    // The formals made here, kept until the list holds them.
    let mut made: Vec<Robj> = Vec::new();
    for f in fields {
        let value = if f.is_required() {
            unsafe { extendr_ffi::R_MissingArg }
        } else if let Some(r) = missing_shown(f) {
            let s = unsafe { r.get() };
            made.push(r);
            s
        } else {
            crate::rview::nil()
        };
        b.object(f.name.as_str(), value);
    }
    b.list()
}

/// The child `s`, which holds the fields and rules it adds, lowered onto
/// its registered parent `parent` with the defaults `defaults` of inherited
/// fields; the problems of the lowering, at paths of the child's declaration.
fn extend(
    mut s: StructDef,
    parent: &str,
    defaults: SEXP,
    lookup: &(impl TypeLookup + Sized),
) -> Read<std::result::Result<StructDef, Vec<DeclError>>> {
    let (pq, p) = rtemis_r8::ir::find_parent(parent, lookup)?;
    let mut changes = Vec::new();
    for (i, (n, x)) in entries(defaults).into_iter().enumerate() {
        let path = format!("/defaults/{i}");
        let n = name(&n, &path)?;
        let default = match p.fields.iter().find(|f| f.name == n) {
            // `NULL` removes the default, which the lowering admits for a
            // field that is not required without one.
            Some(_) if is_null(x) => Some(None),
            Some(f) => Some(Some(Box::new(default_value(
                x,
                &f.ty,
                lookup,
                &path,
                f.name.as_str(),
            )?))),
            None => None,
        };
        changes.push(rtemis_r8::ir::InheritedChange {
            name: n,
            default,
            sensitive: false,
            description: None,
        });
    }
    Ok(rtemis_r8::ir::extend(&mut s, &pq, p, &changes).map(|()| s))
}

/// `type_table(columns = , open = , rules = )`, its columns as fields; a
/// declaration that does not read is the refusal `declaration_failed` of
/// `type_table()`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_ft_table(columns: Robj, open: Robj, rules: Robj) -> extendr_api::Result<Robj> {
    let snapshot = crate::declare::snapshot()?;
    let built = (|| -> Read<FieldType> {
        Ok(FieldType::Table {
            columns: self::columns(unsafe { columns.get() }, &*snapshot, "/columns")?
                .into_boxed_slice(),
            open: is_true(unsafe { open.get() }),
            rules: self::rules(unsafe { rules.get() }, "/rules")?.into_boxed_slice(),
        })
    })();
    Ok(match built {
        Ok(t) => {
            let mut out =
                crate::irser::to_r(&t).map_err(|e| extendr_api::Error::Other(e.to_string()))?;
            out.set_class(["r8_field_type"])?;
            out
        }
        Err(p) => declaration_problem(&p, "type_table()"),
    })
}

/// The literal of the default whose document form is `form`, of a field of type
/// `ty`.
fn literal_of_form(form: Robj, ty: &FieldType, lookup: &dyn TypeLookup) -> Option<Literal> {
    let tree: rtemis_r8::tree::Tree = crate::irde::from_r(unsafe { form.get() }).ok()?;
    Literal::from_tree(&tree, ty, lookup).ok()
}

/// `(default, type, context) -> source`: the R source of the default whose
/// document form is `form`, of a field or a parameter of type `type` in the
/// context `context` (`field`, `inherited`, or `parameter`), as the core
/// writes it (`rtemis_r8::ir::source::r::default_source()`), checked by its
/// read-back: R parses the text with `str2lang()` and evaluates it in R's
/// base environment, and the reader of the context reads the value as
/// declaring R code gives it, which must be the same literal (`==`). The
/// read-back evaluates only the text that the core wrote, in the base
/// environment. A default that the core writes no literal of, whose text R
/// does not evaluate, or whose value reads back as another literal is the
/// `r8_refused` list of `default_not_writable`, naming the type or function
/// `q` and the field or parameter `name` where they are strings; the R
/// caller raises it through `unwrap()`. The defaults of the types of the
/// exports table `ptr` read by those types (`render_lookup()`).
/// spec: R8/cleanup#the-r-source-that-the-core-writes
/// @keywords internal
/// @noRd
#[extendr]
fn r8_default_source(
    form: Robj,
    r#type: Robj,
    context: &str,
    ptr: Robj,
    ns: crate::utf8::Utf8,
    q: Robj,
    name: Robj,
) -> extendr_api::Result<Robj> {
    use rtemis_r8::ir::source::r::{
        DefaultContext, DefaultUnwritable, SourceError, default_source,
    };
    let context = DefaultContext::from_name(context).map_err(crate::values::fail)?;
    let lookup = crate::exports::render_lookup(&ptr, &ns)?;
    let ty =
        crate::irde::from_r::<FieldType>(unsafe { r#type.get() }).map_err(crate::values::fail)?;
    let text_of = |x: &Robj| x.as_str().map(str::to_string);
    let refused = |cause: DefaultUnwritable| {
        let e = SourceError::Default {
            q: text_of(&q),
            name: text_of(&name),
            ty: ty.clone(),
            cause,
        };
        Ok(crate::table::refusal(&e.record(&RSyntax)))
    };
    let Some(l) = literal_of_form(form, &ty, &lookup) else {
        return refused(DefaultUnwritable::NoLiteral);
    };
    let text = match default_source(&l, &ty, context) {
        Ok(t) => t,
        Err(cause) => return refused(cause),
    };
    match read_back(&l, &ty, context, &text, &lookup) {
        Ok(()) => Ok(Robj::from(text)),
        Err(cause) => refused(cause),
    }
}

/// `(default, type, context, text) -> check`: R's read-back of a default's
/// text: R parses and evaluates `text` (`evaluated()`), and the reader of the
/// context reads the value (`default_value()`, or `ir::null_default()` for a
/// parameter's `NULL`), which must give `l`. A text that R does not evaluate
/// is `NotEvaluated`, and a value read as another literal or refused
/// `ReadsOther`. spec: R8/cleanup#the-r-source-that-the-core-writes
pub(crate) fn read_back(
    l: &rtemis_r8::ir::Literal,
    ty: &FieldType,
    context: rtemis_r8::ir::source::r::DefaultContext,
    text: &str,
    lookup: &rtemis_r8::rules::DocumentSet,
) -> std::result::Result<(), rtemis_r8::ir::source::r::DefaultUnwritable> {
    use rtemis_r8::ir::source::r::{DefaultContext, DefaultUnwritable};
    let value = evaluated(text).ok_or(DefaultUnwritable::NotEvaluated)?;
    let back = match context {
        DefaultContext::Parameter if is_null(unsafe { value.get() }) => {
            rtemis_r8::ir::null_default(ty, false, "", "")
                .ok()
                .flatten()
        }
        _ => default_value(unsafe { value.get() }, ty, lookup, "", "").ok(),
    };
    match back {
        Some(b) if b == *l => Ok(()),
        _ => Err(DefaultUnwritable::ReadsOther),
    }
}

/// `named character -> map`: the R object of each type or trait of another
/// namespace and of each replacement generic, by its qualified name, from R's
/// named character vector (`foreign_refs()`, `r8_exports_references()`), or
/// none for `NULL`.
fn bindings_map(bindings: &Robj) -> extendr_api::Result<HashMap<QualifiedName, String>> {
    let mut map = HashMap::new();
    if !bindings.is_null() {
        let objects = bindings.as_str_vector().unwrap_or_default();
        for (k, v) in bindings.names().into_iter().flatten().zip(objects) {
            let key = QualifiedName::parse(k).map_err(crate::values::fail)?;
            map.insert(key, v.to_string());
        }
    }
    Ok(map)
}

/// `character -> set`: the strings of an R character vector, none for
/// `NULL`.
fn string_set(x: &Robj) -> HashSet<String> {
    (x.as_str_vector().unwrap_or_default().into_iter())
        .map(str::to_string)
        .collect()
}

/// `(lines or refusal) -> R`: the lines, or the `r8_refused` list of the
/// refusal's record, which the R caller raises through `unwrap()`.
fn lines_or_refused(
    lines: std::result::Result<Vec<String>, rtemis_r8::ir::source::r::SourceError>,
) -> Robj {
    match lines {
        Ok(lines) => Robj::from(lines),
        Err(e) => crate::table::refusal(&e.record(&RSyntax)),
    }
}

/// `(exports, namespace, name, codec, bindings, generics) -> lines`: the
/// lines of the declaration of the struct, the enum, or the trait `ns::name`
/// in `R/r8-types.R`, as the core writes them
/// (`ir::source::r::struct_source()`, `enum_source()`, and
/// `trait_source()`), each default checked by its read-back (`read_back()`).
/// The declaration and a struct's parent are read from the types of the
/// exports table `ptr` over the registry, and from the registry alone where
/// `ptr` is `NULL` (`render_lookup()`); `bindings` is a named character
/// vector of the R object of each type or trait of another namespace, by
/// qualified name, or `NULL`; `generics` names the methods that extend a
/// generic that R holds, which the file binds no generic of. A part without R
/// source is the `r8_refused` list of its record, which the R caller raises
/// through `unwrap()`; `NULL` where the lookup holds no struct, enum, or
/// trait of that name.
/// spec: R8/cleanup#the-r-source-that-the-core-writes
/// @keywords internal
/// @noRd
#[extendr]
fn r8_declaration_source(
    ptr: Robj,
    ns: crate::utf8::Utf8,
    name: crate::utf8::Utf8,
    rust_stored: bool,
    bindings: Robj,
    generics: Robj,
) -> extendr_api::Result<Robj> {
    use rtemis_r8::ir::TypeDef;
    use rtemis_r8::ir::source::r::{
        References, SourceContext, enum_source, struct_source, trait_source,
    };
    let lookup = crate::exports::render_lookup(&ptr, &ns)?;
    let namespace = Name::new(&*ns).map_err(crate::values::fail)?;
    let name = Name::new(&*name).map_err(crate::values::fail)?;
    let q = QualifiedName::new(namespace.clone(), name);
    let map = bindings_map(&bindings)?;
    let generics = string_set(&generics);
    let check = |l: &rtemis_r8::ir::Literal, ty: &FieldType, context, text: &str| {
        read_back(l, ty, context, text, &lookup)
    };
    let cx = SourceContext {
        refs: References::Package {
            namespace: &namespace,
            bindings: &map,
        },
        check: &check,
        q: None,
    };
    let lines = match lookup.find(&q) {
        Some(TypeDef::Struct(t)) => {
            let parent = t.extends.as_ref().and_then(|p| match lookup.find(p) {
                Some(TypeDef::Struct(p)) => Some(p),
                _ => None,
            });
            struct_source(t, parent, rust_stored, &namespace, &cx)
        }
        Some(TypeDef::Enum(t)) => enum_source(t, rust_stored, &namespace, &cx),
        _ => match lookup.trait_of(&q) {
            Some(t) => trait_source(t, &namespace, &|m: &str| generics.contains(m), &cx),
            None => return Ok(Robj::from(())),
        },
    };
    Ok(lines_or_refused(lines))
}

/// `(exports, namespace, package, codecs, bindings, generics) -> lines`: the
/// lines of `R/r8-types.R`, as the core writes them
/// (`ir::source::r::document_source()`): the declarations of the record of
/// the exports table `ptr` in the namespace `ns`, or of the registry's
/// namespace `ns` where `ptr` is `NULL`, each after those it names, each
/// default checked by its read-back (`read_back()`). `codecs` holds the
/// qualified names of the types with a codec, `bindings` the R object of
/// each type or trait of another namespace by qualified name, and `generics`
/// the names of the methods that extend a generic that R holds. A part
/// without R source is the `r8_refused` list of its record, which the R
/// caller raises through `unwrap()`; `NULL` where `ptr` is `NULL` and the
/// registry holds no declaration of `ns`.
/// spec: R8/cleanup#the-r-source-that-the-core-writes
/// @keywords internal
/// @noRd
#[extendr]
fn r8_document_source(
    ptr: Robj,
    ns: crate::utf8::Utf8,
    package: crate::utf8::Utf8,
    codecs: Robj,
    bindings: Robj,
    generics: Robj,
) -> extendr_api::Result<Robj> {
    use rtemis_r8::ir::TypeDef;
    use rtemis_r8::ir::source::r::{DocumentFacts, References, SourceContext, document_source};
    let lookup = crate::exports::render_lookup(&ptr, &ns)?;
    let namespace = Name::new(&*ns).map_err(crate::values::fail)?;
    let doc = if ptr.is_null() {
        let Some(doc) = lookup.namespace(&namespace).cloned() else {
            return Ok(Robj::from(()));
        };
        doc
    } else {
        crate::exports::record_document(&ptr, &ns, true)?
    };
    let map = bindings_map(&bindings)?;
    let codecs = string_set(&codecs);
    let generics = string_set(&generics);
    let check = |l: &rtemis_r8::ir::Literal, ty: &FieldType, context, text: &str| {
        read_back(l, ty, context, text, &lookup)
    };
    let cx = SourceContext {
        refs: References::Package {
            namespace: &namespace,
            bindings: &map,
        },
        check: &check,
        q: None,
    };
    let rust_stored = |q: &QualifiedName| codecs.contains(&q.to_string());
    let s3_generic = |m: &str| generics.contains(m);
    let parent = |p: &QualifiedName| match lookup.find(p) {
        Some(TypeDef::Struct(s)) => Some(s),
        _ => None,
    };
    let facts = DocumentFacts {
        package: &package,
        rust_stored: &rust_stored,
        s3_generic: &s3_generic,
        parent: &parent,
    };
    Ok(lines_or_refused(document_source(&doc, &facts, &cx)))
}

/// `text -> value`: R's value of the one expression `text`, which R's
/// `str2lang()` parses and R evaluates in its base environment; `None` where
/// either raises an error.
fn evaluated(text: &str) -> Option<Robj> {
    use extendr_ffi::R_BaseEnv;
    let call = lang!("str2lang", text);
    let expr = crate::params::try_eval(unsafe { call.get() }, unsafe { R_BaseEnv })?;
    crate::params::try_eval(unsafe { expr.get() }, unsafe { R_BaseEnv })
}

/// The refusal `declaration_failed` of the declaration `qname` for the
/// problem `p` of a part that does not read, which R's `unwrap()` raises
/// ([`crate::declare::declaration_refused`]).
fn declaration_problem(p: &DeclError, qname: &str) -> Robj {
    crate::declare::declaration_refused(qname, std::slice::from_ref(p))
}

extendr_module! {
    mod reader;
    fn r8_declare;
    fn r8_own_types;
    fn r8_ft_table;
    fn r8_default_source;
    fn r8_declaration_source;
    fn r8_document_source;
}
