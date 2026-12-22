//! The declaration of a struct or an enum, read from the objects the user
//! passes to `new_struct()` and `new_enum()`, and declared in one crossing.
//!
//! A field is read from its name and its object: an `r8_field` from
//! `field()`, an `r8_field_type`, or an R8 type object. A default becomes
//! its JSON form here, through `rtemis_r8::ir::build`. A problem of reading
//! has a code, a JSON Pointer path, and a message, as the declaration check's
//! problems do.
//! spec: R8/class-system#declaring-types

use std::collections::{BTreeMap, HashMap, HashSet};

use extendr_api::prelude::*;
use extendr_ffi::{SEXP, SEXPTYPE, VECTOR_ELT};
use rtemis_r8::ir::build::BuildError;
use rtemis_r8::ir::{
    DeclError, EnumDef, FieldDef, FieldType, Literal, RuleDef, StructDef, TableDef, TypeDef,
    VariantDef,
};
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::rules::TypeLookup;

use crate::fieldtype::field_type;
use crate::rview::{
    attr, attr_string, inherits, is_null, sexptype, string_elt, sym_names, sym_r8_name, xlen,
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

/// The member `key` of a named list, or `NULL`.
pub(crate) fn member(x: SEXP, key: &str) -> SEXP {
    let names = attr(x, sym_names());
    for i in 0..xlen(x) {
        if string_elt(names, i).as_deref() == Some(key) {
            return unsafe { VECTOR_ELT(x, i as isize) };
        }
    }
    crate::rview::nil()
}

/// The names and elements of a named list.
fn entries(x: SEXP) -> Vec<(String, SEXP)> {
    let names = attr(x, sym_names());
    (0..xlen(x))
        .map(|i| {
            (
                string_elt(names, i)
                    .map(|s| s.into_owned())
                    .unwrap_or_default(),
                unsafe { VECTOR_ELT(x, i as isize) },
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

/// The default `x` of `name`, a field or parameter of type `ty`, as the
/// literal of its type (`rtemis_r8::ir::Literal::of()`): an R value of the
/// type, read through the value-access trait after validation.
/// At an option, `NULL` and, for a scalar type, its missing value, R's
/// `NA` of any type included, are [`Literal::Null`].
/// spec: R8/class-system#typed-literals
fn default_value(
    x: SEXP,
    ty: &FieldType,
    lookup: &(impl TypeLookup + Sized),
    path: &str,
    name: &str,
) -> Read<Literal> {
    let invalid = |path: &str, why: &str| DeclError::default_invalid(path, name, why);
    let literal = |r: Result<Literal, rtemis_r8::ir::LiteralError>| {
        r.map_err(|e| invalid(&format!("{path}{}", e.pointer()), &e.to_string()))
    };
    match ty {
        FieldType::Option { inner }
            if is_null(x) || (inner.is_scalar() && crate::rview::missing_one(x, inner)) =>
        {
            Ok(Literal::Null)
        }
        FieldType::Option { inner, .. } => default_value(x, inner, lookup, path, name),
        // A list, each item read by the element's type.
        FieldType::Vec { element, .. } if sexptype(x) == SEXPTYPE::VECSXP => (0..xlen(x))
            .map(|i| {
                let e = unsafe { VECTOR_ELT(x, i as isize) };
                default_value(e, element, lookup, &format!("{path}/{i}"), name)
            })
            .collect::<Read<Vec<_>>>()
            .map(|v| Literal::List(v.into_boxed_slice())),
        FieldType::Named { .. } if !crate::value::is_value(x) => {
            Err(DeclError::of_build(path, BuildError::DefaultNotValue))
        }
        FieldType::HostClass { .. } => Err(DeclError::default_host_class(path, name)),
        _ => {
            let lookup: &dyn TypeLookup = lookup;
            let view = crate::rview::RView::Whole(x);
            let errors = crate::construct::with_cache(|cache| {
                crate::checks::validate_field_access(view, ty, lookup, cache)
            });
            match errors.iter().find(|e| !e.is_unknown_type()) {
                Some(e) => Err(invalid(&format!("{path}{}", e.path), &e.message)),
                None => literal(Literal::of(view, ty, lookup)),
            }
        }
    }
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
        let ty = field_type(x).map_err(|e| DeclError::of_build(type_path, e))?;
        return Ok(FieldDef::new(n, ty));
    }
    let ty = field_type(member(x, "type")).map_err(|e| DeclError::of_build(type_path, e))?;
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
/// (`r8_copied_parts_problem()`). spec: R8/class-system#declaring-types
pub(crate) fn fields(x: SEXP, lookup: &impl TypeLookup, path: &str) -> Read<Vec<FieldDef>> {
    // Sized exactly: the registry keeps the vector for the session, and a
    // collect through `Result` grows it by doubling.
    let items = entries(x);
    let mut out = Vec::with_capacity(items.len());
    for (i, (n, f)) in items.into_iter().enumerate() {
        out.push(field_def(
            &n,
            f,
            lookup,
            &format!("{path}/{i}"),
            false,
            false,
        )?);
    }
    Ok(out)
}

/// The columns of `type_table(columns = )` and of `new_table_type()`, a named
/// list: each a field type, a `field()`, or a `column()`, which adds `unique`
/// and `required`. `new_table_type(like = )` gives the list of `like` and
/// `columns` (`r8_like_columns`): the columns of `like`, a table type object,
/// first, then those of `columns`, each at its position among the
/// declaration's columns; `r8_copied_parts_problem()` refuses a name of both
/// before the declaration. R refuses a type object given as `columns` before
/// the declaration (`r8_columns_refusal()`, `r8_copied_parts_problem()`).
/// spec: R8/class-system#declaring-types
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
        let field = field_def(&n, c, lookup, &p, column, true)?;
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
fn type_object_name(x: SEXP) -> Option<QualifiedName> {
    if !inherits(x, "r8_type") {
        return None;
    }
    let name = crate::rview::attr(x, crate::rview::sym_r8_name());
    string_elt(name, 0).and_then(|n| QualifiedName::parse(&n).ok())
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
                return Err(DeclError::of_build(
                    path,
                    BuildError::NotVariant { name: n },
                ));
            }
            let of = member(v, "of");
            let of = if is_null(of) {
                None
            } else {
                Some(
                    attr_string(of, sym_r8_name())
                        .and_then(|q| QualifiedName::parse(&q).ok())
                        .ok_or_else(|| {
                            DeclError::of_build(format!("{path}/of"), BuildError::VariantOf)
                        })?,
                )
            };
            let kind = rtemis_r8::ir::build::variant_kind(
                fields(member(v, "fields"), lookup, &format!("{path}/fields"))?,
                rules(member(v, "rules"), &format!("{path}/rules"))?,
                of,
            )
            .map_err(|e| DeclError::of_build(path.as_str(), e))?;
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
/// @param parent Character: The qualified name of the struct's parent, or
///   `""`.
/// @param defaults List: The child's defaults of inherited fields, by name.
/// @param parent_formals List: The parent constructor's formals.
/// @param qname Character: The type's qualified name.
/// @return List: `refusal`, the `r8_refused` list of `declaration_failed` for
///   the declaration's problems, each in a rule showing its expression,
///   otherwise `NULL`; `record`, the record when the declaration registers,
///   otherwise `NULL`; and `required`, the names of a struct's required
///   fields; or the `r8_refused` list of the registry's refusal, that of a
///   namespace of another package included.
/// @keywords internal
/// @noRd
#[extendr]
#[allow(clippy::too_many_arguments)]
fn r8_declare(
    kind: crate::utf8::Utf8,
    name: crate::utf8::Utf8,
    description: crate::utf8::Utf8,
    version: i32,
    tag: crate::utf8::Utf8,
    members: Robj,
    rules: Robj,
    namespace: crate::utf8::Utf8,
    package: crate::utf8::Utf8,
    parent: crate::utf8::Utf8,
    defaults: Robj,
    parent_formals: Robj,
    qname: &str,
) -> extendr_api::Result<List> {
    let kind: &str = &kind;
    let name: &str = &name;
    let description: &str = &description;
    let tag: &str = &tag;
    let namespace: &str = &namespace;
    let package: &str = &package;
    let parent: &str = &parent;
    crate::declare::ok_or_return!(
        crate::declare::registry().check_owner(namespace, package),
        crate::declare::refused
    );
    let snapshot = crate::declare::snapshot()?;
    let lookup = &*snapshot;
    let def = (|| -> Read<TypeDef> {
        let n = self::name(name, "/name")?;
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
        TypeDef::Struct(s) if !parent.is_empty() => {
            extend(s, parent, unsafe { defaults.get() }, lookup).map(|r| r.map(TypeDef::Struct))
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
    let q = QualifiedName {
        namespace: Name::new(namespace).map_err(|e| extendr_api::Error::Other(e.to_string()))?,
        name: def.name().clone(),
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

/// The literal of the default whose document form, as `r8_exports_document()`
/// gives it, is `form`, of a field of type `ty`.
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
/// namespace by its qualified name, from R's named character vector
/// (`foreign_refs()`, `replacement_refs()`), or none for `NULL`.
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

/// The required fields of `new_trait(required_fields = )`: each a field type,
/// an R8 type object, or `field(type, description = )`; a default, a fill
/// policy, `sensitive`, a unit, and extensions belong to a struct's field. A
/// field that does not read is the refusal `declaration_failed` of the trait
/// `qname`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_required_fields(required_fields: Robj, qname: &str) -> extendr_api::Result<Robj> {
    let snapshot = crate::declare::snapshot()?;
    let built = (|| -> Read<Vec<rtemis_r8::ir::RequiredField>> {
        let fs = fields(
            unsafe { required_fields.get() },
            &*snapshot,
            "/required_fields",
        )?;
        fs.into_iter()
            .enumerate()
            .map(|(i, f)| {
                rtemis_r8::ir::RequiredField::from_field(f, &format!("/required_fields/{i}"))
            })
            .collect()
    })();
    Ok(match built {
        Ok(r) => crate::irser::declarations_to_r(&r, &*snapshot)
            .map_err(|e| extendr_api::Error::Other(e.to_string()))?,
        Err(p) => declaration_problem(&p, qname),
    })
}

/// The refusal `declaration_failed` of the declaration `qname` for the
/// problem `p` of a part that does not read, which R's `unwrap()` raises
/// ([`crate::declare::declaration_refused`]).
fn declaration_problem(p: &DeclError, qname: &str) -> Robj {
    crate::declare::declaration_refused(qname, std::slice::from_ref(p))
}

/// Whether a call of R holds a default of type `ty` as a literal: a value of
/// a host class has none.
fn has_literal(ty: &FieldType, default: SEXP) -> bool {
    match ty {
        FieldType::HostClass { .. } => false,
        FieldType::Option { inner } => is_null(default) || has_literal(inner, default),
        _ => true,
    }
}

/// The IR parameters of a generic or trait method, from `params()`.
///
/// @param names Character: The parameters' names.
/// @param types List: Each parameter's type, a field type or an R8 type
///   object, or `NULL`.
/// @param constants List: For a default that is a syntactic constant, a list
///   of its value; otherwise `NULL`.
/// @param texts Character: Each default's source text, or `""`.
/// @param descriptions Character: Each parameter's description, or `""`.
/// @param columns_of Character: For each parameter, the earlier parameter whose
///   columns its strings name, or `""`.
/// @param dispatch Character: The names of the dispatched parameters.
/// @param at Character: The path of the parameters in the declaration's IR,
///   at which a problem of a parameter is reported.
/// @param qname Character: The declaration that the refusal of a parameter
///   names.
/// @return List: The IR parameters, or the refusal `declaration_failed` of a
///   parameter that does not read (`r8_refused`).
/// @keywords internal
/// @noRd
#[extendr]
#[allow(clippy::too_many_arguments)]
fn r8_params_ir(
    names: crate::utf8::Utf8s,
    types: Robj,
    constants: Robj,
    texts: crate::utf8::Utf8s,
    descriptions: crate::utf8::Utf8s,
    columns_of: crate::utf8::Utf8s,
    dispatch: crate::utf8::Utf8s,
    at: &str,
    qname: &str,
) -> extendr_api::Result<Robj> {
    let names: Vec<String> = names.to_vec();
    let texts: Vec<String> = texts.to_vec();
    let descriptions: Vec<String> = descriptions.to_vec();
    let columns_of: Vec<String> = columns_of.to_vec();
    let dispatch: Vec<String> = dispatch.to_vec();
    use rtemis_r8::ir::{HostDefault, Param, ParamDef};
    let snapshot = crate::declare::snapshot()?;
    let lookup = &*snapshot;
    // A method that dispatches on its first parameter alone carries no mark.
    let first_only = dispatch.len() == 1 && names.first() == dispatch.first();
    let (types, constants) = unsafe { (types.get(), constants.get()) };
    let built = (|| -> Read<Vec<ParamDef>> {
        let mut out = Vec::with_capacity(names.len());
        for (i, n) in names.iter().enumerate() {
            let path = format!("{at}/{i}");
            let t = unsafe { VECTOR_ELT(types, i as isize) };
            let ty = if is_null(t) {
                None
            } else {
                Some(field_type(t).map_err(|e| DeclError::of_build(format!("{path}/type"), e))?)
            };
            let constant = unsafe { VECTOR_ELT(constants, i as isize) };
            let text = texts.get(i).map(String::as_str).unwrap_or_default();
            let mut default = None;
            let mut host_default = None;
            let mut decided_default = false;
            if !text.is_empty() {
                let value = (!is_null(constant)).then(|| unsafe { VECTOR_ELT(constant, 0) });
                match (&ty, value) {
                    // `NULL`: the one default of an option of a type other
                    // than a scalar; no value of an option of a scalar type,
                    // whose missing value is `NA`; and elsewhere a default that
                    // the function decides.
                    (Some(ty), Some(v)) if is_null(v) => {
                        match rtemis_r8::ir::null_default(ty, false, n, &format!("{path}/default"))?
                        {
                            Some(l) => default = Some(Box::new(l)),
                            None => decided_default = true,
                        }
                    }
                    (Some(ty), Some(v)) if has_literal(ty, v) => {
                        default = Some(Box::new(default_value(
                            v,
                            ty,
                            lookup,
                            &format!("{path}/default"),
                            n,
                        )?));
                    }
                    // A typed parameter's other default, which the check of
                    // the declaration refuses (`param_host_default`), and an
                    // untyped parameter's default, which R evaluates.
                    _ => {
                        host_default = Some(HostDefault {
                            host: "r".into(),
                            text: text.into(),
                        });
                    }
                }
            }
            out.push(ParamDef::from(Param {
                name: n.clone(),
                dispatch: !first_only && dispatch.contains(n),
                ty,
                default,
                host_default,
                decided_default,
                compute: None,
                description: descriptions
                    .get(i)
                    .map(String::as_str)
                    .unwrap_or_default()
                    .into(),
                columns_of: columns_of
                    .get(i)
                    .filter(|c| !c.is_empty())
                    .map(|c| c.as_str().into()),
            }));
        }
        Ok(out)
    })();
    Ok(match built {
        Ok(p) => crate::irser::declarations_to_r(&p, lookup)
            .map_err(|e| extendr_api::Error::Other(e.to_string()))?,
        Err(p) => declaration_problem(&p, qname),
    })
}

extendr_module! {
    mod reader;
    fn r8_params_ir;
    fn r8_required_fields;
    fn r8_declare;
    fn r8_ft_table;
    fn r8_default_source;
    fn r8_declaration_source;
    fn r8_document_source;
}
