//! The declaration of a struct or an enum, read from the objects the user
//! passes to `new_struct()` and `new_enum()`, and declared in one crossing.
//!
//! A field is read from its name and its object: an `r8_field` from
//! `field()`, an `r8_field_type`, or an R8 type object. A default becomes
//! its JSON form here, through `rtemis_r8::ir::build`. A problem of reading
//! has a code, a JSON Pointer path, and a message, as the declaration check's
//! problems do.
//! spec: R8/class-system#declaring-types

use std::collections::BTreeMap;

use extendr_api::prelude::*;
use extendr_ffi::{SEXP, SEXPTYPE, VECTOR_ELT};
use rtemis_r8::ir::build::BuildError;
use rtemis_r8::ir::{
    EnumDef, FieldDef, FieldType, Literal, RuleDef, StructDef, TableDef, TypeDef, VariantDef,
};
use rtemis_r8::name::{Name, NameError, QualifiedName};
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::tree::Exact;
use serde_json::Value;

use crate::fieldtype::field_type;
use crate::rview::{
    attr, attr_string, inherits, is_null, sexptype, string_elt, sym_names, sym_r8_name, xlen,
};

/// A problem of reading a declaration.
pub(crate) struct Problem {
    code: &'static str,
    path: String,
    pub(crate) message: String,
}

type Read<T> = std::result::Result<T, Problem>;

fn problem(code: &'static str, path: &str, message: impl Into<String>) -> Problem {
    Problem {
        code,
        path: path.to_string(),
        message: message.into(),
    }
}

fn build_problem(path: &str, e: BuildError) -> Problem {
    let code = match e {
        BuildError::NotFieldType => "field_type",
        BuildError::DefaultNotValue => "field_default",
        BuildError::ColumnOutsideTable => "column_position",
        BuildError::NotVariant { .. } => "variant_declaration",
        _ => "declaration_argument",
    };
    problem(code, path, e.to_string())
}

/// The name `s` of a declared column ([`Name::column`]).
fn column_name(s: &str, path: &str) -> Read<Name> {
    Name::column(s).map_err(|e| problem("column_name", path, e.to_string()))
}

fn name(s: &str, path: &str) -> Read<Name> {
    Name::new(s).map_err(|e| {
        let code = match e {
            NameError::Reserved(_) => "name_reserved",
            _ => "name_pattern",
        };
        problem(code, path, e.to_string())
    })
}

fn read<T: serde::de::DeserializeOwned>(x: SEXP, path: &str) -> Read<T> {
    crate::irde::from_r(x).map_err(|e| problem("declaration_read", path, e.to_string()))
}

/// The member `key` of a named list, or `NULL`.
fn member(x: SEXP, key: &str) -> SEXP {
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

fn is_true(x: SEXP) -> bool {
    sexptype(x) == SEXPTYPE::LGLSXP && xlen(x) == 1 && unsafe { *extendr_ffi::LOGICAL(x) } == 1
}

fn one_string(x: SEXP) -> Option<String> {
    (sexptype(x) == SEXPTYPE::STRSXP && xlen(x) == 1)
        .then(|| string_elt(x, 0).map(|s| s.into_owned()))
        .flatten()
}

/// The default `x` of `name`, a field or parameter of type `ty`, as the
/// literal of its type (`rtemis_r8::ir::Literal::of()`): an R value of the
/// type, read through the value-access trait after validation.
/// `json_ir()` gives the JSON form of the default and `int64()` an integer by
/// its digits, each read by the type. At `type_option()`, `NULL` and, for a
/// scalar type, its missing value, R's `NA` of any type included, are
/// [`Literal::Null`].
/// spec: R8/class-system#typed-literals
fn default_value(
    x: SEXP,
    ty: &FieldType,
    lookup: &(impl TypeLookup + Sized),
    path: &str,
    name: &str,
) -> Read<Literal> {
    let invalid = |path: &str, why: &str| {
        problem(
            "default_invalid",
            path,
            format!("the default of `{name}` is invalid: {why}"),
        )
    };
    let literal = |r: Result<Literal, rtemis_r8::ir::LiteralError>| {
        r.map_err(|e| invalid(&format!("{path}{}", e.pointer()), &e.to_string()))
    };
    if inherits(x, "r8_json_ir") || inherits(x, "r8_int64") {
        let tree = read::<Exact>(x, path)?.0;
        return literal(Literal::from_tree(&tree, ty, lookup));
    }
    match ty {
        FieldType::Option { inner }
            if is_null(x) || (inner.is_scalar() && crate::rview::missing_one(x, inner)) =>
        {
            Ok(Literal::Null)
        }
        FieldType::Option { inner, .. } => default_value(x, inner, lookup, path, name),
        // A list, whose items may be `json_ir()`.
        FieldType::Vec { element, .. } if sexptype(x) == SEXPTYPE::VECSXP => (0..xlen(x))
            .map(|i| {
                let e = unsafe { VECTOR_ELT(x, i as isize) };
                default_value(e, element, lookup, &format!("{path}/{i}"), name)
            })
            .collect::<Read<Vec<_>>>()
            .map(|v| Literal::List(v.into_boxed_slice())),
        FieldType::Named { .. } if !crate::value::is_value(x) => {
            Err(build_problem(path, BuildError::DefaultNotValue))
        }
        FieldType::HostClass { .. } => Err(invalid(path, "a value of a host class has no literal")),
        _ => {
            let lookup: &dyn TypeLookup = lookup;
            let view = crate::rview::RView::Whole(x);
            let errors = crate::construct::with_cache(|cache| {
                crate::checks::validate_field_access(view, ty, lookup, cache)
            });
            match errors.iter().find(|e| e.code != "unknown_type") {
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
        return Err(build_problem(path, BuildError::ColumnOutsideTable));
    }
    let n = if in_table {
        column_name(n, &format!("{path}/name"))?
    } else {
        name(n, &format!("{path}/name"))?
    };
    let type_path = format!("{path}/type");
    if !inherits(x, "r8_field") {
        return Ok(FieldDef {
            name: n,
            ty: field_type(x).map_err(|e| build_problem(&type_path, e))?,
            default: None,
            description: "".into(),
            sensitive: false,
            unit: None,
            resolve: None,
            inherited_from: None,
            extensions: None,
        });
    }
    let ty = field_type(member(x, "type")).map_err(|e| build_problem(&type_path, e))?;
    let d = member(x, "default");
    // The null of an option is no default: an omitted member of the field
    // takes its missing value.
    let default = if is_true(member(x, "has_default")) && !is_null(d) {
        let d = default_value(d, &ty, lookup, &format!("{path}/default"), n.as_str())?;
        rtemis_r8::ir::field_default(Some(Box::new(d)), &ty)
    } else {
        None
    };
    let ext = member(x, "extensions");
    let extensions = if is_null(ext) {
        None
    } else {
        Some(Box::new(read::<BTreeMap<String, Value>>(
            ext,
            &format!("{path}/extensions"),
        )?))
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

/// The fields of a named list of field objects.
pub(crate) fn fields(x: SEXP, lookup: &impl TypeLookup, path: &str) -> Read<Vec<FieldDef>> {
    // A struct type gives its fields (`new_struct(fields = Type)`).
    if let Some(q) = inherits(x, "r8_struct_fields")
        .then(|| type_object_name(member(x, "type")))
        .flatten()
    {
        return match lookup.find(&q) {
            // A field that the struct inherits is a field of the new struct's own.
            Some(TypeDef::Struct(s)) => Ok(s
                .fields
                .iter()
                .cloned()
                .map(|mut f| {
                    f.inherited_from = None;
                    f
                })
                .collect()),
            _ => Err(problem(
                "field_type",
                path,
                format!("`{q}` is not a struct type; `fields` takes a named list or a struct type"),
            )),
        };
    }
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

/// The columns of `type_table(columns = )` and of `new_table_type()`: each a
/// field type, a `field()`, or a `column()`, which adds `unique` and
/// `required`; or a table type object, of `type_table()` or a declared table
/// type, whose columns these are. `new_table_type(like = )` gives the list of
/// `like` and `columns` (`r8_like_columns`): the columns of `like`, a table
/// type object, first, then those of `columns`, each at its position among the
/// declaration's columns; `r8_copied_parts_problem()` refuses a name of both
/// before the declaration. spec: R8/class-system#declaring-types
pub(crate) fn columns(
    x: SEXP,
    lookup: &impl TypeLookup,
    path: &str,
) -> Read<Vec<rtemis_r8::ir::ColumnDef>> {
    // The columns of a table type object, or `None` for another object;
    // `takes` states what the argument takes.
    let of_type = |x: SEXP, takes: &str| -> Option<Read<Vec<rtemis_r8::ir::ColumnDef>>> {
        if inherits(x, "r8_field_type") {
            return Some(match crate::irde::from_r::<FieldType>(x) {
                Ok(FieldType::Table { columns, .. }) => Ok(columns.to_vec()),
                _ => Err(problem(
                    "field_type",
                    path,
                    format!("the field type is not a table; {takes}"),
                )),
            });
        }
        let q = type_object_name(x)?;
        Some(match lookup.find(&q) {
            Some(TypeDef::Table(t)) => Ok(t.columns.to_vec()),
            _ => Err(problem(
                "field_type",
                path,
                format!("`{q}` is not a table type; {takes}"),
            )),
        })
    };
    let (mut out, x) = if inherits(x, "r8_like_columns") {
        let takes = "`like` takes a table type";
        let like = of_type(member(x, "like"), takes)
            .unwrap_or_else(|| Err(problem("field_type", path, takes)))?;
        (like, member(x, "columns"))
    } else if let Some(copied) = of_type(x, "`columns` takes a named list or a table type") {
        return copied;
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
        if field.resolve.is_some() {
            return Err(problem(
                "resolve_position",
                &format!("{p}/resolve"),
                format!(
                    "column `{n}` has a fill policy, which the fields of a struct or a struct variant take"
                ),
            ));
        }
        out.push(rtemis_r8::ir::ColumnDef {
            field,
            unique: column && is_true(member(c, "unique")),
            required: !column || is_true(member(c, "required")),
        });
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
                return Err(build_problem(&path, BuildError::NotVariant { name: n }));
            }
            let of = member(v, "of");
            let of = if is_null(of) {
                None
            } else {
                Some(
                    attr_string(of, sym_r8_name())
                        .and_then(|q| QualifiedName::parse(&q).ok())
                        .ok_or_else(|| {
                            build_problem(&format!("{path}/of"), BuildError::VariantOf)
                        })?,
                )
            };
            let kind = rtemis_r8::ir::build::variant_kind(
                fields(member(v, "fields"), lookup, &format!("{path}/fields"))?,
                rules(member(v, "rules"), &format!("{path}/rules"))?,
                of,
            )
            .map_err(|e| build_problem(&path, e))?;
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

/// The problems of a declaration that does not read, in the form of the
/// declaration check's problems.
fn problems_of(p: Problem) -> List {
    list!(
        code = vec![p.code.to_string()],
        path = vec![p.path],
        message = vec![p.message]
    )
}

/// Declares a struct or an enum from the user's objects: claims the
/// namespace, reads the declaration, checks it, registers it, and writes its
/// record.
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
/// @return List: `owner`, the package that owns the namespace when it is not
///   `package`, otherwise `""`; `problems`, as character vectors `code`,
///   `path`, and `message`; `record`, the record when the declaration
///   registers, otherwise `NULL`; and `required`, the names of a struct's
///   required fields.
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
) -> extendr_api::Result<List> {
    let kind: &str = &kind;
    let name: &str = &name;
    let description: &str = &description;
    let tag: &str = &tag;
    let namespace: &str = &namespace;
    let package: &str = &package;
    let parent: &str = &parent;
    let owner = crate::declare::claim_namespace(namespace, package)?;
    let empty = || {
        list!(
            code = Vec::<String>::new(),
            path = Vec::<String>::new(),
            message = Vec::<String>::new()
        )
    };
    if !owner.is_empty() {
        return Ok(list!(
            owner = owner,
            problems = empty(),
            record = (),
            formals = (),
            required = Vec::<bool>::new()
        ));
    }
    let snapshot = crate::declare::snapshot()?;
    let lookup = &*snapshot;
    let def = (|| -> Read<TypeDef> {
        let n = self::name(name, "/name")?;
        let version = u32::try_from(version).unwrap_or(1);
        let m = unsafe { members.get() };
        Ok(if kind == "enum" {
            TypeDef::Enum(EnumDef {
                name: n,
                description: description.to_string(),
                tag: self::name(tag, "/tag")?,
                version,
                variants: variants(m, lookup)?,
                migrations: Vec::new(),
                aliases: Vec::new(),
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
                migrations: Vec::new(),
                aliases: Vec::new(),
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
                migrations: Vec::new(),
                aliases: Vec::new(),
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
                owner = "",
                problems = decl_problems(&errors),
                record = (),
                formals = (),
                required = Vec::<bool>::new()
            ));
        }
        Err(p) => {
            return Ok(list!(
                owner = "",
                problems = problems_of(p),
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
        ),
        _ => (Robj::from(()), Vec::new()),
    };
    let q = QualifiedName {
        namespace: Name::new(namespace).map_err(|e| extendr_api::Error::Other(e.to_string()))?,
        name: def.name().clone(),
    };
    let (problems, stale) = crate::declare::declare_type(def, namespace)?;
    let failed = problems.index("code").map(|c| c.len() > 0).unwrap_or(false);
    let record = if failed {
        Robj::from(())
    } else {
        Robj::from(crate::declare::type_record(&q)?.as_slice())
    };
    Ok(list!(
        owner = "",
        problems = problems,
        record = record,
        formals = formals,
        required = required,
        stale = stale
    ))
}

/// The constructor formals of a struct, from the fields as given, and which
/// fields are required. A required field has no default argument; a field
/// with a default takes it, except a `json_ir()` default, which construction
/// fills; any other field takes `NULL`. An inherited field takes the child's
/// default from `defaults`, or else the parent constructor's formal.
fn struct_formals(
    members: SEXP,
    defaults: SEXP,
    parent_formals: SEXP,
    def: &StructDef,
) -> (Robj, Vec<bool>) {
    let mut b = crate::irser::Builder::with_capacity(def.fields.len());
    let mut required = Vec::with_capacity(def.fields.len());
    // The formals made here, kept until the list holds them.
    let mut made: Vec<Robj> = Vec::new();
    // The fields of a struct type give the defaults of its constructor.
    let copied = inherits(members, "r8_struct_fields");
    let own = if copied {
        entries(member(members, "formals"))
    } else {
        entries(members)
    };
    let parent = entries(parent_formals);
    let given = entries(defaults);
    for f in &def.fields {
        let n = f.name.as_str();
        let r = f.is_required();
        required.push(r);
        let value = if r {
            unsafe { extendr_ffi::R_MissingArg }
        } else if f.inherited_from.is_some() {
            match given.iter().find(|(k, _)| k == n) {
                Some((_, d)) if !inherits(*d, "r8_json_ir") => *d,
                Some(_) => crate::rview::nil(),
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
            if copied {
                b.object(n, x);
                continue;
            }
            let d = member(x, "default");
            if inherits(x, "r8_field")
                && is_true(member(x, "has_default"))
                && !is_null(d)
                && !inherits(d, "r8_json_ir")
            {
                d
            } else {
                match &f.ty {
                    // An option of a scalar type shows its missing value.
                    FieldType::Option { inner, .. } if inner.is_scalar() => {
                        let r = crate::construct::missing_formal(inner);
                        let s = unsafe { r.get() };
                        made.push(r);
                        s
                    }
                    _ => crate::rview::nil(),
                }
            }
        };
        b.object(n, value);
    }
    (b.list(), required)
}

/// The child `s`, which holds the fields and rules it adds, lowered onto
/// its registered parent `parent` with the defaults `defaults` of inherited
/// fields; the problems of the lowering, at paths of the child's declaration.
fn extend(
    mut s: StructDef,
    parent: &str,
    defaults: SEXP,
    lookup: &(impl TypeLookup + Sized),
) -> Read<std::result::Result<StructDef, Vec<rtemis_r8::ir::DeclError>>> {
    let pq = QualifiedName::parse(parent)
        .map_err(|e| problem("extends_unknown", "/extends", e.to_string()))?;
    let p = match lookup.find(&pq) {
        Some(TypeDef::Struct(p)) => p,
        Some(TypeDef::Enum(_)) => {
            return Err(problem(
                "extends_not_struct",
                "/extends",
                format!("`{pq}` is an enum; `extends` names a struct"),
            ));
        }
        Some(TypeDef::Table(_)) => {
            return Err(problem(
                "extends_not_struct",
                "/extends",
                format!("`{pq}` is a table; `extends` names a struct"),
            ));
        }
        None => {
            return Err(problem(
                "extends_unknown",
                "/extends",
                format!("`{pq}` is not a registered type"),
            ));
        }
    };
    let mut changes = Vec::new();
    for (i, (n, x)) in entries(defaults).into_iter().enumerate() {
        let path = format!("/defaults/{i}");
        let n = name(&n, &path)?;
        let default = match p.fields.iter().find(|f| f.name == n) {
            // `NULL` removes the default, which the lowering admits for an
            // `type_option()` field only.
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

/// The problems of a declaration check, as character vectors.
fn decl_problems(errors: &[rtemis_r8::ir::DeclError]) -> List {
    list!(
        code = errors
            .iter()
            .map(|e| e.code.to_string())
            .collect::<Vec<_>>(),
        path = errors.iter().map(|e| e.path.clone()).collect::<Vec<_>>(),
        message = errors
            .iter()
            .map(|e| crate::fieldtype::in_r(&e.message))
            .collect::<Vec<_>>()
    )
}

/// `type_table(columns = , open = , rules = )`, its columns as fields.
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
        Err(p) => declaration_problem(&p.message, p.code, &p.path)?,
    })
}

/// The canonical JSON text of the default `x` of a field of type `type`, the
/// document form of its literal, or `""` when `x` is not a default of that
/// type.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_default_canonical(x: Robj, r#type: Robj) -> extendr_api::Result<String> {
    let snapshot = crate::declare::snapshot()?;
    let Ok(ty) = crate::irde::from_r::<FieldType>(unsafe { r#type.get() }) else {
        return Ok(String::new());
    };
    Ok(default_value(unsafe { x.get() }, &ty, &*snapshot, "", "")
        .ok()
        .and_then(|l| l.to_tree(&ty, &*snapshot).ok())
        .map(|t| rtemis_r8::canonical::canonical_text(&t.to_value()))
        .unwrap_or_default())
}

/// The required fields of `new_trait(required_fields = )`: each a field type,
/// an R8 type object, or `field(type, description = )`; a default, a fill
/// policy, `sensitive`, a unit, and extensions belong to a struct's field.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_required_fields(required_fields: Robj) -> extendr_api::Result<Robj> {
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
                if f.default.is_some()
                    || f.resolve.is_some()
                    || f.sensitive
                    || f.unit.is_some()
                    || f.extensions.is_some()
                {
                    return Err(problem(
                        "required_field_form",
                        &format!("/required_fields/{i}"),
                        format!(
                            "required field `{}` has a type and a description; its default, fill policy, sensitivity, unit, and extensions belong to a struct's field",
                            f.name
                        ),
                    ));
                }
                Ok(rtemis_r8::ir::RequiredField {
                    name: f.name,
                    ty: f.ty,
                    description: f.description,
                })
            })
            .collect()
    })();
    Ok(match built {
        Ok(r) => crate::irser::declarations_to_r(&r, &*snapshot)
            .map_err(|e| extendr_api::Error::Other(e.to_string()))?,
        Err(p) => declaration_problem(&p.message, p.code, &p.path)?,
    })
}

/// The problem of a declaration that does not read, as
/// `declaration_failed()` in R takes it: `message`, `code`, and `path`, of
/// class `r8_declaration_problems`.
fn declaration_problem(message: &str, code: &str, path: &str) -> extendr_api::Result<Robj> {
    let mut r: Robj = list!(message = message, code = code, path = path).into();
    r.set_class(["r8_declaration_problems"])?;
    Ok(r)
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
/// @return List: The IR parameters, or the problem of one that does not read,
///   of class `r8_declaration_problems`.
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
                Some(field_type(t).map_err(|e| build_problem(&format!("{path}/type"), e))?)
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
                    (Some(FieldType::Option { inner }), Some(v)) if is_null(v) => {
                        if inner.is_scalar() {
                            return Err(problem(
                                "default_null",
                                &format!("{path}/default"),
                                format!(
                                    "the default of `{n}` is `NULL`, which is no value of the type {}; its default is its missing value, `NA`, or a value of the type",
                                    rtemis_r8::ir::notation::notation(&FieldType::Option {
                                        inner: inner.clone()
                                    })
                                ),
                            ));
                        }
                        default = Some(Box::new(Literal::Null));
                    }
                    (Some(_), Some(v)) if is_null(v) => decided_default = true,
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
        Err(p) => declaration_problem(&p.message, p.code, &p.path)?,
    })
}

extendr_module! {
    mod reader;
    fn r8_params_ir;
    fn r8_required_fields;
    fn r8_declare;
    fn r8_ft_table;
    fn r8_default_canonical;
}
