//! Documents of a call of a typed function, and the JSON Schema of its
//! arguments.
//!
//! A document of a call is a JSON object with the members `"$function"`,
//! the function's qualified name, and `"arguments"`, an object of the
//! arguments by parameter name; `"$types"`, the versions of the named types
//! that the arguments contain, is optional and checked when present.
//! [`read_call`] checks a document against the functions a caller admits and
//! returns every problem at once: of the document's form, of each argument
//! against its parameter's type, and, when every argument holds, of the
//! function's rules. [`arguments_schema`] writes the JSON Schema of the
//! arguments object, which a tool's input schema takes.
//!
//! A function has a document form when every parameter has a type of a
//! document form: no parameter without a type, no `...`, and no
//! `host_class()` outside `option()` ([`undocumented_params`]).

use crate::problem::pointer_token;
use serde_json::{Map, Value, json};

use crate::access::{Access, JsonOf};
use crate::canonical::{Envelope, collect_contained_types, document_error, fill_defaults};
use crate::diagnostic::call::CallExpr;
use crate::emit::{Emitter, Sensitive, Writer};
use crate::ir::{FieldDef, FieldType, FunctionDef, ParamDef, ReturnType};
use crate::name::QualifiedName;
use crate::problem::{Neutral, Problem, Segment};
use crate::rules::TypeLookup;
use crate::tree::{Tree, TreeRef, member_order};
use crate::validate::{ErrorList, RuleCache, ValueError, validate_field_access};

/// The parameters of `def` that a document cannot hold, by name: those
/// without a type, `...`, and those of a type `host_class()` outside
/// `option()`.
pub fn undocumented_params(def: &FunctionDef) -> Vec<String> {
    def.params
        .iter()
        .filter(|p| match p.ty() {
            None => true,
            Some(FieldType::HostClass { .. }) => true,
            Some(_) => false,
        })
        .map(|p| p.name().to_string())
        .collect()
}

/// A parameter's default: `true` when a call may omit its argument.
fn has_default(p: &ParamDef) -> bool {
    match p {
        ParamDef::Name(_) => false,
        ParamDef::Full(p) => p.default.is_some() || p.host_default.is_some() || p.decided_default,
    }
}

/// The JSON Schema 2020-12 of the arguments object of the function `f`, or
/// the names of its parameters that a document cannot hold
/// ([`undocumented_params`]). A parameter without a default is required; one
/// of type `option()` admits `null`. A default in JSON form is `default`, one
/// that is the call which makes a file or a directory is the annotation
/// `x-r8.default_call`, one that the function decides `x-r8.decided_default`, beside
/// the parameter's description, which states its rule, one written in a
/// host's language is the annotation `x-r8.host_default`, and the parameter
/// whose columns a parameter names `x-r8.columns_of`.
/// A double is a number, and `"Infinity"` or `"-Infinity"` as well where the
/// default is one that JSON's numbers do not hold.
/// The function's rules, its return type, and its guarantees, `x-r8.ensures`, are
/// annotations under `x-r8`. With
/// `closed`, `dyn()` and `subtype()` types are the closed lists of
/// [`crate::value_schema::json_schema_with`].
pub fn arguments_schema(
    f: &QualifiedName,
    lookup: &dyn TypeLookup,
    closed: bool,
) -> Result<Value, Vec<String>> {
    let Some(def) = lookup.function_of(f) else {
        return Err(Vec::new());
    };
    let undocumented = undocumented_params(def);
    if !undocumented.is_empty() {
        return Err(undocumented);
    }
    let mut w = crate::value_schema::writer(lookup, closed);
    let mut props = Map::new();
    let mut required = Vec::new();
    for p in &def.params {
        let ParamDef::Full(q) = p else { continue };
        let Some(ty) = &q.ty else { continue };
        let mut s = w.argument(ty, q.default.as_deref());
        if !q.description.is_empty() {
            s["description"] = json!(&*q.description);
        }
        let default = q.default.as_ref().map(|d| d.to_tree(ty, lookup));
        // The call that makes a file is no document of a file.
        let is_call = crate::ir::FileCall::is_of(ty);
        if let Some(Ok(d)) = default.as_ref().filter(|_| !is_call) {
            s["default"] = json!(d);
        }
        // The annotations under `x-r8` join those of the type, such as `dyn`.
        let mut annotate = |key: &str, v: Value| {
            if !s["x-r8"].is_object() {
                s["x-r8"] = json!({});
            }
            s["x-r8"][key] = v;
        };
        if let Some(h) = &q.host_default {
            annotate("host_default", json!({"host": &*h.host, "text": &*h.text}));
        }
        if let Some(Ok(d)) = default.filter(|_| is_call) {
            annotate("default_call", json!(d));
        }
        if q.decided_default {
            annotate("decided_default", json!(true));
        }
        if let Some(c) = &q.columns_of {
            annotate("columns_of", json!(&**c));
        }
        if !has_default(p) {
            required.push(Value::from(q.name.as_str()));
        }
        props.insert(q.name.clone(), s);
    }
    let mut annotations = Map::new();
    annotations.insert("function".into(), json!(f.to_string()));
    // Each rule with its text in the syntax that rules are written in, for a
    // reader of the schema, beside the expression.
    let with_text = |rules: &[crate::ir::RuleDef]| -> Value {
        rules
            .iter()
            .map(|r| {
                let mut v = serde_json::to_value(r).expect("rules serialize");
                v["text"] = json!(crate::rules::text::text(&r.invariant));
                if let Some(w) = &r.when {
                    v["when_text"] = json!(crate::rules::text::text(w));
                }
                v
            })
            .collect()
    };
    if !def.rules.is_empty() {
        annotations.insert("rules".into(), with_text(&def.rules));
    }
    if let Some(ReturnType::Type(t)) = &def.return_type {
        annotations.insert("return_type".into(), w.ty(t));
    }
    if !def.ensures.is_empty() {
        annotations.insert("ensures".into(), with_text(&def.ensures));
    }
    let mut out = Map::new();
    out.insert(
        "$schema".into(),
        json!("https://json-schema.org/draft/2020-12/schema"),
    );
    out.insert("title".into(), json!(f.to_string()));
    if !def.description.is_empty() {
        out.insert("description".into(), json!(def.description));
    }
    out.insert("type".into(), json!("object"));
    out.insert("properties".into(), Value::Object(props));
    if !required.is_empty() {
        out.insert("required".into(), Value::Array(required));
    }
    out.insert("additionalProperties".into(), json!(false));
    out.insert("x-r8".into(), Value::Object(annotations));
    let defs = w.into_defs();
    if !defs.is_empty() {
        out.insert("$defs".into(), Value::Object(defs.into_iter().collect()));
    }
    Ok(Value::Object(out))
}

/// A document of a call that [`read_call`] admits.
#[derive(Debug)]
pub struct Call {
    /// The function's qualified name.
    pub function: QualifiedName,
    /// The arguments given, by parameter name, in the order of the
    /// parameters, each with the defaults of the fields of its values
    /// filled; an omitted argument is not among them.
    pub arguments: Vec<(String, Tree)>,
    /// The problems that the check could not decide: a rule that reads an
    /// omitted argument whose default is written in a host's language, as
    /// `rule_unchecked`.
    pub unchecked: Vec<ValueError>,
}

/// The longest name of a document that a message writes, in characters.
const SHOWN_NAME: usize = 64;

/// The most `unknown_argument` problems of one document.
const UNKNOWN_ARGUMENTS: usize = 10;

/// A name that a document gave, as a message writes it: cut at
/// [`SHOWN_NAME`] characters and `...`, since a document comes from outside
/// the program, and its control characters escaped
/// ([`crate::text::escape_controls`]).
fn shown_name(name: &str) -> String {
    let cut = name.char_indices().nth(SHOWN_NAME).map(|(i, _)| i);
    let mut out = crate::text::escape_controls(&name[..cut.unwrap_or(name.len())]).into_owned();
    if cut.is_some() {
        out.push_str("...");
    }
    out
}

fn form_error(path: &str, message: impl Into<String>) -> ValueError {
    document_error("call_form", path, message.into())
}

/// Reads a document of a call of one of the functions `admitted` and returns
/// the call, or every problem it has: of the document's form (`document_json`,
/// `call_form`), an unknown or inadmissible function (`unknown_function`), a
/// function without a document form (`function_not_documented`), an argument
/// that names no parameter (`unknown_argument`, the first ten, then one for
/// the rest) or that is missing
/// (`missing_argument`), each argument against its parameter's type, with
/// paths under `/arguments`, the versions of `"$types"` when present, and,
/// when every argument holds, the function's rules over the typed
/// parameters, with the defaults of omitted arguments in JSON form filled.
/// The problems of a call that does not hold include its `rule_unchecked`
/// rules.
pub fn read_call(
    text: &str,
    admitted: &[QualifiedName],
    lookup: &dyn TypeLookup,
    cache: &mut RuleCache,
) -> Result<Call, Vec<ValueError>> {
    let doc: Tree = serde_json::from_str(text).map_err(|e| {
        vec![document_error(
            "document_json",
            "",
            crate::canonical::json_fault(&e),
        )]
    })?;
    let Tree::Object(members) = doc else {
        return Err(vec![form_error(
            "",
            "a document of a call must be a JSON object",
        )]);
    };
    let mut errors = Vec::new();
    let mut function = None;
    let mut arguments = None;
    let mut versions = None;
    for (k, v) in members.into_vec() {
        match &*k {
            "$function" => function = Some(v),
            "arguments" => arguments = Some(v),
            "$types" => versions = Some(v),
            other => errors.push(form_error(
                &format!("/{}", pointer_token(other)),
                format!(
                    "`{}` is not a member of a document of a call, which holds `$function`, `arguments`, and `$types`",
                    shown_name(other)
                ),
            )),
        }
    }
    let name = match &function {
        Some(Tree::Str(s)) => match QualifiedName::parse(s) {
            Ok(q) if admitted.contains(&q) => Some(q),
            _ => {
                errors.push(document_error(
                    "unknown_function",
                    "/$function",
                    format!(
                        "`{}` is not a function that this call admits; it admits {}",
                        shown_name(s),
                        admitted_list(admitted)
                    ),
                ));
                None
            }
        },
        _ => {
            errors.push(form_error(
                "/$function",
                "a document of a call must name its function in `$function`, such as \"ns::f\"",
            ));
            None
        }
    };
    let given = match arguments {
        Some(Tree::Object(m)) => Some(m.into_vec()),
        _ => {
            errors.push(form_error(
                "/arguments",
                "a document of a call must hold its arguments in `arguments`, an object",
            ));
            None
        }
    };
    if let Some(Tree::Object(m)) = &versions {
        for (k, v) in m.iter() {
            let whole = matches!(v, Tree::Num(n) if n.as_u64().is_some_and(|x| x >= 1));
            if !whole {
                errors.push(form_error(
                    &format!("/$types/{}", pointer_token(k)),
                    format!(
                        "the version of `{}` must be a whole number of at least 1",
                        shown_name(k)
                    ),
                ));
            }
        }
    }
    let envelope = match &versions {
        None => None,
        Some(Tree::Object(m)) => Some(Envelope {
            versions: m
                .iter()
                .map(|(k, v)| {
                    let v = match v {
                        Tree::Num(n) => n.as_u64(),
                        _ => None,
                    };
                    (&**k, v)
                })
                .collect(),
            declarations: None,
            ir: None,
        }),
        Some(_) => {
            errors.push(form_error(
                "/$types",
                "`$types` must hold a version per type",
            ));
            None
        }
    };
    let (Some(name), Some(given)) = (name, given) else {
        return Err(errors);
    };
    let Some(def) = lookup.function_of(&name) else {
        errors.push(document_error(
            "unknown_function",
            "/$function",
            format!("`{name}` is not registered"),
        ));
        return Err(errors);
    };
    let undocumented = undocumented_params(def);
    if !undocumented.is_empty() {
        errors.push(document_error(
            "function_not_documented",
            "/$function",
            format!(
                "`{name}()` has parameters that a document cannot hold: {}",
                undocumented
                    .iter()
                    .map(|n| format!("`{n}`"))
                    .collect::<Vec<_>>()
                    .join(", ")
            ),
        ));
        return Err(errors);
    }
    let mut args: Vec<(String, Tree)> = Vec::with_capacity(given.len());
    let names: Vec<&str> = def.params.iter().map(ParamDef::name).collect();
    let mut unknown = 0;
    for (k, v) in given {
        if names.contains(&&*k) {
            args.push((k.into(), v));
        } else {
            unknown += 1;
            if unknown > UNKNOWN_ARGUMENTS {
                continue;
            }
            errors.push(ValueError {
                code: "unknown_argument",
                path: format!("/arguments/{}", pointer_token(&k)),
                message: format!(
                    "`{}` is not a parameter of `{name}()`, whose parameters are {}",
                    shown_name(&k),
                    names
                        .iter()
                        .map(|n| format!("`{n}`"))
                        .collect::<Vec<_>>()
                        .join(", ")
                ),
                nearest: crate::name::nearest(&k, names.iter().copied()).map(str::to_string),
                ..Default::default()
            });
        }
    }
    if unknown > UNKNOWN_ARGUMENTS {
        errors.push(ValueError {
            code: "unknown_argument",
            path: "/arguments".to_string(),
            message: format!(
                "{} more arguments name no parameter of `{name}()`",
                unknown - UNKNOWN_ARGUMENTS
            ),
            ..Default::default()
        });
    }
    let mut ordered = Vec::with_capacity(args.len());
    for p in &def.params {
        let ty = p.ty().expect("a parameter of a document form has a type");
        let at = args.iter().position(|(k, _)| k == p.name());
        let Some(at) = at else {
            if !has_default(p) {
                errors.push(ValueError {
                    code: "missing_argument",
                    path: format!("/arguments/{}", pointer_token(p.name())),
                    segments: vec![Segment::Field(p.name().to_string())],
                    problem: Some(Problem::Required { na: false }),
                    ..Default::default()
                });
            }
            continue;
        };
        let (k, mut v) = args.swap_remove(at);
        let found = validate_field_access(JsonOf::of(TreeRef::new(&v)), ty, lookup, cache);
        if found.is_empty() {
            fill_defaults(&mut v, ty, lookup);
        }
        // `null` is the value null of an option; a document omits an
        // argument to take its default.
        let omit = matches!(v, Tree::Null)
            .then(|| omit_suggestion(p))
            .flatten();
        for mut e in found {
            if e.path.is_empty() && omit.is_some() {
                e.suggestion.clone_from(&omit);
            }
            e.path = format!("/arguments/{}{}", pointer_token(&k), e.path);
            e.segments.insert(0, Segment::Field(k.clone()));
            errors.push(e);
        }
        ordered.push((k, v));
    }
    if let Some(envelope) = &envelope {
        let mut found = std::collections::BTreeMap::new();
        for (k, v) in &ordered {
            if let Some(ty) = def
                .params
                .iter()
                .find(|p| p.name() == k)
                .and_then(ParamDef::ty)
            {
                collect_contained_types(JsonOf::of(TreeRef::new(v)), ty, lookup, &mut found);
            }
        }
        for (n, current) in found {
            envelope.check_contained(&n, current, &mut errors);
        }
    }
    let mut unchecked = Vec::new();
    if errors.is_empty() && !def.rules.is_empty() {
        rule_problems(def, &ordered, lookup, &mut errors, &mut unchecked);
    }
    for e in &mut errors {
        if let Some(text) = e.sentence(&Neutral) {
            e.message = text;
        }
    }
    if errors.is_empty() {
        Ok(Call {
            function: name,
            arguments: ordered,
            unchecked,
        })
    } else {
        errors.extend(unchecked);
        Err(errors)
    }
}

/// The suggestion for `null` given at the parameter `p`, whose type is no
/// option, where it has a default: the argument omitted.
fn omit_suggestion(p: &ParamDef) -> Option<crate::diagnostic::Suggestion> {
    let ParamDef::Full(q) = p else { return None };
    let words = if q.default.is_some() {
        format!("omit `{}` to take its default", q.name)
    } else if q.decided_default {
        format!("omit `{}`, whose value the function decides", q.name)
    } else {
        return None;
    };
    Some(crate::diagnostic::Suggestion::words(words))
}

/// The functions that a call admits, as a message names them: `none`, or their
/// names in backticks ([`crate::problem::name_series`]).
fn admitted_list(admitted: &[QualifiedName]) -> String {
    if admitted.is_empty() {
        return "none".to_string();
    }
    let names: Vec<String> = admitted.iter().map(ToString::to_string).collect();
    crate::problem::name_series(names.iter().map(String::as_str), "and")
}

/// The record that the rules of a call read: each argument in `given`, and
/// the constant default in JSON form, filled by `fill_defaults()`, of each
/// omitted argument that has one; with the names of the omitted arguments
/// whose default the function decides or is written in a host's language,
/// which the record does not hold.
pub(crate) fn rule_record<'a>(
    params: &'a [ParamDef],
    given: &[(String, Tree)],
    lookup: &dyn TypeLookup,
) -> (Tree, Vec<&'a str>) {
    let mut decided = Vec::new();
    let mut values: Vec<(Box<str>, Tree)> = Vec::with_capacity(params.len());
    for p in params {
        if let Some((_, v)) = given.iter().find(|(k, _)| k == p.name()) {
            values.push((p.name().into(), v.clone()));
            continue;
        }
        if let ParamDef::Full(q) = p {
            if let (Some(d), Some(ty)) = (&q.default, &q.ty) {
                let mut d = d.to_tree(ty, lookup).unwrap_or(Tree::Null);
                fill_defaults(&mut d, ty, lookup);
                values.push((q.name.as_str().into(), d));
            } else if q.host_default.is_some() || q.decided_default {
                decided.push(q.name.as_str());
            }
        }
    }
    (Tree::Object(values.into_boxed_slice()), decided)
}

/// The problems of the rules `rules` over the parameters `params` of a
/// function or a method, declared at `path`, that read only parameters
/// with a constant default and that those defaults violate, or that do not
/// evaluate over them, so that every call that omits the arguments fails
/// (`default_violates_rule`, at `{path}/rules/{i}`). The record of the
/// defaults holds each constant default, filled at every depth
/// (`Literal::fill_defaults()`), in declared order, as a call that gives no
/// argument reads it. A rule that reads a
/// required parameter, or one whose default the function decides or is
/// written in a host's language, is checked at each call alone, since a
/// parameter that the record does not hold is absent and `is_missing()` of it is
/// true. A rule that does not compile is the problem of the declaration's
/// other checks.
pub fn check_param_defaults(
    params: &[ParamDef],
    rules: &[crate::ir::RuleDef],
    path: &str,
    lookup: &dyn TypeLookup,
) -> Vec<crate::ir::DeclError> {
    if rules.is_empty() {
        return Vec::new();
    }
    let constant = |p: &ParamDef| matches!(p, ParamDef::Full(q) if q.default.is_some());
    let unset: Vec<&str> = params
        .iter()
        .filter(|p| !constant(p))
        .map(ParamDef::name)
        .collect();
    let scope = crate::ir::params_scope(params);
    let record = crate::ir::Literal::Record(
        params
            .iter()
            .filter_map(|p| {
                let ParamDef::Full(q) = p else { return None };
                let mut d = (**q.default.as_ref()?).clone();
                d.fill_defaults(q.ty.as_ref()?, lookup);
                Some((Box::from(q.name.as_str()), d))
            })
            .collect(),
    );
    let view = crate::ir::LiteralRef::new(&record);
    crate::ir::rules_over_defaults(rules, &scope, view, &unset, lookup)
        .into_iter()
        .map(|v| {
            crate::ir::DeclError::of_kind(
                format!("{path}/rules/{}", v.index),
                crate::ir::DeclErrorKind::DefaultViolatesRule {
                    violation: Box::new(v),
                    of: crate::ir::DefaultsOf::Call,
                },
            )
        })
        .collect()
}

/// The violations of the rules of `def` by the arguments `given`, with the
/// defaults in JSON form of omitted arguments; a rule that reads an omitted
/// argument whose default the function decides or is written in a host's
/// language goes to `unchecked`. The rules are compiled for the call. The
/// first [`ERROR_LIMIT`](crate::validate::ERROR_LIMIT) problems are listed and
/// the others counted ([`ErrorList`]).
fn rule_problems(
    def: &FunctionDef,
    given: &[(String, Tree)],
    lookup: &dyn TypeLookup,
    errors: &mut Vec<ValueError>,
    unchecked: &mut Vec<ValueError>,
) {
    let scope: Vec<FieldDef> = def.rule_scope();
    let (record, decided) = rule_record(&def.params, given, lookup);
    let view = JsonOf::of(TreeRef::new(&record));
    let mut list = ErrorList::default();
    for (ri, r) in def.rules.iter().enumerate() {
        let rule = crate::rules::CompiledRule::compile(r, &scope, lookup).ok();
        let reads = |n: &&&str| rule.as_ref().is_some_and(|x| x.reads_field(n));
        if let Some(n) = decided.iter().find(reads) {
            unchecked.push(ValueError {
                code: "rule_unchecked",
                path: "/arguments".to_string(),
                rule: r.id.clone(),
                rule_index: Some(ri),
                message: format!(
                    "the rule reads `{n}`, whose value the function decides when it runs"
                ),
                ..Default::default()
            });
            continue;
        }
        list.check_rule((r, ri), rule.as_ref(), view, &scope, lookup, "/arguments");
    }
    errors.extend(list.into_errors());
}

/// `(f, arguments, lookup) -> text`: the document of a call of `f` in RFC 8785
/// form, each argument a parameter's name and its valid value in any host
/// form, written in place, with `"$types"` holding the version of every named
/// type that the arguments contain. A field that a value omits is left out,
/// and a parameter without a type is `null`; [`read_call`] checks the text. The first
/// parameter whose argument has sensitive content, and that content, where the document
/// withholds it: that of a sensitive field, unless `sensitive`, and the cells of a
/// sensitive column always ([`crate::canonical::document_unless_sensitive()`]).
pub fn write_call<'a, A: Access<'a>>(
    f: &QualifiedName,
    arguments: &[(&str, A)],
    lookup: &dyn TypeLookup,
    sensitive: bool,
) -> Result<String, (String, Sensitive)> {
    let params = lookup.function_of(f).map_or(&[][..], |d| &d.params);
    let mut arguments = arguments.to_vec();
    arguments.sort_by(|a, b| member_order(a.0, b.0));
    // The arguments first, which collects the contained types.
    let mut e = Emitter::new(lookup, String::new(), true);
    e.skip_omitted = true;
    e.w.begin_object();
    for (k, v) in arguments {
        e.w.key(k);
        match (params.iter().find(|p| p.name() == k)).and_then(ParamDef::ty) {
            Some(ty) => e.value(ty, v),
            None => e.w.null(),
        }
        if e.sensitive.is_withheld(sensitive) {
            return Err((k.to_string(), e.sensitive));
        }
    }
    e.w.end_object();
    let mut types: Vec<_> = e.contained.iter().collect();
    types.sort_by(|a, b| member_order(a.0, b.0));
    let mut w = Writer::new(String::new(), true);
    w.begin_object();
    w.key("$function");
    w.string(&f.to_string());
    w.key("$types");
    w.begin_object();
    for (k, version) in types {
        w.key(k);
        w.number(f64::from(*version));
    }
    w.end_object();
    w.key("arguments");
    let mut out = w.out;
    out.push_str(&e.w.out);
    out.push('}');
    Ok(out)
}

impl CallExpr {
    /// The call document of this call or value: `{"$function": "ns::f",
    /// "arguments": {...}}` for a call, `{"$ref": "x"}` for a reference,
    /// `{"$hole": "value"}` for a hole, `{"$expression": e}` for an expression,
    /// `{"$type": "ns::T"}` for a type object, `{"$duration": 30, "unit":
    /// "days"}` for a duration, `{"$function": "ns::f", "$splice": v}` for a
    /// splice, `{"$typed_function": "f", "parameters":
    /// [...], "body": ..., "return_type": ...}` for a typed function, and the
    /// JSON form of a value, a record's further members as the member `...`.
    /// The caller's code: `{"$variable": "tys"}` for a name and
    /// `{"$member": "site", "of": object}` for a member. Opaque code is
    /// `{"$source": "..."}`: the caller's code as its host writes it
    /// ([`crate::diagnostic::call::caller_code`]), and the text in the neutral syntax of an example's
    /// call with an argument by position, code left out, a function literal,
    /// a method, and an assignment.
    pub fn to_document(&self) -> Value {
        match self {
            CallExpr::Call {
                function,
                arguments,
            } if arguments.iter().all(|(k, _)| !k.is_empty()) => {
                let mut args = Map::new();
                for (k, v) in arguments {
                    args.insert(k.clone(), v.to_document());
                }
                serde_json::json!({"$function": function, "arguments": args})
            }
            // The forms of an example: a call with an unnamed argument, code
            // left out, a function literal, a method, and an assignment, each
            // as its text in the neutral syntax.
            CallExpr::Call { .. }
            | CallExpr::Elided
            | CallExpr::Function { .. }
            | CallExpr::Method { .. }
            | CallExpr::Assign { .. } => tagged(
                "$source",
                &crate::diagnostic::call::Writer::write(&Neutral, self),
            ),
            CallExpr::Source(t) => tagged("$source", t),
            CallExpr::Splice { function, list } => {
                serde_json::json!({"$function": function, "$splice": list.to_document()})
            }
            CallExpr::Reference(r) => tagged("$ref", r),
            CallExpr::Variable(v) => tagged("$variable", v),
            CallExpr::Member { object, name } => {
                serde_json::json!({"$member": name, "of": object.to_document()})
            }
            CallExpr::Hole(h) => tagged("$hole", h),
            CallExpr::Expression(e) => serde_json::json!({"$expression": e}),
            CallExpr::Type(t) => tagged("$type", t),
            CallExpr::Duration { value, unit } => CallExpr::record([
                ("$duration", CallExpr::Double(*value)),
                ("unit", CallExpr::from(unit.name())),
            ])
            .to_document(),
            CallExpr::Nothing => Value::Null,
            CallExpr::Logical(b) => Value::Bool(*b),
            CallExpr::Integer(n) => Value::from(*n),
            // JSON's numbers hold no infinity.
            CallExpr::Double(f64::INFINITY) => Value::from("Infinity"),
            CallExpr::Double(f64::NEG_INFINITY) => Value::from("-Infinity"),
            CallExpr::Double(x) => Value::from(*x),
            CallExpr::Text(s) => Value::from(s.as_str()),
            CallExpr::Vector(items) => {
                Value::Array(items.iter().map(CallExpr::to_document).collect())
            }
            CallExpr::Record { members, more } => {
                let mut m = Map::new();
                for (k, v) in members {
                    m.insert(k.clone(), v.to_document());
                }
                if *more {
                    m.insert("...".to_string(), Value::Bool(true));
                }
                Value::Object(m)
            }
            CallExpr::TypedFunction {
                name,
                parameters,
                body,
                return_type,
            } => {
                let parameters: Vec<Value> = parameters
                    .iter()
                    .map(|p| {
                        let mut m = Map::new();
                        m.insert("name".to_string(), Value::from(p.name.as_str()));
                        m.insert("type".to_string(), p.ty.to_document());
                        if let Some(d) = &p.default {
                            m.insert("default".to_string(), Value::from(d.as_str()));
                        }
                        Value::Object(m)
                    })
                    .collect();
                serde_json::json!({
                    "$typed_function": name,
                    "parameters": parameters,
                    "body": body,
                    "return_type": return_type.to_document(),
                })
            }
        }
    }
}

/// The object `{tag: value}` of a call document.
fn tagged(tag: &str, value: &str) -> Value {
    Value::Object(Map::from_iter([(tag.to_string(), Value::from(value))]))
}
