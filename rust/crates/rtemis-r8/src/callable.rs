//! The text of a callable: a typed function, a generic, a trait, and a
//! converter, as lines of spans with roles ([`crate::text`]), which every
//! encoder writes: a header, the usage line of the parameters' names, an
//! aligned row for each parameter (its type, `its class selects the method`, and its default),
//! the return type after `->`, and, for a generic, its methods by the shape of
//! their set, wrapped at a width.

use std::collections::HashMap;

use crate::ir::dispatch::{class_element, impls_by_namespace, positions};
use crate::ir::{
    FieldType, FunctionDef, MethodDef, ParamDef, ReturnType, RuleDef, TraitDef, TypeRef,
};
use crate::layout::declaration::plain;
use crate::name::QualifiedName;
use crate::problem::Syntax;
use crate::rules::DocumentSet;
use crate::text::{Line, Role, Span, Text};

/// A parameter of a signature, as the host shows it.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct Param {
    /// The name.
    pub name: String,
    /// Whether dispatch reads it.
    pub dispatched: bool,
    /// Its declared type in the notation of types; `None` without one.
    pub ty: Option<String>,
    /// Its default as the host writes it; `None` without one.
    pub default: Option<String>,
    /// Its description.
    pub description: String,
    /// The parameter whose columns its strings name; `None` without one.
    pub columns_of: Option<String>,
}

/// The signature of a function or a method.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct Signature {
    /// The name as the host calls it, such as `r8map` or `labels<-`.
    pub name: String,
    /// The parameters, in order.
    pub params: Vec<Param>,
    /// The return type in the notation of types; `None` without one.
    pub returns: Option<String>,
}

/// A method of a generic: its dispatched positions in the notation of types,
/// and the return type that it declares where it declares its own.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Method {
    /// The positions, in the order of the dispatched parameters.
    pub tuple: Vec<String>,
    /// The method's own return type.
    pub returns: Option<String>,
}

impl Signature {
    /// The signature of the method `m` of a trait, as `name` calls it, with the
    /// defaults as the host writes them, `defaults`, by name, and its types in
    /// the notation of `s`.
    pub fn of_method(
        name: &str,
        m: &MethodDef,
        defaults: &HashMap<String, String>,
        s: &dyn Syntax,
    ) -> Signature {
        let dispatched = m.dispatch_positions();
        let returns = m.return_type.as_ref();
        Signature::of_params(
            name,
            &m.params,
            m.positional,
            &dispatched,
            returns,
            defaults,
            s,
        )
    }

    /// The signature of the typed function `f` of the qualified name `q`, as
    /// the host's code calls it, with the defaults `defaults` by name.
    pub fn of_function(
        q: &QualifiedName,
        f: &FunctionDef,
        defaults: &HashMap<String, String>,
        s: &dyn Syntax,
    ) -> Signature {
        let returns = f.return_type.as_ref();
        Signature::of_params(
            &called(&q.to_string(), s),
            &f.params,
            f.positional,
            &[],
            returns,
            defaults,
            s,
        )
    }

    /// The signature of a function that the registry lacks, of the parameters
    /// `names`, with the defaults `defaults` by name.
    pub fn of_names(
        name: &str,
        names: Vec<String>,
        defaults: &HashMap<String, String>,
    ) -> Signature {
        let params = (names.into_iter())
            .map(|name| Param {
                default: defaults.get(&name).cloned(),
                name,
                ..Param::default()
            })
            .collect();
        Signature {
            name: name.to_string(),
            params,
            returns: None,
        }
    }

    /// The signature of the parameters `params`, as `name` calls them, with
    /// the defaults `defaults` by name and the return type `returns`;
    /// `dispatched` holds the positions of the dispatched parameters. After the
    /// first `positional`, where the declaration gives the count, `...` marks
    /// the parameters that take an argument by its full name alone.
    fn of_params(
        name: &str,
        params: &[ParamDef],
        positional: Option<usize>,
        dispatched: &[usize],
        returns: Option<&ReturnType>,
        defaults: &HashMap<String, String>,
        s: &dyn Syntax,
    ) -> Signature {
        let param = |i: usize| {
            let (ty, description, columns_of) = match &params[i] {
                ParamDef::Full(f) => (
                    f.ty.as_ref().map(|t| plain(t, s)),
                    f.description.to_string(),
                    f.columns_of.as_deref().map(String::from),
                ),
                ParamDef::Name(_) => (None, String::new(), None),
            };
            Param {
                name: params[i].name().to_string(),
                dispatched: dispatched.contains(&i),
                ty,
                default: defaults.get(params[i].name()).cloned(),
                description,
                columns_of,
            }
        };
        let named: Vec<usize> = (0..params.len())
            .filter(|&i| params[i].name() != "...")
            .collect();
        let shown: Vec<Param> = match positional {
            Some(k) if k <= named.len() => {
                let boundary = Param {
                    name: "...".to_string(),
                    ..Param::default()
                };
                let (before, after) = named.split_at(k);
                (before.iter().map(|&i| param(i)))
                    .chain(std::iter::once(boundary))
                    .chain(after.iter().map(|&i| param(i)))
                    .collect()
            }
            _ => (0..params.len()).map(param).collect(),
        };
        let first = (dispatched.first())
            .and_then(|&i| params.get(i))
            .map_or("x", |p| p.name());
        Signature {
            name: name.to_string(),
            params: shown,
            returns: returns.map(|r| match r {
                ReturnType::Type(t) => plain(t, s),
                ReturnType::SelfType(_) => format!("the type of {first}"),
            }),
        }
    }
}

/// The name by which the host's code calls the function of the qualified name
/// `qualified` from its own namespace: `r8map` in R for `R8::map`.
fn called(qualified: &str, s: &dyn Syntax) -> String {
    let call = s.function(qualified);
    let call = call.strip_suffix("()").unwrap_or(&call);
    call.rsplit_once("::")
        .map_or(call, |(_, name)| name)
        .to_string()
}

/// The name of the function `q` in a header, its namespace and the name by
/// which the host's code calls it: `R8::r8select` in R for `R8::select`.
pub fn header_name(q: &QualifiedName, s: &dyn Syntax) -> String {
    format!("{}::{}", q.namespace, called(&q.to_string(), s))
}

/// The generic of the method `method` of the trait `t`, of the qualified name
/// `q`: its name in a header, `R8::r8map` in R for `R8::map` and
/// `ns::Area@area` for a method of a trait with several, and its signature,
/// with the defaults `defaults` by name; `None` for a method that the trait
/// lacks.
pub fn generic_signature(
    q: &QualifiedName,
    t: &TraitDef,
    method: &str,
    defaults: &HashMap<String, String>,
    s: &dyn Syntax,
) -> Option<(String, Signature)> {
    let m = t.methods.iter().find(|m| m.name.as_str() == method)?;
    let (name, call) = if t.generic {
        let call = called(&format!("{}::{method}", q.namespace), s);
        (format!("{}::{call}", q.namespace), call)
    } else {
        (format!("{q}@{method}"), method.to_string())
    };
    Some((name, Signature::of_method(&call, m, defaults, s)))
}

/// The methods of the generic of the method `method` of the trait `t`, of the
/// qualified name `q`: for each impl of `docs`, its dispatched positions
/// ([`position_notation()`]) and the return type that it declares.
pub fn generic_methods(
    docs: &DocumentSet,
    q: &QualifiedName,
    t: &TraitDef,
    method: &str,
    s: &dyn Syntax,
) -> Vec<Method> {
    let arity = t.dispatch_arity();
    (impls_by_namespace(docs, q).into_iter())
        .map(|(_, imp)| Method {
            tuple: (positions(imp, arity).into_iter())
                .map(|p| position_notation(p, s))
                .collect(),
            returns: (imp.methods.iter())
                .find(|i| i.name().as_str() == method)
                .and_then(|i| i.return_type())
                .map(|r| plain(r, s)),
        })
        .collect()
}

/// The dispatched position `p` in a list of methods: for an S3 class of R that
/// a field type states, the notation of the `type_vec()` form that declares
/// it, so that a method written `type_vec(type_date())` reads `vector of date`
/// as one written `type_vec(type_double())` reads `vector of double`; the
/// position's name otherwise. A refusal of dispatch names the class itself
/// ([`crate::diagnostic::dispatch::position_text()`]), which is the class of
/// the call's argument.
pub fn position_notation(p: &TypeRef, s: &dyn Syntax) -> String {
    let element = match p {
        TypeRef::HostClass {
            host,
            package,
            class,
            ..
        } if host == "r" && package.is_empty() => class_element(class),
        _ => None,
    };
    element.map_or_else(
        || p.to_string(),
        |element| {
            let ty = FieldType::Vec {
                element: Box::new(element),
                min_length: None,
                max_length: None,
                unique: false,
            };
            plain(&ty, s)
        },
    )
}

/// The display width of spans ([`crate::layout::display_width`]).
fn width_of(spans: &[Span]) -> usize {
    spans
        .iter()
        .map(|s| crate::layout::display_width(&s.text))
        .sum()
}

/// A span of a type or a class: an R8 type by its name, and another in the
/// role of other types.
fn type_span(t: &str) -> Span {
    Span::new(t, Role::TypeName)
}

/// The header `<r8 kind name>`.
pub(crate) fn header(kind: &str, name: &str) -> Line {
    Line::new(
        0,
        vec![
            Span::new("<", Role::Bracket),
            Span::new(format!("r8 {kind} "), Role::Muted),
            Span::new(name, Role::TypeName),
            Span::new(">", Role::Bracket),
        ],
    )
}

/// The usage lines of a signature at `depth`: its call with each default
/// inline, as R's `args()` shows it, wrapped at `width` columns with a hanging
/// indent; a replacement function as its call, `labels(x) <- value`; the names
/// of the dispatched parameters in the role [`Role::Dispatch`].
pub(crate) fn usage(sig: &Signature, depth: usize, width: usize) -> Vec<Line> {
    let item = |p: &Param| {
        let mut spans = vec![Span::new(
            p.name.clone(),
            if p.dispatched {
                Role::Dispatch
            } else {
                Role::Plain
            },
        )];
        if let Some(d) = &p.default {
            spans.push(Span::new(" = ", Role::Plain));
            spans.push(Span::new(d.clone(), Role::Scalar));
        }
        spans
    };
    let n = sig.params.len();
    let (name, args, tail): (&str, &[Param], Vec<Span>) = match sig.name.strip_suffix("<-") {
        Some(base) if n >= 2 => {
            let mut tail = vec![Span::new(") <- ", Role::Plain)];
            tail.extend(item(&sig.params[n - 1]));
            (base, &sig.params[..n - 1], tail)
        }
        _ => (
            sig.name.as_str(),
            &sig.params[..],
            vec![Span::new(")", Role::Plain)],
        ),
    };
    let lead = vec![Span::new(format!("{name}("), Role::Plain)];
    let mut items: Vec<Vec<Span>> = args.iter().map(item).collect();
    match items.last_mut() {
        Some(last) => last.extend(tail),
        None => items.push(tail),
    }
    wrap(depth, lead, items, width)
}

/// The rows of a signature's parameters at `depth`, names aligned: each
/// parameter's type in the notation of types, `its class selects the method`
/// for a parameter that a generic dispatches on, or `any` for one without a type, with its
/// description beneath; then the return type after `->`. The dots have no row.
pub(crate) fn rows(sig: &Signature, depth: usize) -> Vec<Line> {
    let shown: Vec<&Param> = sig.params.iter().filter(|p| p.name != "...").collect();
    let pad = shown
        .iter()
        .map(|p| crate::layout::display_width(&p.name))
        .max()
        .unwrap_or(0)
        + 2;
    let mut out = Vec::new();
    for p in shown {
        let mut spans = vec![Span::new(
            format!(
                "{}{}",
                p.name,
                " ".repeat(pad - crate::layout::display_width(&p.name))
            ),
            Role::FieldName,
        )];
        match (&p.ty, p.dispatched) {
            (Some(t), true) => {
                spans.push(type_span(t));
                spans.push(Span::new(", ", Role::Plain));
                spans.push(Span::new("whose class selects the method", Role::Dispatch));
            }
            (None, true) => {
                spans.push(Span::new("its class selects the method", Role::Dispatch));
            }
            (Some(t), false) => spans.push(type_span(t)),
            (None, false) => spans.push(Span::new("any", Role::Muted)),
        }
        if let Some(of) = &p.columns_of {
            spans.push(Span::new(", columns of ", Role::Plain));
            spans.push(Span::new(of.clone(), Role::FieldName));
        }
        out.push(Line::new(depth, spans));
        if !p.description.is_empty() {
            out.push(Line::new(
                depth + 1,
                vec![Span::new(p.description.clone(), Role::Muted)],
            ));
        }
    }
    if let Some(r) = &sig.returns {
        out.push(Line::new(
            depth,
            vec![Span::new("-> ", Role::Muted), type_span(r)],
        ));
    }
    out
}

/// The lines at `depth` of `lead`, then `items` separated by `, `, wrapped at
/// `width` columns: a line that would pass the width continues on the next,
/// indented to the first item.
fn wrap(depth: usize, lead: Vec<Span>, items: Vec<Vec<Span>>, width: usize) -> Vec<Line> {
    let hang = 2 * depth + width_of(&lead);
    let mut out = Vec::new();
    let mut spans = lead;
    let mut used = hang;
    for (k, item) in items.into_iter().enumerate() {
        let w = width_of(&item);
        if k > 0 && used + 2 + w + 1 > width {
            spans.push(Span::new(",", Role::Plain));
            out.push(Line::new(depth, std::mem::take(&mut spans)));
            spans.push(Span::new(" ".repeat(hang - 2 * depth), Role::Plain));
            used = hang;
        } else if k > 0 {
            spans.push(Span::new(", ", Role::Plain));
            used += 2;
        }
        used += w;
        spans.extend(item);
    }
    out.push(Line::new(depth, spans));
    out
}

/// The key that orders the positions of methods: classes and kinds by name,
/// then R8 types, whose names hold `::`.
fn order_key(t: &str) -> (bool, String) {
    (t.contains("::"), t.to_lowercase())
}

/// A tuple as text: one position alone, several in parentheses.
fn tuple_text(t: &[String]) -> String {
    if t.len() == 1 {
        t[0].clone()
    } else {
        format!("({})", t.join(", "))
    }
}

/// The lines of the methods of a generic whose dispatched parameters are
/// `dispatched`: their count, then, for one dispatched parameter, a wrapped
/// list; for every combination of the classes of each parameter, one row for
/// each parameter; otherwise one row for each class of the first, with the
/// positions of the others; and a method with its own return type on a line of
/// its own, after `->`.
fn methods_lines(dispatched: &[String], methods: &[Method], width: usize) -> Vec<Line> {
    let arity = dispatched.len().max(1);
    let n = methods.len();
    let count = |rest: Vec<Span>| {
        let mut spans = vec![
            Span::new("Methods (", Role::Plain),
            Span::new(n.to_string(), Role::Summary),
            Span::new(")", Role::Plain),
        ];
        spans.extend(rest);
        Line::new(0, spans)
    };
    if n == 0 {
        return vec![count(Vec::new())];
    }
    let mut plain: Vec<&Method> = methods.iter().filter(|m| m.returns.is_none()).collect();
    plain.sort_by(|a, b| {
        let ka: Vec<_> = a.tuple.iter().map(|t| order_key(t)).collect();
        let kb: Vec<_> = b.tuple.iter().map(|t| order_key(t)).collect();
        ka.cmp(&kb)
    });
    let mut own: Vec<&Method> = methods.iter().filter(|m| m.returns.is_some()).collect();
    own.sort_by_key(|m| m.tuple.iter().map(|t| order_key(t)).collect::<Vec<_>>());
    let own_lines = own.iter().map(|m| {
        Line::new(
            1,
            vec![
                type_span(&tuple_text(&m.tuple)),
                Span::new(" -> ", Role::Muted),
                type_span(m.returns.as_deref().unwrap_or_default()),
            ],
        )
    });
    let mut out = Vec::new();
    let colon = || Span::new(":", Role::Plain);
    if arity == 1 {
        out.push(count(vec![colon()]));
        if !plain.is_empty() {
            let items = plain.iter().map(|m| vec![type_span(&m.tuple[0])]).collect();
            out.extend(wrap(1, Vec::new(), items, width));
        }
        out.extend(own_lines);
        return out;
    }
    // The distinct positions of each parameter, in order.
    let sets: Vec<Vec<String>> = (0..arity)
        .map(|i| {
            let mut s: Vec<String> = Vec::new();
            for m in &plain {
                if let Some(t) = m.tuple.get(i)
                    && !s.contains(t)
                {
                    s.push(t.clone());
                }
            }
            s.sort_by_key(|t| order_key(t));
            s
        })
        .collect();
    let product: usize = sets.iter().map(Vec::len).product();
    let names: Vec<String> = (0..arity)
        .map(|i| {
            dispatched
                .get(i)
                .cloned()
                .unwrap_or_else(|| format!("{}", i + 1))
        })
        .collect();
    if own.is_empty() && plain.len() > 1 && product == plain.len() {
        out.push(count(vec![
            colon(),
            Span::new(" every combination of", Role::Muted),
        ]));
        let labels: Vec<String> = (0..arity)
            .map(|i| format!("{} ({})", names[i], sets[i].len()))
            .collect();
        let pad = labels
            .iter()
            .map(|l| crate::layout::display_width(l))
            .max()
            .unwrap_or(0);
        for i in 0..arity {
            let lead = vec![
                Span::new(names[i].clone(), Role::FieldName),
                Span::new(
                    format!(
                        " ({}):{}",
                        sets[i].len(),
                        " ".repeat(pad - crate::layout::display_width(&labels[i]) + 1)
                    ),
                    Role::Plain,
                ),
            ];
            let items = sets[i].iter().map(|t| vec![type_span(t)]).collect();
            out.extend(wrap(1, lead, items, width));
        }
        out.extend(own_lines);
        return out;
    }
    let mut head = vec![colon(), Span::new(" (", Role::Plain)];
    for (i, n) in names.iter().enumerate() {
        if i > 0 {
            head.push(Span::new(", ", Role::Plain));
        }
        head.push(Span::new(n.clone(), Role::Dispatch));
    }
    head.push(Span::new(")", Role::Plain));
    out.push(count(head));
    let firsts = &sets[0];
    let pad = firsts
        .iter()
        .map(|t| crate::layout::display_width(t))
        .max()
        .unwrap_or(0)
        + 2;
    for f in firsts {
        let rest: Vec<Vec<Span>> = plain
            .iter()
            .filter(|m| m.tuple.first() == Some(f))
            .map(|m| vec![type_span(&tuple_text(&m.tuple[1..]))])
            .collect();
        let lead = vec![
            type_span(f),
            Span::new(
                " ".repeat(pad - crate::layout::display_width(f)),
                Role::Plain,
            ),
        ];
        out.extend(wrap(1, lead, rest, width));
    }
    out.extend(own_lines);
    out
}

/// The text of a generic named `name`, its signature `sig`, and its methods,
/// wrapped at `width` columns.
pub fn generic_text(name: &str, sig: &Signature, methods: &[Method], width: usize) -> Text {
    let mut lines = vec![header("generic", name)];
    lines.extend(usage(sig, 0, width));
    lines.extend(rows(sig, 1));
    let dispatched: Vec<String> = sig
        .params
        .iter()
        .filter(|p| p.dispatched)
        .map(|p| p.name.clone())
        .collect();
    lines.extend(methods_lines(&dispatched, methods, width));
    Text { lines }
}

/// The text of a typed function named `name`, of the version `version` where
/// the registry holds it, `<r8 function name v2>`: its signature `sig`, its `rules`
/// and its guarantees `ensures`, each with its ID where it has one and its
/// text, and, for a body in compiled code, the package that holds it, wrapped
/// at `width` columns. A function that the registry lacks has no row for its
/// parameters, whose types are unknown: `any` states a parameter without one.
#[allow(clippy::too_many_arguments)]
pub fn function_text(
    name: &str,
    version: Option<u32>,
    sig: &Signature,
    rules: &[RuleDef],
    ensures: &[RuleDef],
    body: Option<&str>,
    width: usize,
    s: &dyn Syntax,
) -> Text {
    let mut head = header("function", name);
    if let Some(v) = version {
        let end = head.spans.len() - 1;
        head.spans
            .insert(end, Span::new(format!(" v{v}"), Role::Plain));
    }
    let mut lines = vec![head];
    lines.extend(usage(sig, 0, width));
    if let Some(p) = body {
        lines.push(Line::new(
            1,
            vec![Span::new(
                format!("body in Rust, package '{p}'"),
                Role::Muted,
            )],
        ));
    }
    if version.is_some() {
        lines.extend(rows(sig, 1));
    }
    lines.extend(rule_lines(1, "rule", rules, s));
    lines.extend(rule_lines(1, "ensures", ensures, s));
    Text { lines }
}

/// A line at `depth` for each of `rules`, `label ID: text`, with its ID where
/// it has one.
pub(crate) fn rule_lines(
    depth: usize,
    label: &str,
    rules: &[RuleDef],
    s: &dyn Syntax,
) -> Vec<Line> {
    (rules.iter())
        .map(|r| {
            let mut spans = vec![Span::new(label, Role::Muted)];
            if let Some(id) = &r.id {
                spans.push(Span::new(format!(" {id}"), Role::Strong));
            }
            spans.push(Span::new(": ", Role::Plain));
            spans.push(Span::new(crate::report::rule_text(r, s), Role::Plain));
            Line::new(depth, spans)
        })
        .collect()
}

/// The text of a trait named `name`, with the signature of each of its
/// methods, wrapped at `width` columns.
pub fn trait_text(name: &str, methods: &[Signature], width: usize) -> Text {
    let methods: Vec<(&Signature, &str)> = methods.iter().map(|m| (m, "")).collect();
    trait_text_with_descriptions(name, &methods, width)
}

/// The text of a trait named `name`: for each of its methods, its signature
/// with its description, where it has one, beneath the call, wrapped at
/// `width` columns.
pub fn trait_text_with_descriptions(
    name: &str,
    methods: &[(&Signature, &str)],
    width: usize,
) -> Text {
    let mut lines = vec![header("trait", name)];
    for (m, description) in methods {
        lines.extend(usage(m, 1, width));
        if !description.is_empty() {
            lines.push(Line::new(2, vec![Span::new(*description, Role::Muted)]));
        }
        lines.extend(rows(m, 2));
    }
    Text { lines }
}

/// The text of the converter to the type `target`, whose methods convert from
/// the types `sources`: the header and the line `Methods for:` with the sources
/// in the order of classes of a generic's methods, base classes first.
pub fn converter_text(target: &str, sources: &[String]) -> Text {
    let mut lines = vec![header("converter", target)];
    if !sources.is_empty() {
        let mut sorted: Vec<&String> = sources.iter().collect();
        sorted.sort_by_key(|t| order_key(t));
        let mut spans = vec![Span::new("Methods for: ", Role::Plain)];
        for (i, t) in sorted.iter().enumerate() {
            if i > 0 {
                spans.push(Span::new(", ", Role::Plain));
            }
            spans.push(type_span(t));
        }
        lines.push(Line::new(0, spans));
    }
    Text { lines }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::RSyntax;

    /// Each S3 class of R's table of classes has the element whose `type_vec()`
    /// form [`crate::ir::dispatch::base_position()`] reads as the class, and a
    /// list of methods writes the position as that form's notation; a class of
    /// a package, another class, and a base kind keep their names.
    #[test]
    fn a_position_on_a_class_reads_as_the_type_vec_form_that_declares_it() {
        use crate::ir::ClassSystem;
        use crate::ir::dispatch::{FIELD_TYPE_CLASSES, base_position};
        for class in FIELD_TYPE_CLASSES.iter().filter(|c| c.host == "r") {
            let Some(element) = class_element(class.class) else {
                continue;
            };
            let declared = FieldType::Vec {
                element: Box::new(element),
                min_length: None,
                max_length: None,
                unique: false,
            };
            assert_eq!(
                base_position(&declared).map(|p| p.to_string()),
                Ok(class.class.to_string())
            );
        }
        let of = |package: &str, class: &str| {
            let p = TypeRef::HostClass {
                host: "r".to_string(),
                package: package.to_string(),
                class: class.to_string(),
                system: ClassSystem::S3,
            };
            position_notation(&p, &RSyntax)
        };
        assert_eq!(of("", "Date"), "vector of date");
        assert_eq!(of("", "factor"), "vector of factor of any levels");
        assert_eq!(of("", "POSIXct"), "vector of date-time in any zone");
        assert_eq!(of("", "r8_civil_datetime"), "vector of civil date-time");
        assert_eq!(of("", "data.frame"), "data.frame");
        assert_eq!(of("other", "Date"), "Date");
        assert_eq!(position_notation(&TypeRef::Any, &RSyntax), "any");
    }

    /// The texts of a generic of a trait of `ns` and of R8, of a method of a
    /// trait with several, and of a typed function, from their declarations:
    /// each name as the host's code calls it, the types in its notation, the
    /// defaults of the host, `...` at the boundary of the parameters matched by
    /// name, and the return type of a method that gives `Self`.
    #[test]
    fn a_signature_reads_from_its_declaration() {
        use crate::ir::IrDocument;
        use crate::problem::Neutral;
        use crate::rules::TypeLookup;
        use serde_json::json;
        let double = json!({"kind": "double"});
        let x = json!({"name": "x", "dispatch": true});
        let scale = json!({
            "name": "scale", "positional": 1, "return_type": "Self",
            "params": [x, {"name": "by", "type": double, "default": 2.0}]
        });
        let documents = |namespace: &str, generic: bool| {
            let doc = json!({
                "$ir": 1, "namespace": namespace,
                "traits": [{"name": "scale", "generic": generic, "methods": [scale]}],
                "functions": [{
                    "name": "bmi", "version": 1, "return_type": double,
                    "params": [{"name": "weight", "type": double}]
                }],
                "impls": [{
                    "trait": format!("{namespace}::scale"),
                    "target": {"kind": "host_class", "host": "r", "class": "Date", "system": "s3"},
                    "methods": ["scale"]
                }]
            });
            let none = DocumentSet::default();
            let doc = IrDocument::from_json(&doc.to_string(), &none).unwrap();
            DocumentSet::from(vec![doc])
        };
        let defaults = HashMap::from([("by".to_string(), "2".to_string())]);
        let text = |namespace: &str, generic: bool, s: &dyn Syntax| {
            let docs = documents(namespace, generic);
            let q = QualifiedName::parse(&format!("{namespace}::scale")).unwrap();
            let t = docs.trait_of(&q).unwrap();
            assert!(generic_signature(&q, t, "area", &defaults, s).is_none());
            let (name, sig) = generic_signature(&q, t, "scale", &defaults, s).unwrap();
            let methods = generic_methods(&docs, &q, t, "scale", s);
            generic_text(&name, &sig, &methods, 80).plain_lines()
        };
        assert_eq!(
            text("ns", true, &RSyntax),
            [
                "<r8 generic ns::scale>",
                "scale(x, ..., by = 2)",
                "  x   its class selects the method",
                "  by  double",
                "  -> the type of x",
                "Methods (1):",
                "  vector of date",
            ]
        );
        assert_eq!(text("R8", true, &RSyntax)[0], "<r8 generic R8::r8scale>");
        assert_eq!(text("R8", true, &Neutral)[0], "<r8 generic R8::scale>");
        assert_eq!(
            text("ns", false, &RSyntax)[0],
            "<r8 generic ns::scale@scale>"
        );
        let docs = documents("R8", true);
        let q = QualifiedName::parse("R8::bmi").unwrap();
        let sig = Signature::of_function(&q, docs.function_of(&q).unwrap(), &defaults, &RSyntax);
        assert_eq!(header_name(&q, &RSyntax), "R8::r8bmi");
        assert_eq!(sig.name, "r8bmi");
        assert_eq!(sig.params[0].ty.as_deref(), Some("double"));
        assert_eq!(sig.returns.as_deref(), Some("double"));
        let sig = Signature::of_names("f", vec!["x".into(), "by".into()], &defaults);
        let read: Vec<_> = (sig.params.iter())
            .map(|p| (p.name.as_str(), p.default.as_deref()))
            .collect();
        assert_eq!(read, [("x", None), ("by", Some("2"))]);
    }

    /// A converter lists its sources, base classes first.
    #[test]
    fn a_converter_lists_its_sources_in_one_line() {
        let t = converter_text(
            "demo::Range",
            &["R8::Tabular".to_string(), "list".to_string()],
        );
        assert_eq!(
            crate::text::encode_plain(&t),
            "<r8 converter demo::Range>\nMethods for: list, R8::Tabular"
        );
    }

    fn p(name: &str) -> Param {
        Param {
            name: name.into(),
            ..Param::default()
        }
    }

    fn map_sig() -> Signature {
        let mut x = p("x");
        x.dispatched = true;
        let mut f = p("f");
        f.dispatched = true;
        let mut columns = p("columns");
        columns.default = Some("NULL".into());
        Signature {
            name: "r8map".into(),
            params: vec![x, f, columns],
            returns: None,
        }
    }

    fn m(t: &[&str]) -> Method {
        Method {
            tuple: t.iter().map(|s| s.to_string()).collect(),
            returns: None,
        }
    }

    #[test]
    fn a_generic_of_irregular_methods_has_a_row_for_each_first_class() {
        let methods = [
            m(&["R8::Raven", "r8_calc"]),
            m(&["R8::Raven", "r8_function"]),
            m(&["list", "r8_function"]),
            m(&["vector of double", "r8_function"]),
        ];
        let t = generic_text("R8::r8map", &map_sig(), &methods, 80);
        assert_eq!(
            t.plain_lines(),
            [
                "<r8 generic R8::r8map>",
                "r8map(x, f, columns = NULL)",
                "  x        its class selects the method",
                "  f        its class selects the method",
                "  columns  any",
                "Methods (4): (x, f)",
                "  list              r8_function",
                "  vector of double  r8_function",
                "  R8::Raven         r8_calc, r8_function",
            ]
        );
    }

    #[test]
    fn every_combination_is_one_row_for_each_parameter_wrapped() {
        let mut methods = Vec::new();
        for x in ["a", "b", "c"] {
            for f in ["g", "h"] {
                methods.push(m(&[x, f]));
            }
        }
        let t = generic_text("ns::g", &map_sig(), &methods, 80);
        let lines = t.plain_lines();
        assert_eq!(lines[5], "Methods (6): every combination of");
        assert_eq!(lines[6], "  x (3): a, b, c");
        assert_eq!(lines[7], "  f (2): g, h");
        let narrow = generic_text("ns::g", &map_sig(), &methods, 12).plain_lines();
        let at = narrow
            .iter()
            .position(|l| l.starts_with("Methods"))
            .expect("the methods' header");
        assert_eq!(
            &narrow[at + 1..at + 4],
            ["  x (3): a,", "         b,", "         c"]
        );
    }

    /// Names of Greek, Cyrillic, and Hangul letters, precomposed and
    /// decomposed, align by display width: a Hangul syllable takes two
    /// columns, a combining mark none.
    #[test]
    fn rows_align_names_of_every_script_by_display_width() {
        let names = [
            "x",
            "\u{03b4}\u{03cc}\u{03c3}\u{03b7}",
            "\u{03b4}\u{03bf}\u{0301}\u{03c3}\u{03b7}",
            "\u{1f00}\u{03bd}\u{03b8}\u{03c1}\u{03c9}\u{03c0}\u{03bf}\u{03c2}",
            "\u{0432}\u{043e}\u{0437}\u{0440}\u{0430}\u{0441}\u{0442}",
            "\u{b098}\u{c774}",
            "\u{1102}\u{1161}\u{110b}\u{1175}",
        ];
        let sig = Signature {
            name: "f".into(),
            params: names.iter().map(|n| p(n)).collect(),
            returns: None,
        };
        let rows: Vec<String> = generic_text("ns::f", &sig, &[], 200)
            .plain_lines()
            .into_iter()
            .filter(|l| l.ends_with("  any"))
            .collect();
        assert_eq!(rows.len(), names.len());
        for row in &rows {
            assert_eq!(
                crate::layout::display_width(row),
                "  ".len() + 8 + 2 + 3,
                "{row}"
            );
        }
        let methods = [
            m(&["\u{0391}\u{03c1}\u{03c7}\u{03ae}", "g"]),
            m(&["\u{d45c}", "h"]),
        ];
        let lines = generic_text("R8::r8map", &map_sig(), &methods, 80).plain_lines();
        let at = lines
            .iter()
            .position(|l| l.starts_with("Methods"))
            .expect("the methods' header");
        let widths: Vec<usize> = lines[at + 1..]
            .iter()
            .map(|l| crate::layout::display_width(l))
            .collect();
        assert_eq!(widths, [9, 9], "{:?}", &lines[at + 1..]);
    }

    /// The call holds the defaults, wrapped with a hanging indent; each row
    /// holds the type, with the description beneath; a replacement function
    /// reads as its call.
    #[test]
    fn the_call_holds_the_defaults_and_the_rows_the_types() {
        let mut x = p("x");
        x.ty = Some("vector of double".into());
        let mut n = p("n");
        n.ty = Some("integer [0, Inf)".into());
        n.default = Some("10L".into());
        n.description = "The number of rows drawn.".into();
        let mut seed = p("seed");
        seed.ty = Some("integer or NA".into());
        seed.default = Some("NULL".into());
        let sig = Signature {
            name: "draw".into(),
            params: vec![x, n, seed, p("...")],
            returns: Some("double".into()),
        };
        assert_eq!(
            function_text("ns::draw", Some(2), &sig, &[], &[], None, 80, &RSyntax).plain_lines(),
            [
                "<r8 function ns::draw v2>",
                "draw(x, n = 10L, seed = NULL, ...)",
                "  x     vector of double",
                "  n     integer [0, Inf)",
                "    The number of rows drawn.",
                "  seed  integer or NA",
                "  -> double",
            ]
        );
        assert_eq!(
            function_text("ns::draw", None, &sig, &[], &[], None, 24, &RSyntax).plain_lines(),
            [
                "<r8 function ns::draw>",
                "draw(x, n = 10L,",
                "     seed = NULL, ...)",
            ]
        );
        let named = |id: Option<&str>, op: &str, right: &str| -> RuleDef {
            let left = if op == "<=" { "n" } else { "x" };
            serde_json::from_value(serde_json::json!({
                "id": id, "invariant": {op: [{"val": [left]}, {"val": [right]}]}
            }))
            .unwrap()
        };
        assert_eq!(
            &function_text(
                "ns::draw",
                Some(1),
                &sig,
                &[named(Some("SIZE"), "<=", "size")],
                &[named(None, ">=", "low"), named(Some("MAX"), "<=", "high")],
                None,
                80,
                &RSyntax
            )
            .plain_lines()[7..],
            [
                "  rule SIZE: n <= size",
                "  ensures: x >= low",
                "  ensures MAX: n <= high",
            ]
        );
        let replace = Signature {
            name: "labels<-".into(),
            params: vec![p("x"), p("value")],
            returns: None,
        };
        assert_eq!(
            function_text(
                "ns::labels<-",
                Some(1),
                &replace,
                &[],
                &[],
                None,
                80,
                &RSyntax
            )
            .plain_lines()[1],
            "labels(x) <- value"
        );
    }

    #[test]
    fn a_method_with_its_own_return_type_is_a_line_of_its_own() {
        let mut x = p("x");
        x.dispatched = true;
        let sig = Signature {
            name: "train".into(),
            params: vec![x],
            returns: Some("subtype of ns::Model".into()),
        };
        let methods = [
            Method {
                tuple: vec!["ns::A".into()],
                returns: Some("ns::Linear".into()),
            },
            m(&["ns::B"]),
        ];
        assert_eq!(
            generic_text("ns::train", &sig, &methods, 80).plain_lines(),
            [
                "<r8 generic ns::train>",
                "train(x)",
                "  x  its class selects the method",
                "  -> subtype of ns::Model",
                "Methods (2):",
                "  ns::B",
                "  ns::A -> ns::Linear",
            ]
        );
    }
}
