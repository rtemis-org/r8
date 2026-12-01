//! The text of a callable: a typed function, a generic, a trait, and a
//! converter, as lines of spans with roles ([`crate::text`]), which every
//! encoder writes: a header, the usage line of the parameters' names, an
//! aligned row for each parameter (its type, `dispatched`, and its default),
//! the return type after `->`, and, for a generic, its methods by the shape of
//! their set, wrapped at a width. A literal of a rule, `int64()` and
//! `json_ir()`, is its header and its text ([`literal_text`]).
//!
//! spec: R8/class-system#text-output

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

/// The number of characters of spans.
fn width_of(spans: &[Span]) -> usize {
    spans.iter().map(|s| s.text.chars().count()).sum()
}

/// A span of a type or a class: an R8 type by its name, and another in the
/// role of other types.
fn type_span(t: &str) -> Span {
    Span::new(t, Role::TypeName)
}

/// The header `<r8 kind name>`.
fn header(kind: &str, name: &str) -> Line {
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

/// The usage line of a signature: its name and its parameters' names, a
/// replacement function as its call, `labels(x) <- value`.
fn usage(sig: &Signature, depth: usize) -> Line {
    let names: Vec<&str> = sig.params.iter().map(|p| p.name.as_str()).collect();
    let text = match sig.name.strip_suffix("<-") {
        Some(base) if names.len() >= 2 => format!(
            "{base}({}) <- {}",
            names[..names.len() - 1].join(", "),
            names[names.len() - 1]
        ),
        _ => format!("{}({})", sig.name, names.join(", ")),
    };
    Line::new(depth, vec![Span::new(text, Role::Plain)])
}

/// The rows of a signature's parameters at `depth`, names aligned: each
/// parameter with a type, a dispatch, a default, or a description, then the
/// return type after `->`.
fn rows(sig: &Signature, depth: usize) -> Vec<Line> {
    let shown: Vec<&Param> = sig
        .params
        .iter()
        .filter(|p| {
            p.ty.is_some() || p.dispatched || p.default.is_some() || !p.description.is_empty()
        })
        .collect();
    let pad = shown
        .iter()
        .map(|p| p.name.chars().count())
        .max()
        .unwrap_or(0)
        + 2;
    let mut out = Vec::new();
    for p in shown {
        // A row of a name alone, as for a parameter with a description only,
        // carries no padding after the name.
        let alone = p.ty.is_none() && !p.dispatched && p.default.is_none();
        let name = if alone {
            p.name.clone()
        } else {
            format!("{:<pad$}", p.name, pad = pad)
        };
        let mut spans = vec![Span::new(name, Role::FieldName)];
        let mut first = true;
        if let Some(t) = &p.ty {
            spans.push(type_span(t));
            first = false;
        }
        if p.dispatched {
            if !first {
                spans.push(Span::new(", ", Role::Plain));
            }
            spans.push(Span::new("dispatched", Role::Muted));
            first = false;
        }
        if let Some(d) = &p.default {
            spans.push(Span::new(if first { "= " } else { " = " }, Role::Plain));
            spans.push(Span::new(d.clone(), Role::Scalar));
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
fn wrapped(depth: usize, lead: Vec<Span>, items: Vec<Vec<Span>>, width: usize) -> Vec<Line> {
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
            out.extend(wrapped(1, Vec::new(), items, width));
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
        let pad = labels.iter().map(|l| l.chars().count()).max().unwrap_or(0);
        for i in 0..arity {
            let lead = vec![
                Span::new(names[i].clone(), Role::FieldName),
                Span::new(
                    format!(
                        " ({}):{}",
                        sets[i].len(),
                        " ".repeat(pad - labels[i].chars().count() + 1)
                    ),
                    Role::Plain,
                ),
            ];
            let items = sets[i].iter().map(|t| vec![type_span(t)]).collect();
            out.extend(wrapped(1, lead, items, width));
        }
        out.extend(own_lines);
        return out;
    }
    out.push(count(vec![
        colon(),
        Span::new(format!(" ({})", names.join(", ")), Role::Muted),
    ]));
    let firsts = &sets[0];
    let pad = firsts.iter().map(|t| t.chars().count()).max().unwrap_or(0) + 2;
    for f in firsts {
        let rest: Vec<Vec<Span>> = plain
            .iter()
            .filter(|m| m.tuple.first() == Some(f))
            .map(|m| vec![type_span(&tuple_text(&m.tuple[1..]))])
            .collect();
        let lead = vec![
            type_span(f),
            Span::new(" ".repeat(pad - f.chars().count()), Role::Plain),
        ];
        out.extend(wrapped(1, lead, rest, width));
    }
    out.extend(own_lines);
    out
}

/// The text of a generic named `name`, its signature `sig`, and its methods,
/// wrapped at `width` columns.
pub fn generic_text(name: &str, sig: &Signature, methods: &[Method], width: usize) -> Text {
    let mut lines = vec![header("generic", name), usage(sig, 0)];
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

/// The text of a typed function named `name`: its signature `sig`, its rules,
/// each with its ID where it has one and its text, and, for a body in
/// compiled code, the package that holds it.
pub fn function_text(
    name: &str,
    sig: &Signature,
    rules: &[(Option<String>, String)],
    body: Option<&str>,
) -> Text {
    let mut lines = vec![header("function", name), usage(sig, 0)];
    if let Some(p) = body {
        lines.push(Line::new(
            1,
            vec![Span::new(
                format!("body in Rust, package '{p}'"),
                Role::Muted,
            )],
        ));
    }
    lines.extend(rows(sig, 1));
    for (id, text) in rules {
        let mut spans = vec![Span::new("rule", Role::Muted)];
        if let Some(id) = id {
            spans.push(Span::new(format!(" {id}"), Role::Strong));
        }
        spans.push(Span::new(": ", Role::Plain));
        spans.push(Span::new(text.clone(), Role::Plain));
        lines.push(Line::new(1, spans));
    }
    Text { lines }
}

/// The text of a trait named `name`, with the signature of each of its
/// methods.
pub fn trait_text(name: &str, methods: &[Signature]) -> Text {
    let mut lines = vec![header("trait", name)];
    for m in methods {
        lines.push(usage(m, 1));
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

/// The text of a literal of a rule of the kind `kind`, `int64` or `json_ir`,
/// whose text is `text`: `<r8 int64> 9007199254740993`.
pub fn literal_text(kind: &str, text: &str) -> Text {
    Text {
        lines: vec![Line::new(
            0,
            vec![
                Span::new("<", Role::Bracket),
                Span::new(format!("r8 {kind}"), Role::Muted),
                Span::new(">", Role::Bracket),
                Span::new(" ", Role::Plain),
                Span::new(text, Role::Scalar),
            ],
        )],
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A converter lists its sources, base classes first; a literal is its
    /// header and its text.
    #[test]
    fn a_converter_and_a_literal_read_as_one_line_each() {
        let t = converter_text(
            "demo::Range",
            &["R8::Tabular".to_string(), "list".to_string()],
        );
        assert_eq!(
            crate::text::encode_plain(&t),
            "<r8 converter demo::Range>\nMethods for: list, R8::Tabular"
        );
        assert_eq!(
            crate::text::encode_plain(&literal_text("int64", "9007199254740993")),
            "<r8 int64> 9007199254740993"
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
                "r8map(x, f, columns)",
                "  x        dispatched",
                "  f        dispatched",
                "  columns  = NULL",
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
        let narrow = generic_text("ns::g", &map_sig(), &methods, 12);
        assert_eq!(
            &narrow.plain_lines()[6..9],
            ["  x (3): a,", "         b,", "         c"]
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
                "  x  dispatched",
                "  -> subtype of ns::Model",
                "Methods (2):",
                "  ns::B",
                "  ns::A -> ns::Linear",
            ]
        );
    }
}
