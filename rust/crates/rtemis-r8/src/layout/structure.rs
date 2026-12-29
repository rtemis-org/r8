//! The structure of a value ([`LayoutOptions::inspect`]): one line for each of
//! its parts with the part's name, its type, and its first values, aligned
//! among the parts of one level. The parts of a nested value follow its line,
//! one level deeper.
//!
//! A line is cut to the width between two values and ends in ` ...`, where
//! values are left out as well; a value alone that is wider than the line is cut
//! inside. The layout reads only the parts that it shows.

use super::*;
use crate::ir::notation::{list_notation, notation};

/// A part of a value.
struct Part {
    name: Span,
    /// The type of the part, with its shape.
    ty: Vec<Span>,
    values: Values,
    /// The lines that follow the part's own.
    below: Vec<Line>,
}

/// What follows the type on the line of a part.
enum Values {
    None,
    /// The first of `n` values.
    First(Vec<String>, usize),
    /// One text, such as `NA` or that of an impl of `Display`.
    Text(Vec<Span>),
}

/// The lines of the parts of one level, at most `room` of them before the count
/// of the others.
struct Level<'o> {
    options: &'o LayoutOptions,
    depth: usize,
    room: usize,
    parts: Vec<Part>,
    used: usize,
}

impl<'o> Level<'o> {
    fn new(options: &'o LayoutOptions, depth: usize, room: usize) -> Level<'o> {
        let parts = Vec::new();
        Level {
            options,
            depth,
            room,
            parts,
            used: 0,
        }
    }

    /// Whether a further part has a line.
    fn is_open(&self) -> bool {
        self.used < self.room
    }

    /// The lines left to the parts of a part added next.
    fn room_below(&self) -> usize {
        self.room.saturating_sub(self.used + 1)
    }

    fn push(&mut self, name: Span, (ty, values, below): Typed) {
        self.used += 1 + below.len();
        let values = match values {
            Values::First(shown, _) if shown.is_empty() => Values::None,
            Values::Text(spans) if spans.is_empty() => Values::None,
            values => values,
        };
        self.parts.push(Part {
            name,
            ty,
            values,
            below,
        });
    }

    /// Writes the lines, then the count of the `more` parts left out, each a
    /// `one` and together `several`.
    fn finish(self, more: usize, one: &str, several: &str, lines: &mut Vec<Line>) {
        let names = self.parts.iter().map(|p| display_width(&p.name.text)).max();
        // A type without values after it leaves the column of types as it is.
        let types = (self.parts.iter())
            .filter(|p| !matches!(p.values, Values::None))
            .map(|p| width_of(&p.ty))
            .max();
        for p in self.parts {
            let pad = names.unwrap_or(0) - display_width(&p.name.text) + 2;
            let mut line = vec![p.name, Span::new(" ".repeat(pad), Role::Plain)];
            let pad = types.unwrap_or(0).saturating_sub(width_of(&p.ty)) + 2;
            line.extend(p.ty);
            finish_line(line, pad, p.values, self.depth, self.options, lines);
            lines.extend(p.below);
        }
        if more > 0 {
            let noun = if more == 1 { one } else { several };
            let text = format!("{} more {noun}", group_digits(more as u64));
            lines.push(Line::new(self.depth, vec![Span::new(text, Role::Muted)]));
        }
    }
}

/// Adds `line`, a name and a type, with `pad` spaces and the `values` in the room
/// that the width leaves.
fn finish_line(
    mut line: Vec<Span>,
    pad: usize,
    values: Values,
    depth: usize,
    options: &LayoutOptions,
    lines: &mut Vec<Line>,
) {
    let room = (options.width)
        .saturating_sub(2 * depth + width_of(&line) + pad)
        .max(CUT_FLOOR);
    let values = match values {
        Values::First(shown, n) if !shown.is_empty() => {
            vec![Span::new(fitted(&shown, n, room), Role::Scalar)]
        }
        Values::Text(spans) => cut_spans(spans, room),
        _ => Vec::new(),
    };
    if !values.is_empty() {
        line.push(Span::new(" ".repeat(pad), Role::Plain));
        line.extend(values);
    }
    lines.push(Line::new(depth, line));
}

/// `(texts, n, width) -> text`: the first of `n` values, as many as `width`
/// columns hold, separated by spaces, with ` ...` where values are left out.
fn fitted(shown: &[String], n: usize, width: usize) -> String {
    let mut used = 0;
    let mut k = 0;
    for (i, text) in shown.iter().enumerate() {
        used += display_width(text) + usize::from(i > 0);
        let mark = if i + 1 < n { 4 } else { 0 };
        if used + mark <= width {
            k = i + 1;
        } else if used > width {
            break;
        }
    }
    match k {
        0 => cut(&shown[0], width, false),
        k => with_ellipsis(shown[..k].to_vec(), n),
    }
}

/// `spans` in at most `width` columns, the last one cut.
fn cut_spans(spans: Vec<Span>, width: usize) -> Vec<Span> {
    let mut room = width;
    let mut out = Vec::with_capacity(spans.len());
    let whole = width_of(&spans) <= width;
    for mut span in spans {
        let w = display_width(&span.text);
        if !whole && w + 3 > room {
            // The mark takes three of the columns left, of this span's own text.
            span.text = cut(&format!("{}   ", span.text), room.max(3), false);
            out.push(span);
            break;
        }
        room = room.saturating_sub(w);
        out.push(span);
    }
    out
}

/// The bracket that ends the header of a value.
fn is_close(s: &Span) -> bool {
    s.role == Role::Bracket && s.text == ">"
}

/// The type of a part, its values, and the lines below it.
type Typed = (Vec<Span>, Values, Vec<Line>);

/// The fields of the value `v` of the named type `ty`, or the columns of a
/// table, at `depth`.
#[allow(clippy::too_many_arguments)]
pub(super) fn fields<'a, A: Access<'a>>(
    v: A,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    options: &LayoutOptions,
    display: &mut DisplayText<'_, A>,
    depth: usize,
    room: usize,
    lines: &mut Vec<Line>,
) {
    if let Some(TypeDef::Table(t)) = lookup.find(ty) {
        return columns(t, v, options, depth, room, lines);
    }
    let Some(defs) = field_defs(v, ty, lookup) else {
        return;
    };
    let mut level = Level::new(options, depth, room);
    for (i, f) in defs.iter().enumerate() {
        if !level.is_open() {
            break;
        }
        let x = v.member_at(i, f.name.as_str());
        let typed = if f.sensitive && !crate::access::absent_at(x, &f.ty) {
            let withheld = Span::new("<sensitive>", Role::Muted);
            (stated(&f.ty, options), text(withheld, options), Vec::new())
        } else {
            let below = level.room_below();
            typed(&f.ty, x, false, lookup, options, display, depth, below)
        };
        level.push(Span::new(f.name.to_string(), Role::FieldName), typed);
    }
    let more = defs.len() - level.parts.len();
    level.finish(more, "field", "fields", lines);
}

/// The columns of the table `v` at `depth`: each with its short notation
/// ([`short_type`]), its first cells, and on lines of their own its
/// description, its name before a cleaning, and the column whose texts it
/// holds.
pub(super) fn columns<'a, A: Access<'a>>(
    def: &crate::ir::TableDef,
    v: A,
    options: &LayoutOptions,
    depth: usize,
    room: usize,
    lines: &mut Vec<Line>,
) {
    let Ok(t) = v.table(&def.columns, def.open) else {
        return;
    };
    let Ok(meta) = v.table_metadata(&def.columns, &t) else {
        return;
    };
    let mut level = Level::new(options, depth, room);
    let mut read = 0;
    for (i, (name, cells)) in t.columns.iter().enumerate() {
        if !level.is_open() {
            break;
        }
        read += 1;
        let Some(c) = table_column(def, v, &meta, i, name, *cells) else {
            continue;
        };
        let inner = c.ty.split_missing().0;
        let label = short_type(&c.ty, c.unit.as_deref(), options.syntax);
        let values = if c.sensitive {
            text(Span::new("<sensitive>", Role::Muted), options)
        } else {
            let n = t.rows as usize;
            Values::First(first_cells(&inner, *cells, n, options), n)
        };
        let facts = meta.facts(i);
        let noted = [
            (
                "description",
                (c.description).or_else(|| facts.and_then(|f| f.description.clone())),
            ),
            (
                "name before cleaning",
                facts.and_then(|f| f.source_name.clone()),
            ),
            ("texts of", facts.and_then(|f| f.of.clone())),
        ];
        let below = noted.into_iter().filter_map(|(what, fact)| {
            let text = format!("{what}: {}", escaped_line(&fact?));
            let text = cut(&text, options.width.saturating_sub(2 * (depth + 1)), false);
            Some(Line::new(depth + 1, vec![Span::new(text, Role::Muted)]))
        });
        let ty = vec![Span::new(label, type_role(&inner))];
        let name = Span::new(name.to_string(), Role::ColumnName);
        level.push(name, (ty, values, below.collect()));
    }
    level.finish(t.columns.len() - read, "column", "columns", lines);
}

/// The entries of `record` at `depth`, of a nested record at most
/// [`LayoutOptions::max_entries`].
pub(super) fn entries<'a, A: Access<'a>>(
    record: &dyn Record<'a, A>,
    lookup: &dyn TypeLookup,
    options: &LayoutOptions,
    display: &mut DisplayText<'_, A>,
    depth: usize,
    room: usize,
    lines: &mut Vec<Line>,
) {
    let n = record.len();
    let listed = if depth > 1 { options.max_entries } else { n };
    let mut level = Level::new(options, depth, room);
    for i in 0..n.min(listed) {
        if !level.is_open() {
            break;
        }
        let below = level.room_below();
        match record.entry(i) {
            Entry::Field { name, ty, value } => {
                let column = record.is_columns();
                let typed = typed(&ty, value, column, lookup, options, display, depth, below);
                level.push(name.span(), typed);
            }
            Entry::Record {
                name,
                label,
                shape,
                record: child,
            } => {
                let mut nested = Vec::new();
                if depth < options.max_depth {
                    let child = child.as_ref();
                    entries(
                        child,
                        lookup,
                        options,
                        display,
                        depth + 1,
                        below,
                        &mut nested,
                    );
                }
                let ty = vec![
                    Span::new(label, Role::TypeOther),
                    Span::new(shape, Role::Summary),
                ];
                level.push(name.span(), (ty, Values::None, nested));
            }
        }
    }
    let more = n - level.parts.len();
    let (one, several) = match record.is_columns() {
        true => ("column", "columns"),
        false => ("element", "elements"),
    };
    level.finish(more, one, several, lines);
}

/// The structure of the value `x` of the type `ft` without a name.
pub(super) fn value<'a, A: Access<'a>>(
    ft: &FieldType,
    x: A,
    lookup: &dyn TypeLookup,
    options: &LayoutOptions,
    display: &mut DisplayText<'_, A>,
    lines: &mut Vec<Line>,
) {
    let (ty, values, below) = typed(ft, x, false, lookup, options, display, 0, options.max_lines);
    finish_line(ty, 2, values, 0, options, lines);
    lines.extend(below);
}

/// One line: the type `ty`, the `length` of a list, then its `first` values.
pub(super) fn items(
    ty: &str,
    first: Vec<String>,
    length: Option<usize>,
    options: &LayoutOptions,
) -> Text {
    let mut ty = vec![Span::new(ty, Role::TypeName)];
    ty.extend(length.map(length_of_list));
    let mut lines = Vec::new();
    let values = Values::First(first, length.unwrap_or(1));
    finish_line(ty, 2, values, 0, options, &mut lines);
    Text { lines }
}

/// The length of a list after its type in r8's text: ` (3 values)`.
fn length_of_list(n: usize) -> Span {
    let values = crate::message::pluralize(n as u64, "value", "values");
    Span::new(format!(" ({values})"), Role::Muted)
}

/// A text in place of values, which `head = 0` leaves out as it does values.
fn text(span: Span, options: &LayoutOptions) -> Values {
    match options.head {
        0 => Values::None,
        _ => Values::Text(vec![span]),
    }
}

/// The type `ft` as a line states it where no value gives its shape.
fn stated(ft: &FieldType, options: &LayoutOptions) -> Vec<Span> {
    let inner = match ft {
        FieldType::Option { inner, .. } => inner.as_ref(),
        other => other,
    };
    let name = match inner {
        FieldType::Named { name } => return type_name(name),
        t if t.is_scalar() => column_label(t, Words::of(options.syntax)),
        t if t.is_factor() => label_in(t, Words::of(options.syntax)),
        t => notation(t, options.syntax).replace('`', ""),
    };
    vec![Span::new(name, type_role(inner))]
}

/// The name of a declared type, `ns::Dose`, and `raven` for that of R8.
fn type_name(name: &QualifiedName) -> Vec<Span> {
    if name.namespace.as_str() == "R8" && name.name.as_str() == "Raven" {
        return vec![Span::new("raven", Role::TypeName)];
    }
    vec![
        Span::new(format!("{}::", name.namespace), Role::Muted),
        Span::new(name.name.to_string(), Role::TypeName),
    ]
}

/// `(type, value) -> (type, values, lines)`: what the line of the value `x` of the
/// type `ft` at `depth` states, and the lines below it, at most `room`. The type
/// of a `column` has no length, which the header of its table states.
#[allow(clippy::too_many_arguments)]
fn typed<'a, A: Access<'a>>(
    ft: &FieldType,
    x: A,
    column: bool,
    lookup: &dyn TypeLookup,
    options: &LayoutOptions,
    display: &mut DisplayText<'_, A>,
    depth: usize,
    room: usize,
) -> Typed {
    let words = Words::of(options.syntax);
    if crate::access::absent_at(x, ft) {
        let null = absent(options);
        return match ft {
            FieldType::SemiStructured => (vec![null], Values::None, Vec::new()),
            FieldType::Option { inner, .. } if inner.is_scalar() => {
                let missing = Span::new(words.missing, Role::Muted);
                (stated(ft, options), text(missing, options), Vec::new())
            }
            _ => (stated(ft, options), text(null, options), Vec::new()),
        };
    }
    if let Some(name) = nested_name(ft, x, lookup) {
        return declared(x, &name, lookup, options, display, depth, room);
    }
    let ft = match ft {
        FieldType::Option { inner, .. } => inner.as_ref(),
        other => other,
    };
    if ft.is_scalar() {
        let shown = match options.head {
            0 => Vec::new(),
            _ => vec![scalar_text(ft, x, options.base, words)],
        };
        return (stated(ft, options), Values::First(shown, 1), Vec::new());
    }
    let d = described(ft, x, options);
    let mut ty = d.ty;
    match ft {
        FieldType::Vec { element, .. } if column && is_scalar(element) => {
            let label = short_type(element, None, options.syntax);
            ty = vec![Span::new(label, type_role(element))];
        }
        FieldType::Vec { element, .. } if options.syntax.notation() == Notation::R8 => {
            let name = match options.syntax.has_type_text() {
                true => label_in(ft, words),
                false => list_notation(&[column_label(element, words)]),
            };
            ty = vec![Span::new(name, type_role(element))];
            ty.push(length_of_list(d.n));
        }
        _ if column && ft.is_factor() => ty.truncate(1),
        _ => {}
    }
    if !d.note.is_empty() {
        ty.push(Span::new(format!(" {}", d.note), Role::Muted));
    }
    let mut below = Vec::new();
    if let FieldType::Vec { element, .. } = ft
        && names_type(element)
        && options.head > 0
        && room > 0
    {
        let listed = LayoutOptions {
            head: options.head.min(room),
            ..options.clone()
        };
        item_lines(
            element,
            x,
            d.n,
            lookup,
            &listed,
            display,
            depth + 1,
            &mut below,
        );
    }
    (ty, Values::First(d.items, d.n), below)
}

/// What the line of the value `x` of the declared type `name` states, and the
/// lines below it: the text of an impl of `Display`, or its fields; at
/// `max_depth` its one-line text without its header.
fn declared<'a, A: Access<'a>>(
    x: A,
    name: &QualifiedName,
    lookup: &dyn TypeLookup,
    options: &LayoutOptions,
    display: &mut DisplayText<'_, A>,
    depth: usize,
    room: usize,
) -> Typed {
    let mut ty = type_name(name);
    // The header is `<ns::Type@Variant>` and the shape of a table.
    let header = header_spans(x, name, lookup, options.unicode);
    let end = header.iter().position(is_close).unwrap_or(0);
    ty.extend(header[..end].iter().skip(3).cloned());
    let after = |spans: &[Span]| -> Vec<Span> {
        let end = spans.iter().position(is_close).map_or(0, |i| i + 1);
        let mut rest = spans[end..].to_vec();
        if let Some(first) = rest.first_mut() {
            first.text = first.text.trim_start().to_string();
        }
        rest.retain(|s| !s.text.is_empty());
        rest
    };
    if let Some(t) = display(x, name, TextForm::Lines) {
        if options.head == 0 {
            return (ty, Values::None, Vec::new());
        }
        let mut shown = t.lines.into_iter();
        let first = shown.next().map(|l| l.spans).unwrap_or_default();
        let below = shown.take(room).map(|l| {
            let depth = depth + 1 + l.depth;
            let spans = cut_spans(l.spans, options.width.saturating_sub(2 * depth));
            Line::new(depth, spans)
        });
        return (ty, Values::Text(first), below.collect());
    }
    if depth >= options.max_depth {
        let spans = match options.head {
            0 => header,
            _ => one_line_spans(x, name, lookup, options, display, options.width),
        };
        return (ty, Values::Text(after(&spans)), Vec::new());
    }
    let mut below = Vec::new();
    fields(
        x,
        name,
        lookup,
        options,
        display,
        depth + 1,
        room,
        &mut below,
    );
    (ty, Values::Text(after(&header)), below)
}
