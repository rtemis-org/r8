//! R8's default layout of a value: a header line naming the type, then one
//! line per field, a nested value's fields indented under it. A vector, a
//! matrix, or a factor shows its element type, its length or shape, and the
//! head of its items, read through the range readers of [`Access`]; a
//! table shows its shape and column names, and a sparse matrix its shape
//! and the number of stored entries. No part of the layout reads a whole
//! vector.

pub mod declaration;
pub mod declaration_line;
pub(crate) mod plots;
mod structure;

pub(crate) use plots::bar_line;

use std::borrow::Cow;

use crate::access::{Access, count_missing};
use crate::ir::{FieldDef, FieldType, TypeDef};
use crate::message::group_digits;
use crate::name::QualifiedName;
use crate::problem::{LISTED, Notation, Syntax};
use crate::rules::TypeLookup;
use crate::text::{Line, Role, Span, Text};

/// The settings of a layout. A host builds it from `default()` and its setters.
#[derive(Debug, Clone)]
#[non_exhaustive]
pub struct LayoutOptions {
    /// The number of items a vector's head shows.
    pub head: usize,
    /// Text after the top-level header, such as a Rust-stored value's size,
    /// as a `summary` span.
    pub summary: Option<String>,
    /// The number of entries that a nested [`Record`] shows.
    pub max_entries: usize,
    /// The number of lines that a structure ([`LayoutOptions::inspect`]) shows
    /// under its header, before the count of the parts left out.
    pub max_lines: usize,
    /// The depth of the deepest entries of a [`Record`] that its layout
    /// shows.
    pub max_depth: usize,
    /// The number of characters in a line of a table.
    pub width: usize,
    /// The number of rows up to which the grid of a table shows every row. The
    /// grid of a longer table shows its first and its last rows, which with the
    /// line that counts the others take at most as many lines, and at least one
    /// row at each end.
    pub rows: usize,
    /// Characters outside ASCII are written.
    pub unicode: bool,
    /// The style of a table, which draws its lines where `unicode` holds.
    pub table_style: TableStyle,
    /// The number from which a table's rows are numbered, the host's
    /// [`crate::problem::Syntax::base`]: 1 in R, 0 in Python.
    pub base: u64,
    /// The host's syntax, in which a rule's expression is written
    /// ([`crate::rules::text::text_in`]): an integer literal is `1L` in R. Its
    /// notation gives the words of a missing value and of a logical one: `NA`
    /// and `TRUE` in R, and `missing` and `true` in r8.
    pub syntax: &'static dyn crate::problem::Syntax,
    /// A value shows its structure (`r8inspect()` in R): one line for each part
    /// with its name, its type, and its first `head` values, aligned among the
    /// parts of one level and cut to the width; `head = 0` gives the types alone.
    /// A table shows its columns in place of its grid, each fact of a column on
    /// a line below it, then its rules. After `max_lines` lines the last line
    /// counts the other parts.
    pub inspect: bool,
    /// The header of a one-line text ([`layout_line`]) is written in angle
    /// brackets, `<ns::Type>`; `false` writes `ns::Type`, for a host that
    /// brackets the whole line, as pillar's `obj_sum()` does in R. The header
    /// of a nested value keeps its brackets.
    pub header_brackets: bool,
    /// The header of a table ends with a plot of the distribution of each column, as wide
    /// as the column: two lines of block characters, and one of ASCII where `unicode`
    /// does not hold. A plot of more than 10,000 rows is drawn from 10,000 of them,
    /// spread over the table. A sensitive column shows `<sensitive>`, and is not read.
    pub distributions: bool,
}

/// The style of the print of a table.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum TableStyle {
    /// A box of light lines around the grid, the header block, and the rows.
    #[default]
    Box,
    /// The grid without lines.
    Grid,
}

impl TableStyle {
    /// The style named `name`: `"box"` or `"grid"`.
    pub fn parse(name: &str) -> Option<TableStyle> {
        match name {
            "box" => Some(TableStyle::Box),
            "grid" => Some(TableStyle::Grid),
            _ => None,
        }
    }
}

impl LayoutOptions {
    /// With the number of items that a vector's head shows.
    pub fn head(mut self, head: usize) -> Self {
        self.head = head;
        self
    }

    /// With the text after the top-level header.
    pub fn summary(mut self, summary: Option<String>) -> Self {
        self.summary = summary;
        self
    }

    /// With the number of characters in a line of a table.
    pub fn width(mut self, width: usize) -> Self {
        self.width = width;
        self
    }

    /// With the number of rows up to which the grid of a table shows every row.
    pub fn rows(mut self, rows: usize) -> Self {
        self.rows = rows;
        self
    }

    /// With whether characters outside ASCII are written.
    pub fn unicode(mut self, unicode: bool) -> Self {
        self.unicode = unicode;
        self
    }

    /// With the style of a table.
    pub fn table_style(mut self, table_style: TableStyle) -> Self {
        self.table_style = table_style;
        self
    }

    /// With the number from which a table's rows are numbered.
    pub fn base(mut self, base: u64) -> Self {
        self.base = base;
        self
    }

    /// With the syntax in which a rule's expression is written.
    pub fn syntax(mut self, syntax: &'static dyn crate::problem::Syntax) -> Self {
        self.syntax = syntax;
        self
    }

    /// With whether a table shows its structure in place of its grid.
    pub fn inspect(mut self, inspect: bool) -> Self {
        self.inspect = inspect;
        self
    }

    /// With whether the header of a table ends with a plot of each column.
    pub fn distributions(mut self, distributions: bool) -> Self {
        self.distributions = distributions;
        self
    }

    /// With whether the header of a one-line text is written in angle brackets.
    pub fn header_brackets(mut self, header_brackets: bool) -> Self {
        self.header_brackets = header_brackets;
        self
    }

    /// The rows that the grid of a table of `n` rows shows at each end, or `None`
    /// where it shows every row.
    fn end_rows(&self, n: usize) -> Option<usize> {
        let end = (self.rows.saturating_sub(2) / 2).max(1);
        (n > self.rows && n > 2 * end).then_some(end)
    }
}

/// The display width of a text: two columns for a wide character, none for a
/// combining mark.
pub fn display_width(s: &str) -> usize {
    unicode_width::UnicodeWidthStr::width(s)
}

/// The words of a value in a print, in the notation of the host's syntax: R's
/// `NA`, `TRUE`, and `FALSE`, and `missing`, `true`, and `false` of r8's text.
#[derive(Clone, Copy)]
pub(crate) struct Words {
    pub(crate) notation: Notation,
    /// Whether the name of a type is that of r8's text.
    has_type_text: bool,
    /// The missing value.
    pub(crate) missing: &'static str,
    /// The missing cell of a column of text or of a factor in a table's grid.
    missing_text: &'static str,
}

impl Words {
    pub(crate) fn of(syntax: &dyn crate::problem::Syntax) -> Words {
        let (notation, missing) = (syntax.notation(), syntax.missing_value());
        let missing_text = match notation {
            Notation::R => "<NA>",
            Notation::R8 => missing,
        };
        Words {
            notation,
            has_type_text: syntax.has_type_text(),
            missing,
            missing_text,
        }
    }

    pub(crate) fn logical(self, b: bool) -> &'static str {
        match (self.notation, b) {
            (Notation::R, true) => "TRUE",
            (Notation::R, false) => "FALSE",
            (Notation::R8, true) => "true",
            (Notation::R8, false) => "false",
        }
    }

    /// The text `s` of a cell that is printed without quotes. A text that would
    /// read as the missing cell takes double quotes: `"missing"` in r8.
    pub(crate) fn cell(self, s: String) -> String {
        match self.notation {
            Notation::R8 if s.trim_matches('"') == self.missing => quote(&s),
            _ => s,
        }
    }
}

/// The host's word for the absence of a whole value: `NULL` in R, and `nothing` in
/// r8's text.
fn absent(options: &LayoutOptions) -> Span {
    let word = options.syntax.shown(&crate::rules::Shown::Absent);
    Span::new(word, Role::Muted)
}

impl Default for LayoutOptions {
    fn default() -> Self {
        LayoutOptions {
            head: 8,
            summary: None,
            max_entries: 32,
            max_lines: 128,
            max_depth: 3,
            width: 80,
            rows: ALL_ROWS,
            unicode: true,
            table_style: TableStyle::Box,
            base: 0,
            syntax: &crate::problem::Neutral,
            inspect: false,
            header_brackets: true,
            distributions: false,
        }
    }
}

/// The text of a nested value, in the form asked, that its host supplies in
/// place of the core's, such as the text of an impl of `Display`: `None` for
/// the core's text. A value of another declaration than the session's takes
/// the core's text, since an impl reads the fields of its own declaration.
pub type DisplayText<'d, A> = dyn FnMut(A, &QualifiedName, TextForm) -> Option<Text> + 'd;

/// The form of a text that a layout asks a host for.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TextForm {
    /// The multi-line text, `format()` in R: its first line follows a
    /// field's name, and its other lines follow the field.
    Lines,
    /// The one-line text, `format_line()` in R: one line, whose spans take
    /// the place of the value's one-line text.
    Line,
}

/// The layout of the value `v` of the named type `ty`.
pub fn layout<'a, A: Access<'a>>(
    v: A,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    options: &LayoutOptions,
) -> Text {
    layout_with(v, ty, lookup, options, &mut |_, _, _| None)
}

/// The layout of the value `v` of the named type `ty`, where `display`
/// supplies the text of nested values: its first line follows the field's
/// name, and its other lines follow the field, one level deeper.
pub fn layout_with<'a, A: Access<'a>>(
    v: A,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    options: &LayoutOptions,
    display: &mut DisplayText<'_, A>,
) -> Text {
    let mut lines = Vec::new();
    if let Some(TypeDef::Table(t)) = lookup.find(ty) {
        let shown = if options.inspect {
            table_structure(ty, t, v, options)
        } else {
            table_grid(ty, t, v, options)
        };
        if let Some(lines) = shown {
            return Text { lines };
        }
    }
    let mut header = header_spans(v, ty, lookup, options.unicode);
    if let Some(s) = &options.summary {
        header.push(Span::new(" ", Role::Plain));
        header.push(Span::new(s.clone(), Role::Summary));
    }
    lines.push(Line::new(0, header));
    if options.inspect {
        structure::fields(
            v,
            ty,
            lookup,
            options,
            display,
            1,
            options.max_lines,
            &mut lines,
        );
    } else {
        fields(v, ty, lookup, options, display, 1, &mut lines);
    }
    Text { lines }
}

/// `<ns::Type>` or `<ns::Type@Variant>`: brackets, the namespace muted, the
/// type's name, and the variant; a table's shape follows, `<ns::Visits> 3 rows
/// × 2 columns`.
fn header_spans<'a, A: Access<'a>>(
    v: A,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    unicode: bool,
) -> Vec<Span> {
    let mut out = vec![
        Span::new("<", Role::Bracket),
        Span::new(format!("{}::", ty.namespace), Role::Muted),
        Span::new(ty.name.to_string(), Role::TypeName),
    ];
    if let Some(TypeDef::Enum(e)) = lookup.find(ty)
        && let Ok(variant) = v.variant(ty, e)
    {
        out.push(Span::new("@", Role::Bracket));
        out.push(Span::new(variant.into_owned(), Role::Variant));
    }
    out.push(Span::new(">", Role::Bracket));
    // A table's rows and columns ([`shape_text`]).
    if let Some(TypeDef::Table(t)) = lookup.find(ty)
        && let Ok(t) = v.table(&t.columns, t.open)
    {
        let extent = format!(" {}", shape_text(t.rows, t.columns.len() as u64, unicode));
        out.push(Span::new(extent, Role::Summary));
    }
    out
}

/// The fields of the value of the named type `ty`, of its variant for an
/// enum, as lines indented `depth` levels. The value of a field declared
/// `sensitive` is withheld.
fn fields<'a, A: Access<'a>>(
    v: A,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    options: &LayoutOptions,
    display: &mut DisplayText<'_, A>,
    depth: usize,
    lines: &mut Vec<Line>,
) {
    if let Some(TypeDef::Table(t)) = lookup.find(ty) {
        return table_lines(t, v, options, depth, lines);
    }
    let Some(defs) = field_defs(v, ty, lookup) else {
        return;
    };
    for (i, f) in defs.iter().enumerate() {
        let x = v.member_at(i, f.name.as_str());
        if f.sensitive && !crate::access::absent_at(x, &f.ty) {
            let line = vec![
                Span::new(f.name.to_string(), Role::FieldName),
                Span::new(": ", Role::Plain),
                Span::new("<sensitive>", Role::Muted),
            ];
            lines.push(Line::new(depth, line));
            continue;
        }
        field_lines(
            Span::new(f.name.to_string(), Role::FieldName),
            &f.ty,
            x,
            lookup,
            options,
            display,
            depth,
            lines,
        );
    }
}

/// The declared fields of the value `v` of the named type `ty`: a struct's,
/// or those of the variant of an enum that `v` holds; `None` for a table and
/// for a type that `lookup` lacks.
fn field_defs<'t, 'a, A: Access<'a>>(
    v: A,
    ty: &QualifiedName,
    lookup: &'t dyn TypeLookup,
) -> Option<&'t [FieldDef]> {
    let def = lookup.find(ty)?;
    let variant = match def {
        TypeDef::Enum(e) => v.variant(ty, e).ok(),
        _ => None,
    };
    def.fields(variant.as_deref(), lookup)
}

/// value of a named type, layout options -> its text on one line: the text of
/// a value shown inside other text, such as an element of a list or a cell
/// of a table (`format_line()` in R, whose default it is).
///
/// The line is the header, `<ns::Type>` or `<ns::Type@Variant>` and a
/// table's shape, then the fields as `name = value` separated by commas:
/// a vector as its type, its length, and its first [`LISTED`] items; a
/// nested value as its own one-line text, its fields in parentheses, and
/// its header alone at `max_depth`; a field declared `sensitive` as
/// `<sensitive>`. The fields past the first [`LISTED`] are counted, `, and 2
/// more`, and the fields that pass `width` are removed whole from the right
/// into that count, `2 fields` where none is left; the header and every
/// count are kept.
pub fn layout_line<'a, A: Access<'a>>(
    v: A,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    options: &LayoutOptions,
) -> Line {
    layout_line_with(v, ty, lookup, options, &mut |_, _, _| None)
}

/// value of a named type, layout options, the texts of nested values -> its
/// text on one line, as [`layout_line`] writes it, where `display` supplies
/// the one-line text ([`TextForm::Line`]) of each nested value it returns
/// `Some` for.
pub fn layout_line_with<'a, A: Access<'a>>(
    v: A,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    options: &LayoutOptions,
    display: &mut DisplayText<'_, A>,
) -> Line {
    let listed = LayoutOptions {
        head: options.head.min(LISTED),
        ..options.clone()
    };
    Line::new(0, line_spans(v, ty, lookup, &listed, display, 0))
}

/// The spans of the one-line text of the value `v` of the named type `ty`,
/// nested `depth` levels ([`layout_line`]).
fn line_spans<'a, A: Access<'a>>(
    v: A,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    options: &LayoutOptions,
    display: &mut DisplayText<'_, A>,
    depth: usize,
) -> Vec<Span> {
    let mut out = header_spans(v, ty, lookup, options.unicode);
    if depth == 0 && !options.header_brackets {
        out.retain(|s| !(s.role == Role::Bracket && matches!(s.text.as_str(), "<" | ">")));
    }
    let defs = match field_defs(v, ty, lookup) {
        Some(defs) if !defs.is_empty() && depth < options.max_depth => defs,
        _ => return out,
    };
    let mut parts: Vec<Vec<Span>> = Vec::with_capacity(defs.len().min(LISTED));
    for (i, f) in defs.iter().enumerate().take(LISTED) {
        let x = v.member_at(i, f.name.as_str());
        let mut part = vec![
            Span::new(f.name.to_string(), Role::FieldName),
            Span::new(" = ", Role::Plain),
        ];
        if f.sensitive && !crate::access::absent_at(x, &f.ty) {
            part.push(Span::new("<sensitive>", Role::Muted));
        } else if let Some(name) = nested_name(&f.ty, x, lookup) {
            match host_line(display, x, &name) {
                Some(spans) => part.extend(spans),
                None => part.extend(line_spans(x, &name, lookup, options, display, depth + 1)),
            }
        } else {
            // A nested value is handled above, so `value()` reads no
            // `display` and returns `Nested::None`.
            value(&f.ty, x, lookup, options, &mut |_, _, _| None, &mut part);
        }
        parts.push(part);
    }
    // The fields of a nested value follow its header in parentheses, so
    // that its commas stay apart from those of the value around it.
    let (open, close) = if depth == 0 { (" ", "") } else { (" (", ")") };
    let fixed = width_of(&out) + display_width(open) + display_width(close);
    let widths: Vec<usize> = parts.iter().map(|p| width_of(p)).collect();
    let noun = ("field", "fields");
    let (shown, tail) = members_shown(&widths, defs.len(), fixed, options.width, noun);
    out.push(Span::new(open, Role::Plain));
    for (i, part) in parts.into_iter().take(shown).enumerate() {
        if i > 0 {
            out.push(Span::new(", ", Role::Plain));
        }
        out.extend(part);
    }
    if !tail.is_empty() {
        out.push(Span::new(tail, Role::Muted));
    }
    if !close.is_empty() {
        out.push(Span::new(close, Role::Plain));
    }
    out
}

/// What the members of a one-line text are, as one and as several.
type Noun = (&'static str, &'static str);

/// `(widths, total, fixed, width, noun) -> (shown, count)`: how many of the
/// first members of a one-line text it shows, of the display widths `widths`
/// and `total` in all, separated by `, ` beside `fixed` columns of other text,
/// and the text that counts the others. At most [`LISTED`] are shown, and
/// those that pass `width` are left out whole from the right.
fn members_shown(
    widths: &[usize],
    total: usize,
    fixed: usize,
    width: usize,
    noun: Noun,
) -> (usize, String) {
    let mut n = widths.len().min(LISTED);
    loop {
        let tail = more_text(n == 0, total - n, noun);
        let shown = widths[..n].iter().sum::<usize>() + 2 * n.saturating_sub(1);
        if n == 0 || fixed + shown + display_width(&tail) <= width {
            return (n, tail);
        }
        n -= 1;
    }
}

/// The text that counts the `more` members a one-line text leaves out:
/// `, and 2 more` after shown members, `2 fields` where none is shown.
fn more_text(none_shown: bool, more: usize, (one, several): Noun) -> String {
    match (more, none_shown) {
        (0, _) => String::new(),
        (1, true) => format!("1 {one}"),
        (n, true) => format!("{} {several}", group_digits(n as u64)),
        (n, false) => format!(", and {} more", group_digits(n as u64)),
    }
}

/// The display width of the text of `spans`.
fn width_of(spans: &[Span]) -> usize {
    spans.iter().map(|s| display_width(&s.text)).sum()
}

/// The spans of the core's one-line text of the value `v` of the named type
/// `ty` in `width` columns, for a value inside the multi-line layout: an
/// element of a vector and a value at `max_depth`.
fn one_line_spans<'a, A: Access<'a>>(
    v: A,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    options: &LayoutOptions,
    display: &mut DisplayText<'_, A>,
    width: usize,
) -> Vec<Span> {
    if let Some(spans) = host_line(display, v, ty) {
        return spans;
    }
    let listed = LayoutOptions {
        head: options.head.min(LISTED),
        width,
        ..options.clone()
    };
    line_spans(v, ty, lookup, &listed, display, 0)
}

/// The text that an impl of `format_line` for `type_name` returns, as the
/// host reads it (`text`: `None` where the result is no single string) ->
/// that text, where it holds no line break; otherwise the refusal
/// `format_line_result`, whose Received is the result (`received`).
#[doc(hidden)]
pub fn line_result(
    type_name: &str,
    text: Option<String>,
    received: impl FnOnce() -> crate::diagnostic::Received,
) -> Result<String, Box<crate::diagnostic::relations::Relation>> {
    match text {
        Some(t) if !t.contains(['\n', '\r']) => Ok(t),
        _ => Err(Box::new(
            crate::diagnostic::relations::Relation::FormatLineResult {
                type_name: type_name.to_string(),
                received: received(),
            },
        )),
    }
}

/// The spans of the one-line text that the host supplies for the value `v`
/// of the named type `ty` ([`TextForm::Line`]): those of its first line.
fn host_line<'a, A: Access<'a>>(
    display: &mut DisplayText<'_, A>,
    v: A,
    ty: &QualifiedName,
) -> Option<Vec<Span>> {
    let text = display(v, ty, TextForm::Line)?;
    Some(
        text.lines
            .into_iter()
            .next()
            .map(|l| l.spans)
            .unwrap_or_default(),
    )
}

/// The lines of the first `head` of the `n` elements of the vector `x` of
/// values of the element type `element`, at `depth`: each its position from
/// `base`, `[1]`, then its one-line text, or the host's word for an absent value;
/// `... 2 more` where elements remain.
#[allow(clippy::too_many_arguments)]
fn item_lines<'a, A: Access<'a>>(
    element: &FieldType,
    x: A,
    n: usize,
    lookup: &dyn TypeLookup,
    options: &LayoutOptions,
    display: &mut DisplayText<'_, A>,
    depth: usize,
    lines: &mut Vec<Line>,
) {
    let shown = n.min(options.head);
    for i in 0..shown {
        let item = x.item(i);
        let mut line = vec![
            Span::new(format!("[{}]", i as u64 + options.base), Role::Muted),
            Span::new(" ", Role::Plain),
        ];
        match nested_name(element, item, lookup) {
            Some(name) => {
                let room = options.width.saturating_sub(2 * depth + width_of(&line));
                line.extend(one_line_spans(item, &name, lookup, options, display, room));
            }
            None => line.push(absent(options)),
        }
        lines.push(Line::new(depth, line));
    }
    if shown < n {
        lines.push(Line::new(
            depth,
            vec![Span::new(
                format!("... {} more", group_digits((n - shown) as u64)),
                Role::Muted,
            )],
        ));
    }
}

/// Whether the values of the field type `ft` are values of declared types:
/// `named`, `dyn`, or a subtype, or an option of one.
fn names_type(ft: &FieldType) -> bool {
    match ft {
        FieldType::Option { inner, .. } => names_type(inner),
        FieldType::Named { .. } | FieldType::Dyn { .. } | FieldType::Subtype { .. } => true,
        _ => false,
    }
}

/// The named type of the value `x` of the field type `ft` where the value is
/// a nested value of a declared type: a `named` field, or a `dyn` or a
/// subtype field whose value names its type; `None` for a missing value.
fn nested_name<'a, A: Access<'a>>(
    ft: &FieldType,
    x: A,
    lookup: &dyn TypeLookup,
) -> Option<QualifiedName> {
    if crate::access::absent_at(x, ft) {
        return None;
    }
    match ft {
        FieldType::Option { inner, .. } => nested_name(inner, x, lookup),
        FieldType::Named { name } => Some(name.clone()),
        FieldType::Dyn { .. } | FieldType::Subtype { .. } => {
            match crate::access::concrete(x, ft, lookup).expect("a dynamic field type") {
                Ok((name, _)) => Some(name),
                Err(_) => None,
            }
        }
        _ => None,
    }
}

/// The rows of a table that its grid shows at each end by default, and the number
/// of rows up to which it shows every one.
pub(crate) const END_ROWS: usize = 5;
pub(crate) const ALL_ROWS: usize = 12;
/// The cells up to which a grid counts the missing ones.
pub(crate) const COUNTED_CELLS: u64 = 250_000;
/// The display width below which a narrowed column of text is not cut.
pub(crate) const CUT_FLOOR: usize = 8;
/// The rules of a table that its print shows.
pub(crate) const SHOWN_RULES: usize = 3;

/// A column of a table's grid: its header, its cells, and their widths.
pub(crate) struct GridColumn {
    pub(crate) name: String,
    pub(crate) ty: String,
    pub(crate) role: Role,
    /// The qualifier line: a unit, a zone, or a count of levels ([`qualifier`]).
    pub(crate) qualifier: Option<String>,
    pub(crate) missing: u64,
    /// The text of each cell shown, `None` for a missing one.
    pub(crate) cells: Vec<Option<String>>,
    /// The decimals of the cells of a column of doubles that is not sensitive.
    pub(crate) decimals: Option<Decimals>,
    /// The text of a missing cell: in R `<NA>` of a column of text or of a
    /// factor, which a text `"NA"` differs from, and `NA` otherwise; in r8
    /// `missing`, which a text `"missing"` differs from by its quotes.
    pub(crate) missing_text: &'static str,
    pub(crate) right: bool,
    /// The display width of the widest of the header and the cells.
    pub(crate) width: usize,
    /// The width that a narrowed column keeps: its header's width and at
    /// least [`CUT_FLOOR`] for a column of text or of a factor, whose cells a
    /// narrowing cuts, and its width for any other ([`narrow_widths`]).
    pub(crate) floor: usize,
}

/// The table `v` as a grid: the rows and columns it has, the names of the columns
/// with their types, units, and missing cells, the first and the last rows, and
/// what the grid leaves out.
fn table_grid<'a, A: Access<'a>>(
    ty: &QualifiedName,
    def: &crate::ir::TableDef,
    v: A,
    options: &LayoutOptions,
) -> Option<Vec<Line>> {
    let t = v.table(&def.columns, def.open).ok()?;
    let meta = v.table_metadata(&def.columns, &t).ok()?;
    let (n, k) = (t.rows as usize, t.columns.len());
    let of = |n: usize, what: &str| {
        format!(
            "{} {what}{}",
            group_digits(n as u64),
            if n == 1 { "" } else { "s" }
        )
    };
    let mut lines = vec![table_header(ty, n, k, options)];
    if k == 0 {
        return Some(lines);
    }
    let shown: Vec<usize> = match options.end_rows(n) {
        None => (0..n).collect(),
        Some(end) => (0..end).chain(n - end..n).collect(),
    };
    let counted = t.rows.saturating_mul(k as u64) <= COUNTED_CELLS;
    // The width of the row numbers; a table of no rows has no column of them.
    let numbers = if n == 0 {
        0
    } else {
        display_width(&group_digits(n as u64))
    };
    let boxed = options.unicode && options.table_style == TableStyle::Box;
    // A grid takes two spaces before each column; a box, a line and a space
    // before each cell and a space after it, and the closing line.
    let (lead, gap) = match (boxed, numbers) {
        (true, 0) => (1, 3),
        (true, _) => (numbers + 4, 3),
        (false, _) => (numbers, 2),
    };
    let words = Words::of(options.syntax);
    let mut room = options.width.saturating_sub(lead);
    let mut columns: Vec<GridColumn> = Vec::new();
    // The type of each column shown, without its option, and whether it is sensitive.
    let mut types: Vec<(FieldType, bool)> = Vec::new();
    // The first sensitive column shown, and whether the table's type declares it.
    let mut withheld: Option<(String, bool)> = None;
    for (i, (name, cells)) in t.columns.iter().enumerate() {
        let declared = def
            .columns
            .iter()
            .find(|c| c.name.as_str() == name.as_ref());
        let (ft, unit, sensitive) = match declared {
            Some(c) => (
                c.ty.clone(),
                c.unit.as_deref().map(str::to_string),
                c.sensitive,
            ),
            None => (
                crate::access::column_type(&meta, i, name, None, v, *cells)
                    .ok()?
                    .into_owned(),
                meta.facts(i).and_then(|f| f.unit.clone()),
                meta.is_sensitive(i),
            ),
        };
        let inner = match &ft {
            FieldType::Option { inner, .. } => inner.as_ref(),
            other => other,
        };
        let c = grid_column(
            name, inner, unit, sensitive, *cells, &shown, n, counted, None, words,
        );
        // The first column is always shown; a column whose floor does not fit
        // ends the columns shown.
        if c.floor + gap > room && !columns.is_empty() {
            break;
        }
        room = room.saturating_sub(c.floor + gap);
        if sensitive && withheld.is_none() {
            withheld = Some((c.name.clone(), declared.is_some()));
        }
        columns.push(c);
        types.push((inner.clone(), sensitive));
    }
    let widths = narrow_widths(&columns, options.width.saturating_sub(lead), gap);
    for (c, w) in columns.iter_mut().zip(widths) {
        if w < c.width {
            for cell in c.cells.iter_mut().flatten() {
                *cell = cut(cell, w, options.unicode);
            }
            c.width = w;
        }
    }
    let hidden_rows = n - shown.len();
    let cell_of = |c: &GridColumn, i: usize| -> (String, Role) {
        match &c.cells[i] {
            Some(s) => (s.clone(), Role::Plain),
            None => (c.missing_text.to_string(), Role::Missing),
        }
    };
    let mut plot_lines = 0;
    let header_rows: Vec<Vec<(String, Role)>> = {
        let mut rows = vec![
            columns
                .iter()
                .map(|c| (c.name.clone(), Role::ColumnName))
                .collect(),
            columns.iter().map(|c| (c.ty.clone(), c.role)).collect(),
        ];
        if columns.iter().any(|c| c.qualifier.is_some()) {
            rows.push(
                columns
                    .iter()
                    .map(|c| (c.qualifier.clone().unwrap_or_default(), Role::Summary))
                    .collect(),
            );
        }
        if columns.iter().any(|c| c.missing > 0) {
            rows.push(
                columns
                    .iter()
                    .map(|c| {
                        let missing = if c.missing > 0 {
                            format!("{} {}", group_digits(c.missing), words.missing)
                        } else {
                            String::new()
                        };
                        (missing, Role::Missing)
                    })
                    .collect(),
            );
        }
        if options.distributions && n > 0 {
            let read = plots::sampled(n);
            let mut plots: Vec<Vec<String>> = (columns.iter().zip(&types).zip(&t.columns))
                .map(|((c, (ty, sensitive)), (_, cells))| match sensitive {
                    true => plots::withheld(options.unicode),
                    false => plots::plot(ty, *cells, &read, c.width, c.right, options.unicode),
                })
                .collect();
            plot_lines = plots[0].len();
            for line in 0..plot_lines {
                let of = |(p, c): (&mut Vec<String>, &GridColumn)| {
                    (std::mem::take(&mut p[line]), c.role)
                };
                rows.push(plots.iter_mut().zip(&columns).map(of).collect());
            }
        }
        rows
    };
    let header_end = lines.len() + usize::from(boxed) + header_rows.len();
    if boxed {
        box_lines(
            &mut lines,
            &columns,
            &header_rows,
            &shown,
            hidden_rows,
            numbers,
            options.base,
            &cell_of,
        );
        if hidden_rows > 0 {
            let line = format!("{} not shown", of(hidden_rows, "row"));
            lines.push(Line::new(0, vec![Span::new(line, Role::Muted)]));
        }
    } else {
        let hidden = format!("{} not shown", of(hidden_rows, "row"));
        plain_lines(
            &mut lines,
            &columns,
            &header_rows,
            &shown,
            (hidden_rows, &hidden),
            numbers,
            options.base,
            &cell_of,
        );
    }
    for span in (lines[header_end - plot_lines..header_end].iter_mut()).flat_map(|l| &mut l.spans) {
        span.is_faint = span.role != Role::Plain && span.role != Role::Muted;
    }
    let hidden = k - columns.len();
    if hidden > 0 {
        let names: Vec<String> = t.columns[columns.len()..]
            .iter()
            .map(|(name, _)| name.to_string())
            .collect();
        // A name is listed where it fits in the width with its separator and,
        // unless it is the last, the mark `, ...` of the names after it.
        let mut line = format!("{} not shown: ", of(hidden, "column"));
        for (i, name) in names.iter().enumerate() {
            let sep = if i == 0 { "" } else { ", " };
            let mark = if i + 1 == names.len() { 0 } else { 5 };
            if i > 0
                && display_width(&line) + sep.len() + display_width(name) + mark > options.width
            {
                line.push_str(", ...");
                break;
            }
            line.push_str(sep);
            line.push_str(name);
        }
        lines.push(Line::new(0, vec![Span::new(line, Role::Muted)]));
    }
    if !counted {
        let line = format!(
            "missing cells are not counted in {} cells",
            group_digits(t.rows.saturating_mul(k as u64))
        );
        lines.push(Line::new(0, vec![Span::new(line, Role::Muted)]));
    }
    if let Some((name, declared)) = withheld {
        withheld_lines(&mut lines, &name, declared, options);
    }
    rule_lines(&mut lines, meta.rules(), options, SHOWN_RULES);
    Some(lines)
}

/// The line that gives the call which shows the values of the sensitive column `name`,
/// the first of the grid; the call has a line of its own where both do not fit in the
/// width, and is never cut. No line in a host without that call.
fn withheld_lines(lines: &mut Vec<Line>, name: &str, declared: bool, options: &LayoutOptions) {
    let s = options.syntax;
    let Some(call) = crate::diagnostic::exits::unmark([name], declared, s) else {
        return;
    };
    let call = s.call(&call);
    let gives = format!("shows the values of {}", s.name(name));
    let one = format!("{call} {gives}");
    let texts = match display_width(&one) <= options.width {
        true => vec![one],
        false => vec![call, gives],
    };
    let muted = |t: String| Line::new(0, vec![Span::new(t, Role::Muted)]);
    lines.extend(texts.into_iter().map(muted));
}

/// The shape of a table, `5 rows × 2 columns` (U+00D7), with `x` in place of `×`
/// where the output writes ASCII alone: the one notation of a shape in every
/// header, of an R8 table and of a host's table alike.
pub fn shape_text(rows: u64, columns: u64, unicode: bool) -> String {
    let times = if unicode { "\u{d7}" } else { "x" };
    let of = |n: u64, what: &str| {
        format!(
            "{} {what}{}",
            group_digits(n),
            if n == 1 { "" } else { "s" }
        )
    };
    format!("{} {times} {}", of(rows, "row"), of(columns, "column"))
}

/// The header of a table's print: `<raven table>` for `R8::Raven` and
/// `<ns::Type table>` for another table type, then its `n` rows and `k`
/// columns ([`shape_text`]).
pub(crate) fn table_header(
    ty: &QualifiedName,
    n: usize,
    k: usize,
    options: &LayoutOptions,
) -> Line {
    let mut header = type_label(ty);
    header.push(Span::new(
        format!(" {}", shape_text(n as u64, k as u64, options.unicode)),
        Role::Summary,
    ));
    Line::new(0, header)
}

/// The name of a table type in a print: `<raven table>` or `<ns::Type table>`.
fn type_label(ty: &QualifiedName) -> Vec<Span> {
    let label = if ty.namespace.as_str() == "R8" && ty.name.as_str() == "Raven" {
        vec![Span::new("raven", Role::TypeName)]
    } else {
        vec![
            Span::new(format!("{}::", ty.namespace), Role::Muted),
            Span::new(ty.name.to_string(), Role::TypeName),
        ]
    };
    let mut header = vec![Span::new("<", Role::Bracket)];
    header.extend(label);
    header.push(Span::new(" table", Role::Muted));
    header.push(Span::new(">", Role::Bracket));
    header
}

/// The structure of the table `v` ([`LayoutOptions::inspect`]): the header of
/// its print, one line per column ([`structure::columns`]), and every rule that its
/// rows satisfy, those of its type and then its own.
fn table_structure<'a, A: Access<'a>>(
    ty: &QualifiedName,
    def: &crate::ir::TableDef,
    v: A,
    options: &LayoutOptions,
) -> Option<Vec<Line>> {
    let t = v.table(&def.columns, def.open).ok()?;
    let meta = v.table_metadata(&def.columns, &t).ok()?;
    let mut lines = vec![table_header(ty, t.rows as usize, t.columns.len(), options)];
    structure::columns(def, v, options, 1, options.max_lines, &mut lines);
    rule_lines(&mut lines, &meta.rules_with_type(def), options, usize::MAX);
    Some(lines)
}

/// The lines of the rules `rules` below a table: one for each of the first
/// `shown`, `rule ID: expression` or `rule: expression` for a rule without an
/// ID, in the text of [`crate::rules::text`] and cut to the width, then the
/// count of the others. The grid shows a table's own rules, the first
/// [`SHOWN_RULES`]; the rules of a named table type belong to the type, whose
/// print shows them.
pub(crate) fn rule_lines(
    lines: &mut Vec<Line>,
    rules: &[crate::ir::RuleDef],
    options: &LayoutOptions,
    shown: usize,
) {
    for r in rules.iter().take(shown) {
        let mut text = crate::rules::text::text_in(&r.invariant, options.syntax);
        if let Some(w) = &r.when {
            text = format!(
                "{text}, when {}",
                crate::rules::text::text_in(w, options.syntax)
            );
        }
        let line = format!(
            "rule{}: {}",
            r.id.as_ref().map(|id| format!(" {id}")).unwrap_or_default(),
            escaped_line(&text)
        );
        let line = cut(&line, options.width, options.unicode);
        lines.push(Line::new(0, vec![Span::new(line, Role::Muted)]));
    }
    if rules.len() > shown {
        let more = rules.len() - shown;
        let line = format!(
            "{} {} more rule{}",
            if options.unicode { "\u{2026}" } else { "..." },
            group_digits(more as u64),
            if more == 1 { "" } else { "s" }
        );
        lines.push(Line::new(0, vec![Span::new(line, Role::Muted)]));
    }
}

/// The lines of a table's box: the top line, the header block, a rule, the
/// rows with a row of `…` where rows are left out, and the bottom line, each
/// cell between a line and a space and a space; numbers and their names
/// right-aligned, and texts and theirs left-aligned. A table of no rows, whose
/// `numbers` is 0, has the top line, the header block, and the bottom line.
#[allow(clippy::too_many_arguments)]
pub(crate) fn box_lines(
    lines: &mut Vec<Line>,
    columns: &[GridColumn],
    header_rows: &[Vec<(String, Role)>],
    shown: &[usize],
    hidden_rows: usize,
    numbers: usize,
    base: u64,
    cell_of: &dyn Fn(&GridColumn, usize) -> (String, Role),
) {
    let widths: Vec<usize> = std::iter::once(numbers)
        .filter(|&w| w > 0)
        .chain(columns.iter().map(|c| c.width))
        .collect();
    let rule = |left: char, mid: char, right: char| {
        let mut t = String::new();
        t.push(left);
        for (i, w) in widths.iter().enumerate() {
            if i > 0 {
                t.push(mid);
            }
            t.extend(std::iter::repeat_n('\u{2500}', w + 2));
        }
        t.push(right);
        Line::new(0, vec![Span::new(t, Role::Muted)])
    };
    let padded = |s: &str, width: usize, right: bool| {
        let pad = " ".repeat(width.saturating_sub(display_width(s)));
        if right {
            format!("{pad}{s}")
        } else {
            format!("{s}{pad}")
        }
    };
    // A line of cells: the row number's, then one for each column.
    let row = |number: &str, cells: &[(String, Role)]| {
        let bar = || Span::new("\u{2502}", Role::Muted);
        let mut line = Vec::new();
        if numbers > 0 {
            line.extend([
                bar(),
                Span::new(" ", Role::Plain),
                Span::new(padded(number, numbers, true), Role::Muted),
                Span::new(" ", Role::Plain),
            ]);
        }
        for (c, (s, role)) in columns.iter().zip(cells) {
            line.push(bar());
            line.push(Span::new(" ", Role::Plain));
            line.push(Span::new(padded(s, c.width, c.right), *role));
            line.push(Span::new(" ", Role::Plain));
        }
        line.push(bar());
        Line::new(0, line)
    };
    lines.push(rule('\u{250c}', '\u{252c}', '\u{2510}'));
    for cells in header_rows {
        lines.push(row("", cells));
    }
    if !shown.is_empty() {
        lines.push(rule('\u{251c}', '\u{253c}', '\u{2524}'));
    }
    for (i, &r) in shown.iter().enumerate() {
        if hidden_rows > 0 && 2 * i == shown.len() {
            let dots: Vec<(String, Role)> = columns
                .iter()
                .map(|_| ("\u{2026}".to_string(), Role::Muted))
                .collect();
            lines.push(row("\u{2026}", &dots));
        }
        let cells: Vec<(String, Role)> = columns.iter().map(|c| cell_of(c, i)).collect();
        lines.push(row(&group_digits(r as u64 + base), &cells));
    }
    lines.push(rule('\u{2514}', '\u{2534}', '\u{2518}'));
}

/// The lines of a grid without lines: the header block, then the rows, with
/// two spaces before each cell and nothing after the last text of a line.
/// Numbers and their names are right-aligned; texts and theirs are
/// left-aligned. A row's
/// number from `base` leads it where `numbers`, the width of the numbers, is
/// not 0. `hidden` is the number of rows left out and the text of the line
/// that stands for them after the first half of the rows shown.
#[allow(clippy::too_many_arguments)]
pub(crate) fn plain_lines(
    lines: &mut Vec<Line>,
    columns: &[GridColumn],
    header_rows: &[Vec<(String, Role)>],
    shown: &[usize],
    hidden: (usize, &str),
    numbers: usize,
    base: u64,
    cell_of: &dyn Fn(&GridColumn, usize) -> (String, Role),
) {
    let margin = " ".repeat(numbers);
    // The text before a cell, and the cell; the last one ends its line.
    let aligned = |s: &str, c: &GridColumn, last: bool| {
        let pad = " ".repeat(c.width.saturating_sub(display_width(s)));
        match (c.right, last) {
            (true, _) if s.is_empty() && last => (String::new(), String::new()),
            (true, _) => (format!("  {pad}"), s.to_string()),
            (false, true) => ("  ".to_string(), s.to_string()),
            (false, false) => ("  ".to_string(), format!("{s}{pad}")),
        }
    };
    for texts in header_rows {
        let mut line = vec![Span::new(margin.clone(), Role::Plain)];
        // Nothing follows the last text of the line.
        let end = texts.iter().rposition(|(s, _)| !s.is_empty());
        for (i, (c, (s, role))) in columns.iter().zip(texts).enumerate() {
            if end.is_none_or(|e| i > e) {
                break;
            }
            let (pad, s) = aligned(s, c, Some(i) == end);
            let s = match Some(i) == end {
                // A plot ends with the blanks of its last bins.
                true => s.trim_end().to_string(),
                false => s,
            };
            line.push(Span::new(pad, Role::Plain));
            line.push(Span::new(s, *role));
        }
        lines.push(Line::new(0, line));
    }
    for (i, &r) in shown.iter().enumerate() {
        if hidden.0 > 0 && 2 * i == shown.len() {
            let dots = format!("{margin}  ... {}", hidden.1);
            lines.push(Line::new(0, vec![Span::new(dots, Role::Muted)]));
        }
        let mut line = Vec::new();
        if numbers > 0 {
            let number = group_digits(r as u64 + base);
            let pad = " ".repeat(numbers.saturating_sub(display_width(&number)));
            line.push(Span::new(format!("{pad}{number}"), Role::Muted));
        }
        for (j, c) in columns.iter().enumerate() {
            let (s, role) = cell_of(c, i);
            let (pad, s) = aligned(&s, c, j + 1 == columns.len());
            line.push(Span::new(pad, Role::Plain));
            line.push(Span::new(s, role));
        }
        lines.push(Line::new(0, line));
    }
}

/// The zone of the date-times `cells` of the type `ty`: that of the type, or of an
/// open type the one that the cells state. `None` where it is unset.
pub(crate) fn zone_name<'a, A: Access<'a>>(ty: &FieldType, cells: A) -> Option<String> {
    match ty {
        FieldType::Option { inner, .. } => zone_name(inner, cells),
        FieldType::Posixct { zone, .. } => zone.as_deref().map(str::to_string),
        FieldType::PosixctOpen { .. } => {
            (cells.datetime_zone()).and_then(|z| z.name().map(str::to_string))
        }
        _ => None,
    }
}

/// A column of the table's grid, with its header and the cells of the rows
/// `shown`: the header's type line, `ordered` for an ordered factor; its
/// qualifier line, which holds the unit in brackets, the zone of a date-time
/// (its name, `zone unset`, or `any zone` for `type_posixct_open()`), and the
/// count of a factor's levels (`3 levels`, or `open` for `type_factor_open()`);
/// and each cell in one line, a date-time as [`instant_text`] writes it in the
/// zone that the column states, or, for an open column, in the zone that its
/// host form holds. The doubles take the decimals `held`, or those of the rows `shown`.
#[allow(clippy::too_many_arguments)]
pub(crate) fn grid_column<'a, A: Access<'a>>(
    name: &str,
    ty: &FieldType,
    unit: Option<String>,
    sensitive: bool,
    cells: A,
    shown: &[usize],
    n: usize,
    counted: bool,
    held: Option<Decimals>,
    words: Words,
) -> GridColumn {
    let numeric = matches!(ty, FieldType::Double(_) | FieldType::Integer(_));
    let factor = match ty.factor_parts() {
        Some((levels, ordered)) => cells.factor(levels, ordered).ok(),
        None => None,
    };
    let missing = match &factor {
        _ if !counted => 0,
        Some(f) => f.codes.count_missing() as u64,
        None => count_missing(cells, ty, n) as u64,
    };
    // The zone that the cells of a date-time are written in.
    let zone = zone_name(ty, cells);
    let mut decimals = None;
    let text: Vec<Option<String>> = if sensitive {
        shown
            .iter()
            .map(|_| Some("<sensitive>".to_string()))
            .collect()
    } else if let Some(f) = &factor {
        shown
            .iter()
            .map(|&i| {
                let mut code = [crate::access::MISSING_CODE];
                f.codes.read(i, &mut code);
                f.level(code[0]).map(|l| words.cell(escaped_line(l)))
            })
            .collect()
    } else if matches!(ty, FieldType::Double(_)) {
        let x: Vec<Option<f64>> = shown
            .iter()
            .map(|&i| {
                let item = cells.item(i);
                if item.is_absent() {
                    None
                } else {
                    item.double().ok()
                }
            })
            .collect();
        let (text, used) = doubles_text(&x, held);
        decimals = Some(used);
        text
    } else {
        shown
            .iter()
            .map(|&i| {
                let x = cells.item(i);
                if x.is_absent() {
                    return None;
                }
                Some(match ty {
                    FieldType::Character(_) => x
                        .character()
                        .map_or("?".into(), |s| words.cell(escaped_line(&s))),
                    FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => x
                        .datetime()
                        .map_or("?".into(), |m| instant_text(m, zone.as_deref())),
                    _ => scalar_text(ty, x, 0, words),
                })
            })
            .collect()
    };
    let label = header_label(ty, words);
    let qualifier = qualifier(unit.as_deref(), ty);
    let missing_text = if matches!(ty, FieldType::Character(_)) || ty.is_factor() {
        words.missing_text
    } else {
        words.missing
    };
    let header = [
        display_width(name),
        display_width(&label),
        qualifier.as_deref().map_or(0, display_width),
        if missing > 0 {
            display_width(&group_digits(missing)) + 1 + words.missing.len()
        } else {
            0
        },
    ]
    .into_iter()
    .max()
    .unwrap_or(0);
    let width = text
        .iter()
        .map(|c| c.as_ref().map_or(missing_text.len(), |s| display_width(s)))
        .fold(header, usize::max);
    let cut = !sensitive && (matches!(ty, FieldType::Character(_)) || ty.is_factor());
    GridColumn {
        name: name.to_string(),
        ty: label,
        role: type_role(ty),
        qualifier,
        missing,
        cells: text,
        decimals,
        missing_text,
        right: numeric,
        width,
        floor: if cut {
            width.min(header.max(CUT_FLOOR))
        } else {
            width
        },
    }
}

/// `(unit) -> text`: the unit `unit` after a name or a type on one line, in parentheses,
/// `sbp: double [0, 400] (mmHg)`: square brackets hold a range.
pub(crate) fn unit_beside(unit: &str) -> String {
    format!("({unit})")
}

/// The qualifier line of a column's header: the unit `unit`, and the zone of a
/// date-time of the type `ty` or the count of a factor's levels, as `mg/L, 3 levels`;
/// `None` where it has none of them. The row holds nothing else, so that a unit has no
/// parentheses on it ([`unit_beside()`]).
pub(crate) fn qualifier(unit: Option<&str>, ty: &FieldType) -> Option<String> {
    let of = match ty {
        FieldType::Posixct { zone, .. } => {
            Some(zone.as_deref().unwrap_or("zone unset").to_string())
        }
        FieldType::PosixctOpen { .. } => Some("any zone".to_string()),
        FieldType::Factor { levels, .. } => Some(format!(
            "{} level{}",
            group_digits(levels.len() as u64),
            if levels.len() == 1 { "" } else { "s" }
        )),
        FieldType::FactorOpen { .. } => Some("open".to_string()),
        _ => None,
    };
    match (unit, of) {
        (Some(u), Some(o)) => Some(format!("{u}, {o}")),
        (u, o) => u.map(str::to_string).or(o),
    }
}

/// The widths of the columns of a grid whose natural widths `columns` gives,
/// within `room` characters, each column taking `gap` beside its width: every
/// column at its natural width where they fit; otherwise the columns of text
/// and of factors give way, the widest first down to the next widest, ties to
/// the rightmost, each to no less than its floor ([`GridColumn::floor`]).
/// The caller keeps the columns whose floors fit.
pub(crate) fn narrow_widths(columns: &[GridColumn], room: usize, gap: usize) -> Vec<usize> {
    let at = |cap: usize| -> Vec<usize> {
        columns
            .iter()
            .map(|c| c.width.min(cap).max(c.floor))
            .collect()
    };
    let total = |w: &[usize]| w.iter().map(|w| w + gap).sum::<usize>();
    let natural: Vec<usize> = columns.iter().map(|c| c.width).collect();
    if total(&natural) <= room {
        return natural;
    }
    // The largest cap at which the columns fit; the floors fit at a cap of 0.
    let (mut lo, mut hi) = (0usize, natural.iter().copied().max().unwrap_or(0));
    while lo < hi {
        let mid = (lo + hi).div_ceil(2);
        if total(&at(mid)) <= room {
            lo = mid;
        } else {
            hi = mid - 1;
        }
    }
    let mut widths = at(lo);
    // The room left goes, a character each, to the columns held at the cap,
    // from the left, so that a tie cuts the rightmost.
    let mut left = room.saturating_sub(total(&widths));
    for (w, c) in widths.iter_mut().zip(columns) {
        if left == 0 {
            break;
        }
        if *w == lo && c.width > lo && lo >= c.floor {
            *w += 1;
            left -= 1;
        }
    }
    widths
}

/// The text `s` in at most `width` display columns: `s` where it fits, and
/// otherwise its first grapheme clusters followed by `…`, or `...` where
/// `unicode` is false, so that a cut never splits a character from its
/// combining marks.
pub(crate) fn cut(s: &str, width: usize, unicode: bool) -> String {
    if display_width(s) <= width {
        return s.to_string();
    }
    let ellipsis = if unicode { "\u{2026}" } else { "..." };
    let room = width.saturating_sub(display_width(ellipsis));
    let mut out = String::new();
    let mut used = 0;
    for g in unicode_segmentation::UnicodeSegmentation::graphemes(s, true) {
        let w = display_width(g);
        if used + w > room {
            break;
        }
        used += w;
        out.push_str(g);
    }
    out.push_str(ellipsis);
    out
}

/// A text in one line: each control character escaped, a line break as `\n`
/// ([`crate::text::escape_controls`]), so that a width measured on it is the
/// printed width.
pub(crate) fn escaped_line(s: &str) -> String {
    crate::text::escape_controls(s).into_owned()
}

/// How the cells of a column of doubles write their digits.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Decimals {
    /// Each cell takes its own digits, as where the cells hold a value of 1e9 or more, or
    /// one below 0.0001.
    Each,
    /// The cells take this number of decimals. One that needs more ([`Digits::needed()`]),
    /// or that is as large or as small as above, takes its own digits.
    Same(usize),
}

/// The significant digits at which a cell of a table begins ([`Digits::needed()`]).
pub(crate) const CELL_DIGITS: usize = 4;
/// The significant digits at which a value printed alone begins, as R prints one.
const VALUE_DIGITS: usize = 7;
/// The most significant digits of a printed double. The digits after them hold the noise of a
/// calculation, such as that of 0.1 + 0.2.
const MOST_DIGITS: usize = 12;

/// The finite double `v`, not 0, by its first [`MOST_DIGITS`] significant digits, from which
/// [`Digits::rounded()`] tells each shorter one.
struct Digits {
    v: f64,
    /// The digits as one whole number.
    whole: u64,
    /// The exponent of the first digit.
    exponent: i32,
}

impl Digits {
    fn of(v: f64) -> Digits {
        let (whole, exponent) = Digits::written(v, MOST_DIGITS);
        Digits { v, whole, exponent }
    }

    /// The first `k` significant digits of `v` and the exponent of the first.
    fn written(v: f64, k: usize) -> (u64, i32) {
        let text = format!("{:.*e}", k - 1, v.abs());
        let (mantissa, exponent) = text.split_once('e').unwrap_or((&text, "0"));
        let digit = |all: u64, c: u8| match c {
            b'0'..=b'9' => all * 10 + u64::from(c - b'0'),
            _ => all,
        };
        let whole = mantissa.bytes().fold(0, digit);
        (whole, exponent.parse().unwrap_or(0))
    }

    /// `k -> (digits, exponent)`: the number of the significant digits of `v` rounded to `k`
    /// of them, without the zeros at their end, and the exponent of the first: `(2, 1)` of
    /// 45.997 and 3.
    fn rounded(&self, k: usize) -> (usize, i32) {
        let unit = 10u64.pow(MOST_DIGITS.saturating_sub(k) as u32);
        let (mut whole, mut exponent) = match self.whole % unit * 2 == unit {
            // Half a unit after a first rounding can lie on either side of it in `v`.
            true => Digits::written(self.v, k),
            false => ((self.whole + unit / 2) / unit, self.exponent),
        };
        if whole == 10u64.pow(k.min(MOST_DIGITS) as u32) {
            (whole, exponent) = (whole / 10, exponent + 1);
        }
        let mut digits = k.min(MOST_DIGITS);
        while digits > 1 && whole.is_multiple_of(10) {
            (whole, digits) = (whole / 10, digits - 1);
        }
        (digits, exponent)
    }

    /// `(from, is_scientific) -> k`: the significant digits that `v` prints with, the fewest
    /// from `from` to [`MOST_DIGITS`] with which the text is `v` to [`MOST_DIGITS`] digits, or
    /// reads as rounded: it shows at least four digits, and a decimal unless it
    /// `is_scientific`. A short number reads as exact, so that 45.997 is `45.997` and not
    /// `46.00`. A printed number and its value then lie on the same side of each limit of at
    /// most three digits.
    fn needed(&self, from: usize, is_scientific: bool) -> usize {
        let (all, _) = self.rounded(MOST_DIGITS);
        let reads_as_rounded = |k: &usize| {
            let (digits, exponent) = self.rounded(*k);
            digits >= 4 && (is_scientific || digits as i32 - 1 > exponent)
        };
        (from..all).find(reads_as_rounded).unwrap_or(all.max(from))
    }
}

/// `(v, from) -> decimals`: the decimals of the digits that `v` needs, `from` or more
/// ([`Digits::needed()`]).
pub(crate) fn decimals_from(v: f64, from: usize) -> usize {
    if v.fract() == 0.0 {
        return 0;
    }
    let v = Digits::of(v);
    let (digits, exponent) = v.rounded(v.needed(from, false));
    (digits as i32 - 1 - exponent).max(0) as usize
}

/// Whether a table writes `v` with decimals, not by its own digits alone.
pub(crate) fn is_plain(v: f64) -> bool {
    v == 0.0 || (1e-4..1e9).contains(&v.abs())
}

/// The doubles of a column by the decimals `held`, and those decimals; without them, by
/// one number of decimals, the most that a value needs ([`Digits::needed()`]).
fn doubles_text(x: &[Option<f64>], held: Option<Decimals>) -> (Vec<Option<String>>, Decimals) {
    let finite = || x.iter().flatten().copied().filter(|v| v.is_finite());
    let own = |v: f64| decimals_from(v, CELL_DIGITS);
    let decimals = held.unwrap_or_else(|| match finite().all(is_plain) {
        true => Decimals::Same(finite().map(own).max().unwrap_or(0)),
        false => Decimals::Each,
    });
    let text = |v: f64| match decimals {
        Decimals::Same(d) if v.is_finite() && (held.is_none() || is_plain(v) && own(v) <= d) => {
            format!("{v:.d$}")
        }
        _ => number(v),
    };
    (x.iter().map(|v| v.map(text)).collect(), decimals)
}

/// The columns of a table, one line each: its name, the type of its cells, its
/// unit, and its first cells, aligned; at most `LISTED_COLUMNS` of them.
fn table_lines<'a, A: Access<'a>>(
    def: &crate::ir::TableDef,
    v: A,
    options: &LayoutOptions,
    depth: usize,
    lines: &mut Vec<Line>,
) {
    const LISTED_COLUMNS: usize = 20;
    let Ok(t) = v.table(&def.columns, def.open) else {
        return;
    };
    let Ok(meta) = v.table_metadata(&def.columns, &t) else {
        return;
    };
    let total = t.columns.len();
    let shown = || t.columns.iter().take(LISTED_COLUMNS);
    let width = shown().map(|(k, _)| display_width(k)).max();
    for (i, (k, cells)) in shown().enumerate() {
        let Some(c) = table_column(def, v, &meta, i, k, *cells) else {
            continue;
        };
        let pad = width.unwrap_or(0) - display_width(k);
        let inner = c.ty.split_missing().0;
        let mut line = vec![
            Span::new(k.to_string(), Role::ColumnName),
            Span::new(format!("{}  ", " ".repeat(pad)), Role::Plain),
            Span::new(
                label_in(&inner, Words::of(options.syntax)),
                type_role(&inner),
            ),
        ];
        if let Some(u) = &c.unit {
            line.push(Span::new(format!(" {}", unit_beside(u)), Role::Summary));
        }
        line.push(Span::new(": ", Role::Plain));
        line.push(if c.sensitive {
            Span::new("<sensitive>", Role::Muted)
        } else {
            let n = t.rows as usize;
            let first = first_cells(&inner, *cells, n, options);
            Span::new(with_ellipsis(first, n), Role::Scalar)
        });
        lines.push(Line::new(depth, line));
    }
    if total > LISTED_COLUMNS {
        let more = group_digits((total - LISTED_COLUMNS) as u64);
        let line = vec![Span::new(format!("{more} more columns"), Role::Muted)];
        lines.push(Line::new(depth, line));
    }
}

/// What a layout states of a column of a table.
struct TableColumn {
    ty: FieldType,
    unit: Option<String>,
    sensitive: bool,
    /// The description that the table's type declares.
    description: Option<String>,
}

/// The column `i` of the table `v`, whose name is `name`: as the table's type
/// declares it, or by its cells; `None` where its type does not read.
fn table_column<'a, A: Access<'a>>(
    def: &crate::ir::TableDef,
    v: A,
    meta: &crate::metadata::TableMetadata,
    i: usize,
    name: &str,
    cells: A,
) -> Option<TableColumn> {
    if let Some(c) = def.columns.iter().find(|c| c.name.as_str() == name) {
        return Some(TableColumn {
            ty: c.ty.clone(),
            unit: c.unit.as_deref().map(str::to_string),
            sensitive: c.sensitive,
            description: Some(c.description.to_string()).filter(|d| !d.is_empty()),
        });
    }
    let ty = crate::access::column_type(meta, i, name, None, v, cells).ok()?;
    Some(TableColumn {
        ty: ty.into_owned(),
        unit: meta.facts(i).and_then(|f| f.unit.clone()),
        sensitive: meta.is_sensitive(i),
        description: None,
    })
}

/// The texts of the first [`LayoutOptions::head`] of the `n` cells of a column
/// of the type `ty`.
fn first_cells<'a, A: Access<'a>>(
    ty: &FieldType,
    cells: A,
    n: usize,
    options: &LayoutOptions,
) -> Vec<String> {
    let words = Words::of(options.syntax);
    (0..n.min(options.head))
        .map(|i| cell_text(ty, cells, i, words))
        .collect()
}

/// The short notation of the type `ty` of a column whose unit is `unit`: the
/// name of its base type, as the grid of a table names it, then in parentheses
/// the unit, and the zone of a date-time or the number of levels of a factor:
/// `double (mg)`, `POSIXct (UTC)`, `factor (dose, 3 levels)`. An
/// optional type has the notation of its inner type, and bounds, allowed
/// values, and lengths are left out; [`crate::ir::notation::notation`] states
/// them. The names are those of the syntax `s`: R's `Date`, and in r8 the words of the text
/// of types, `date` and `string`.
pub fn short_type(ty: &FieldType, unit: Option<&str>, s: &dyn Syntax) -> String {
    let inner = match ty {
        FieldType::Option { inner, .. } => inner.as_ref(),
        other => other,
    };
    let mut out = column_label(inner, Words::of(s));
    if let Some(q) = qualifier(unit, inner) {
        out.push_str(&format!(" {}", unit_beside(&q)));
    }
    out
}

/// The short notation ([`short_type`]) of the type whose notation
/// ([`crate::ir::notation::notation`]) is `notation`, for a value that holds a
/// column's type as its notation, such as the columns of a dry run's
/// `R8::Changes`: the leading words of a notation name its base type, and
/// those of a date-time and of a factor its zone and its levels, which the
/// notation lists as the first [`crate::problem::LISTED`] and the number of
/// the others. `short_notation(&notation(t, s), s)` equals
/// `short_type(t, None, s)` for every type, where `s` is the syntax of
/// the notation, which names its missing value. A text that is no type's notation is returned as it is.
pub fn short_notation(notation: &str, s: &dyn Syntax) -> String {
    if s.has_type_text() {
        let (text, count) = match notation.rsplit_once(" of ") {
            Some((text, n)) if n.ends_with(" levels") || n.ends_with(" level") => (text, Some(n)),
            Some((text, n)) if n.ends_with(" values") => (text, None),
            _ => (notation, None),
        };
        let declared = |n: &str| QualifiedName::parse(n).ok();
        if let Some(of) = notation.strip_prefix("array of ") {
            return format!("Array<{}>", notation_label(of).unwrap_or_else(|| of.into()));
        }
        if let Ok(t) = crate::ir::type_text::parse(text, &declared) {
            let name = column_label(t.split_missing().0.as_ref(), Words::of(s));
            return match count {
                Some(n) => format!("{name} ({n})"),
                None => short_type(&t, None, s),
            };
        }
    }
    let t = notation.strip_prefix("optional ").unwrap_or(notation);
    let Some(label) = notation_label(t) else {
        return notation.to_string();
    };
    let qualifier = if let Some(rest) = t.strip_prefix("date-time") {
        let rest = rest
            .strip_suffix(", rounded to the microsecond")
            .unwrap_or(rest);
        // The clause of an unset zone follows the missing value.
        let missing = format!(" or {}", s.missing_value());
        let rest = (rest.strip_suffix(&missing))
            .or_else(|| rest.strip_prefix(&missing))
            .unwrap_or(rest);
        match rest {
            ", zone unset" => Some("zone unset".to_string()),
            " in any zone" => Some("any zone".to_string()),
            _ => rest.strip_prefix(" in ").map(str::to_string),
        }
    } else if let Some(rest) = t
        .strip_prefix("ordered ")
        .unwrap_or(t)
        .strip_prefix("factor")
    {
        if rest.starts_with(" of any levels") {
            Some("open".to_string())
        } else {
            rest.strip_prefix(" {")
                .and_then(levels_listed)
                .map(|(n, _)| n)
                .or_else(|| levels_withheld(rest))
                .map(|n| format!("{} level{}", group_digits(n), if n == 1 { "" } else { "s" }))
        }
    } else {
        None
    };
    match qualifier {
        Some(q) => format!("{label} ({q})"),
        None => label,
    }
}

/// The base type's name that [`element_label`] gives the type whose notation
/// is `t`, `None` where `t` is no type's notation.
fn notation_label(t: &str) -> Option<String> {
    let t = t.strip_prefix("optional ").unwrap_or(t);
    // An element that admits a missing value is in parentheses.
    let t = t.strip_prefix('(').unwrap_or(t);
    // The word `w` leads `t`, alone or before a space or a comma.
    let leads = |w: &str| {
        t.strip_prefix(w)
            .is_some_and(|r| r.is_empty() || r.starts_with(' ') || r.starts_with(','))
    };
    let label = if let Some(of) = t.strip_prefix("vector of ") {
        format!("vec<{}>", notation_label(of)?)
    } else if leads("civil date-time") {
        "civil_datetime".into()
    } else if leads("date-time") {
        "POSIXct".into()
    } else if leads("date") {
        "Date".into()
    } else if leads("factor") || leads("ordered factor") {
        "factor".into()
    } else if let Some(name) = t.strip_prefix("implementor of `") {
        format!("dyn {}", name.strip_suffix('`')?)
    } else if let Some(name) = t.strip_prefix("subtype of `") {
        format!("dyn {}", name.strip_suffix('`')?)
    } else if let Some(name) = t.strip_prefix('`') {
        name.strip_suffix('`')?.to_string()
    } else if t == "semi-structured" {
        "semi_structured".into()
    } else if let Some(w) = [
        "logical",
        "integer",
        "position",
        "double",
        "character",
        "raw",
    ]
    .into_iter()
    .find(|w| leads(w))
    {
        w.into()
    } else if [
        "matrix",
        "sparse matrix",
        "array",
        "table",
        "open table",
        "object of class",
        "map",
        "ordered map",
    ]
    .into_iter()
    .any(leads)
        || t.split_once(" x ")
            .is_some_and(|(n, _)| n.parse::<u32>().is_ok())
    {
        "value".into()
    } else {
        return None;
    };
    Some(label)
}

/// The number of levels of a factor whose notation lists them as `body`, the
/// text after the set's opening brace: each level in Rust's quotes, then
/// `and n more` where the levels are more than [`crate::problem::LISTED`]; with
/// the text after the closing brace.
fn levels_listed(body: &str) -> Option<(u64, &str)> {
    let mut n = 0u64;
    let mut rest = body;
    loop {
        rest = rest.strip_prefix(", ").unwrap_or(rest);
        if let Some(after) = rest.strip_prefix('}') {
            return Some((n, after));
        }
        if let Some(more) = rest.strip_prefix("and ") {
            let (k, after) = more.split_once(" more")?;
            return Some((n + k.parse::<u64>().ok()?, after.strip_prefix('}')?));
        }
        let mut chars = rest.strip_prefix('"')?.char_indices();
        let end = loop {
            match chars.next()? {
                (_, '\\') => {
                    chars.next()?;
                }
                (i, '"') => break i,
                _ => {}
            }
        };
        n += 1;
        rest = &rest[1 + end + 1..];
    }
}

/// `(notation) -> text`: the notation of a column's type with the number of a
/// factor's levels in their place, as [`crate::ir::notation::column_notation`]
/// writes a withheld one, for a host that holds a column's type as its
/// notation; another type's notation as it is.
pub fn withheld_notation(notation: &str) -> Cow<'_, str> {
    let factor = notation.strip_prefix("ordered ").unwrap_or(notation);
    match factor.strip_prefix("factor {").and_then(levels_listed) {
        Some((n, after)) => {
            let ordered = &notation[..notation.len() - factor.len()];
            let levels = crate::message::pluralize(n, "level", "levels");
            format!("{ordered}factor of {levels}{after}").into()
        }
        None => notation.into(),
    }
}

/// The number of levels of a factor whose notation withholds them, from the
/// text after its base type: `" of 2 levels"`
/// ([`crate::ir::notation::column_notation`]).
fn levels_withheld(rest: &str) -> Option<u64> {
    let (n, noun) = rest.strip_prefix(" of ")?.split_once(' ')?;
    let n = n.replace(',', "").parse().ok()?;
    noun.starts_with("level").then_some(n)
}

/// The text of cell `i` of a column of the type `ty`.
fn cell_text<'a, A: Access<'a>>(ty: &FieldType, cells: A, i: usize, words: Words) -> String {
    if let Some((levels, ordered)) = ty.factor_parts() {
        let Ok(f) = cells.factor(levels, ordered) else {
            return String::new();
        };
        let mut code = [crate::access::MISSING_CODE];
        f.codes.read(i, &mut code);
        let level = f.level(code[0]).map(|l| words.cell(l.to_string()));
        return level.unwrap_or_else(|| words.missing.to_string());
    }
    let x = cells.item(i);
    if crate::access::absent_at(x, ty) {
        words.missing.to_string()
    } else {
        scalar_text(ty, x, 0, words)
    }
}

/// The lines of the field `name` of the type `ft` whose value is `x`, at
/// `depth`: `name: value`, then the fields of a nested value one level
/// deeper, or the other lines of the text `display` supplies for it.
#[allow(clippy::too_many_arguments)]
fn field_lines<'a, A: Access<'a>>(
    name: Span,
    ft: &FieldType,
    x: A,
    lookup: &dyn TypeLookup,
    options: &LayoutOptions,
    display: &mut DisplayText<'_, A>,
    depth: usize,
    lines: &mut Vec<Line>,
) {
    let line = vec![name, Span::new(": ", Role::Plain)];
    value_lines(line, ft, x, lookup, options, display, depth, lines);
}

/// The layout of a host's value `x` of the field type `ft` that is no record,
/// such as an atomic vector: a field's lines without its name,
/// `integer[3] 1 2 3`, or with [`LayoutOptions::inspect`] its type, two spaces,
/// and its first items, `integer[3]  1 2 3`.
pub fn layout_field<'a, A: Access<'a>>(
    ft: &FieldType,
    x: A,
    lookup: &dyn TypeLookup,
    options: &LayoutOptions,
    display: &mut DisplayText<'_, A>,
) -> Text {
    let mut lines = Vec::new();
    if options.inspect {
        structure::value(ft, x, lookup, options, display, &mut lines);
    } else {
        value_lines(Vec::new(), ft, x, lookup, options, display, 0, &mut lines);
    }
    Text { lines }
}

/// The lines of the value `x` of the field type `ft` at `depth`, the first
/// after the spans `line`, and those of its fields or of its nested text one
/// level deeper.
#[allow(clippy::too_many_arguments)]
fn value_lines<'a, A: Access<'a>>(
    mut line: Vec<Span>,
    ft: &FieldType,
    x: A,
    lookup: &dyn TypeLookup,
    options: &LayoutOptions,
    display: &mut DisplayText<'_, A>,
    depth: usize,
    lines: &mut Vec<Line>,
) {
    let start = line.len();
    let nested = value(ft, x, lookup, options, display, &mut line);
    // A nested value whose fields would pass `max_depth` shows its one-line
    // text in place of its header.
    if let Nested::Fields(name) = &nested
        && depth >= options.max_depth
    {
        line.truncate(start);
        let room = options.width.saturating_sub(2 * depth + width_of(&line));
        line.extend(one_line_spans(x, name, lookup, options, display, room));
        lines.push(Line::new(depth, line));
        return;
    }
    lines.push(Line::new(depth, line));
    match nested {
        Nested::Fields(name) => {
            fields(x, &name, lookup, options, display, depth + 1, lines);
        }
        Nested::Items(element, n) => {
            item_lines(&element, x, n, lookup, options, display, depth + 1, lines)
        }
        Nested::Lines(more) => lines.extend(
            more.into_iter()
                .map(|l| Line::new(depth + 1 + l.depth, l.spans)),
        ),
        Nested::None => {}
    }
}

/// `(type, texts, length, options) -> text`: the structure of a host's value that is
/// no [`Access`], in one line: the notation `ty` of its type, the `length` of a list,
/// then `items`, the texts of its first values.
pub fn layout_items(
    ty: &str,
    items: &[String],
    length: Option<usize>,
    options: &LayoutOptions,
) -> Text {
    let first = items[..items.len().min(options.head)].to_vec();
    structure::items(ty, first, length, options)
}

/// The name of an entry of a [`Record`]: a key, or a position, which the
/// layout shows as `muted`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EntryName {
    /// The name's text, such as `model` or `[[2]]`.
    pub text: String,
    /// The name is a position, not a key.
    pub positional: bool,
}

impl EntryName {
    /// The name's span: `field_name` for a key, `muted` for a position.
    fn span(&self) -> Span {
        let role = if self.positional {
            Role::Muted
        } else {
            Role::FieldName
        };
        Span::new(self.text.clone(), role)
    }
}

/// An entry of a [`Record`].
pub enum Entry<'a, A: Access<'a>> {
    /// A field: `value`, of the type `ty`, which the host infers.
    Field {
        /// The entry's name.
        name: EntryName,
        /// The field type of the value.
        ty: FieldType,
        /// The value.
        value: A,
    },
    /// A nested record, shown as `name: label shape` with its entries one
    /// level deeper, such as `params: list[3]`.
    Record {
        /// The entry's name.
        name: EntryName,
        /// The record's kind, such as `list`, as `type_other`.
        label: String,
        /// The record's shape, such as `[3]`, as `summary`.
        shape: String,
        /// The record's entries.
        record: Box<dyn Record<'a, A> + 'a>,
    },
}

/// A host object without an R8 type whose entries the host classifies,
/// such as an R list, a data frame, or a Python dictionary. The layout reads
/// only the entries it shows.
pub trait Record<'a, A: Access<'a>> {
    /// The number of entries.
    fn len(&self) -> usize;
    /// Whether the record has no entries.
    fn is_empty(&self) -> bool {
        self.len() == 0
    }
    /// Whether the entries are the columns of a table of the host, whose
    /// header states the length of each.
    fn is_columns(&self) -> bool {
        false
    }
    /// The entry at `index`, from 0.
    fn entry(&self, index: usize) -> Entry<'a, A>;
}

/// The structure of a record: a header, `<label>` and `summary`, then a line
/// for each entry with its name, its type, and its first values, aligned among
/// the entries of one level. The lines end at `max_lines` with the count of the
/// record's other entries; a nested level shows at most `max_entries`, and a
/// record at `max_depth` its label and its shape alone.
pub fn layout_record<'a, A: Access<'a>>(
    label: &str,
    summary: &str,
    record: &dyn Record<'a, A>,
    lookup: &dyn TypeLookup,
    options: &LayoutOptions,
    display: &mut DisplayText<'_, A>,
) -> Text {
    let mut lines = vec![Line::new(
        0,
        vec![
            Span::new("<", Role::Bracket),
            Span::new(label.to_string(), Role::TypeOther),
            Span::new(">", Role::Bracket),
            Span::new(" ", Role::Plain),
            Span::new(summary.to_string(), Role::Summary),
        ],
    )];
    structure::entries(
        record,
        lookup,
        options,
        display,
        1,
        options.max_lines,
        &mut lines,
    );
    Text { lines }
}

/// What follows a field's line.
enum Nested {
    /// Nothing.
    None,
    /// The fields of a nested value of the named type.
    Fields(QualifiedName),
    /// The lines of a nested value's text after its first.
    Lines(Vec<Line>),
    /// The elements of a vector of values of declared types, of the element
    /// type and the length, each on a line of its one-line text.
    Items(FieldType, usize),
}

/// The header of the nested value `x` of the named type `name` appended to
/// `line`, or the first line of the text `display` supplies for it.
fn append_nested_header<'a, A: Access<'a>>(
    x: A,
    name: QualifiedName,
    lookup: &dyn TypeLookup,
    options: &LayoutOptions,
    display: &mut DisplayText<'_, A>,
    line: &mut Vec<Span>,
) -> Nested {
    match display(x, &name, TextForm::Lines) {
        Some(t) => {
            let mut it = t.lines.into_iter();
            if let Some(first) = it.next() {
                line.extend(first.spans);
            }
            Nested::Lines(it.collect())
        }
        None => {
            line.extend(header_spans(x, &name, lookup, options.unicode));
            Nested::Fields(name)
        }
    }
}

/// Appends the spans of a field's value to `line`, and returns what follows
/// the line.
fn value<'a, A: Access<'a>>(
    ft: &FieldType,
    x: A,
    lookup: &dyn TypeLookup,
    options: &LayoutOptions,
    display: &mut DisplayText<'_, A>,
    line: &mut Vec<Span>,
) -> Nested {
    let words = Words::of(options.syntax);
    if crate::access::absent_at(x, ft) {
        // A scalar is missing, and a whole object absent.
        line.push(match ft {
            FieldType::Option { inner, .. } if inner.is_scalar() => {
                Span::new(words.missing, Role::Muted)
            }
            _ => absent(options),
        });
        return Nested::None;
    }
    let ft = match ft {
        FieldType::Option { inner, .. } => inner.as_ref(),
        other => other,
    };
    if is_scalar(ft) {
        let text = scalar_text(ft, x, options.base, words);
        line.push(Span::new(text, Role::Scalar));
        return Nested::None;
    }
    match ft {
        FieldType::Named { name } => {
            return append_nested_header(x, name.clone(), lookup, options, display, line);
        }
        FieldType::Dyn { .. } | FieldType::Subtype { .. } => {
            return match crate::access::concrete(x, ft, lookup).expect("a dynamic field type") {
                Ok((name, _)) => append_nested_header(x, name, lookup, options, display, line),
                Err(_) => {
                    line.push(Span::new(label_in(ft, words), Role::Muted));
                    Nested::None
                }
            };
        }
        _ => {}
    }
    let d = described(ft, x, options);
    line.extend(d.ty);
    if !d.items.is_empty() || d.n > 0 && d.listed {
        line.push(Span::new(" ", Role::Plain));
        line.push(Span::new(with_ellipsis(d.items, d.n), Role::Scalar));
    }
    if !d.note.is_empty() {
        line.push(Span::new(format!(" {}", d.note), Role::Muted));
    }
    match ft {
        FieldType::Vec { element, .. } if d.n > 0 && names_type(element) => {
            Nested::Items(element.as_ref().clone(), d.n)
        }
        _ => Nested::None,
    }
}

/// What a layout states of a value of a type that is neither a scalar nor
/// declared.
#[derive(Default)]
struct Described {
    /// The type with its shape: `double[2 x 3]`.
    ty: Vec<Span>,
    /// The texts of the first items, at most [`LayoutOptions::head`].
    items: Vec<String>,
    /// The number of items.
    n: usize,
    /// Whether a text states items.
    listed: bool,
    /// What else the type states, in parentheses: `(3 levels)`.
    note: String,
}

impl Described {
    /// The type named `name` with `role`, then its shape.
    fn of(name: impl Into<String>, role: Role, shape: String) -> Described {
        let mut d = Described::default();
        d.ty.push(Span::new(name, role));
        if !shape.is_empty() {
            d.ty.push(Span::new(shape, Role::Summary));
        }
        d
    }

    /// With the first of its `n` items.
    fn items(mut self, items: Vec<String>, n: usize) -> Described {
        (self.items, self.n, self.listed) = (items, n, true);
        self
    }
}

/// The size of the file `x` and the endings of its secondary files, of which a list of more
/// than three states two and the number of the others: `(11 B, with .fai and .gzi)`.
pub(crate) fn file_note(x: &crate::file_value::OwnedFile) -> String {
    let size = crate::text::format_size(x.contents().size);
    let endings = x.secondary_files().iter().map(|(e, _)| e.to_string());
    let mut endings: Vec<String> = endings.collect();
    if endings.len() > 3 {
        let more = crate::message::more_items(endings.len() as u64 - 2);
        endings.truncate(2);
        endings.push(more);
    }
    match endings.is_empty() {
        true => format!("({size})"),
        false => format!("({size}, with {})", crate::problem::and_list(&endings)),
    }
}

/// The number of the files of the directory `x` and the sum of their sizes: `(2 files, 11 B)`.
pub(crate) fn directory_note(x: &crate::file_value::OwnedDirectory) -> String {
    let (n, size) = x.files();
    let files = crate::message::pluralize(n, "file", "files");
    format!("({files}, {})", crate::text::format_size(size))
}

/// `(type, value, options) -> description`: the type of the value `x` with its
/// shape, and the texts of its first items.
fn described<'a, A: Access<'a>>(ft: &FieldType, x: A, options: &LayoutOptions) -> Described {
    let words = Words::of(options.syntax);
    let count = |n: usize| format!("[{}]", group_digits(n as u64));
    let name = |word: &str| match words.has_type_text {
        true => type_word(ft),
        false => word.to_string(),
    };
    let first = |element: &FieldType, v: A, n: usize| {
        head(element, v, n, options.head, options.base, words)
    };
    match ft {
        FieldType::Raw => {
            let n = x.bytes().map(|b| b.len()).unwrap_or(0);
            Described::of("raw", Role::TypeOther, count(n))
        }
        FieldType::File { .. } => {
            let d = Described::of(name("file"), Role::TypeOther, String::new());
            let Ok(x) = x.file(ft) else {
                return d;
            };
            Described {
                note: file_note(&x),
                ..d.items(vec![words.cell(x.contents().basename.to_string())], 1)
            }
        }
        FieldType::Directory { .. } => {
            let d = Described::of(name("directory"), Role::TypeOther, String::new());
            let Ok(x) = x.directory(ft) else {
                return d;
            };
            Described {
                note: directory_note(&x),
                ..d.items(vec![words.cell(x.basename().to_string())], 1)
            }
        }
        FieldType::HostClass { class, .. } => {
            Described::of(class.clone(), Role::TypeOther, String::new())
        }
        FieldType::Vec { element, .. } => {
            let n = x.vec(element).unwrap_or(0);
            let d = Described::of(label_in(element, words), type_role(element), count(n));
            if is_scalar(element) {
                d.items(first(element, x, n), n)
            } else {
                Described { n, ..d }
            }
        }
        FieldType::Factor { .. } | FieldType::FactorOpen { .. } => {
            let read = ft
                .factor_parts()
                .and_then(|(levels, ordered)| x.factor(levels, ordered).ok());
            let Some(f) = read else {
                return Described::of(name("factor"), Role::TypeCategorical, String::new());
            };
            let n = f.codes.len();
            let k = n.min(options.head);
            let mut shown = Vec::with_capacity(k);
            f.codes.each_in(0, k, |_, c| {
                let level = usize::try_from(c).ok().and_then(|c| c.checked_sub(1));
                let level = level.and_then(|c| f.levels.get(c));
                shown.push(match level {
                    Some(l) => words.cell(l.to_string()),
                    None => words.missing.to_string(),
                });
            });
            let levels = crate::message::pluralize(f.levels.len() as u64, "level", "levels");
            Described {
                note: format!("({levels})"),
                ..Described::of(name("factor"), Role::TypeCategorical, count(n)).items(shown, n)
            }
        }
        FieldType::Matrix { element, .. } | FieldType::Array { element, .. } => {
            let of = |shape| Described::of(label_in(element, words), type_role(element), shape);
            match x.dense(element) {
                Ok(d) => {
                    let shape: Vec<String> = d.shape.iter().map(|s| group_digits(*s)).collect();
                    of(format!("[{}]", shape.join(" x ")))
                        .items(first(element, d.data, d.len), d.len)
                }
                Err(_) => of(String::new()),
            }
        }
        FieldType::MatrixOf { of } => {
            Described::of(format!("matrix of {of}"), Role::Summary, String::new())
        }
        FieldType::TableOf { of } => {
            Described::of(format!("table of {of}"), Role::Summary, String::new())
        }
        FieldType::SparseMatrix { element, .. } => match x.sparse(element) {
            Ok(sp) => {
                let shape = format!(
                    "[{} x {}], {} stored",
                    group_digits(sp.shape[0]),
                    group_digits(sp.shape[1]),
                    group_digits(sp.len as u64)
                );
                let mut d = Described::of(label_in(element, words), type_role(element), shape);
                d.ty.insert(0, Span::new("sparse ", Role::Summary));
                d
            }
            Err(_) => Described::of("sparse matrix", Role::TypeOther, String::new()),
        },
        FieldType::Table { columns, open, .. } => match x.table(columns, *open) {
            Ok(t) => {
                let k = t.columns.len();
                let shape = format!("[{} x {}]", group_digits(t.rows), group_digits(k as u64));
                let names = t.columns.iter().take(options.head);
                Described::of("table", Role::TypeOther, shape)
                    .items(names.map(|(n, _)| n.to_string()).collect(), k)
            }
            Err(_) => Described::of("table", Role::TypeOther, String::new()),
        },
        FieldType::BtreeMap { value: vt, .. } | FieldType::IndexMap { value: vt, .. } => {
            let ordered = matches!(ft, FieldType::IndexMap { .. });
            let n = x.map(vt, ordered).unwrap_or(0);
            let word = if ordered { "ordered map" } else { "map" };
            let d = Described::of(name(word), Role::TypeOther, count(n));
            if !is_scalar(vt) {
                return d;
            }
            let mut shown = Vec::new();
            x.each_entry(vt, ordered, |i, e| {
                if i < options.head
                    && let Ok((k, item)) = e
                {
                    let item = scalar_text(vt, item, options.base, words);
                    shown.push(format!("{k}: {item}"));
                }
            });
            d.items(shown, n)
        }
        _ => Described::of(label_in(ft, words), Role::TypeOther, String::new()),
    }
}

/// Whether a type is a scalar, or `option()` of one.
fn is_scalar(ft: &FieldType) -> bool {
    match ft {
        FieldType::Option { inner, .. } => inner.is_scalar(),
        other => other.is_scalar(),
    }
}

/// The role of the name of the base type `ft`, after rtemislive's column
/// types: `type_number` for double, `type_integer` for integer,
/// `type_categorical` for factor, `type_string` for character,
/// `type_boolean` for logical, `type_datetime` for a date, a date-time, or a
/// civil date-time, and
/// `type_other` for every other type.
pub(crate) fn type_role(ft: &FieldType) -> Role {
    match ft {
        FieldType::Option { inner, .. } => type_role(inner),
        FieldType::Double(_) => Role::TypeNumber,
        FieldType::Integer(_) | FieldType::Position => Role::TypeInteger,
        FieldType::Factor { .. } | FieldType::FactorOpen { .. } => Role::TypeCategorical,
        FieldType::Character(_) => Role::TypeString,
        FieldType::Logical => Role::TypeBoolean,
        FieldType::Date
        | FieldType::Posixct { .. }
        | FieldType::PosixctOpen { .. }
        | FieldType::CivilDatetime => Role::TypeDatetime,
        _ => Role::TypeOther,
    }
}

/// The base type's name of a column, as the header of a table's grid writes it
/// in `notation`: [`element_label`], with `date` in r8's notation, the word of
/// r8's types.
pub(crate) fn column_label(ft: &FieldType, words: Words) -> String {
    if words.has_type_text {
        return type_word(ft);
    }
    match (ft, words.notation) {
        (FieldType::Option { inner, .. }, _) => column_label(inner, words),
        (FieldType::Vec { element, .. }, _) => {
            format!("vec<{}>", column_label(element, words))
        }
        (FieldType::Date, Notation::R8) => "date".into(),
        _ => element_label(ft),
    }
}

/// The base type's name of a column as [`column_label`] writes it, and `ordered` for an
/// ordered factor outside the text of r8, whose word for it is `ordinal`.
pub(crate) fn header_label(ft: &FieldType, words: Words) -> String {
    match ft.factor_parts() {
        Some((_, true)) if !words.has_type_text => "ordered".into(),
        _ => column_label(ft, words),
    }
}

/// The name of a type in the summary of a value: [`element_label`], or r8's word.
fn label_in(ft: &FieldType, words: Words) -> String {
    match words.has_type_text {
        true => type_word(ft),
        false => element_label(ft),
    }
}

/// The word of the text of r8 for the type `ft` without its limits
/// ([`crate::ir::type_text`]): `string`, `ordinal`, `Array<date>`. A type without a text
/// has the name of [`element_label`].
fn type_word(ft: &FieldType) -> String {
    match ft {
        FieldType::Option { inner, .. } => type_word(inner),
        FieldType::Character(_) => "string".into(),
        FieldType::Factor { ordered, .. } | FieldType::FactorOpen { ordered, .. } => {
            crate::ir::type_text::factor(*ordered)
        }
        FieldType::Date => "date".into(),
        FieldType::File { .. } => "File".into(),
        FieldType::Directory { .. } => "Directory".into(),
        FieldType::BtreeMap { value, .. } => format!("BTreeMap<string, {}>", type_word(value)),
        FieldType::IndexMap { value, .. } => format!("IndexMap<string, {}>", type_word(value)),
        FieldType::Matrix { element, .. } => format!("Array<{}, 2>", type_word(element)),
        FieldType::Array {
            element,
            dim: Some(dim),
        } => format!("Array<{}, {}>", type_word(element), dim.len()),
        FieldType::Vec { element, .. } => format!("Array<{}>", type_word(element)),
        ft => element_label(ft),
    }
}

/// The name of an element type in a vector's summary.
fn element_label(ft: &FieldType) -> String {
    match ft {
        FieldType::Option { inner, .. } => element_label(inner),
        FieldType::Logical => "logical".into(),
        FieldType::Integer(_) => "integer".into(),
        FieldType::Position => "position".into(),
        FieldType::Double(_) => "double".into(),
        FieldType::Character(_) => "character".into(),
        FieldType::Raw => "raw".into(),
        FieldType::Date => "Date".into(),
        FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => "POSIXct".into(),
        FieldType::CivilDatetime => "civil_datetime".into(),
        FieldType::Factor { .. } | FieldType::FactorOpen { .. } => "factor".into(),
        FieldType::SemiStructured => "semi_structured".into(),
        FieldType::File { .. } => "file".into(),
        FieldType::Directory { .. } => "directory".into(),
        FieldType::Named { name } => name.to_string(),
        FieldType::Dyn { r#trait } => format!("dyn {}", r#trait),
        FieldType::Subtype { of } => format!("dyn {of}"),
        FieldType::Vec { element, .. } => format!("vec<{}>", element_label(element)),
        _ => "value".into(),
    }
}

/// The texts of the first `k` of the `n` items of a sequence of a scalar type; a
/// position from `from`.
fn head<'a, A: Access<'a>>(
    element: &FieldType,
    v: A,
    n: usize,
    k: usize,
    from: u64,
    words: Words,
) -> Vec<String> {
    let k = n.min(k);
    let base = match element {
        FieldType::Option { inner, .. } => inner.as_ref(),
        other => other,
    };
    let mut shown: Vec<String> = Vec::with_capacity(k);
    let na = || words.missing.to_string();
    match base {
        FieldType::Double(_) => v.each_double_in(0, k, |_, r| {
            shown.push(r.ok().flatten().map(number).unwrap_or_else(na));
        }),
        FieldType::Integer(_) => v.each_integer_in(0, k, |_, r| {
            shown.push(r.ok().flatten().map(|i| i.to_string()).unwrap_or_else(na));
        }),
        FieldType::Position => v.each_position_in(0, k, |_, r| {
            shown.push(
                r.ok()
                    .flatten()
                    .map(|p| (p + from as i64).to_string())
                    .unwrap_or_else(na),
            );
        }),
        FieldType::Logical => v.each_logical_in(0, k, |_, r| {
            shown.push(
                r.ok()
                    .flatten()
                    .map(|b| words.logical(b).to_string())
                    .unwrap_or_else(na),
            );
        }),
        FieldType::Character(_) => v.each_character_in(0, k, |_, r| {
            shown.push(r.ok().flatten().map(|s| quote(&s)).unwrap_or_else(na));
        }),
        FieldType::Date => v.each_date_in(0, k, |_, r| {
            shown.push(r.ok().flatten().map(date_text).unwrap_or_else(na));
        }),
        FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
            // A vector of an open zone is written in the zone its host form
            // holds.
            let zone: Option<String> = match base {
                FieldType::Posixct { zone, .. } => zone.as_deref().map(str::to_string),
                _ => v.datetime_zone().and_then(|z| z.name().map(str::to_string)),
            };
            v.each_datetime_in(0, k, |_, r| {
                shown.push(
                    r.ok()
                        .flatten()
                        .map(|m| instant_text(m, zone.as_deref()))
                        .unwrap_or_else(na),
                );
            })
        }
        FieldType::CivilDatetime => v.each_civil_datetime_in(0, k, |_, r| {
            shown.push(
                r.ok()
                    .flatten()
                    .map(crate::civil::display)
                    .unwrap_or_else(na),
            );
        }),
        _ => {}
    }
    shown
}

/// Items separated by spaces, with `...` when they are fewer than `n`.
fn with_ellipsis(mut shown: Vec<String>, n: usize) -> String {
    if shown.len() < n {
        shown.push("...".to_string());
    }
    shown.join(" ")
}

/// The text of a scalar value; a position from `base`.
fn scalar_text<'a, A: Access<'a>>(ft: &FieldType, x: A, base: u64, words: Words) -> String {
    if crate::access::absent_at(x, ft) {
        return words.missing.to_string();
    }
    let ft = match ft {
        FieldType::Option { inner, .. } => inner.as_ref(),
        other => other,
    };
    let text = match ft {
        FieldType::Logical => x.logical().map(|b| words.logical(b).to_string()),
        FieldType::Integer(_) => x.integer().map(|i| i.to_string()),
        FieldType::Position => x.position().map(|p| (p + base as i64).to_string()),
        FieldType::Double(_) => x.double().map(number),
        FieldType::Character(_) => x.character().map(|s| quote(&s)),
        FieldType::Date => x.date().map(date_text),
        FieldType::Posixct { zone, .. } => x.datetime().map(|m| instant_text(m, zone.as_deref())),
        FieldType::PosixctOpen { .. } => {
            let zone = x.datetime_zone();
            x.datetime()
                .map(|m| instant_text(m, zone.as_ref().and_then(|z| z.name())))
        }
        FieldType::CivilDatetime => x.civil_datetime().map(crate::civil::display),
        _ => return "?".to_string(),
    };
    text.unwrap_or_else(|_| "?".to_string())
}

/// A double printed alone: up to 7 significant digits, as R prints it by default, and up to 12
/// where fewer show a short number that is not the value ([`Digits::needed()`]); `NA`, `NaN`,
/// `Inf`, and `-Inf`; and scientific notation for a magnitude below 1e-4 or at or above 1e15.
pub fn number(x: f64) -> String {
    if x.is_nan() {
        // R's NA_real_ is the NaN whose low word is 1954.
        return if x.to_bits() & 0xFFFF_FFFF == 1954 {
            "NA".to_string()
        } else {
            "NaN".to_string()
        };
    }
    if x.is_infinite() {
        return if x > 0.0 { "Inf" } else { "-Inf" }.to_string();
    }
    if x == 0.0 {
        return "0".to_string();
    }
    let magnitude = x.abs();
    if !(1e-4..1e15).contains(&magnitude) {
        let s = format!("{x:.*e}", Digits::of(x).needed(VALUE_DIGITS, true) - 1);
        let (mantissa, exp) = s.split_once('e').unwrap_or((&s, "0"));
        let mantissa = trim_zeros(mantissa);
        let exp: i32 = exp.parse().unwrap_or(0);
        return format!(
            "{mantissa}e{}{:02}",
            if exp < 0 { "-" } else { "+" },
            exp.abs()
        );
    }
    let decimals = decimals_from(x, VALUE_DIGITS);
    trim_zeros(&format!("{x:.decimals$}")).to_string()
}

/// A decimal without trailing zeros after its point.
fn trim_zeros(s: &str) -> &str {
    if s.contains('.') {
        s.trim_end_matches('0').trim_end_matches('.')
    } else {
        s
    }
}

/// A string in double quotes, with `"` and `\` escaped by a backslash and its
/// control characters as [`crate::text::escape_controls`] writes them.
pub(crate) fn quote(s: &str) -> String {
    let mut out = String::with_capacity(s.len() + 2);
    out.push('"');
    for c in s.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            c => out.push(c),
        }
    }
    out.push('"');
    crate::text::escape_controls(&out).into_owned()
}

/// The civil date of a number of days since 1970-01-01, `YYYY-MM-DD`.
fn date_text(days: i64) -> String {
    let (y, m, d) = civil(days);
    format!("{y:04}-{m:02}-{d:02}")
}

/// An instant of `micros` microseconds since 1970-01-01T00:00:00Z in the
/// zone `zone`, with the fraction of a second where it has one: in a stated
/// zone, the clock reading there and its offset at that instant,
/// `2026-01-01 09:00:00 +09:00` (`+00:00` in UTC, and seconds where the
/// offset has them); in an unset zone, the UTC reading and `Z`,
/// `2026-01-01 00:00:00Z`, so that `Z` marks an unstated zone alone. The
/// offset is that of the IANA database bundled in the crate ([`crate::zone`]),
/// the same on every machine; a name that the database lacks is read as
/// unset.
fn instant_text(micros: i64, zone: Option<&str>) -> String {
    let secs = micros.div_euclid(1_000_000);
    let frac = micros.rem_euclid(1_000_000);
    let offset = zone.and_then(|z| {
        let tz = crate::zone::db().get(z).ok()?;
        let at = jiff::Timestamp::from_second(secs).ok()?;
        Some(i64::from(tz.to_offset(at).seconds()))
    });
    let local = secs + offset.unwrap_or(0);
    let (y, m, d) = civil(local.div_euclid(86_400));
    let s = local.rem_euclid(86_400);
    let time = format!("{:02}:{:02}:{:02}", s / 3600, (s / 60) % 60, s % 60);
    let fraction = if frac == 0 {
        String::new()
    } else {
        format!(".{}", format!("{frac:06}").trim_end_matches('0'))
    };
    let suffix = match offset {
        None => "Z".to_string(),
        Some(o) => {
            let sign = if o < 0 { '-' } else { '+' };
            let a = o.abs();
            let seconds = if a % 60 == 0 {
                String::new()
            } else {
                format!(":{:02}", a % 60)
            };
            format!(" {sign}{:02}:{:02}{seconds}", a / 3600, (a / 60) % 60)
        }
    };
    format!("{y:04}-{m:02}-{d:02} {time}{fraction}{suffix}")
}

/// The year, month, and day of a number of days since 1970-01-01, in the
/// proleptic Gregorian calendar (Howard Hinnant's `civil_from_days`).
fn civil(days: i64) -> (i64, u32, u32) {
    let z = days + 719_468;
    let era = z.div_euclid(146_097);
    let doe = z.rem_euclid(146_097);
    let yoe = (doe - doe / 1460 + doe / 36_524 - doe / 146_096) / 365;
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
    let mp = (5 * doy + 2) / 153;
    let d = (doy - (153 * mp + 2) / 5 + 1) as u32;
    let m = if mp < 10 { mp + 3 } else { mp - 9 } as u32;
    let y = yoe + era * 400 + i64::from(m <= 2);
    (y, m, d)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::{R8Syntax, RSyntax};

    fn column(width: usize, floor: usize) -> GridColumn {
        GridColumn {
            name: String::new(),
            ty: String::new(),
            role: Role::Plain,
            qualifier: None,
            missing: 0,
            cells: Vec::new(),
            decimals: None,
            missing_text: "NA",
            right: false,
            width,
            floor,
        }
    }

    /// The short notation of a type's notation is the short notation of the
    /// type, for every kind of type, the levels of a factor counted past
    /// those that the notation lists.
    #[test]
    fn the_short_notation_of_a_notation_is_that_of_its_type() {
        use serde_json::json;
        let types = [
            json!({"kind": "logical"}),
            json!({"kind": "integer", "min": 0, "whole_doubles": true}),
            json!({"kind": "integer", "values": [1, 2, 3, 4, 5, 6, 7]}),
            json!({"kind": "position"}),
            json!({"kind": "double", "exclusive_max": "Infinity"}),
            json!({"kind": "double", "integers": true}),
            json!({"kind": "character", "values": ["a, b", "c"]}),
            json!({"kind": "character", "pattern": "^[a-z]+$"}),
            json!({"kind": "raw"}),
            json!({"kind": "date"}),
            json!({"kind": "posixct"}),
            json!({"kind": "posixct", "zone": "Asia/Tokyo", "round_to_microsecond": true}),
            json!({"kind": "posixct", "round_to_microsecond": true}),
            json!({"kind": "posixct_open"}),
            json!({"kind": "civil_datetime"}),
            json!({"kind": "factor", "levels": ["lo", "hi"], "ordered": true}),
            json!({"kind": "factor", "levels": ["a\", \"b", "c\\"], "missing": true}),
            json!({"kind": "factor", "levels": ["or NA", "a`b", "x, y", "x}", "and 2 more}"], "missing": true}),
            json!({"kind": "factor", "levels": ["\"} or NA", ", and 9 more}", " or missing", "(", "é\n", "z"]}),
            json!({"kind": "factor", "levels": ["a", "b", "c", "d", "e", "f", "g"]}),
            json!({"kind": "factor", "levels": ["only"]}),
            json!({"kind": "factor_open", "ordered": true}),
            json!({"kind": "semi_structured"}),
            json!({"kind": "vec", "element": {"kind": "option", "inner": {"kind": "double"}}, "min_length": 2}),
            json!({"kind": "vec", "element": {"kind": "posixct", "zone": "UTC"}}),
            json!({"kind": "matrix", "element": {"kind": "double"}, "nrow": 2, "ncol": 3}),
            json!({"kind": "array", "element": {"kind": "integer"}, "dim": [2, 3, 4]}),
            json!({"kind": "named", "name": "pkg::Visit"}),
            json!({"kind": "option", "inner": {"kind": "date"}}),
            json!({"kind": "option", "inner": {"kind": "double"}}),
            json!({"kind": "option", "inner": {"kind": "posixct", "round_to_microsecond": true}}),
            json!({"kind": "option", "inner": {"kind": "posixct", "zone": "UTC", "round_to_microsecond": true}}),
            json!({"kind": "option", "inner": {"kind": "factor", "levels": ["x"]}}),
        ];
        for ir in types {
            let t: FieldType = serde_json::from_value(ir.clone()).unwrap();
            let notation = crate::ir::notation::notation(&t, &crate::problem::RSyntax);
            assert_eq!(
                short_notation(&notation, &crate::problem::RSyntax),
                short_type(&t, None, &RSyntax),
                "{ir}"
            );
            let notation = crate::ir::notation::notation(&t, &crate::problem::Neutral);
            assert_eq!(
                short_notation(&notation, &crate::problem::Neutral),
                short_type(&t, None, &RSyntax),
                "{ir}"
            );
            let notation = crate::ir::notation::notation(&t, &R8Syntax);
            assert_eq!(
                short_notation(&notation, &R8Syntax),
                short_type(&t, None, &R8Syntax),
                "{ir}"
            );
            let withheld = crate::ir::notation::column_notation(&t, true, &R8Syntax);
            assert_eq!(
                short_notation(&withheld, &R8Syntax),
                short_type(&t, None, &R8Syntax),
                "{ir}"
            );
            // The number of the levels where the notation withholds them.
            let withheld = crate::ir::notation::column_notation(&t, true, &crate::problem::RSyntax);
            assert_eq!(
                short_notation(&withheld, &crate::problem::RSyntax),
                short_type(&t, None, &RSyntax),
                "{ir}"
            );
            let notation = crate::ir::notation::notation(&t, &crate::problem::RSyntax);
            if crate::ir::is_column_type(&t) {
                assert_eq!(withheld_notation(&notation), withheld, "{ir}");
            }
        }
        assert_eq!(
            short_notation(
                "factor {\"a\", \"b\", \"c\", \"d\", \"e\", and 2 more}",
                &crate::problem::RSyntax
            ),
            "factor (7 levels)"
        );
        assert_eq!(
            short_notation("date-time in UTC", &crate::problem::RSyntax),
            "POSIXct (UTC)"
        );
        // A text that is no notation is kept.
        assert_eq!(
            short_notation("a column", &crate::problem::RSyntax),
            "a column"
        );
    }

    #[test]
    fn a_narrowed_grid_cuts_the_widest_texts_first() {
        // A column that is not cut, and two of text with a floor of 8.
        let cs = [column(10, 10), column(30, 8), column(20, 8)];
        assert_eq!(narrow_widths(&cs, 100, 3), vec![10, 30, 20]);
        assert_eq!(narrow_widths(&cs, 69, 3), vec![10, 30, 20]);
        // The widest gives way to the next widest.
        assert_eq!(narrow_widths(&cs, 60, 3), vec![10, 21, 20]);
        // Both give way; a tie cuts the rightmost.
        assert_eq!(narrow_widths(&cs, 40, 3), vec![10, 11, 10]);
        // No column goes below its floor.
        assert_eq!(narrow_widths(&cs, 35, 3), vec![10, 8, 8]);
    }

    #[test]
    fn a_cut_keeps_whole_characters() {
        assert_eq!(cut("abcdef", 6, true), "abcdef");
        assert_eq!(cut("abcdefgh", 6, true), "abcde\u{2026}");
        assert_eq!(cut("abcdefgh", 6, false), "abc...");
        // A wide character takes two columns.
        assert_eq!(cut("日本語のテキスト", 7, true), "日本語\u{2026}");
        // A combining mark stays with its letter.
        assert_eq!(
            cut("e\u{301}e\u{301}e\u{301}e\u{301}", 3, true),
            "e\u{301}e\u{301}\u{2026}"
        );
        assert_eq!(escaped_line("a\nb\tc"), "a\\nb\\tc");
    }

    #[test]
    fn a_qualifier_holds_a_unit_a_zone_or_a_count_of_levels() {
        let ty = |j: serde_json::Value| -> FieldType { serde_json::from_value(j).expect("a type") };
        let double = ty(serde_json::json!({"kind": "double"}));
        assert_eq!(qualifier(Some("kg"), &double).as_deref(), Some("kg"));
        assert_eq!(qualifier(None, &double), None);
        let tokyo = ty(serde_json::json!({"kind": "posixct", "zone": "Asia/Tokyo"}));
        assert_eq!(qualifier(None, &tokyo).as_deref(), Some("Asia/Tokyo"));
        let unset = ty(serde_json::json!({"kind": "posixct"}));
        assert_eq!(qualifier(None, &unset).as_deref(), Some("zone unset"));
        let open = ty(serde_json::json!({"kind": "posixct_open"}));
        assert_eq!(qualifier(Some("s"), &open).as_deref(), Some("s, any zone"));
        let f = ty(serde_json::json!({"kind": "factor", "levels": ["b", "a", "c"]}));
        assert_eq!(qualifier(None, &f).as_deref(), Some("3 levels"));
        let one = ty(serde_json::json!({"kind": "factor", "levels": ["a"]}));
        assert_eq!(qualifier(None, &one).as_deref(), Some("1 level"));
        let any = ty(serde_json::json!({"kind": "factor_open"}));
        assert_eq!(qualifier(None, &any).as_deref(), Some("open"));
    }

    #[test]
    fn a_tables_rules_print_below_it() {
        let rule = |j: serde_json::Value| -> crate::ir::RuleDef {
            serde_json::from_value(j).expect("a rule")
        };
        let rules = vec![
            rule(
                serde_json::json!({"id": "PRESSURES", "invariant": {"<": [{"val": ["dbp"]}, {"val": ["sbp"]}]}}),
            ),
            rule(
                serde_json::json!({"invariant": {">": [{"val": ["sbp"]}, 0]}, "when": {"val": ["seen"]}}),
            ),
            rule(serde_json::json!({"invariant": {">": [{"val": ["dbp"]}, 0]}})),
            rule(serde_json::json!({"invariant": {">": [{"val": ["hr"]}, 0]}})),
        ];
        let text = |rules: &[crate::ir::RuleDef], options: &LayoutOptions| -> Vec<String> {
            let mut lines = Vec::new();
            rule_lines(&mut lines, rules, options, SHOWN_RULES);
            lines
                .iter()
                .map(|l| l.spans.iter().map(|s| s.text.as_str()).collect())
                .collect()
        };
        let options = LayoutOptions::default();
        assert_eq!(
            text(&rules, &options),
            vec![
                "rule PRESSURES: dbp < sbp",
                "rule: sbp > 0.0, when seen",
                "rule: dbp > 0.0",
                "\u{2026} 1 more rule",
            ]
        );
        let narrow = LayoutOptions {
            width: 16,
            unicode: false,
            ..LayoutOptions::default()
        };
        assert_eq!(text(&rules[..1], &narrow), vec!["rule PRESSURE..."]);
        assert!(text(&[], &options).is_empty());
        // The structure of a table shows every rule.
        let mut lines = Vec::new();
        rule_lines(&mut lines, &rules, &options, usize::MAX);
        assert_eq!(lines.len(), 4);
    }

    #[test]
    fn a_short_type_names_the_base_type_its_unit_and_its_zone_or_levels() {
        let ty = |j: serde_json::Value| -> FieldType { serde_json::from_value(j).expect("a type") };
        let dose = ty(serde_json::json!({"kind": "option", "inner": {"kind": "double", "min": 0}}));
        assert_eq!(short_type(&dose, Some("mg"), &RSyntax), "double (mg)");
        let when = ty(serde_json::json!({"kind": "posixct", "zone": "UTC"}));
        assert_eq!(short_type(&when, None, &RSyntax), "POSIXct (UTC)");
        let arm = ty(serde_json::json!({"kind": "factor", "levels": ["a", "b"]}));
        assert_eq!(short_type(&arm, None, &RSyntax), "factor (2 levels)");
        let any = ty(serde_json::json!({"kind": "factor_open"}));
        assert_eq!(short_type(&any, Some("u"), &RSyntax), "factor (u, open)");
        let text = ty(serde_json::json!({"kind": "character", "values": ["x", "y"]}));
        assert_eq!(short_type(&text, None, &RSyntax), "character");
        let date = ty(serde_json::json!({"kind": "option", "inner": {"kind": "date"}}));
        assert_eq!(short_type(&date, None, &RSyntax), "Date");
        assert_eq!(short_type(&date, None, &R8Syntax), "date");
        let dates = ty(serde_json::json!({"kind": "vec", "element": {"kind": "date"}}));
        assert_eq!(short_type(&dates, None, &RSyntax), "vec<Date>");
        assert_eq!(short_type(&dates, None, &R8Syntax), "Array<date>");
    }

    #[test]
    fn numbers_print_as_r_prints_them() {
        assert_eq!(number(1.0), "1");
        assert_eq!(number(0.1), "0.1");
        assert_eq!(number(1.0 / 3.0), "0.3333333");
        assert_eq!(number(123456.789), "123456.8");
        assert_eq!(number(-2.5), "-2.5");
        assert_eq!(number(1e-5), "1e-05");
        assert_eq!(number(1.5e20), "1.5e+20");
        assert_eq!(number(f64::INFINITY), "Inf");
        assert_eq!(number(f64::from_bits(0x7FF0_0000_0000_07A2)), "NA");
        assert_eq!(number(f64::NAN), "NaN");
    }

    /// A number that a short text would hide takes more digits, and the noise of a calculation
    /// none.
    #[test]
    fn a_column_shows_where_a_short_number_is_not_its_value() {
        let sum = [0.1, 0.2].iter().sum();
        for (x, expected) in [
            (vec![45.997, 46.0004, 52.75], "45.9970 46.0004 52.7500"),
            (vec![45.9, 46.0, 52.3], "45.9 46.0 52.3"),
            (vec![45.9958932, 46.0013689], "45.996 46.001"),
            (vec![48.78988, 51.097], "48.790 51.097"),
            (vec![48.78988, 51.123], "48.79 51.12"),
            (vec![0.0499996, 0.05], "0.0499996 0.0500000"),
            (vec![sum, 0.3], "0.3 0.3"),
            (vec![1e12 + 0.1], "1000000000000"),
            (vec![1234.56, 2345.67, 3456.5], "1234.6 2345.7 3456.5"),
            (vec![1234.5, 1000000.25], "1234.5 1000000.2"),
            (vec![1e-9], "1e-09"),
            (vec![1.0, 400.0], "1 400"),
            (vec![-0.0, 1.5], "-0.0 1.5"),
        ] {
            let x: Vec<_> = x.into_iter().map(Some).collect();
            let (text, _) = doubles_text(&x, None);
            let text: Vec<_> = text.into_iter().flatten().collect();
            assert_eq!(text.join(" "), expected, "{x:?}");
        }
    }

    #[test]
    fn a_value_alone_shows_where_a_short_number_is_not_it() {
        for (x, expected) in [
            (48.78988, "48.78988"),
            (0.1 + 0.2, "0.3"),
            (45.99999996, "45.99999996"),
            (0.049999999, "0.049999999"),
            (123456789.123, "123456789.1"),
            (4.9999999996e-7, "4.9999999996e-07"),
            (1.0 / 3e8, "3.333333e-09"),
        ] {
            assert_eq!(number(x), expected);
        }
    }

    /// A printed number and its value lie on the same side of each limit of at most three
    /// digits.
    #[test]
    fn a_printed_cell_and_its_value_lie_on_one_side_of_a_short_limit() {
        for limit in [0.05, 0.3, 1.0, 1.25, 46.0, 98.6, 120.0, 999.0] {
            for e in 3..11 {
                for sign in [-1.0, 1.0] {
                    let x: f64 = limit * (1.0 + sign * 4.0 * 10f64.powi(-e));
                    let (text, _) = doubles_text(&[Some(x)], None);
                    let printed: f64 = text[0]
                        .as_deref()
                        .expect("a cell")
                        .parse()
                        .expect("a number");
                    assert_eq!(printed < limit, x < limit, "{x}: {printed}");
                    assert_ne!(printed, limit, "{x}");
                }
            }
        }
    }

    /// The types `demo::Kernel`, `demo::Fit`, `demo::Path`, `demo::Node`, and
    /// `demo::Visits`, and a value of `demo::Fit`.
    fn fit() -> (crate::rules::DocumentSet, serde_json::Value) {
        use crate::ir::IrDocument;
        use crate::rules::DocumentSet;
        let doc = IrDocument::from_json(
            r#"{"$ir": 1, "namespace": "demo", "types": [
              {"kind": "enum", "name": "Kernel", "description": "", "tag": "type", "version": 1,
               "variants": [{"name": "Linear", "description": "", "kind": "unit"},
                            {"name": "Rbf", "description": "", "kind": "struct",
                             "fields": [{"name": "gamma", "type": {"kind": "double"}, "description": ""}]}]},
              {"kind": "struct", "name": "Fit", "description": "", "version": 1, "fields": [
                {"name": "name", "type": {"kind": "character"}, "description": ""},
                {"name": "coef", "type": {"kind": "vec", "element": {"kind": "double"}}, "description": ""},
                {"name": "k", "type": {"kind": "option", "inner": {"kind": "integer"}}, "description": ""},
                {"name": "token", "type": {"kind": "character"}, "description": "", "sensitive": true},
                {"name": "kernel", "type": {"kind": "named", "name": "demo::Kernel"}, "description": ""},
                {"name": "note", "type": {"kind": "character"}, "description": ""}]},
              {"kind": "struct", "name": "Path", "description": "", "version": 1, "fields": [
                {"name": "stops", "type": {"kind": "vec", "element": {"kind": "named", "name": "demo::Kernel"}}, "description": ""}]},
              {"kind": "struct", "name": "Node", "description": "", "version": 1, "fields": [
                {"name": "label", "type": {"kind": "character"}, "description": ""},
                {"name": "child", "type": {"kind": "option", "inner": {"kind": "named", "name": "demo::Node"}}, "description": ""}]},
              {"kind": "table", "name": "Visits", "description": "", "version": 1, "columns": [
                {"name": "id", "type": {"kind": "integer"}, "description": ""},
                {"name": "sbp", "type": {"kind": "double"}, "description": ""}]}]}"#, &crate::rules::NoLookup
        )
        .expect("the document reads");
        let set = DocumentSet::from(vec![doc]);
        let v: serde_json::Value = serde_json::from_str(
            r#"{"name": "a", "coef": [0.1, 0.25, 1, 2, 3, 4, 5, 6, 7, 8],
                "token": "s3cret",
                "kernel": {"type": "Rbf", "gamma": 0.5}, "note": "b"}"#,
        )
        .expect("the value reads");
        (set, v)
    }

    #[test]
    fn a_value_lays_out_with_its_header_fields_and_heads() {
        use crate::access::Json;
        let (set, v) = fit();
        let q = QualifiedName::parse("demo::Fit").expect("a name");
        let t = layout(
            Json::new(&v),
            &q,
            &set,
            &LayoutOptions {
                summary: Some("1.00 KiB".into()),
                ..LayoutOptions::default()
            },
        );
        assert_eq!(
            crate::text::encode_plain(&t),
            "<demo::Fit> 1.00 KiB\n  name: \"a\"\n  coef: double[10] 0.1 0.25 1 2 3 4 5 6 ...\n  k: missing\n  token: <sensitive>\n  kernel: <demo::Kernel@Rbf>\n    gamma: 0.5\n  note: \"b\""
        );
        assert_eq!(t.lines[0].spans[1], Span::new("demo::", Role::Muted));
        assert_eq!(t.lines[5].spans[5], Span::new("@", Role::Bracket));
        assert_eq!(t.lines[2].spans[2], Span::new("double", Role::TypeNumber));
        assert_eq!(t.lines[2].spans[3], Span::new("[10]", Role::Summary));
        let depths: Vec<usize> = t.lines.iter().map(|l| l.depth).collect();
        assert_eq!(depths, [0, 1, 1, 1, 1, 1, 2, 1]);
        let mut calls = Vec::new();
        let shown = layout_with(
            Json::new(&v),
            &q,
            &set,
            &LayoutOptions::default(),
            &mut |_, name, _| {
                calls.push(name.to_string());
                Some(Text {
                    lines: vec![
                        vec![Span::new("RBF kernel", Role::UserText)].into(),
                        Line::new(1, vec![Span::new("gamma = 0.5", Role::UserText)]),
                    ],
                })
            },
        );
        assert_eq!(calls, ["demo::Kernel"]);
        assert_eq!(
            crate::text::encode_plain(&shown),
            "<demo::Fit>\n  name: \"a\"\n  coef: double[10] 0.1 0.25 1 2 3 4 5 6 ...\n  k: missing\n  token: <sensitive>\n  kernel: RBF kernel\n      gamma = 0.5\n  note: \"b\""
        );
    }

    #[test]
    fn a_value_writes_one_line_of_its_header_and_first_fields() {
        use crate::access::Json;
        let (set, v) = fit();
        let q = QualifiedName::parse("demo::Fit").expect("a name");
        let line = |options: &LayoutOptions| layout_line(Json::new(&v), &q, &set, options).plain();
        let wide = LayoutOptions {
            width: 200,
            ..LayoutOptions::default()
        };
        assert_eq!(
            line(&wide),
            "<demo::Fit> name = \"a\", coef = double[10] 0.1 0.25 1 2 3 ..., k = missing, token = <sensitive>, kernel = <demo::Kernel@Rbf> (gamma = 0.5), and 1 more"
        );
        // A width removes whole fields from the right into the count.
        assert_eq!(
            line(&LayoutOptions::default()),
            "<demo::Fit> name = \"a\", coef = double[10] 0.1 0.25 1 2 3 ..., and 4 more"
        );
        assert_eq!(
            line(&LayoutOptions {
                width: 10,
                ..LayoutOptions::default()
            }),
            "<demo::Fit> 6 fields"
        );
        // Without `header_brackets`, the header alone loses its brackets.
        let bare = LayoutOptions {
            header_brackets: false,
            ..wide.clone()
        };
        assert!(line(&bare).starts_with("demo::Fit name = \"a\", coef = double[10]"));
        assert!(line(&bare).ends_with("kernel = <demo::Kernel@Rbf> (gamma = 0.5), and 1 more"));
        let narrow = LayoutOptions { width: 10, ..bare };
        assert_eq!(line(&narrow), "demo::Fit 6 fields");
        // At `max_depth`, a nested value shows its header alone.
        let shallow = LayoutOptions {
            max_depth: 1,
            ..wide.clone()
        };
        assert!(line(&shallow).contains("kernel = <demo::Kernel@Rbf>, and 1 more"));
        let spans = layout_line(Json::new(&v), &q, &set, &wide).spans;
        assert_eq!(spans.last(), Some(&Span::new(", and 1 more", Role::Muted)));
        // A host's text of a nested value takes its place.
        let mut calls = Vec::new();
        let shown = layout_line_with(Json::new(&v), &q, &set, &wide, &mut |_, name, form| {
            calls.push((name.to_string(), form));
            Some(Text {
                lines: vec![vec![Span::new("RBF kernel", Role::UserText)].into()],
            })
        });
        assert_eq!(calls, [("demo::Kernel".to_string(), TextForm::Line)]);
        assert!(shown.plain().contains("kernel = RBF kernel, and 1 more"));
        // A unit variant has no fields.
        let unit: serde_json::Value =
            serde_json::from_str(r#"{"type": "Linear"}"#).expect("a value");
        let kernel = QualifiedName::parse("demo::Kernel").expect("a name");
        assert_eq!(
            layout_line(Json::new(&unit), &kernel, &set, &wide).plain(),
            "<demo::Kernel@Linear>"
        );
        // A table shows its header and its shape.
        let table: serde_json::Value =
            serde_json::from_str(r#"{"$length": 3, "id": [1, 2, 3], "sbp": [120, 130, 125]}"#)
                .expect("a value");
        let visits = QualifiedName::parse("demo::Visits").expect("a name");
        assert_eq!(
            layout_line(Json::new(&table), &visits, &set, &wide).plain(),
            "<demo::Visits> 3 rows × 2 columns"
        );
    }

    #[test]
    fn an_impls_line_is_one_string_without_a_line_break() {
        use crate::diagnostic::{Object, Received, Refusal};
        let received = || Received::of(Object::Other);
        assert_eq!(
            line_result("demo::Point", Some("x = 1".into()), received).ok(),
            Some("x = 1".to_string())
        );
        for text in [Some("x = 1\ny = 2".to_string()), Some("a\rb".into()), None] {
            let refused = line_result("demo::Point", text, received).unwrap_err();
            assert_eq!(refused.code(), "format_line_result");
        }
    }

    #[test]
    fn values_inside_a_layout_show_their_one_line_text() {
        use crate::access::Json;
        let (set, _) = fit();
        let plain = |v: &serde_json::Value, ty: &str, options: &LayoutOptions| {
            let q = QualifiedName::parse(ty).expect("a name");
            crate::text::encode_plain(&layout(Json::new(v), &q, &set, options))
        };
        // Each element of a vector of values, on a line of its own.
        let path: serde_json::Value = serde_json::from_str(
            r#"{"stops": [{"type": "Linear"}, {"type": "Rbf", "gamma": 2}, {"type": "Linear"}]}"#,
        )
        .expect("a value");
        assert_eq!(
            plain(&path, "demo::Path", &LayoutOptions::default()),
            "<demo::Path>\n  stops: demo::Kernel[3]\n    [0] <demo::Kernel@Linear>\n    [1] <demo::Kernel@Rbf> gamma = 2\n    [2] <demo::Kernel@Linear>"
        );
        assert_eq!(
            plain(
                &path,
                "demo::Path",
                &LayoutOptions {
                    head: 1,
                    base: 1,
                    ..LayoutOptions::default()
                }
            ),
            "<demo::Path>\n  stops: demo::Kernel[3]\n    [1] <demo::Kernel@Linear>\n    ... 2 more"
        );
        // A nested value whose fields would pass `max_depth`.
        let chain: serde_json::Value = serde_json::from_str(
            r#"{"label": "a", "child": {"label": "b", "child": {"label": "c",
                "child": {"label": "d", "child": {"label": "e"}}}}}"#,
        )
        .expect("a value");
        let head = "<demo::Node>\n  label: \"a\"\n  child: <demo::Node>\n    label: \"b\"\n    child: <demo::Node>\n      label: \"c\"\n      child: ";
        assert_eq!(
            plain(&chain, "demo::Node", &LayoutOptions::default()),
            format!("{head}<demo::Node> label = \"d\", and 1 more")
        );
        let wide = LayoutOptions {
            width: 120,
            ..LayoutOptions::default()
        };
        assert_eq!(
            plain(&chain, "demo::Node", &wide),
            format!(
                "{head}<demo::Node> label = \"d\", child = <demo::Node> (label = \"e\", child = null)"
            )
        );
        // An absent value has the word of the host's text, in a print and in a
        // structure.
        let node: serde_json::Value = serde_json::json!({"label": "a"});
        let r8 = LayoutOptions::default().syntax(&crate::problem::R8Syntax);
        assert_eq!(
            plain(&node, "demo::Node", &r8),
            "<demo::Node>\n  label: \"a\"\n  child: nothing"
        );
        assert_eq!(
            plain(&node, "demo::Node", &r8.inspect(true)),
            "<demo::Node>\n  label  string      \"a\"\n  child  demo::Node  nothing"
        );
        // A host's one-line text of an element and of a value at the bound.
        let mut forms = Vec::new();
        let mut host = |_: Json<'_>, name: &QualifiedName, form: TextForm| {
            forms.push(form);
            (form == TextForm::Line).then(|| Text {
                lines: vec![vec![Span::new(format!("{name} by its impl"), Role::UserText)].into()],
            })
        };
        let q = QualifiedName::parse("demo::Path").expect("a name");
        let t = layout_with(
            Json::new(&path),
            &q,
            &set,
            &LayoutOptions::default(),
            &mut host,
        );
        assert!(crate::text::encode_plain(&t).contains("    [1] demo::Kernel by its impl"));
        assert_eq!(forms, [TextForm::Line; 3]);
    }

    /// A record over a JSON array of entries, each `[name, value]`, with
    /// `null` names as positions.
    struct JsonRecord<'a>(&'a [serde_json::Value]);

    impl<'a> Record<'a, crate::access::Json<'a>> for JsonRecord<'a> {
        fn len(&self) -> usize {
            self.0.len()
        }

        fn entry(&self, index: usize) -> Entry<'a, crate::access::Json<'a>> {
            use crate::ir::DoubleType;
            let pair = self.0[index].as_array().expect("an entry is [name, value]");
            let name = match pair[0].as_str() {
                Some(n) => EntryName {
                    text: n.to_string(),
                    positional: false,
                },
                None => EntryName {
                    text: format!("[[{}]]", index + 1),
                    positional: true,
                },
            };
            match &pair[1] {
                serde_json::Value::Array(items) if items.iter().all(|i| i.is_array()) => {
                    Entry::Record {
                        name,
                        label: "list".into(),
                        shape: format!("[{}]", items.len()),
                        record: Box::new(JsonRecord(items)),
                    }
                }
                serde_json::Value::Array(_) => Entry::Field {
                    name,
                    ty: FieldType::Vec {
                        element: Box::new(FieldType::Double(DoubleType::default())),
                        min_length: None,
                        max_length: None,
                        unique: false,
                    },
                    value: crate::access::Json::new(&pair[1]),
                },
                _ => Entry::Field {
                    name,
                    ty: FieldType::Double(DoubleType::default()),
                    value: crate::access::Json::new(&pair[1]),
                },
            }
        }
    }

    #[test]
    fn a_record_lays_out_its_entries_within_its_limits() {
        let no_types = crate::rules::DocumentSet::default();
        let v: serde_json::Value = serde_json::from_str(
            r#"[["n_trees", 500], ["auc", [0.81, 0.84, 0.79]],
                [null, [["a", 1], ["b", [["c", [["d", 4]]]]]]],
                ["x", 1], ["y", 2], ["z", 3]]"#,
        )
        .expect("the entries read");
        let entries = v.as_array().expect("an array");
        let lines = |max_entries: usize, max_lines: usize| {
            let options = LayoutOptions {
                max_entries,
                max_lines,
                ..LayoutOptions::default().syntax(&crate::problem::RSyntax)
            };
            let record = JsonRecord(entries);
            layout_record(
                "list",
                "6 elements",
                &record,
                &no_types,
                &options,
                &mut |_, _, _| None,
            )
        };
        let t = lines(1, 128);
        assert_eq!(
            crate::text::encode_plain(&t),
            "<list> 6 elements\n  n_trees  double     500\n  auc      double[3]  0.81 0.84 0.79\n  [[3]]    list[2]\n    a  double  1\n    1 more element\n  x        double     1\n  y        double     2\n  z        double     3"
        );
        assert_eq!(t.lines[0].spans[1], Span::new("list", Role::TypeOther));
        assert_eq!(t.lines[3].spans[0], Span::new("[[3]]", Role::Muted));
        // The lines of a nested level are of the lines of the whole.
        assert_eq!(
            crate::text::encode_plain(&lines(32, 5)),
            "<list> 6 elements\n  n_trees  double     500\n  auc      double[3]  0.81 0.84 0.79\n  [[3]]    list[2]\n    a  double  1\n    b  list[1]\n      1 more element\n  3 more elements"
        );
    }

    /// The structure of a table of the host reads the columns that it shows alone.
    #[test]
    fn a_wide_structure_reads_the_columns_that_it_shows() {
        struct Wide(std::cell::Cell<usize>, serde_json::Value);
        impl<'a> Record<'a, crate::access::Json<'a>> for &'a Wide {
            fn len(&self) -> usize {
                5_000
            }
            fn is_columns(&self) -> bool {
                true
            }
            fn entry(&self, index: usize) -> Entry<'a, crate::access::Json<'a>> {
                self.0.set(self.0.get() + 1);
                let ty = r#"{"kind": "vec", "element": {"kind": "double"}}"#;
                Entry::Field {
                    name: EntryName {
                        text: format!("V{}", index + 1),
                        positional: false,
                    },
                    ty: serde_json::from_str(ty).expect("a type"),
                    value: crate::access::Json::new(&self.1),
                }
            }
        }
        let wide = Wide(Default::default(), serde_json::json!([1.5, 2]));
        let t = layout_record(
            "data.frame",
            "2 rows",
            &&wide,
            &crate::rules::DocumentSet::default(),
            &LayoutOptions::default(),
            &mut |_, _, _| None,
        );
        assert_eq!(wide.0.get(), 128);
        let lines: Vec<String> = t.lines.iter().map(Line::plain).collect();
        assert_eq!(lines.len(), 130);
        assert_eq!(lines[1], "  V1    double  1.5 2");
        assert_eq!(lines[129], "  4,872 more columns");
    }

    #[test]
    fn a_structure_states_the_type_of_each_part() {
        use crate::access::Json;
        let fit = fit();
        let options = LayoutOptions::default()
            .syntax(&crate::problem::RSyntax)
            .inspect(true);
        fn plain<'a>(
            (set, v): &'a (crate::rules::DocumentSet, serde_json::Value),
            options: &LayoutOptions,
            display: &mut DisplayText<'_, Json<'a>>,
        ) -> String {
            let q = QualifiedName::parse("demo::Fit").expect("a name");
            let t = layout_with(Json::new(v), &q, set, options, display);
            crate::text::encode_plain(&t)
        }
        assert_eq!(
            plain(&fit, &options, &mut |_, _, _| None),
            "<demo::Fit>\n  name    character   \"a\"\n  coef    double[10]  0.1 0.25 1 2 3 4 5 6 ...\n  k       integer     NA\n  token   character   <sensitive>\n  kernel  demo::Kernel@Rbf\n    gamma  double  0.5\n  note    character   \"b\""
        );
        // The types alone, without the values and what stands in their place.
        assert_eq!(
            plain(&fit, &options.clone().head(0), &mut |_, _, _| None),
            "<demo::Fit>\n  name    character\n  coef    double[10]\n  k       integer\n  token   character\n  kernel  demo::Kernel@Rbf\n    gamma  double\n  note    character"
        );
        // A line ends between two values, and the text of an impl follows its type.
        let mut rbf = |_: Json<'_>, _: &QualifiedName, form: TextForm| {
            (form == TextForm::Lines).then(|| Text {
                lines: vec![vec![Span::new("RBF kernel of one", Role::UserText)].into()],
            })
        };
        assert_eq!(
            plain(&fit, &options.width(40), &mut rbf),
            "<demo::Fit>\n  name    character         \"a\"\n  coef    double[10]        0.1 0.25 ...\n  k       integer           NA\n  token   character         <sensitive>\n  kernel  demo::Kernel@Rbf  RBF kerne...\n  note    character         \"b\""
        );
    }

    #[test]
    fn dates_and_strings() {
        assert_eq!(date_text(0), "1970-01-01");
        assert_eq!(date_text(19_723), "2024-01-01");
        assert_eq!(date_text(-1), "1969-12-31");
        assert_eq!(instant_text(1_500_000, None), "1970-01-01 00:00:01.5Z");
        assert_eq!(
            instant_text(1_500_000, Some("UTC")),
            "1970-01-01 00:00:01.5 +00:00"
        );
        // 2026-01-01T00:00:00Z in Tokyo, and either side of the change to
        // summer time in Paris, 2026-03-29T01:00:00Z.
        assert_eq!(
            instant_text(1_767_225_600_000_000, Some("Asia/Tokyo")),
            "2026-01-01 09:00:00 +09:00"
        );
        assert_eq!(
            instant_text(1_774_745_999_000_000, Some("Europe/Paris")),
            "2026-03-29 01:59:59 +01:00"
        );
        assert_eq!(
            instant_text(1_774_746_000_000_000, Some("Europe/Paris")),
            "2026-03-29 03:00:00 +02:00"
        );
        // An offset with seconds: local mean time in Tokyo before 1888.
        assert_eq!(
            instant_text(-3_000_000_000_000_000, Some("Asia/Tokyo")),
            "1874-12-08 03:58:59 +09:18:59"
        );
        assert_eq!(
            instant_text(-1, Some("America/New_York")),
            "1969-12-31 18:59:59.999999 -05:00"
        );
        assert_eq!(quote("a\"b\n"), "\"a\\\"b\\n\"");
    }
}
