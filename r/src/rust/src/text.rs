//! Text output for R: the default layout of an R8 value, the encoders, the
//! theme, and the resolution of the output type, through the core's `text`
//! and `layout` modules.
//!
//! R holds text as an `r8_text` object: a character vector of plain lines,
//! indentation included, with the spans of each role other than `plain` as
//! one-based character positions (`line`, `start`, `end`, `role`) and each
//! line's depth. The core holds a line as its depth and spans, without the
//! indentation. [`text_to_r`] and [`text_from_r`] convert between the two,
//! from characters at the R side to UTF-8 strings at the Rust side.
//! spec: R8/class-system#text-output

use std::collections::HashSet;

use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use extendr_ffi::{R_xlen_t, SEXPTYPE, VECTOR_ELT};
use rtemis_r8::ir::build::host_class;
use rtemis_r8::ir::{CharacterType, ClassSystem, DoubleType, FieldType, IntegerType};
use rtemis_r8::layout::{
    Entry, EntryName, LayoutOptions, Record, TextForm, layout_line, layout_line_with,
    layout_record, layout_with,
};
use rtemis_r8::message::group_digits;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::text::{
    ALL_ROLES, Color, ColorDepth, HtmlStyle, Line, OutputType, Role, Span, Style, Text, Theme, css,
    encode_ansi, encode_html, encode_markdown, encode_plain,
};

use crate::rview::{
    RView, attr, inherits, is_null, nil, sexptype, string_elt, strings, sym_class, sym_dim,
    sym_names, table_rows, with_attribute_check_off, with_attribute_check_on, xlen,
};

fn fail(message: impl Into<String>) -> Error {
    Error::Other(message.into())
}

/// The R lists of an `r8_text`: `lines`, `line`, `start`, `end`, `role`,
/// and `depth`.
pub(crate) fn text_to_r(t: &Text) -> List {
    let mut lines = Vec::with_capacity(t.lines.len());
    let mut depth = Vec::with_capacity(t.lines.len());
    let (mut line, mut start, mut end, mut role) = (vec![], vec![], vec![], vec![]);
    for (i, l) in t.lines.iter().enumerate() {
        let mut text = l.indent();
        let mut pos = 2 * l.depth;
        for s in &l.spans {
            let p = s.plain();
            let n = p.chars().count();
            if s.role != Role::Plain && n > 0 {
                line.push((i + 1) as i32);
                start.push((pos + 1) as i32);
                end.push((pos + n) as i32);
                role.push(s.role.name());
            }
            pos += n;
            text.push_str(&p);
        }
        lines.push(text);
        depth.push(l.depth as i32);
    }
    list!(
        lines = lines,
        line = line,
        start = start,
        end = end,
        role = role,
        depth = depth
    )
}

/// The elements of an integer vector; an empty vector is read without its
/// data pointer, which R sets to 1 for a vector of length zero and
/// extendr's slices would read as unaligned.
fn int_vec(v: &Robj) -> Option<Vec<i32>> {
    match v.rtype() {
        Rtype::Integers if v.len() == 0 => Some(Vec::new()),
        Rtype::Integers => v.as_integer_vector(),
        _ => None,
    }
}

/// The elements of a character vector, read as [`int_vec`] reads integers.
pub(crate) fn str_vec(v: &Robj) -> Option<Vec<String>> {
    match v.rtype() {
        Rtype::Strings if v.len() == 0 => Some(Vec::new()),
        // Text to show: a string that is no text shows replacement characters.
        Rtype::Strings => {
            crate::utf8::all(v).map(|s| s.into_iter().map(Option::unwrap_or_default).collect())
        }
        _ => None,
    }
}

/// An integer vector of an `r8_text` list.
fn ints(x: &List, name: &str) -> Result<Vec<i32>> {
    x.dollar(name)
        .ok()
        .and_then(|v| int_vec(&v))
        .ok_or_else(|| fail(format!("an `r8_text` holds `{name}` as integers")))
}

/// The core's text of an `r8_text` list: each line without the two spaces
/// per level of its depth, its spans in order, and the text between them
/// as `plain` spans.
fn text_from_r(x: &List) -> Result<Text> {
    let lines: Vec<String> = x
        .dollar("lines")
        .ok()
        .and_then(|v| str_vec(&v))
        .ok_or_else(|| fail("an `r8_text` holds its lines as character"))?;
    let depth = ints(x, "depth")?;
    let line = ints(x, "line")?;
    let start = ints(x, "start")?;
    let end = ints(x, "end")?;
    let role: Vec<String> = x
        .dollar("role")
        .ok()
        .and_then(|v| str_vec(&v))
        .ok_or_else(|| fail("an `r8_text` holds its roles as character"))?;
    if depth.len() != lines.len() || [start.len(), end.len(), role.len()] != [line.len(); 3] {
        return Err(fail(
            "the spans and depths of an `r8_text` do not match its lines",
        ));
    }
    let mut spans: Vec<Vec<(usize, usize, Role)>> = vec![Vec::new(); lines.len()];
    for k in 0..line.len() {
        let r = Role::from_name(&role[k])
            .ok_or_else(|| fail(format!("`{}` is not a role of R8", role[k])))?;
        let i = line[k] as usize;
        if i == 0 || i > lines.len() || start[k] < 1 || end[k] < start[k] {
            return Err(fail("a span of an `r8_text` lies outside its lines"));
        }
        spans[i - 1].push((start[k] as usize - 1, end[k] as usize, r));
    }
    let mut out = Vec::with_capacity(lines.len());
    for (i, text) in lines.iter().enumerate() {
        let chars: Vec<char> = text.chars().collect();
        let d = depth[i].max(0) as usize;
        let indent = (2 * d).min(chars.len());
        let mut cursor = indent;
        let mut line_spans = Vec::new();
        let mut these = std::mem::take(&mut spans[i]);
        these.sort_by_key(|s| s.0);
        for (s, e, r) in these {
            if e > chars.len() || s < cursor {
                return Err(fail(
                    "the spans of an `r8_text` overlap or exceed its lines",
                ));
            }
            if s > cursor {
                line_spans.push(Span::new(
                    chars[cursor..s].iter().collect::<String>(),
                    Role::Plain,
                ));
            }
            line_spans.push(Span::new(chars[s..e].iter().collect::<String>(), r));
            cursor = e;
        }
        if cursor < chars.len() {
            line_spans.push(Span::new(
                chars[cursor..].iter().collect::<String>(),
                Role::Plain,
            ));
        }
        out.push(Line::new(d, line_spans));
    }
    Ok(Text { lines: out })
}

/// The qualified names of the types whose nested values show the text of
/// `display`.
fn display_set(types: &Robj) -> Result<HashSet<String>> {
    Ok(str_vec(types)
        .ok_or_else(|| fail("the names of types are character"))?
        .into_iter()
        .collect())
}

/// The text, in the form asked, of a nested value of the registered
/// declaration that the R function `display(v, line)` returns for it: for a
/// type in `shown`, the lists of an `r8_text` (`TextForm::Lines`); for a type
/// in `lines`, one string (`TextForm::Line`), which `display` has checked. The
/// first error goes to `failure`, and every later value takes the core's
/// text, as does a value of another declaration.
/// spec: R8/class-system#one-line-text
fn display_text<'f, 'a>(
    shown: &'f HashSet<String>,
    lines: &'f HashSet<String>,
    display: &'f Function,
    failure: &'f mut Option<Error>,
) -> impl FnMut(RView<'a>, &QualifiedName, TextForm) -> Option<Text> + 'f {
    move |v: RView<'a>, name: &QualifiedName, form: TextForm| {
        let current = v
            .sexp()
            .and_then(crate::value::id)
            .is_some_and(crate::value::current);
        let set = match form {
            TextForm::Lines => shown,
            TextForm::Line => lines,
        };
        if failure.is_some() || !current || !set.contains(&name.to_string()) {
            return None;
        }
        let line = form == TextForm::Line;
        let result = v
            .robj()
            .and_then(|r| {
                with_attribute_check_on(|| {
                    crate::rust_stored::unscoped(|| display.call(pairlist!(r, line)))
                })
            })
            .and_then(|t| {
                if t.is_null() {
                    return Ok(None);
                }
                if line {
                    // `display_parts()` in R refuses any result but one string
                    // (`one_line_of()`), so every result reads here.
                    let Some(one) = crate::utf8::one(&t) else {
                        return Ok(None);
                    };
                    return Ok(Some(Text {
                        lines: vec![vec![Span::new(one, Role::UserText)].into()],
                    }));
                }
                let l: List = t.try_into()?;
                text_from_r(&l).map(Some)
            });
        match result {
            Ok(t) => t,
            Err(e) => {
                *failure = Some(e);
                None
            }
        }
    }
}

/// The default layout of an R8 value, as the lists of an `r8_text`.
///
/// Nested values whose type is in `display_types` show the text that
/// `display` returns for them, the lists of an `r8_text`, or the default
/// layout when it returns `NULL`. The registry is copied before the layout
/// reads the value, so that `display` may declare and construct values.
///
/// @param x An R8 value.
/// @param display_types Character: The qualified names of the types whose
///   values show the text of `display`.
/// @param line_types Character: The qualified names of the types whose
///   values show the one-line text of `display`.
/// @param display Function: The text of a nested value, `display(v, line)`.
/// @param summary Character or `NULL`: Text after the header, as a
///   `summary` span.
/// @param head Integer: The number of items a vector's head shows.
/// @param width Integer: The characters of a line.
/// @param unicode Logical: Whether the output shows characters outside ASCII.
/// @param style Character: The style of a table, `"box"` or `"grid"`.
/// @param inspect Logical: Whether a table shows its structure, one line per
///   column, in place of its grid (`r8inspect()`).
/// @return List: The lists of an `r8_text`.
/// @keywords internal
/// @noRd
#[extendr]
#[allow(clippy::too_many_arguments)]
fn r8_layout_value(
    x: Robj,
    display_types: Robj,
    line_types: Robj,
    display: Function,
    summary: Nullable<String>,
    head: i32,
    width: i32,
    unicode: bool,
    style: &str,
    inspect: bool,
) -> Result<List> {
    let table_style = rtemis_r8::layout::TableStyle::parse(style).ok_or_else(|| {
        fail(format!(
            "The style of a table is \"box\" or \"grid\"; \"{style}\" is not one: options(r8.table_style = \"grid\")."
        ))
    })?;
    let xs = unsafe { x.get() };
    let type_name = crate::value::type_name(xs).ok_or_else(|| fail("`x` is not an R8 value"))?;
    let q = QualifiedName::parse(&type_name).map_err(|e| fail(e.to_string()))?;
    let (docs, other) = declarations_of(xs)?;
    let lookup: &dyn TypeLookup = &*docs;
    let shown = display_set(&display_types)?;
    let lines = display_set(&line_types)?;
    let options = LayoutOptions {
        head: head.max(0) as usize,
        summary: match summary {
            Nullable::NotNull(s) => Some(s),
            Nullable::Null => None,
        },
        width: width.max(20) as usize,
        unicode,
        table_style,
        base: 1,
        syntax: &rtemis_r8::problem::r::RSyntax,
        inspect,
        ..LayoutOptions::default()
    };
    let mut failure: Option<Error> = None;
    let layout = || {
        layout_with(
            RView::Whole(xs),
            &q,
            lookup,
            &options,
            &mut display_text(&shown, &lines, &display, &mut failure),
        )
    };
    let text = read_under(other, layout)?;
    match failure {
        Some(e) => Err(e),
        None => Ok(text_to_r(&text)),
    }
}

/// R8 value -> the declarations it reads under, and whether they are another
/// than the session's: a value of another declaration reads as of its own.
fn declarations_of(xs: SEXP) -> Result<(std::sync::Arc<rtemis_r8::compiled::Snapshot>, bool)> {
    let made = crate::value::id(xs)
        .filter(|&id| !crate::value::current(id))
        .and_then(crate::value::value_declarations);
    let other = made.is_some();
    Ok((made.map_or_else(crate::declare::snapshot, Ok)?, other))
}

/// R8 value, its type's qualified name -> its one-line text, the core's
/// (`rtemis_r8::layout::layout_line()`), for the Received line of a
/// refusal: in ASCII, in `RECEIVED_WIDTH` columns, read under the
/// declarations it was made under, and `None` where its fields do not read.
/// The error path calls no impl of the type. spec: R8/class-system#one-line-text
pub(crate) fn received_line(xs: SEXP, type_name: &str) -> Option<String> {
    let q = QualifiedName::parse(type_name).ok()?;
    let docs = declarations_of(xs).ok()?.0;
    let lookup: &dyn TypeLookup = &*docs;
    let options = LayoutOptions {
        width: rtemis_r8::diagnostic::RECEIVED_WIDTH,
        unicode: false,
        base: 1,
        syntax: &rtemis_r8::problem::r::RSyntax,
        ..LayoutOptions::default()
    };
    crate::value::looking(|| layout_line(RView::Whole(xs), &q, lookup, &options).plain())
}

/// The result of an impl of `format_line` for `type_name` -> that text,
/// where the core finds it one string without a line break
/// (`rtemis_r8::layout::line_result()`), or the refusal
/// `format_line_result`, of class `r8_refused`.
/// spec: R8/class-system#one-line-text
///
/// @param text The impl's result.
/// @param type_name Character: The type or class whose impl gave it.
/// @return Character, or a refusal of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_line_result(text: Robj, type_name: &str) -> Robj {
    let received = || crate::diagnostic::received_of(unsafe { text.get() });
    match rtemis_r8::layout::line_result(type_name, crate::utf8::one(&text), received) {
        Ok(line) => line.into(),
        Err(r) => crate::table::refusal(&rtemis_r8::diagnostic::Diagnostic::refusal(
            &*r,
            &rtemis_r8::problem::RSyntax,
        )),
    }
}

/// The result of `f`, which reads an R8 value: under `value::looking()`
/// where the value was made under other declarations (`other`), where a
/// field that does not read is an error.
fn read_under<T>(other: bool, mut f: impl FnMut() -> T) -> Result<T> {
    if other {
        crate::value::looking(f).ok_or_else(|| fail("the fields of `x` do not read"))
    } else {
        Ok(f())
    }
}

/// R object -> its one-line text, plain: for an R8 value, the header and
/// the first fields of `rtemis_r8::layout::layout_line_with()`, where a
/// nested value of a type in `line_types` shows the text of
/// `display(v, TRUE)`; for a declaration whose print has one line, that line
/// uncut (`crate::format::declaration_line()`); for another object, the first
/// line of its layout as a field without a name (`integer[3] 1 2 3`), with at
/// most `LISTED` items.
/// spec: R8/class-system#one-line-text
///
/// @param x An R object.
/// @param line_types Character: The qualified names of the types whose
///   values show the one-line text of `display`.
/// @param display Function: The text of a nested R8 value, `display(v,
///   line)`.
/// @param width Integer: The characters of the line.
/// @param unicode Logical: Whether the line writes characters outside ASCII.
/// @param header_brackets Logical: Whether an R8 value's header is written in
///   angle brackets (`LayoutOptions::header_brackets`).
/// @return Character: One string.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_format_line(
    x: Robj,
    line_types: Robj,
    display: Function,
    width: i32,
    unicode: bool,
    header_brackets: bool,
) -> Result<String> {
    let xs = unsafe { x.get() };
    let lines = display_set(&line_types)?;
    let none = HashSet::new();
    let mut failure: Option<Error> = None;
    let options = LayoutOptions {
        width: width.max(20) as usize,
        unicode,
        base: 1,
        syntax: &rtemis_r8::problem::r::RSyntax,
        header_brackets,
        ..LayoutOptions::default()
    };
    let text = if let Some(type_name) = crate::value::type_name(xs) {
        let q = QualifiedName::parse(&type_name).map_err(|e| fail(e.to_string()))?;
        let (docs, other) = declarations_of(xs)?;
        let lookup: &dyn TypeLookup = &*docs;
        let line = || {
            layout_line_with(
                RView::Whole(xs),
                &q,
                lookup,
                &options,
                &mut display_text(&none, &lines, &display, &mut failure),
            )
            .plain()
        };
        read_under(other, line)?
    } else if let Some(line) = crate::format::declaration_line(xs, options.width) {
        line
    } else {
        let docs = crate::declare::snapshot()?;
        let lookup: &dyn TypeLookup = &*docs;
        let ty = infer_type(xs, false);
        let listed = LayoutOptions {
            head: rtemis_r8::problem::LISTED,
            ..options
        };
        with_attribute_check_off(|| {
            rtemis_r8::layout::layout_field(
                &ty,
                RView::Whole(xs),
                lookup,
                &listed,
                &mut display_text(&none, &lines, &display, &mut failure),
            )
        })
        .lines
        .first()
        .map(Line::plain)
        .unwrap_or_default()
    };
    match failure {
        Some(e) => Err(e),
        None => Ok(text),
    }
}

/// One line -> one markdown code span (`rtemis_r8::text::markdown_code_span()`),
/// for a value's one-line text in inline code.
/// spec: R8/class-system#text-output
///
/// @param line Character: One line.
/// @return Character: One string.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_markdown_code_span(line: &str) -> String {
    rtemis_r8::text::markdown_code_span(line)
}

/// The field type of the element `x` of a list, or of a column of a data
/// frame when `column`, inferred from its R type, class, length, and
/// attributes in constant time.
fn infer_type(x: SEXP, column: bool) -> FieldType {
    let other = |class: &str, system: ClassSystem| host_class(class, "", system);
    let vector = |element: FieldType| FieldType::Vec {
        element: Box::new(element),
        min_length: None,
        max_length: None,
        unique: false,
    };
    // A length is read only from a vector: R refuses it for a closure.
    let scalar = || !column && xlen(x) == 1;
    if is_null(x) {
        return FieldType::SemiStructured;
    }
    if let Some(t) = crate::value::type_name(x) {
        return QualifiedName::parse(&t)
            .map(|name| FieldType::Named { name })
            .unwrap_or_else(|_| other("r8_value", ClassSystem::S3));
    }
    if inherits(x, "factor") {
        return FieldType::FactorOpen {
            ordered: inherits(x, "ordered"),
            missing: false,
        };
    }
    if inherits(x, "data.frame") {
        return FieldType::Table {
            columns: Box::default(),
            open: true,
            rules: Box::default(),
        };
    }
    if inherits(x, "dgCMatrix") {
        return FieldType::SparseMatrix {
            element: Box::new(FieldType::Double(DoubleType::default())),
            nrow: None,
            ncol: None,
        };
    }
    if inherits(x, "Date") || inherits(x, "POSIXct") || inherits(x, "r8_civil_datetime") {
        let ft = if inherits(x, "Date") {
            FieldType::Date
        } else if inherits(x, "r8_civil_datetime") {
            FieldType::CivilDatetime
        } else {
            crate::rview::posixct_type(x)
        };
        return if scalar() { ft } else { vector(ft) };
    }
    let element = match sexptype(x) {
        SEXPTYPE::LGLSXP => FieldType::Logical,
        SEXPTYPE::INTSXP => FieldType::Integer(IntegerType::default()),
        SEXPTYPE::REALSXP => FieldType::Double(DoubleType::default()),
        SEXPTYPE::STRSXP => FieldType::Character(CharacterType::default()),
        SEXPTYPE::RAWSXP if attr(x, sym_class()) == nil() => return FieldType::Raw,
        t => {
            let class = strings(attr(x, sym_class()))
                .into_iter()
                .flatten()
                .next()
                .map(|c| c.into_owned());
            return match class {
                Some(class) => other(&class, explicit_system(x)),
                None => other(implicit_class(t), ClassSystem::Implicit),
            };
        }
    };
    if attr(x, sym_class()) != nil() {
        let class = strings(attr(x, sym_class()))
            .into_iter()
            .flatten()
            .next()
            .map(|c| c.into_owned())
            .unwrap_or_default();
        return other(&class, explicit_system(x));
    }
    let dim = attr(x, sym_dim());
    if !is_null(dim) {
        return if xlen(dim) == 2 {
            FieldType::Matrix {
                element: Box::new(element),
                nrow: None,
                ncol: None,
            }
        } else {
            FieldType::Array {
                element: Box::new(element),
                dim: None,
            }
        };
    }
    if scalar() && attr(x, sym_names()) == nil() {
        element
    } else {
        vector(element)
    }
}

/// The class R reports for an object of the type `t` without a class
/// attribute, other than an atomic vector.
fn implicit_class(t: SEXPTYPE) -> &'static str {
    match t {
        SEXPTYPE::VECSXP => "list",
        SEXPTYPE::CLOSXP | SEXPTYPE::BUILTINSXP | SEXPTYPE::SPECIALSXP => "function",
        SEXPTYPE::ENVSXP => "environment",
        SEXPTYPE::SYMSXP => "name",
        SEXPTYPE::LANGSXP => "call",
        SEXPTYPE::CPLXSXP => "complex",
        SEXPTYPE::EXTPTRSXP => "externalptr",
        SEXPTYPE::OBJSXP => "S4",
        _ => "object",
    }
}

/// The class system of an object with a class attribute: S4 for an S4
/// object, S3 otherwise.
fn explicit_system(x: SEXP) -> ClassSystem {
    // SAFETY: `x` is a live, protected R object.
    if bool::from(unsafe { extendr_ffi::Rf_isS4(x) }) {
        ClassSystem::S4
    } else {
        ClassSystem::S3
    }
}

/// A list without a class attribute, which the layout shows as a nested
/// record.
fn is_plain_list(x: SEXP) -> bool {
    sexptype(x) == SEXPTYPE::VECSXP && attr(x, sym_class()) == nil()
}

/// An R list, or a data frame's columns when `columns`, as a record: each
/// element an entry, named by its name, or by its position (`[[2]]`) when
/// it has none.
struct ListRecord {
    x: SEXP,
    columns: bool,
}

impl<'a> Record<'a, RView<'a>> for ListRecord {
    fn len(&self) -> usize {
        xlen(self.x)
    }

    fn entry(&self, index: usize) -> Entry<'a, RView<'a>> {
        let elt = unsafe { VECTOR_ELT(self.x, index as R_xlen_t) };
        let names = attr(self.x, sym_names());
        let key = (sexptype(names) == SEXPTYPE::STRSXP && index < xlen(names))
            .then(|| string_elt(names, index))
            .flatten();
        let name = match key {
            Some(n) if !n.is_empty() => EntryName {
                text: n.into_owned(),
                positional: false,
            },
            _ => EntryName {
                text: format!("[[{}]]", index + 1),
                positional: true,
            },
        };
        if !self.columns && is_plain_list(elt) {
            return Entry::Record {
                name,
                label: "list".to_string(),
                shape: format!("[{}]", group_digits(xlen(elt) as u64)),
                record: Box::new(ListRecord {
                    x: elt,
                    columns: false,
                }),
            };
        }
        let mut ty = infer_type(elt, self.columns);
        if self.columns && is_plain_list(elt) {
            ty = host_class("list", "", ClassSystem::Implicit);
        }
        Entry::Field {
            name,
            ty,
            value: RView::Whole(elt),
        }
    }
}

/// The text of a class name for a header, every character kept: the encoders
/// write its control characters escaped (`rtemis_r8::text::escape_controls()`).
/// spec: R8/class-system#text-output
fn class_label(x: SEXP) -> String {
    strings(attr(x, sym_class()))
        .into_iter()
        .flatten()
        .next()
        .map(|c| c.into_owned())
        .unwrap_or_else(|| "list".to_string())
}

/// The default layout of a list, a data frame, or an atomic vector, as the
/// lists of an `r8_text`: for a list or a data frame, a header naming the
/// class with the number of elements, or its rows and columns in the notation
/// of a table's header (`rtemis_r8::layout::shape_text()`), then a line per
/// element or column, its field type inferred from the R object; for an
/// atomic vector, the line of a field without its name, `integer[3] 1 2 3`
/// (`rtemis_r8::layout::layout_field()`).
///
/// @param x A list, a data frame, or an atomic vector.
/// @param display_types Character: The qualified names of the types whose
///   values show the text of `display`.
/// @param line_types Character: The qualified names of the types whose
///   values show the one-line text of `display`.
/// @param display Function: The text of a nested R8 value, `display(v,
///   line)`.
/// @param head Integer: The number of items a vector's head shows.
/// @param unicode Logical: Whether the output writes characters outside
///   ASCII.
/// @return List: The lists of an `r8_text`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_layout_object(
    x: Robj,
    display_types: Robj,
    line_types: Robj,
    display: Function,
    head: i32,
    unicode: bool,
) -> Result<List> {
    let xs = unsafe { x.get() };
    let options = LayoutOptions {
        head: head.max(0) as usize,
        base: 1,
        syntax: &rtemis_r8::problem::r::RSyntax,
        unicode,
        ..LayoutOptions::default()
    };
    if sexptype(xs) != SEXPTYPE::VECSXP {
        let docs = crate::declare::snapshot()?;
        let lookup: &dyn TypeLookup = &*docs;
        let shown = display_set(&display_types)?;
        let lines = display_set(&line_types)?;
        let ty = infer_type(xs, false);
        let mut failure: Option<Error> = None;
        let text = with_attribute_check_off(|| {
            rtemis_r8::layout::layout_field(
                &ty,
                RView::Whole(xs),
                lookup,
                &options,
                &mut display_text(&shown, &lines, &display, &mut failure),
            )
        });
        return match failure {
            Some(e) => Err(e),
            None => Ok(text_to_r(&text)),
        };
    }
    let frame = inherits(xs, "data.frame");
    let n = xlen(xs);
    let summary = if frame {
        let rows = with_attribute_check_off(|| table_rows(xs)).unwrap_or(0);
        rtemis_r8::layout::shape_text(rows, n as u64, unicode)
    } else {
        format!(
            "{} element{}",
            group_digits(n as u64),
            if n == 1 { "" } else { "s" }
        )
    };
    let docs = crate::declare::snapshot()?;
    let lookup: &dyn TypeLookup = &*docs;
    let shown = display_set(&display_types)?;
    let lines = display_set(&line_types)?;
    let record = ListRecord {
        x: xs,
        columns: frame,
    };
    let mut failure: Option<Error> = None;
    let text = with_attribute_check_off(|| {
        layout_record(
            &class_label(xs),
            &summary,
            &record,
            lookup,
            &options,
            &mut display_text(&shown, &lines, &display, &mut failure),
        )
    });
    match failure {
        Some(e) => Err(e),
        None => Ok(text_to_r(&text)),
    }
}

/// The style of a role in an R theme table: `color` (a hex code or `NA`),
/// `bold`, and `italic`.
fn style_from_r(role: &str, x: &Robj) -> Result<Style> {
    let l: List = x
        .clone()
        .try_into()
        .map_err(|_| fail(format!("the style of `{role}` is a list")))?;
    let color = match l
        .dollar("color")
        .ok()
        .filter(|c| !c.is_null() && !c.is_na())
        .and_then(|c| crate::utf8::one(&c))
    {
        Some(hex) => Some(Color::from_hex(&hex).ok_or_else(|| {
            fail(format!(
                "the color of `{role}` is a hex code such as \"#6CA3A0\", not \"{hex}\""
            ))
        })?),
        None => None,
    };
    let flag = |name: &str| {
        l.dollar(name)
            .ok()
            .and_then(|v| v.as_bool())
            .unwrap_or(false)
    };
    Ok(Style {
        color,
        bold: flag("bold"),
        italic: flag("italic"),
    })
}

/// A theme from an R theme table, a named list of styles by role.
pub(crate) fn theme_from_r(x: &List) -> Result<Theme> {
    let mut theme = Theme::rtemis();
    for (name, style) in x.iter() {
        let role =
            Role::from_name(name).ok_or_else(|| fail(format!("`{name}` is not a role of R8")))?;
        theme = theme.with(role, style_from_r(name, &style)?);
    }
    Ok(theme)
}

/// The R theme table of a theme: a style per role, with the 256-color index
/// of each color.
fn theme_to_r(theme: &Theme) -> List {
    let roles: Vec<&str> = ALL_ROLES.iter().map(|r| r.name()).collect();
    let styles: Vec<Robj> = ALL_ROLES
        .iter()
        .map(|r| {
            let s = theme.style(*r);
            let (color, index): (Robj, Robj) = match s.color {
                Some(c) => (c.hex().into(), (c.index as i32).into()),
                None => (Rstr::na().into(), Rint::na().into()),
            };
            list!(
                color = color,
                index = index,
                bold = s.bold,
                italic = s.italic
            )
            .into()
        })
        .collect();
    let mut out = List::from_values(styles);
    out.set_names(roles).expect("one name per role");
    out
}

/// R8's theme with the styles of `overrides` in place of its own: each
/// member a role, whose `color`, `bold`, and `italic` replace the default
/// style's.
///
/// @param overrides List: Styles by role, each a list of `color`, `bold`,
///   and `italic`, any of which may be absent.
/// @return List: A style per role: `color`, `index`, `bold`, and `italic`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_theme_table(overrides: List) -> Result<List> {
    let mut theme = Theme::rtemis();
    for (name, value) in overrides.iter() {
        let role = Role::from_name(name).ok_or_else(|| {
            fail(format!(
                "`{name}` is not a role of R8; the roles are {}",
                ALL_ROLES.map(|r| r.name()).join(", ")
            ))
        })?;
        if value.is_null() {
            continue;
        }
        let l: List = value
            .try_into()
            .map_err(|_| fail(format!("the style of `{name}` is a list")))?;
        let mut style = theme.style(role);
        for (member, v) in l.iter() {
            match member {
                "color" => style.color = match crate::utf8::one(&v) {
                    Some(hex) => Some(Color::from_hex(&hex).ok_or_else(|| {
                        fail(format!(
                            "the color of `{name}` is a hex code such as \"#6CA3A0\", not \"{hex}\""
                        ))
                    })?),
                    None if v.is_null() || v.is_na() => None,
                    None => return Err(fail(format!("the color of `{name}` is a hex code"))),
                },
                "bold" | "italic" => {
                    // `NA` and `NULL` clear the weight or the slant.
                    let b = if v.is_null() || v.is_na() {
                        false
                    } else {
                        v.as_bool().ok_or_else(|| {
                            fail(format!("`{member}` of `{name}` is TRUE or FALSE"))
                        })?
                    };
                    if member == "bold" {
                        style.bold = b;
                    } else {
                        style.italic = b;
                    }
                }
                other => {
                    return Err(fail(format!(
                        "`{other}` is not a member of a style; a style has `color`, `bold`, and `italic`"
                    )));
                }
            }
        }
        theme = theme.with(role, style);
    }
    Ok(theme_to_r(&theme))
}

/// The text of a string in a role, a line for each of its lines
/// (`rtemis_r8::text::span_text()`).
///
/// @param text Character: One string.
/// @param role Character: The role, one of `r8_roles()`.
/// @return List: The parts of an `r8_text`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_span_text(text: crate::utf8::Utf8, role: &str) -> Result<List> {
    let role = Role::from_name(role).ok_or_else(|| fail(format!("`{role}` is not a role")))?;
    Ok(text_to_r(&rtemis_r8::text::span_text(&text, role)))
}

/// The text of a theme (`rtemis_r8::text::theme_text()`).
///
/// @param theme List: A theme table, as `r8_theme_table()` gives it.
/// @return List: The parts of an `r8_text`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_theme_text(theme: List) -> Result<List> {
    Ok(text_to_r(&rtemis_r8::text::theme_text(&theme_from_r(
        &theme,
    )?)))
}

/// Checks the arguments of `r8theme()`, `overrides`, as the parameters of a
/// function whose parameters are the roles, each `optional(R8::Style)`: an
/// argument without a name is `argument_unnamed`, a name that is no role is
/// `unknown_parameter` with the nearest role, and the style of each role is
/// checked by the core's validator as the fields of an `R8::Style`.
///
/// @param overrides List: The arguments of `r8theme()`.
/// @return `NULL` where they pass; an object of class `r8_refused` holding the
///   record of a name; or the problems of the styles, of class `r8_problems`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_theme_check(overrides: List) -> Result<Robj> {
    use rtemis_r8::diagnostic::Diagnostic;
    use rtemis_r8::diagnostic::relations::Relation;
    use rtemis_r8::problem::{RSyntax, Segment};
    let function = rtemis_r8::problem::r::qualified_name("R8", "r8theme");
    let roles: Vec<String> = ALL_ROLES.iter().map(|r| r.name().to_string()).collect();
    let x: Robj = overrides.clone().into();
    let xs = unsafe { x.get() };
    let names: Vec<Option<String>> = {
        let nm = unsafe { extendr_ffi::Rf_getAttrib(xs, extendr_ffi::R_NamesSymbol) };
        let given: Vec<Option<String>> = strings(nm)
            .into_iter()
            .map(|s| s.map(|s| s.into_owned()).filter(|s| !s.is_empty()))
            .collect();
        (0..xlen(xs))
            .map(|i| given.get(i).cloned().flatten())
            .collect()
    };
    for (i, name) in names.iter().enumerate() {
        let value = unsafe { VECTOR_ELT(xs, i as R_xlen_t) };
        let d = match name {
            None => Relation::ArgumentUnnamed {
                function: function.clone(),
                position: (i + 1) as u64,
                named_by: "a role".to_string(),
                received: crate::diagnostic::received_of(value),
            },
            Some(n) if !roles.contains(n) => Relation::UnknownParameter {
                function: function.clone(),
                name: n.clone(),
                parameters: roles.clone(),
                received: {
                    let given = Robj::from(n.as_str());
                    crate::diagnostic::received_of(unsafe { given.get() })
                },
            },
            _ => continue,
        };
        return Ok(crate::table::refusal(&Diagnostic::refusal(&d, &RSyntax)));
    }
    let style = QualifiedName::parse("R8::Style").map_err(|e| fail(e.to_string()))?;
    let docs = crate::declare::registry().snapshot();
    let mut errors = Vec::new();
    for (i, name) in names.iter().enumerate() {
        let value = unsafe { VECTOR_ELT(xs, i as R_xlen_t) };
        let role = name.clone().unwrap_or_default();
        let found = if sexptype(value) == SEXPTYPE::VECSXP {
            // A member that is `NULL` or one `NA` clears the role's style, and
            // the check reads the other members.
            let given: List = unsafe { Robj::from_sexp(value) }
                .try_into()
                .map_err(|_| fail("a style is a list"))?;
            let kept: Vec<(String, Robj)> = given
                .iter()
                .filter(|(_, v)| !(v.is_null() || (v.len() == 1 && v.is_na())))
                .map(|(n, v)| (n.to_string(), v))
                .collect();
            let draft = List::from_names_and_values(
                kept.iter().map(|(n, _)| n.as_str()),
                kept.iter().map(|(_, v)| v.clone()),
            )?;
            let draft: Robj = draft.into();
            crate::construct::with_cache(|cache| {
                crate::checks::validate_access(
                    crate::rview::RView::Draft(unsafe { draft.get() }, "", None),
                    &style,
                    &*docs,
                    cache,
                )
            })
        } else {
            crate::signature::errors_of(
                value,
                &FieldType::Option {
                    inner: Box::new(FieldType::Named {
                        name: style.clone(),
                    }),
                },
                &docs,
                None,
            )
        };
        for mut e in found {
            e.path = format!("/{role}{}", e.path);
            e.segments.insert(0, Segment::Field(role.clone()));
            if let Some(text) = e.sentence(&rtemis_r8::problem::Neutral) {
                e.message = text;
            }
            errors.push(e);
        }
    }
    if errors.is_empty() {
        return Ok(().into());
    }
    crate::construct::problems(&errors)
}

/// The names of R8's roles.
///
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_roles() -> Vec<&'static str> {
    ALL_ROLES.iter().map(|r| r.name()).collect()
}

/// The stylesheet of the html classes mode: the rules of `theme`, and
/// those of R8's light and dark themes that differ from them, for the roles
/// outside `named`.
///
/// @param theme List: A theme table, or `NULL` for R8's theme.
/// @param named Character: The roles the theme names.
/// @return Character: The stylesheet.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_css_text(theme: Nullable<List>, named: Robj) -> Result<String> {
    let base = match theme {
        Nullable::NotNull(l) => theme_from_r(&l)?,
        Nullable::Null => Theme::rtemis(),
    };
    let named = str_vec(&named).ok_or_else(|| fail("`named` is character"))?;
    let mut light = Theme::rtemis_light();
    let mut dark = Theme::rtemis_dark();
    for n in &named {
        let role = Role::from_name(n).ok_or_else(|| fail(format!("`{n}` is not a role of R8")))?;
        light = light.with(role, base.style(role));
        dark = dark.with(role, base.style(role));
    }
    Ok(css(&base, &light, &dark))
}

/// An `r8_text` encoded as one output type.
///
/// @param text List: The lists of an `r8_text`.
/// @param output_type Character: `plain`, `ansi`, `html`, or `markdown`.
/// @param theme List: A theme table, or `NULL` for R8's theme.
/// @param depth Character: The color depth of `ansi`, `256` or `24bit`.
/// @param html_classes Logical: `html` marks styles by class only.
/// @param inline Logical: `markdown` writes one line.
/// @return Character: One string, lines joined by line breaks.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_text_encode(
    text: List,
    output_type: crate::utf8::Utf8,
    theme: Nullable<List>,
    depth: crate::utf8::Utf8,
    html_classes: bool,
    inline: bool,
) -> Result<String> {
    let output_type: &str = &output_type;
    let depth: &str = &depth;
    let t = text_from_r(&text)?;
    let theme = match theme {
        Nullable::NotNull(l) => theme_from_r(&l)?,
        Nullable::Null => Theme::rtemis(),
    };
    let ty = OutputType::from_name(output_type).ok_or_else(|| {
        fail(format!(
            "`output_type` is \"plain\", \"ansi\", \"html\", or \"markdown\", not \"{output_type}\""
        ))
    })?;
    Ok(match ty {
        OutputType::Plain => encode_plain(&t),
        OutputType::Ansi => encode_ansi(
            &t,
            &theme,
            if depth == "24bit" {
                ColorDepth::TrueColor
            } else {
                ColorDepth::Colors256
            },
        ),
        OutputType::Html => encode_html(
            &t,
            &theme,
            if html_classes {
                HtmlStyle::Classes
            } else {
                HtmlStyle::Inline
            },
        ),
        OutputType::Markdown => encode_markdown(&t, inline),
    })
}

extendr_module! {
    mod text;
    fn r8_layout_value;
    fn r8_layout_object;
    fn r8_format_line;
    fn r8_markdown_code_span;
    fn r8_line_result;
    fn r8_theme_table;
    fn r8_theme_check;
    fn r8_theme_text;
    fn r8_span_text;
    fn r8_roles;
    fn r8_text_encode;
    fn r8_css_text;
}
