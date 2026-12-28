//! The columns of a read whose texts are all numbers or dates in a form that no read
//! converts, since it does not state its value alone.

use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::call::{CallExpr, call, whole_type};
use rtemis_r8::diagnostic::progress::Progress;
use rtemis_r8::ir::{FieldType, Logic, Operator, build};
use rtemis_r8::problem::{Syntax, and_list, free_name, listed_names};
use rtemis_r8::table::owned::{OwnedColumn, TextColumn};

use crate::message::of_file;
use crate::text;
use crate::{ColumnSpec, ColumnsRead, Kind};

/// The form of the texts of a column.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Form {
    /// Numbers with a decimal comma, `12,5`.
    DecimalComma,
    /// Dates of a day, a month, and a year of four digits with the character between them, by
    /// the orders that every cell admits.
    Date {
        between: char,
        day_first: bool,
        month_first: bool,
    },
}

/// The inferred columns of a read whose texts have one form that a read leaves as text.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnreadForm {
    form: Form,
    columns: Vec<String>,
    /// Whether the first column has a missing cell.
    has_missing: bool,
    /// A name that the file does not hold for a new column made from the first one.
    new_name: String,
}

/// `(header, specs, read) -> forms`: the columns that a read infers as text, and whose every
/// cell that is not missing is a number with a decimal comma or a date such as `31/12/2024`, by
/// form, in the order of the file. The cells of each column are read to the first one of
/// another form.
///
/// A column whose every cell is up to three digits, a comma, and three digits is left out, since
/// `1,234` is as well a whole number of thousands, and so is a column of dates that no one order
/// of the day and the month reads.
pub fn unread_forms(
    header: &[String],
    specs: &[ColumnSpec],
    read: &ColumnsRead,
) -> Vec<UnreadForm> {
    let mut forms: Vec<UnreadForm> = Vec::new();
    for (k, column) in read.columns.iter().enumerate() {
        let is_inferred = !specs[k].declared && matches!(specs[k].kind, Kind::Infer | Kind::Smart);
        let OwnedColumn::Character(texts) = column else {
            continue;
        };
        let Some(form) = is_inferred.then(|| form_of(texts)).flatten() else {
            continue;
        };
        match forms.iter_mut().find(|f| f.form == form) {
            Some(f) => f.columns.push(header[k].clone()),
            None => forms.push(UnreadForm {
                form,
                columns: vec![header[k].clone()],
                has_missing: texts.iter().any(|t| t.is_none()),
                new_name: free_name(&header[k], |n| header.iter().any(|h| h == n)),
            }),
        }
    }
    forms
}

/// The record `read_as_text` of the sentence `line` of [`UnreadForm::sentence()`] about the
/// file `label`.
pub fn read_as_text(label: &str, line: &str) -> Diagnostic {
    Progress::ReadAsText.record(of_file(label, line), None)
}

impl UnreadForm {
    /// What the read left as text, and the call that converts it, of the first column where
    /// there are several. The call states the type of the new values, with `allow_missing = TRUE` where
    /// the column has a missing cell, since a column keeps its type otherwise. A host without
    /// `calc()` states no type, and its call adds a column under a free name. The other columns
    /// take a call of the same form.
    ///
    /// ```text
    /// The column `crp` holds numbers with a decimal comma, and was read as text.
    /// `r8set(x, values = list(crp = calc(parse_double(replace(crp, ",", ".")), type = type_double())))` gives the numbers.
    /// ```
    pub fn sentence(&self, s: &dyn Syntax) -> String {
        let is_one = self.columns.len() == 1;
        let names = and_list(&listed_names(&self.columns, s));
        let (columns, holds, was) = match is_one {
            true => ("column", "holds", "was"),
            false => ("columns", "hold", "were"),
        };
        let what = match self.form {
            Form::DecimalComma => "numbers with a decimal comma".to_string(),
            Form::Date { between, .. } => {
                let of = |a: &str, b: &str| format!("{a}{between}{b}{between}year");
                match self.form {
                    Form::Date {
                        day_first: true,
                        month_first: true,
                        ..
                    } => "dates whose day and month could be in either order".to_string(),
                    Form::Date {
                        day_first: true, ..
                    } => {
                        format!("dates written as {}", of("day", "month"))
                    }
                    _ => format!("dates written as {}", of("month", "day")),
                }
            }
        };
        let read = format!("The {columns} {names} {holds} {what}, and {was} read as text.");
        match self.conversion(s) {
            Some(how) => format!("{read} {how}"),
            None => read,
        }
    }

    /// The sentence of the call that converts the first column; `None` where its name is none
    /// that an expression reads.
    fn conversion(&self, s: &dyn Syntax) -> Option<String> {
        let column = &self.columns[0];
        let path = || build::path(&[column]).ok();
        let string = |t: String| Logic::String(t.into());
        let set = |value: Logic, ty: FieldType| {
            let value = CallExpr::Expression(value);
            let ty = match self.has_missing {
                true => FieldType::Option {
                    inner: Box::new(ty),
                },
                false => ty,
            };
            let values = match whole_type(&ty).filter(|_| s.has("R8::calc")) {
                Some(ty) => {
                    let typed = call("R8::calc", &[("", value), ("type", ty)]);
                    call("list", &[(column, typed)])
                }
                None => call("calcs", &[(&self.new_name, value)]),
            };
            let x = CallExpr::Reference("x".to_string());
            s.call(&call("R8::set", &[("x", x), ("values", values)]))
        };
        let (of, others) = match &self.columns[..] {
            [_] => (String::new(), None),
            [_, other] => (format!(" of {}", s.name(column)), Some(s.name(other))),
            _ => (
                format!(" of {}", s.name(column)),
                Some("the other columns".to_string()),
            ),
        };
        let and_others = (others.as_ref())
            .map(|o| format!(", and a call of the same form those of {o}"))
            .unwrap_or_default();
        Some(match self.form {
            Form::DecimalComma => {
                let points = vec![path()?, string(",".into()), string(".".into())];
                let points = build::call(Operator::Replace, points);
                let value = build::call(Operator::ParseDouble, vec![points]);
                format!(
                    "`{}` gives the numbers{of}{and_others}.",
                    set(value, FieldType::Double(Default::default()))
                )
            }
            Form::Date {
                between,
                day_first,
                month_first,
            } => {
                let day = format!("%d{between}%m{between}%Y");
                let month = format!("%m{between}%d{between}%Y");
                let first = if day_first { &day } else { &month };
                let value = vec![path()?, string(first.clone())];
                let call = set(build::call(Operator::ParseDate, value), FieldType::Date);
                match day_first && month_first {
                    true => {
                        let month = s.call(&CallExpr::from(&month));
                        let others = (others.as_ref())
                            .map(|o| format!(" A call of the same form gives those of {o}."))
                            .unwrap_or_default();
                        format!(
                            "`{call}` gives the dates{of} with the day first, and `date_format = {month}` those with the month first.{others}"
                        )
                    }
                    false => format!("`{call}` gives the dates{of}{and_others}."),
                }
            }
        })
    }
}

/// The form of every text of a column that is not missing; `None` for a column without one.
fn form_of(texts: &TextColumn) -> Option<Form> {
    let mut cells = texts.iter().flatten().map(text::trim).peekable();
    if decimal_comma(cells.peek()?).is_some() {
        let mut is_decimal = false;
        for t in cells {
            is_decimal |= decimal_comma(t)?;
        }
        return is_decimal.then_some(Form::DecimalComma);
    }
    let (between, mut day_first, mut month_first) = date(cells.peek()?)?;
    for t in cells {
        let (b, day, month) = date(t)?;
        (day_first, month_first) = (day_first && day, month_first && month);
        if b != between || !(day_first || month_first) {
            return None;
        }
    }
    Some(Form::Date {
        between,
        day_first,
        month_first,
    })
}

/// Whether the number with a comma `t`, digits on both sides of it, is no whole number of
/// thousands; `None` for another text.
fn decimal_comma(t: &str) -> Option<bool> {
    let digits = |t: &str| !t.is_empty() && t.bytes().all(|b| b.is_ascii_digit());
    let (whole, part) = t.strip_prefix(['+', '-']).unwrap_or(t).split_once(',')?;
    (digits(whole) && digits(part))
        .then(|| part.len() != 3 || whole.len() > 3 || whole.starts_with('0'))
}

/// The character between the parts of the date `t`, such as `31/12/2024`, and whether it is a
/// day of the calendar with the day first and with the month first; `None` for another text.
fn date(t: &str) -> Option<(char, bool, bool)> {
    let between = t.chars().find(|c| !c.is_ascii_digit())?;
    if !matches!(between, '/' | '.' | '-') {
        return None;
    }
    let mut parts = t.split(between);
    let (a, b, year) = (parts.next()?, parts.next()?, parts.next()?);
    if parts.next().is_some() || !(1..=2).contains(&a.len()) || !(1..=2).contains(&b.len()) {
        return None;
    }
    let is_day = |day: &str, month: &str| {
        let iso = format!("{year}-{month:0>2}-{day:0>2}");
        text::date(&iso).is_some()
    };
    let (day_first, month_first) = (is_day(a, b), is_day(b, a));
    (day_first || month_first).then_some((between, day_first, month_first))
}

#[cfg(test)]
mod tests {
    use rtemis_r8::problem::{R8Syntax, RSyntax};

    use super::*;
    use crate::{Csv, Options, ReadOptions};

    /// The sentences of the text `text`, cut at semicolons.
    fn said(text: &str, kind: Kind) -> Vec<String> {
        said_in(text, kind, &RSyntax)
    }

    /// [`said()`] in the syntax `s`.
    fn said_in(text: &str, kind: Kind, s: &dyn Syntax) -> Vec<String> {
        let csv = Csv::new(text, Options::default().delimiter(b';')).unwrap();
        let spec = ColumnSpec::new(kind).declared(false).missing(["", "NA"]);
        let specs = vec![spec; csv.header().len()];
        let read = csv.read(&specs, &ReadOptions::default()).unwrap();
        let forms = unread_forms(csv.header(), &specs, &read);
        forms.iter().map(|f| f.sentence(s)).collect()
    }

    #[test]
    fn a_column_of_decimal_commas_is_named() {
        assert_eq!(
            said("id;crp\na;0,3\nb;NA\nc;-12,50\n", Kind::Infer),
            [
                "The column `crp` holds numbers with a decimal comma, and was read as text. \
              `r8set(x, values = list(crp = calc(parse_double(replace(crp, \",\", \".\")), \
              type = type_double(allow_missing = TRUE))))` gives the numbers."
            ]
        );
        // r8's text states no type of a calculation: a new column, under a free name.
        let of_r8 = said_in("crp;crp_new\n0,3;1\n", Kind::Infer, &R8Syntax);
        assert!(
            of_r8[0].contains(
                "`set(x, values = {crp_new2: parse_double(replace(crp, \",\", \".\"))})` gives"
            ),
            "{of_r8:?}"
        );
        let two = said("crp;dose\n0,3;1,5\n", Kind::Infer);
        assert!(
            two[0].starts_with("The columns `crp` and `dose` hold numbers"),
            "{two:?}"
        );
        assert!(
            two[0].ends_with(
                "gives the numbers of `crp`, and a call of the same form those of `dose`."
            ),
            "{two:?}"
        );
        let three = said("crp;dose;bmi\n0,3;1,5;21,4\n", Kind::Infer);
        assert!(
            three[0].ends_with("a call of the same form those of the other columns."),
            "{three:?}"
        );
        // One cell of another form, numbers of thousands, and a column that the call leaves as text.
        for text in ["crp\n0,3\n<0,1\n", "n\n1,234\n12,500\n", "crp\nNA\n"] {
            assert_eq!(said(text, Kind::Infer), [""; 0], "{text:?}");
        }
        assert_eq!(said("n\n1,234\n12,5\n", Kind::Infer).len(), 1);
        assert_eq!(said("crp\n0,3\n", Kind::Text), [""; 0]);
    }

    #[test]
    fn a_column_of_dates_is_named_with_the_orders_that_its_cells_admit() {
        let of = |cells: &str| said(&format!("visit\n{cells}\n"), Kind::Infer);
        let both = of("01/02/2024\n3/4/2024");
        assert_eq!(
            both,
            [
                "The column `visit` holds dates whose day and month could be in either order, and was \
              read as text. `r8set(x, values = list(visit = calc(parse_date(visit, date_format = \
              \"%d/%m/%Y\"), type = type_date())))` gives the dates with the day first, and `date_format = \
              \"%m/%d/%Y\"` those with the month first."
            ]
        );
        let two = said("from;to\n01/02/2024;03/04/2024\n", Kind::Infer);
        assert!(
            two[0].starts_with("The columns `from` and `to` hold dates whose day and month"),
            "{two:?}"
        );
        assert!(
            two[0].ends_with("with the month first. A call of the same form gives those of `to`."),
            "{two:?}"
        );
        let day = of("01.02.2024\n31.12.2024");
        assert!(day[0].contains("day.month.year, and"), "{day:?}");
        assert!(
            day[0].contains("\"%d.%m.%Y\"), type = type_date())))` gives the dates."),
            "{day:?}"
        );
        let month = of("01/02/2024\n12/31/2024");
        assert!(month[0].contains("month/day/year, and"), "{month:?}");
        for cells in [
            "31/12/2024\n12/31/2024",
            "01/02/2024\n01.02.2024",
            "31/02/2024",
            "01/02/24",
            "1/2",
        ] {
            assert_eq!(of(cells), [""; 0], "{cells:?}");
        }
    }

    #[test]
    fn a_name_that_no_expression_reads_has_no_call() {
        let said = said("\"\";crp\n1,5;a\n", Kind::Infer);
        assert!(said[0].ends_with("read as text."), "{said:?}");
    }
}
