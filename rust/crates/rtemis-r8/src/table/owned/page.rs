//! A page of a table: a range of its rows and columns, as the texts that its print
//! shows, for a host that lays them out itself, such as a web page or a notebook.

use std::ops::Range;

use super::{OwnedColumn, OwnedView, Table};
use crate::access::{column_type, is_sensitive};
use crate::ir::FieldType;
use crate::layout::{
    COUNTED_CELLS, Decimals, GridColumn, LayoutOptions, SHOWN_RULES, Words, grid_column, plots,
    rule_lines, table_header,
};
use crate::message::{group_digits, pluralize};
use crate::metadata::declared_facts;
use crate::problem::Syntax;
use crate::text::{HtmlStyle, Line, Role, Span, Theme, span_html};

/// The rows and the columns of a table that a notebook shows, from the first ones.
const SHOWN: (usize, usize) = (20, 20);
/// The characters of a line of a column's plot, whatever the width that a host gives the
/// column.
const PLOT_WIDTH: usize = 16;

/// The style of a plot: its characters have one width, and its two lines touch.
const PLOT_STYLE: &str = "style=\"font-family:monospace;line-height:1\"";

/// The settings of a page. A host builds it from `default()` and its setters.
#[derive(Debug, Clone)]
#[non_exhaustive]
pub struct PageOptions {
    /// The host's syntax, whose notation gives the words of a missing value and of a
    /// logical one, and in which the table's rules are written.
    pub syntax: &'static dyn Syntax,
    /// The number of the table's first row, as [`LayoutOptions::base`].
    pub base: u64,
    /// The page states the exact text of each cell whose printed text differs from it
    /// ([`Cells::Texts`]).
    pub exact: bool,
    /// The decimals of the doubles of each column of the page, in the order of its columns,
    /// such as those that another page of the same columns states
    /// ([`PageColumn::decimals`]), so that a column keeps its form from page to page. A
    /// column without them takes those of its own cells on the page.
    pub decimals: Vec<Option<Decimals>>,
    /// The missing cells of the page's columns are counted in a table of any size, which
    /// reads each of these columns whole.
    pub count_missing: bool,
    /// Each column states a plot of its distribution ([`PageColumn::plot`]), which reads at
    /// most 10,000 cells of the column.
    pub distributions: bool,
}

impl Default for PageOptions {
    fn default() -> Self {
        let LayoutOptions { syntax, base, .. } = LayoutOptions::default();
        PageOptions {
            syntax,
            base,
            exact: false,
            decimals: Vec::new(),
            count_missing: false,
            distributions: false,
        }
    }
}

impl PageOptions {
    /// The settings with `syntax`.
    pub fn syntax(mut self, syntax: &'static dyn Syntax) -> Self {
        self.syntax = syntax;
        self
    }

    /// The settings with `base`.
    pub fn base(mut self, base: u64) -> Self {
        self.base = base;
        self
    }

    /// The settings with `exact`.
    pub fn exact(mut self, exact: bool) -> Self {
        self.exact = exact;
        self
    }

    /// The settings with `decimals`.
    pub fn decimals(mut self, decimals: Vec<Option<Decimals>>) -> Self {
        self.decimals = decimals;
        self
    }

    /// The settings with `count_missing`.
    pub fn count_missing(mut self, count_missing: bool) -> Self {
        self.count_missing = count_missing;
        self
    }

    /// The settings with `distributions`.
    pub fn distributions(mut self, distributions: bool) -> Self {
        self.distributions = distributions;
        self
    }
}

/// A range of the rows and columns of a table ([`Table::page()`]).
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct TablePage {
    /// The first line of the table's print: its type, and its rows and columns.
    pub header: Line,
    /// The number of rows of the whole table.
    pub rows: usize,
    /// The number of columns of the whole table.
    pub columns: usize,
    /// The rows of the page, positions from 0.
    pub row_range: Range<usize>,
    /// The position of the page's first column, from 0.
    pub first_column: usize,
    /// The number that the print gives the page's first row.
    pub first_number: u64,
    /// The columns of the page.
    pub page: Vec<PageColumn>,
    /// The word of a missing value, which the count of a column's missing cells takes.
    pub missing_word: &'static str,
    /// The lines of the table's own rules, as its print shows them.
    pub rules: Vec<Line>,
}

/// A column of a page.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct PageColumn {
    /// The name.
    pub name: String,
    /// The type as the header of the print names it, such as `double`.
    pub ty: String,
    /// The role of the type's text.
    pub role: Role,
    /// The unit in brackets, the zone of a date-time, or the count of a factor's
    /// levels, as the print words them: `[mg/L]`, `UTC`, `3 levels`.
    pub qualifier: Option<String>,
    /// The description that the table's type or its metadata states.
    pub description: Option<String>,
    /// The missing cells of the whole column; `None` for a table of more cells than
    /// the print counts, where [`PageOptions::count_missing`] is not set.
    pub missing: Option<u64>,
    /// The decimals of the cells of a column of doubles; `None` for any other column and
    /// for a sensitive one.
    pub decimals: Option<Decimals>,
    /// The cells are numbers, which a print aligns at the right.
    pub is_number: bool,
    /// The text of a missing cell, as the print writes it: `missing`, or `<NA>` for a
    /// text in R.
    pub missing_text: &'static str,
    /// The plot of the distribution of the whole column, as the header of the print draws
    /// it: two lines of block characters, which a host writes in a font of one width without
    /// a gap between them. Both are empty for a column without a distribution, such as one
    /// of distinct texts, and a sensitive column has `<sensitive>` in place of its plot.
    /// `None` for a table without rows and where [`PageOptions::distributions`] is not set.
    pub plot: Option<[String; 2]>,
    /// The cells.
    pub cells: Cells,
}

/// The cells of a column on a page.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Cells {
    /// The column is sensitive, and the page holds none of its cells.
    Withheld,
    /// The cells of the page's rows, as texts.
    Texts {
        /// The text of each cell as the print writes it; `None` for a missing one. The
        /// decimals of a double are those of [`PageColumn::decimals`].
        shown: Vec<Option<String>>,
        /// The text of each cell whose printed text differs from the value: the
        /// shortest digits that read back as the double, and a text without escapes or
        /// quotes. `None` where the printed text is exact or the cell is missing; empty
        /// where every one is, or where [`PageOptions::exact`] is not set.
        exact: Vec<Option<String>>,
    },
}

/// The range `r` cut to `len` places.
fn within(r: Range<usize>, len: usize) -> Range<usize> {
    let start = r.start.min(len);
    start..r.end.clamp(start, len)
}

impl Table {
    /// `(table, rows, columns, options) -> page`: the cells of `rows` and `columns`,
    /// positions from 0, as the print of the table writes them, with what the print
    /// states of each column. The decimals of a double depend on the cells of the page, as
    /// in the print, so that two pages of one column can write a value with different ones,
    /// unless [`PageOptions::decimals`] gives them; [`PageOptions::exact`] gives the value.
    /// A range beyond the table is cut to it. No other column is read, and the cells of a
    /// sensitive column are withheld.
    pub fn page(
        &self,
        rows: Range<usize>,
        columns: Range<usize>,
        options: &PageOptions,
    ) -> TablePage {
        let (n, k) = (self.rows(), self.columns().len());
        let rows = within(rows, n);
        let shown: Vec<usize> = rows.clone().collect();
        let counted = options.count_missing || (n as u64).saturating_mul(k as u64) <= COUNTED_CELLS;
        let plotted = (options.distributions && n > 0).then(|| plots::sampled(n));
        self.page_of(
            n,
            rows,
            &shown,
            columns,
            counted,
            plotted.as_deref(),
            options,
        )
    }

    /// `(table, positions, rows, columns, options) -> page`: a page of the table of the rows
    /// at `positions`, from 0, as [`Table::page()`] gives one of [`Table::take()`]'s result:
    /// `rows` counts from 0 among `positions`. Only the cells of the page are read, so that
    /// no column states its missing cells or a plot.
    ///
    /// # Panics
    ///
    /// Panics where a position of the page lies outside the table.
    pub fn page_at(
        &self,
        positions: &[u32],
        rows: Range<usize>,
        columns: Range<usize>,
        options: &PageOptions,
    ) -> TablePage {
        let rows = within(rows, positions.len());
        let shown: Vec<usize> = positions[rows.clone()]
            .iter()
            .map(|&r| r as usize)
            .collect();
        self.page_of(positions.len(), rows, &shown, columns, false, None, options)
    }

    /// The page of the rows `shown` of the table, which stand at `rows` among the `n` that
    /// the page states. Its columns count their missing cells where `counted`, and plot the
    /// rows `plotted`.
    #[allow(clippy::too_many_arguments)]
    fn page_of(
        &self,
        n: usize,
        rows: Range<usize>,
        shown: &[usize],
        columns: Range<usize>,
        counted: bool,
        plotted: Option<&[usize]>,
        options: &PageOptions,
    ) -> TablePage {
        let k = self.columns().len();
        let columns = within(columns, k);
        let layout = LayoutOptions::default()
            .syntax(options.syntax)
            .width(usize::MAX);
        let mut rules = Vec::new();
        rule_lines(&mut rules, self.metadata().rules(), &layout, SHOWN_RULES);
        TablePage {
            header: table_header(self.type_name(), n, k, &layout),
            rows: n,
            columns: k,
            first_number: rows.start as u64 + options.base,
            row_range: rows,
            first_column: columns.start,
            page: columns
                .enumerate()
                .map(|(nth, i)| self.page_column(nth, i, shown, counted, plotted, options))
                .collect(),
            missing_word: Words::of(options.syntax).missing,
            rules,
        }
    }

    /// The column `i` of the table, the one at `nth` of a page of the rows `shown`, whose
    /// missing cells are counted where `counted`, with the plot of the rows `plotted`.
    fn page_column(
        &self,
        nth: usize,
        i: usize,
        shown: &[usize],
        counted: bool,
        plotted: Option<&[usize]>,
        options: &PageOptions,
    ) -> PageColumn {
        let (name, column) = (self.names().get(i), &self.columns()[i]);
        let (cells, meta) = (OwnedView::of_column(column), self.metadata());
        let declared = &self.def().columns;
        let is_own = |c: &&crate::ir::ColumnDef| c.name.as_str() == name;
        // The declared columns stand first, in their order, and only an optional one
        // lacks.
        let own = declared.get(i).filter(is_own);
        let own = own.or_else(|| declared.iter().find(is_own));
        let facts = match own {
            Some(c) => declared_facts(c),
            None => meta.facts(i).cloned().unwrap_or_default(),
        };
        let sensitive = is_sensitive(own.map(|c| &c.field), meta, i);
        let stored;
        let ty = match own {
            Some(c) => &c.ty,
            None => {
                stored = column_type(meta, i, name, None, OwnedView::new(self), cells)
                    .expect("the type of a column of a table");
                stored.as_ref()
            }
        };
        let ty = match ty {
            FieldType::Option { inner, .. } => inner.as_ref(),
            other => other,
        };
        let field = ty;
        let words = Words::of(options.syntax);
        let GridColumn {
            name,
            ty,
            role,
            qualifier,
            missing,
            cells: texts,
            decimals,
            missing_text,
            right,
            ..
        } = grid_column(
            name,
            ty,
            facts.unit,
            sensitive,
            cells,
            shown,
            self.rows(),
            counted,
            options.decimals.get(nth).copied().flatten(),
            words,
        );
        PageColumn {
            name,
            ty,
            role,
            qualifier,
            description: facts.description,
            missing: counted.then_some(missing),
            decimals,
            is_number: right,
            missing_text,
            plot: plotted.map(|rows| {
                let lines = match sensitive {
                    true => plots::withheld(true),
                    false => plots::plot(field, cells, rows, PLOT_WIDTH, right, true),
                };
                lines.try_into().expect("the two lines of a plot of blocks")
            }),
            cells: match sensitive {
                true => Cells::Withheld,
                false => Cells::Texts {
                    exact: match options.exact {
                        true => exact_texts(column, shown, &texts),
                        false => Vec::new(),
                    },
                    shown: texts,
                },
            },
        }
    }
}

/// The exact text of each cell of `rows` of `column` whose printed text, in `printed`,
/// differs from it; empty where none does.
fn exact_texts(
    column: &OwnedColumn,
    rows: &[usize],
    printed: &[Option<String>],
) -> Vec<Option<String>> {
    let of = |&i: &usize, printed: &str| -> Option<String> {
        let text = match column {
            OwnedColumn::Double(x) => {
                let x = x[i];
                if !x.is_finite() || printed.parse() == Ok(x) {
                    return None;
                }
                return Some(ryu_js::Buffer::new().format(x).to_string());
            }
            OwnedColumn::Character(x) => x.get(i)?,
            OwnedColumn::Factor(x) => {
                let level = usize::try_from(x.codes()[i]).ok()?.checked_sub(1)?;
                x.levels().get(level)?
            }
            _ => return None,
        };
        (text != printed).then(|| text.to_string())
    };
    let exact: Vec<Option<String>> = rows
        .iter()
        .zip(printed)
        .map(|(i, printed)| of(i, printed.as_deref()?))
        .collect();
    match exact.iter().any(Option::is_some) {
        true => exact,
        false => Vec::new(),
    }
}

impl Table {
    /// `(table, syntax, distributions) -> html`: the first 20 rows and columns of the table as a
    /// notebook shows them ([`TablePage::html()`]), with the count of those left out. The
    /// rows count from the base of `s`, and the head holds the plots of the columns where
    /// `distributions` holds. Every host with notebooks sends it as `text/html`.
    pub fn notebook_html(&self, s: &'static dyn Syntax, distributions: bool) -> String {
        let options = PageOptions::default().syntax(s).base(s.base());
        let options = options.distributions(distributions);
        let page = self.page(0..SHOWN.0, 0..SHOWN.1, &options);
        page.html(&Theme::rtemis(), HtmlStyle::Inline)
    }
}

impl TablePage {
    /// `(page, theme, style) -> html`: the page as a `div` element of class
    /// `r8`: the header of the print, a `table` element of class `dataframe`, whose head
    /// holds the names, the types, the qualifiers, the missing cells, and the plots, and whose
    /// rows start with their numbers, then the rows and the columns that the page leaves out,
    /// and the table's rules. Every text is escaped, and a missing or a withheld cell
    /// has the role that the print gives it.
    pub fn html(&self, theme: &Theme, style: HtmlStyle) -> String {
        let span = |text: String, role: Role| span_html(&Span::new(text, role), theme, style);
        let line = |l: &Line| -> String {
            let spans = l.spans.iter().map(|s| span_html(s, theme, style));
            format!("<div>{}</div>", spans.collect::<String>())
        };
        let cell = |c: &PageColumn, tag: &str, html: &str| {
            let side = if c.is_number { "right" } else { "left" };
            format!("<{tag} style=\"text-align:{side}\">{html}</{tag}>")
        };
        let head = |of: &dyn Fn(&PageColumn) -> Option<(String, Role)>| -> String {
            let texts: Vec<_> = self.page.iter().map(of).collect();
            if texts.iter().all(Option::is_none) {
                return String::new();
            }
            let cells = self.page.iter().zip(texts).map(|(c, text)| {
                let html = text.map_or_else(String::new, |(t, role)| span(t, role));
                cell(c, "th", &html)
            });
            format!("<tr><th></th>{}</tr>", cells.collect::<String>())
        };
        let mut out = format!("<div class=\"r8\">{}", line(&self.header));
        if !self.page.is_empty() {
            out.push_str("<table class=\"dataframe\"><thead>");
            out.push_str(&head(&|c| Some((c.name.clone(), Role::ColumnName))));
            out.push_str(&head(&|c| Some((c.ty.clone(), c.role))));
            out.push_str(&head(&|c| Some((c.qualifier.clone()?, Role::Summary))));
            out.push_str(&head(&|c| {
                let count = c.missing.filter(|m| *m > 0)?;
                Some((
                    format!("{} {}", group_digits(count), self.missing_word),
                    Role::Missing,
                ))
            }));
            if self.page.iter().any(|c| c.plot.is_some()) {
                let cells = self.page.iter().map(|c| {
                    let lines = c.plot.iter().flatten();
                    // Quarto writes the table anew, with one space for a line's end and
                    // for spaces in a row: a line is an element, and its spaces keep
                    // their number. An empty line keeps its height.
                    let line = |l: &String| {
                        let text = if l.is_empty() { " " } else { l };
                        span(text.replace(' ', "\u{a0}"), c.role)
                    };
                    let lines = lines.map(|l| format!("<div>{}</div>", line(l)));
                    let lines: String = lines.collect();
                    cell(c, "th", &format!("<div {PLOT_STYLE}>{lines}</div>"))
                });
                out.push_str(&format!("<tr><th></th>{}</tr>", cells.collect::<String>()));
            }
            out.push_str("</thead><tbody>");
            for r in 0..self.row_range.len() {
                let number = group_digits(self.first_number + r as u64);
                out.push_str(&format!("<tr><th>{}</th>", span(number, Role::Muted)));
                for c in &self.page {
                    let (text, role) = match &c.cells {
                        Cells::Withheld => ("<sensitive>", Role::Muted),
                        Cells::Texts { shown, .. } => match &shown[r] {
                            Some(t) => (t.as_str(), Role::Plain),
                            None => (c.missing_text, Role::Missing),
                        },
                    };
                    out.push_str(&cell(c, "td", &span(text.to_string(), role)));
                }
                out.push_str("</tr>");
            }
            out.push_str("</tbody></table>");
        }
        let left_out = [
            (self.rows - self.row_range.len(), "row", "rows"),
            (self.columns - self.page.len(), "column", "columns"),
        ];
        for (n, one, several) in left_out {
            if n > 0 {
                let text = format!("{} not shown", pluralize(n as u64, one, several));
                out.push_str(&format!("<div>{}</div>", span(text, Role::Muted)));
            }
        }
        for rule in &self.rules {
            out.push_str(&line(rule));
        }
        out.push_str("</div>");
        out
    }
}

#[cfg(test)]
mod tests;
