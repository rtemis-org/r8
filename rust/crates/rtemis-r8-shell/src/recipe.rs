//! The entries of the recipe of a view, read as the calls of a session: what each reads, and
//! its arguments over a table.

use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::ir::Logic;
use rtemis_r8::rules::each::{EachColumns, each_columns, holds_each};
use rtemis_r8::rules::{ExprPlace, from_parsed, reads};
use rtemis_r8_lang::RecipeCall;
use rtemis_r8_run::tables::TableArguments;

use crate::output::Transcript;
use crate::refusal::{self as refuse, Refusal};
use crate::select::{each_of, with_each};
use crate::session::{Run, SYNTAX, Session};
use crate::value::{Table, Value};

/// The arguments of an entry of a recipe.
#[derive(Debug, Clone, PartialEq)]
pub enum RecipeArguments {
    /// The condition of `filter()`.
    Filter(Logic),
    /// The columns of `sort()`.
    Sort {
        /// The columns, the first foremost.
        by: Vec<String>,
        /// Those of them in descending order.
        descending: Vec<String>,
    },
    /// The columns of `select()`.
    Select {
        /// The columns. Without a table, those that the entry names, by the `exclude` of an
        /// `each()` too.
        columns: Vec<String>,
        /// Whether `each()` selects columns by what the table says of them.
        by_type: bool,
        /// Its form, where it has one.
        form: Option<SelectionForm>,
    },
}

/// The form of a selection that names its columns, or those that it leaves out.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct SelectionForm {
    /// The columns named, which come first.
    pub columns: Vec<String>,
    /// Where it stands, every other column but these follows, in the table's order.
    pub exclude: Option<Vec<String>>,
}

impl SelectionForm {
    /// The form with the columns of an `each()` after it, where that has one.
    fn then(mut self, each: EachColumns) -> Option<SelectionForm> {
        match each {
            _ if each.has_condition || self.exclude.is_some() => return None,
            EachColumns {
                names: Some(names),
                exclude: None,
                ..
            } => add_once(&mut self.columns, names),
            EachColumns {
                names: None,
                exclude,
                ..
            } => self.exclude = Some(exclude.unwrap_or_default()),
            _ => return None,
        }
        Some(self)
    }
}

/// Adds to `columns` each of `names` that it lacks.
fn add_once(columns: &mut Vec<String>, names: impl IntoIterator<Item = String>) {
    for name in names {
        if !columns.contains(&name) {
            columns.push(name);
        }
    }
}

impl RecipeArguments {
    /// The columns that the entry names, each once.
    pub fn reads(&self) -> Vec<String> {
        match self {
            RecipeArguments::Filter(l) => {
                let mut read = reads(l);
                for each in each_columns(l) {
                    let named = [each.names, each.exclude].into_iter().flatten();
                    add_once(&mut read, named.flatten());
                }
                read
            }
            RecipeArguments::Sort { by, descending } => {
                let mut read = by.clone();
                read.extend(descending.iter().filter(|d| !by.contains(d)).cloned());
                read
            }
            RecipeArguments::Select { columns, .. } => columns.clone(),
        }
    }

    /// Whether the entry reads columns beside those that it names, by their types.
    pub fn reads_by_type(&self) -> bool {
        match self {
            RecipeArguments::Filter(l) => holds_each(l),
            RecipeArguments::Sort { .. } => false,
            RecipeArguments::Select { by_type, .. } => *by_type,
        }
    }
}

impl Session {
    /// `(operation, arguments, table) -> arguments`: the entry of a recipe, read over the
    /// columns of `x`, or without a table. The error is that of the text, or of the entry that
    /// `x` lacks a column for. An entry that reads a value of the session by `@name` is
    /// refused, since a recipe is stored without the session.
    pub fn recipe_arguments(
        &self,
        op: &str,
        r8: &str,
        x: Option<&Table>,
    ) -> Result<RecipeArguments, Box<Diagnostic>> {
        let entry = RecipeCall::parse(op, r8).map_err(|f| Box::new(f.record(SYNTAX)))?;
        let value = |e: &_| {
            let value = self.logic(e, ExprPlace::Calculation).ok()?;
            Some(Value::Constant(value).text())
        };
        if let Some(refused) = entry.session_value(value) {
            return Err(Box::new(refused.record(SYNTAX)));
        }
        let read = self.entry_arguments(&entry, x);
        read.map_err(|refused| Box::new(refused.failure(entry.text()).error))
    }

    fn entry_arguments(
        &self,
        entry: &RecipeCall,
        x: Option<&Table>,
    ) -> Result<RecipeArguments, Refusal> {
        let sink = &mut Transcript::default();
        let call = entry.call();
        let run = &mut Run::new(entry.text(), call.span(), sink);
        // The types of the columns decide the arguments, and no row does.
        let given = x.map_or(Value::Unknown, |x| Value::Table(x.slice(0..0)));
        let a = self.arguments(call, Some((given, call.name().span())), run)?;
        let taken: &[&str] = match entry.operation() {
            "filter" => &["rule"],
            "sort" => &["by", "descending"],
            _ => &["columns"],
        };
        let other = a.given.iter().find(|(name, _, at)| {
            name != "x" && a.place(name) == Some(*at) && !taken.contains(&&**name)
        });
        if let Some((name, _, at)) = other {
            return Err(refuse::unread(name, *at));
        }
        let strings = |name| a.strings(name).into_iter().map(str::to_string).collect();
        Ok(match entry.operation() {
            "filter" => {
                let (rule, _) = a.condition("rule").expect("declared");
                RecipeArguments::Filter(rule.clone())
            }
            "sort" => RecipeArguments::Sort {
                by: strings("by"),
                descending: strings("descending"),
            },
            _ => {
                let items = call.arguments().iter().find_map(|a| with_each(a.value()));
                let mut columns: Vec<String> = strings("columns");
                let mut form = Some(SelectionForm::default());
                if items.is_none() {
                    form = form.map(|f| SelectionForm {
                        columns: columns.clone(),
                        ..f
                    });
                }
                let mut named = Vec::new();
                for item in items.unwrap_or_default() {
                    if let Some(e) = each_of(item) {
                        let e = from_parsed(e, ExprPlace::Calculation, self)?;
                        for each in each_columns(&e) {
                            let of = [each.names.clone(), each.exclude.clone()];
                            add_once(&mut named, of.into_iter().flatten().flatten());
                            form = form.and_then(|f| f.then(each));
                        }
                    } else if let Ok(of) = self.columns_of_item(item, true, run)? {
                        add_once(&mut named, of.iter().cloned());
                        let names = Some(of);
                        let of = EachColumns {
                            names,
                            ..EachColumns::default()
                        };
                        form = form.and_then(|f| f.then(of));
                    }
                }
                if x.is_none() {
                    add_once(&mut columns, named);
                }
                RecipeArguments::Select {
                    columns,
                    by_type: items.is_some(),
                    form,
                }
            }
        })
    }
}
