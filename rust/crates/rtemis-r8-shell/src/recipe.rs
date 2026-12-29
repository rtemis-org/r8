//! The entries of the recipe of a view, read as the calls of a session: what each reads, and
//! its arguments over a table.

use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::ir::Logic;
use rtemis_r8::rules::each::holds_each;
use rtemis_r8::rules::{ExprPlace, reads};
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
        /// The columns. Without a table, those that the entry names.
        columns: Vec<String>,
        /// Whether `each()` selects columns by what the table says of them.
        by_type: bool,
    },
}

impl RecipeArguments {
    /// The columns that the entry names, each once.
    pub fn reads(&self) -> Vec<String> {
        match self {
            RecipeArguments::Filter(l) => reads(l),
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
                if x.is_none() {
                    for item in items.unwrap_or_default() {
                        if each_of(item).is_none()
                            && let Ok(named) = self.columns_of_item(item, true, run)?
                        {
                            columns.extend(named);
                        }
                    }
                }
                RecipeArguments::Select {
                    columns,
                    by_type: items.is_some(),
                }
            }
        })
    }
}
